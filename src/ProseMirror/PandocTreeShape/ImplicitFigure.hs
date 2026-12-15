{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- Pandoc ↔ ProseMirror bridge for Pandoc's implicit_figures extension.
--
-- When implicit_figures is enabled, Pandoc emits a Figure for a lone image with text in its brackets. The text is the figure's caption,
-- and Pandoc also gives it to the image as its alt (so alt == caption), unless an `alt` attribute holds another one.
-- Also, Pandoc emits a Paragraph with an inline image (not a Figure) when it encounters `![](url)` (no caption) in Markdown,
-- keeping an `alt` attribute among the image's key-values.
-- In the ProseMirror model, a block-level image is always a figure with an optional caption, and its image has an alt only when the author wrote one.
-- This module's functions reconcile the above models.
module ProseMirror.PandocTreeShape.ImplicitFigure (dropAltEqualToCaption, unwrapCaptionlessFigure, wrapLoneImageInFigure) where

import Data.List (find)
import qualified Data.Text as T
import qualified Text.Pandoc.Builder as Builder (text, toList)
import Text.Pandoc.Definition as Pandoc (Block (..), Caption (..), Inline (..))
import Text.Pandoc.Walk (Walkable, walk)
import Utils.Pandoc (equalWhenStringified)

dropAltEqualToCaption :: (Walkable Block t) => t -> t
dropAltEqualToCaption = walk dropAlt
  where
    dropAlt :: Block -> Block
    dropAlt (Pandoc.Figure attr cap [Pandoc.Plain [Pandoc.Image imageAttr alt target]])
      | not (null alt) && altEqualToCaption cap alt = Pandoc.Figure attr cap [Pandoc.Plain [Pandoc.Image imageAttr [] target]]
    dropAlt b = b

    altEqualToCaption :: Caption -> [Inline] -> Bool
    altEqualToCaption (Pandoc.Caption Nothing [Pandoc.Plain capInlines]) alt = capInlines `equalWhenStringified` alt
    altEqualToCaption (Pandoc.Caption Nothing [Pandoc.Para capInlines]) alt = capInlines `equalWhenStringified` alt
    altEqualToCaption _ _ = False

-- A captionless figure whose image has no alt can't be written as a Markdown figure,
-- so unwrap it to a plain image that serializes to `![](url)`.
unwrapCaptionlessFigure :: (Walkable Block t) => t -> t
unwrapCaptionlessFigure = walk unwrap
  where
    unwrap :: Block -> Block
    unwrap (Pandoc.Figure (figureId, _, _) (Pandoc.Caption Nothing []) [Pandoc.Plain [Pandoc.Image (imageId, imageClasses, imageKeyValues) [] target]]) =
      Pandoc.Para [Pandoc.Image (unwrappedImageId, imageClasses, imageKeyValues) [] target]
      where
        -- The figure's identifier moves back to the image, unless the image has its own.
        unwrappedImageId
          | T.null imageId = figureId
          | otherwise = imageId
    unwrap block = block

-- The inverse of unwrapCaptionlessFigure:
-- a lone image in a paragraph (`![](url)`, which Pandoc leaves as a plain image because it has no caption) is wrapped into a captionless Figure.
wrapLoneImageInFigure :: (Walkable Block t) => t -> t
wrapLoneImageInFigure = walk wrap
  where
    wrap :: Block -> Block
    wrap (Pandoc.Para [Pandoc.Image (imageId, imageClasses, imageKeyValues) alt target]) =
      Pandoc.Figure figureAttr (Pandoc.Caption Nothing []) [Pandoc.Plain [Pandoc.Image wrappedImageAttr wrappedAlt target]]
      where
        -- The image's identifier moves to the figure, where Pandoc keeps a figure's identifier.
        figureAttr = (imageId, [], [])
        wrappedImageAttr = (T.empty, imageClasses, filter (not . isAltWithText) imageKeyValues)
        -- An empty `alt` stays in the key-values: as the image's alt it would read as no alt.
        isAltWithText (key, value) = key == "alt" && not (T.null value)
        -- Pandoc leaves the `alt` attribute of an image without a caption in its key-values, so it's moved to the image's alt here.
        wrappedAlt = maybe alt (Builder.toList . Builder.text . snd) (find isAltWithText imageKeyValues)
    wrap block = block
