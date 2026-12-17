{-# LANGUAGE OverloadedStrings #-}

-- Pandoc's Markdown reader keeps the HTML in a document as raw HTML. The figures and images in it are read with
-- Pandoc's HTML reader here, so that they are figures and images like the ones written in Markdown.
module Markdown.HtmlImages (readHtmlFiguresAndImages) where

import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Text.Pandoc (PandocError, ReaderOptions (readerExtensions), readHtml, runPure)
import Text.Pandoc.Definition (Block (..), Format (..), Inline (Image, RawInline), Pandoc (..))
import Text.Pandoc.Extensions (Extension (Ext_raw_html), enableExtension)
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Walk (query, walk)
import Text.Pandoc.XML (html4Attributes, html5Attributes, rdfaAttributes)

readHtmlFiguresAndImages :: (Block -> Bool) -> ReaderOptions -> Pandoc -> Pandoc
readHtmlFiguresAndImages mustStayRawHtml opts = readHtmlImages opts . readHtmlFigures mustStayRawHtml opts

readHtmlFigures :: (Block -> Bool) -> ReaderOptions -> Pandoc -> Pandoc
readHtmlFigures mustStayRawHtml opts (Pandoc meta blocks) = Pandoc meta (walk readHtmlFigure blocks)
  where
    readHtmlFigure :: Block -> Block
    readHtmlFigure block@(RawBlock (Format "html") html) = case readWithPandocHtmlReader opts html of
      [figure@Figure {}] | not (mustStayRawHtml figure || hasHtml4OnlyAttribute figure) -> figure
      -- Any other HTML stays as it was written.
      _ -> block
    readHtmlFigure block = block

    hasHtml4OnlyAttribute :: Block -> Bool
    hasHtml4OnlyAttribute figure = any isHtml4Only (query figureAttributeNames figure <> query imageAttributeNames figure)

    figureAttributeNames :: Block -> [T.Text]
    figureAttributeNames (Figure (_, _, keyValues) _ _) = map fst keyValues
    figureAttributeNames _ = []

    imageAttributeNames :: Inline -> [T.Text]
    imageAttributeNames (Image (_, _, keyValues) _ _) = map fst keyValues
    imageAttributeNames _ = []

    -- Pandoc's HTML writer writes these names with a `data-` prefix: `align` becomes `data-align`.
    isHtml4Only :: T.Text -> Bool
    isHtml4Only name = Set.member name html4Attributes && Set.notMember name (html5Attributes <> rdfaAttributes)

readHtmlImages :: ReaderOptions -> Pandoc -> Pandoc
readHtmlImages opts (Pandoc meta blocks) = Pandoc meta ((walk readHtmlImage . walk readLoneHtmlImageAsCaptionless) blocks)
  where
    readLoneHtmlImageAsCaptionless :: Block -> Block
    readLoneHtmlImageAsCaptionless (Para [inline]) = Para [maybe inline moveAltToAttribute (imageFromRawHtml inline)]
    readLoneHtmlImageAsCaptionless (Plain [inline]) = Plain [maybe inline moveAltToAttribute (imageFromRawHtml inline)]
    readLoneHtmlImageAsCaptionless block = block

    moveAltToAttribute :: Inline -> Inline
    moveAltToAttribute (Image (identifier, classes, keyValues) alt target)
      -- Markdown's brackets hold the caption of an image alone in a paragraph, so its alt is the `alt` attribute.
      | not (null alt) = Image (identifier, classes, ("alt", stringify alt) : keyValues) [] target
    moveAltToAttribute inline = inline

    readHtmlImage :: Inline -> Inline
    readHtmlImage inline = fromMaybe inline (imageFromRawHtml inline)

    imageFromRawHtml :: Inline -> Maybe Inline
    imageFromRawHtml (RawInline (Format "html") html) = case readWithPandocHtmlReader opts html of
      [Plain [image@Image {}]] -> Just image
      _ -> Nothing
    imageFromRawHtml _ = Nothing

-- No blocks for HTML the reader fails on.
readWithPandocHtmlReader :: ReaderOptions -> T.Text -> [Block]
readWithPandocHtmlReader opts html = either noBlocks blocksOf eitherDoc
  where
    eitherDoc :: Either PandocError Pandoc
    eitherDoc = runPure (readHtml optsKeepingRawHtml html)

    -- With `raw_html`, the HTML reader keeps the elements it has no node for as raw HTML, where it would
    -- otherwise leave them out.
    optsKeepingRawHtml = opts {readerExtensions = enableExtension Ext_raw_html (readerExtensions opts)}

    noBlocks :: PandocError -> [Block]
    noBlocks _ = []

    blocksOf :: Pandoc -> [Block]
    blocksOf (Pandoc _ htmlBlocks) = htmlBlocks
