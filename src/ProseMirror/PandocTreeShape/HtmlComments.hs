{-# LANGUAGE OverloadedStrings #-}

module ProseMirror.PandocTreeShape.HtmlComments (dropHtmlComments, dropEmptyHtmlComments) where

import qualified Data.Text as T
import Text.Pandoc.Definition as Pandoc (Block (..), Format (..), Inline (..), Pandoc)
import Text.Pandoc.Walk (walk)

-- Pandoc represents HTML comments (notably its `<!-- -->` block separator) as raw blocks, or raw inlines within a
-- paragraph, that carry no document content. They have no ProseMirror representation but are safe to discard, so we
-- drop them before tree conversion. Any *other* raw block or inline survives and becomes a conversion error.
-- TODO: Keep HTML comments instead of dropping them: a save deletes them from the file.
dropHtmlComments :: Pandoc.Pandoc -> Pandoc.Pandoc
dropHtmlComments = walk (filter (not . isHtmlCommentBlock)) . walk (filter (not . isHtmlCommentInline))
  where
    isHtmlCommentBlock :: Pandoc.Block -> Bool
    isHtmlCommentBlock (Pandoc.RawBlock format content) = isHtmlComment format content
    isHtmlCommentBlock _ = False

    isHtmlCommentInline :: Pandoc.Inline -> Bool
    isHtmlCommentInline (Pandoc.RawInline format content) = isHtmlComment format content
    isHtmlCommentInline _ = False

isHtmlComment :: Pandoc.Format -> T.Text -> Bool
isHtmlComment (Pandoc.Format formatName) content =
  formatName == "html" && "<!--" `T.isPrefixOf` strippedContent && "-->" `T.isSuffixOf` strippedContent
  where
    strippedContent = T.strip content

dropEmptyHtmlComments :: Pandoc.Pandoc -> Pandoc.Pandoc
dropEmptyHtmlComments = walk (filter (not . isEmptyHtmlCommentBlock)) . walk (filter (not . isEmptyHtmlCommentInline))
  where
    isEmptyHtmlCommentBlock :: Pandoc.Block -> Bool
    isEmptyHtmlCommentBlock (Pandoc.RawBlock format content) = isEmptyHtmlComment format content
    isEmptyHtmlCommentBlock _ = False

    isEmptyHtmlCommentInline :: Pandoc.Inline -> Bool
    isEmptyHtmlCommentInline (Pandoc.RawInline format content) = isEmptyHtmlComment format content
    isEmptyHtmlCommentInline _ = False



isEmptyHtmlComment :: Pandoc.Format -> T.Text -> Bool
isEmptyHtmlComment format content = isHtmlComment format content && T.null (T.strip commentText)
  where
    commentText = (T.dropEnd 3 . T.drop 4 . T.strip) content
