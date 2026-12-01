{-# LANGUAGE OverloadedStrings #-}

module Markdown.HtmlComments (dropInlineHtmlComments, dropEmptyHtmlComments) where

import qualified Data.Text as T
import Text.Pandoc.Definition as Pandoc (Block (..), Format (..), Inline (..), Pandoc)
import Text.Pandoc.Walk (walk)

dropInlineHtmlComments :: Pandoc.Pandoc -> Pandoc.Pandoc
dropInlineHtmlComments = walk (filter (not . isHtmlCommentInline))
  where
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
