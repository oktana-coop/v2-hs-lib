module ProseMirror.PandocTreeShape.UnrepresentableContent (UnrepresentableContent (..), maybeUnrepresentableBlockContent, maybeUnrepresentableInlineContent, findUnrepresentableContent, findUnrepresentableMetadataContent, findUnrepresentableBlocks, findUnrepresentableInlines, dropUnrepresentableContent) where

import Data.Maybe (isJust, maybeToList)
import ProseMirror.PandocTreeShape.RawMarkdown (isSupportedBlock, holdsNotes)
import Text.Pandoc.Definition as Pandoc (Block (..), Inline (..), Meta, Pandoc (..))
import Text.Pandoc.Walk (query, walk)

data UnrepresentableContent
  = RawBlockNoteContent
  | StrikeoutContent
  | UnderlineContent
  | SmallCapsContent
  | SuperscriptContent
  | SubscriptContent
  | SpanContent
  | MathContent
  | CitationContent
  | RawInlineContent
  | MetadataNoteContent
  deriving (Show, Eq, Ord)

maybeUnrepresentableBlockContent :: Pandoc.Block -> Maybe UnrepresentableContent
maybeUnrepresentableBlockContent block
  -- Unsupported blocks are rendered as Markdown, except the ones holding notes.
  | not (isSupportedBlock block) && holdsNotes block = Just RawBlockNoteContent
  | otherwise = Nothing

maybeUnrepresentableInlineContent :: Pandoc.Inline -> Maybe UnrepresentableContent
maybeUnrepresentableInlineContent inline = case inline of
  Pandoc.Strikeout _ -> Just StrikeoutContent
  Pandoc.Underline _ -> Just UnderlineContent
  Pandoc.SmallCaps _ -> Just SmallCapsContent
  Pandoc.Superscript _ -> Just SuperscriptContent
  Pandoc.Subscript _ -> Just SubscriptContent
  Pandoc.Span _ _ -> Just SpanContent
  Pandoc.Math _ _ -> Just MathContent
  Pandoc.Cite _ _ -> Just CitationContent
  Pandoc.RawInline _ _ -> Just RawInlineContent
  _ -> Nothing

findUnrepresentableContent :: Pandoc.Pandoc -> [UnrepresentableContent]
findUnrepresentableContent doc@(Pandoc.Pandoc meta _) =
  query (maybeToList . maybeUnrepresentableBlockContent) doc
    <> query (maybeToList . maybeUnrepresentableInlineContent) doc
    <> findUnrepresentableMetadataContent meta

findUnrepresentableMetadataContent :: Meta -> [UnrepresentableContent]
findUnrepresentableMetadataContent = query metadataNoteContent
  where
    metadataNoteContent :: Pandoc.Inline -> [UnrepresentableContent]
    -- ProseMirror's doc keeps the metadata as front matter, which can't hold the contents of notes.
    metadataNoteContent (Pandoc.Note _) = [MetadataNoteContent]
    metadataNoteContent _ = []

findUnrepresentableBlocks :: Pandoc.Pandoc -> [Pandoc.Block]
findUnrepresentableBlocks = query (\block -> [block | isUnrepresentableBlock block])

findUnrepresentableInlines :: Pandoc.Pandoc -> [Pandoc.Inline]
findUnrepresentableInlines = query (\inline -> [inline | isUnrepresentableInline inline])

dropUnrepresentableContent :: Pandoc.Pandoc -> Pandoc.Pandoc
dropUnrepresentableContent = walk (filter (not . isUnrepresentableInline)) . walk (filter (not . isUnrepresentableBlock))

isUnrepresentableBlock :: Pandoc.Block -> Bool
isUnrepresentableBlock = isJust . maybeUnrepresentableBlockContent

isUnrepresentableInline :: Pandoc.Inline -> Bool
isUnrepresentableInline = isJust . maybeUnrepresentableInlineContent
