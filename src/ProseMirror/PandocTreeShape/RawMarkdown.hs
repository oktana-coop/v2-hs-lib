{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- The editor doesn't yet support all Pandoc blocks. Each of the non-supported ones becomes a raw Markdown 
-- block holding the Markdown writer's rendering of it, so that it can be edited as text.
module ProseMirror.PandocTreeShape.RawMarkdown (renderUnsupportedBlocksAsMarkdown, isSupportedBlock, holdsNotes) where

import Data.Monoid (Any (..))
import qualified Data.Text as T
import Markdown.PandocWriter (writeNormalizedMarkdown)
import Text.Pandoc (PandocMonad, WriterOptions (writerTemplate))
import Text.Pandoc.Definition (Block (..), Caption (..), Format (..), Inline (Note), Pandoc (..), nullMeta)
import Text.Pandoc.Walk (query, walkM)

renderUnsupportedBlocksAsMarkdown :: (PandocMonad m) => WriterOptions -> Pandoc -> m Pandoc
-- Only the body: the metadata is front matter text.
renderUnsupportedBlocksAsMarkdown opts (Pandoc meta blocks) = Pandoc meta <$> renderUnsupportedAsMarkdown blocks
  where
    renderUnsupportedAsMarkdown :: (PandocMonad m) => [Block] -> m [Block]
    renderUnsupportedAsMarkdown = traverse renderAsMarkdownIfUnsupported

    renderAsMarkdownIfUnsupported :: (PandocMonad m) => Block -> m Block
    renderAsMarkdownIfUnsupported block
      | isSupportedBlock block = traverseNestedBlocks renderUnsupportedAsMarkdown block
      -- Left as it is: rendering it as Markdown would renumber its notes from 1, clashing with the document's.
      | holdsNotes block = pure block
      | otherwise = renderAsMarkdown block

    renderAsMarkdown :: (PandocMonad m) => Block -> m Block
    renderAsMarkdown block = do
      markdown <- writeNormalizedMarkdown opts {writerTemplate = Nothing} (Pandoc nullMeta [block])
      pure (RawBlock (Format "markdown") (T.dropWhileEnd (== '\n') markdown))

-- The supported block with the function applied to each list of blocks nested in it: its children, and the blocks
-- of its notes and caption.
traverseNestedBlocks :: forall m. (Monad m) => ([Block] -> m [Block]) -> Block -> m Block
traverseNestedBlocks f block = case block of
  Plain inlines -> Plain <$> traverseNoteBlocks inlines
  Para inlines -> Para <$> traverseNoteBlocks inlines
  Header level attr inlines -> Header level attr <$> traverseNoteBlocks inlines
  BlockQuote children -> BlockQuote <$> f children
  BulletList items -> BulletList <$> traverse f items
  OrderedList attrs items -> OrderedList attrs <$> traverse f items
  Figure attr caption children -> Figure attr <$> traverseCaptionBlocks caption <*> f children
  Div attr children -> Div attr <$> f children
  -- Code blocks, raw blocks and horizontal rules hold no other blocks.
  _ -> pure block
  where
    traverseNoteBlocks :: [Inline] -> m [Inline]
    traverseNoteBlocks = walkM traverseNote

    traverseNote :: Inline -> m Inline
    traverseNote (Note children) = Note <$> f children
    traverseNote inline = pure inline

    traverseCaptionBlocks :: Caption -> m Caption
    traverseCaptionBlocks (Caption short children) = Caption <$> traverse traverseNoteBlocks short <*> f children

-- The blocks the editor has a node for.
isSupportedBlock :: Block -> Bool
isSupportedBlock block = case block of
  Plain _ -> True
  Para _ -> True
  Header {} -> True
  CodeBlock {} -> True
  RawBlock {} -> True
  BlockQuote _ -> True
  BulletList _ -> True
  OrderedList {} -> True
  HorizontalRule -> True
  Figure {} -> True
  Div {} -> True
  _ -> False

holdsNotes :: Block -> Bool
holdsNotes = getAny . query isNote
  where
    isNote :: Inline -> Any
    isNote (Note _) = Any True
    isNote _ = Any False
