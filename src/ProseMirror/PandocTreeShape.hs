-- Pandoc tree shapes reconciled with the ProseMirror model, one module per shape.
module ProseMirror.PandocTreeShape
  ( module ProseMirror.PandocTreeShape.HeadingAttrs,
    module ProseMirror.PandocTreeShape.ImageAlt,
    module ProseMirror.PandocTreeShape.ImplicitFigure,
    module ProseMirror.PandocTreeShape.OrderedListAttrs,
    module ProseMirror.PandocTreeShape.ListSpacing,
    module ProseMirror.PandocTreeShape.RawMarkdown,
    module ProseMirror.PandocTreeShape.UnrepresentableContent,
    reconcileWithProseMirrorModel,
    dropDetailsLostInProseMirror,
  )
where

import Markdown.HtmlComments (dropEmptyHtmlComments, dropInlineHtmlComments)
import ProseMirror.PandocTreeShape.HeadingAttrs
import ProseMirror.PandocTreeShape.ImageAlt
import ProseMirror.PandocTreeShape.ImplicitFigure
import ProseMirror.PandocTreeShape.OrderedListAttrs
import ProseMirror.PandocTreeShape.ListSpacing
import ProseMirror.PandocTreeShape.RawMarkdown
import ProseMirror.PandocTreeShape.UnrepresentableContent
import Text.Pandoc (PandocMonad, WriterOptions)
import Text.Pandoc.Definition (Block, Pandoc (..))

-- What a Pandoc document goes through before it is mapped to ProseMirror nodes, by the conversion and by
-- the diff alike: unsupported blocks rendered as raw Markdown, implicit figures reconciled with ProseMirror's
-- figure model, empty and inline HTML comments dropped.
--
-- TODO: Read simple HTML figures and lone `<img>`s in Markdown as Pandoc figures, so the editor shows them as figures.
reconcileWithProseMirrorModel :: (PandocMonad m) => WriterOptions -> Pandoc -> m Pandoc
reconcileWithProseMirrorModel opts =
  fmap (dropInlineHtmlComments . dropEmptyHtmlComments . stripCaptionEqualToAlt . wrapLoneImageInFigure)
    . renderUnsupportedBlocksAsMarkdown opts

-- Only the body loses these details, as ProseMirror nodes. ProseMirror's doc holds the metadata as front matter
-- text, which keeps them.
dropDetailsLostInProseMirror :: Pandoc -> Pandoc
dropDetailsLostInProseMirror (Pandoc meta blocks) = Pandoc meta (dropDetails blocks)
  where
    dropDetails :: [Block] -> [Block]
    dropDetails = stringifyImageAlt . plainToPara . stripOrderedListAttrs . stripHeadingAttrs
