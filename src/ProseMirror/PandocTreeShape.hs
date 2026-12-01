-- Pandoc tree shapes reconciled with the ProseMirror model, one module per shape.
module ProseMirror.PandocTreeShape
  ( module ProseMirror.PandocTreeShape.HeadingAttrs,
    module ProseMirror.PandocTreeShape.ImageAlt,
    module ProseMirror.PandocTreeShape.ImplicitFigure,
    module ProseMirror.PandocTreeShape.OrderedListAttrs,
    module ProseMirror.PandocTreeShape.ListSpacing,
    module ProseMirror.PandocTreeShape.UnrepresentableContent,
    reconcileWithProseMirrorModel,
    dropDetailsLostInProseMirror,
  )
where

import Markdown.HtmlComments (dropHtmlComments)
import ProseMirror.PandocTreeShape.HeadingAttrs
import ProseMirror.PandocTreeShape.ImageAlt
import ProseMirror.PandocTreeShape.ImplicitFigure
import ProseMirror.PandocTreeShape.OrderedListAttrs
import ProseMirror.PandocTreeShape.ListSpacing
import ProseMirror.PandocTreeShape.UnrepresentableContent
import Text.Pandoc.Definition (Block, Pandoc (..))

-- What a Pandoc document goes through before it is mapped to ProseMirror nodes, by the conversion and by
-- the diff alike: implicit figures reconciled with ProseMirror's figure model, HTML comments dropped.
-- TODO: reconstruct supported raw HTML (e.g. `<figure>` with a caption) into native Pandoc
-- blocks here, so it flows through the normal conversion path instead of erroring downstream.
-- TODO: Keep block HTML comments with text instead of dropping them: a save deletes them from the file.
reconcileWithProseMirrorModel :: Pandoc -> Pandoc
reconcileWithProseMirrorModel = dropHtmlComments . stripCaptionEqualToAlt . wrapLoneImageInFigure

-- Only the body loses these details, as ProseMirror nodes. ProseMirror's doc holds the metadata as front matter
-- text, which keeps them.
dropDetailsLostInProseMirror :: Pandoc -> Pandoc
dropDetailsLostInProseMirror (Pandoc meta blocks) = Pandoc meta (dropDetails blocks)
  where
    dropDetails :: [Block] -> [Block]
    dropDetails = stringifyImageAlt . plainToPara . stripOrderedListAttrs . stripHeadingAttrs
