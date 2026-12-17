module ProseMirror.PandocTreeShape.Figure (isSupportedFigure) where

import Text.Pandoc.Definition (Block (..), Caption (..), Inline (Image))

-- The figures the editor's figure holds: one image, and no caption or a caption of one paragraph.
isSupportedFigure :: Block -> Bool
isSupportedFigure (Figure _ (Caption Nothing caption) [Plain [Image {}]]) = isAtMostOneParagraph caption
isSupportedFigure _ = False

isAtMostOneParagraph :: [Block] -> Bool
isAtMostOneParagraph [] = True
isAtMostOneParagraph [Plain _] = True
isAtMostOneParagraph [Para _] = True
isAtMostOneParagraph _ = False
