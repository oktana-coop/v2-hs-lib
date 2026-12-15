{-# LANGUAGE OverloadedStrings #-}

module ProseMirror.Tree (PMTree, PMTreeNode (..), groupedInlinesPandocTreeToPMTree, pmDocFromPMTree, leafTextSpansPandocTreeNodeToPMNode, treeTextSpanNodeToPMTextNode, treeMarkToPMMark, pmNodeFromInlineSpan, pmTreeFromPMDoc, pmTreeToGroupedInlinesTree) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (nonEmpty, toList)
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import qualified Data.Text as T
import Data.Tree (Tree (..), foldTree, unfoldTree)
import DocTree.Common as RichText (BlockNode (..), Image (..), InlineSpan (..), LinkMark (..), Mark (..), NoteId (..), TextSpan (..))
import qualified DocTree.GroupedInlines as GroupedInlinesTree
import qualified DocTree.LeafTextSpans as LeafTextSpansTree
import GHC.Base (NonEmpty)
import ProseMirror.Error (PMConversionError (..))
import ProseMirror.Model (CodeBlockLanguage)
import qualified ProseMirror.Model as PM (Block (..), BlockNode (..), CodeBlockLanguage (..), HeadingLevel (..), Image (..), InlineNode (..), Link (..), Mark (..), Node (..), NoteId (..), OrderedListStart (..), PMDoc (..), PandocAttributes (..), RawBlockFormat (..), TextNode (..), assertRootNodeIsDoc, wrapChildrenToBlock)
import qualified Text.Pandoc.Builder as Pandoc
  ( Attr,
    Block (..),
    Caption (..),
    Format (..),
    Inline (..),
    ListNumberDelim (DefaultDelim),
    ListNumberStyle (DefaultStyle),
    emptyCaption,
    nullAttr,
  )
import qualified Text.Pandoc.Shared as Pandoc (stringify)

data PMTreeNode
  = PMNode PM.Node
  | WrapperInlineNode
  | WrapperBlockNode
  | -- Nodes that cannot be represented in ProseMirror.
    UnrepresentableNode
  deriving (Show)

type PMTree = Tree PMTreeNode

pmDocFromPMTree :: PMTree -> Either PMConversionError PM.PMDoc
pmDocFromPMTree pmTree = foldTree pmTreeNodeFolder pmTree >>= extractRootBlock
  where
    extractRootBlock :: [PM.Node] -> Either PMConversionError PM.PMDoc
    extractRootBlock nodes = case listToMaybe nodes of
      Just node -> first InvariantError (PM.assertRootNodeIsDoc node)
      Nothing -> Left (InvariantError "No root node found.")

pmTreeNodeFolder :: PMTreeNode -> [Either PMConversionError [PM.Node]] -> Either PMConversionError [PM.Node]
pmTreeNodeFolder pmTreeNode eitherChildNodes = do
  childNodes <- sequenceA eitherChildNodes
  pmTreeNodeToPMNodes pmTreeNode childNodes
  where
    pmTreeNodeToPMNodes :: PMTreeNode -> [[PM.Node]] -> Either PMConversionError [PM.Node]
    pmTreeNodeToPMNodes (PMNode pmNode@(PM.InlineNode _)) _ = Right [pmNode]
    pmTreeNodeToPMNodes WrapperInlineNode childNodes = Right $ concat childNodes
    pmTreeNodeToPMNodes WrapperBlockNode childNodes = Right $ concat childNodes
    pmTreeNodeToPMNodes UnrepresentableNode _ = Left (InvariantError unrepresentableNodeErrorMessage)
    pmTreeNodeToPMNodes (PMNode (PM.BlockNode blockNode)) childNodes = Right [PM.BlockNode $ PM.wrapChildrenToBlock blockNode $ concat childNodes]

unrepresentableNodeErrorMessage :: String
unrepresentableNodeErrorMessage = "Found content with no ProseMirror representation."

groupedInlinesPandocTreeToPMTree :: Tree GroupedInlinesTree.DocNode -> Either PMConversionError PMTree
-- The doc's metadata isn't read from the tree.
groupedInlinesPandocTreeToPMTree (Node GroupedInlinesTree.Root childTrees) = do
  pmChildren <- traverse groupedInlinesPandocTreeToPMTree childTrees
  Right $ Node (PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.Doc Nothing, PM.content = Nothing}) pmChildren
-- The metadata has no nodes in ProseMirror, so the tree must have no metadata subtree.
groupedInlinesPandocTreeToPMTree (Node GroupedInlinesTree.Metadata _) = Left (UnexpectedTreeShapeError metadataNodeErrorMessage)
groupedInlinesPandocTreeToPMTree (Node (GroupedInlinesTree.MetaNode _) _) = Left (UnexpectedTreeShapeError metadataNodeErrorMessage)
-- The body has no node in ProseMirror: its blocks are the doc's content.
groupedInlinesPandocTreeToPMTree (Node GroupedInlinesTree.Body childTrees) = do
  pmChildren <- traverse groupedInlinesPandocTreeToPMTree childTrees
  Right $ Node WrapperBlockNode pmChildren
-- Figure is special-cased: PM's `figure { figure_content { image? }, caption? }` shape
-- constrains its children, which the generic block clause below can't validate.
groupedInlinesPandocTreeToPMTree (Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode blockNode@(RichText.PandocBlock (Pandoc.Figure _ _ _)))) childTrees) = do
  (maybeContentTree, maybeCaptionTree) <- parseFigureSubtrees childTrees
  pmContent <- traverse groupedInlinesPandocTreeToPMTree maybeContentTree
  pmCaption <- traverse groupedInlinesPandocTreeToPMTree maybeCaptionTree
  Right $ Node (treeBlockNodeToPMBlockNode blockNode) (maybeToList pmContent ++ maybeToList pmCaption)
groupedInlinesPandocTreeToPMTree (Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode blockNode)) childTrees) = do
  pmChildren <- traverse groupedInlinesPandocTreeToPMTree childTrees
  Right $ Node (treeBlockNodeToPMBlockNode blockNode) pmChildren
groupedInlinesPandocTreeToPMTree (Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.InlineNode (GroupedInlinesTree.InlineContent inlineSpans))) _) =
  Right $ Node WrapperInlineNode (map pmTreeFromInlineSpan inlineSpans)

-- pandoc-tree always lifts a Figure's list of blocks into a FigureContent and (when non-empty)
-- the caption into a Caption sibling, body first. Both are optional in the result. The
-- parser accepts those shapes and rejects anything else (multi-content, wrong order, unexpected child types).
-- The at-most-one-image constraint is also enforced here (figure_content { image? }).
parseFigureSubtrees :: [Tree GroupedInlinesTree.DocNode] -> Either PMConversionError (Maybe (Tree GroupedInlinesTree.DocNode), Maybe (Tree GroupedInlinesTree.DocNode))
parseFigureSubtrees [] = Right (Nothing, Nothing)
parseFigureSubtrees [c]
  | isCaptionTree c = Right (Nothing, Just c)
  | isFigureContentTree c, hasAtMostOneImage c = Right (Just c, Nothing)
  | isFigureContentTree c = Left (NodeSpecViolationError figureContentErrorMessage)
  | otherwise = Left (UnexpectedTreeShapeError "Figure child must be a FigureContent or a Caption")
parseFigureSubtrees [c1, c2]
  | isFigureContentTree c1, isCaptionTree c2, hasAtMostOneImage c1 = Right (Just c1, Just c2)
  | isFigureContentTree c1, isCaptionTree c2 = Left (NodeSpecViolationError figureContentErrorMessage)
parseFigureSubtrees _ = Left (UnexpectedTreeShapeError "The figure must have at most one content block followed by at most one caption")

metadataNodeErrorMessage :: String
metadataNodeErrorMessage = "Found a metadata node: the metadata subtree is left out before the conversion."

figureContentErrorMessage :: String
figureContentErrorMessage = "The figure content must contain at most one image (no other inline content)"

hasAtMostOneImage :: Tree GroupedInlinesTree.DocNode -> Bool
hasAtMostOneImage (Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.FigureContent _))) []) = True
hasAtMostOneImage
  ( Node
      (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.FigureContent _)))
      [Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.InlineNode (GroupedInlinesTree.InlineContent spans))) _]
    ) = case spans of
    [] -> True
    [RichText.InlineImage _] -> True
    _ -> False
hasAtMostOneImage _ = False

isCaptionTree :: Tree GroupedInlinesTree.DocNode -> Bool
isCaptionTree (Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.Caption _))) _) = True
isCaptionTree _ = False

isFigureContentTree :: Tree GroupedInlinesTree.DocNode -> Bool
isFigureContentTree (Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.FigureContent _))) _) = True
isFigureContentTree _ = False

leafTextSpansPandocTreeNodeToPMNode :: LeafTextSpansTree.DocNode -> PMTreeNode
-- The doc's metadata isn't read from the tree.
leafTextSpansPandocTreeNodeToPMNode LeafTextSpansTree.Root = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.Doc Nothing, PM.content = Nothing}
-- The metadata has no nodes in ProseMirror, so the tree must have no metadata subtree.
leafTextSpansPandocTreeNodeToPMNode LeafTextSpansTree.Metadata = UnrepresentableNode
leafTextSpansPandocTreeNodeToPMNode (LeafTextSpansTree.MetaNode _) = UnrepresentableNode
leafTextSpansPandocTreeNodeToPMNode LeafTextSpansTree.Body = WrapperBlockNode
leafTextSpansPandocTreeNodeToPMNode (LeafTextSpansTree.RichTextNode (LeafTextSpansTree.BlockNode node)) = treeBlockNodeToPMBlockNode node
leafTextSpansPandocTreeNodeToPMNode (LeafTextSpansTree.RichTextNode (LeafTextSpansTree.InlineNode)) = WrapperInlineNode
leafTextSpansPandocTreeNodeToPMNode (LeafTextSpansTree.RichTextNode (LeafTextSpansTree.InlineContent inlineSpan)) = pmNodeFromInlineSpan inlineSpan

pmTreeFromInlineSpan :: InlineSpan -> Tree PMTreeNode
pmTreeFromInlineSpan inlineSpan = Node (pmNodeFromInlineSpan inlineSpan) []

pmNodeFromInlineSpan :: InlineSpan -> PMTreeNode
pmNodeFromInlineSpan (InlineText textSpan) = PMNode (PM.InlineNode (PM.InlineText (treeTextSpanNodeToPMTextNode textSpan)))
pmNodeFromInlineSpan (NoteRef (NoteId noteId)) = PMNode $ PM.InlineNode $ PM.NoteRef $ PM.NoteId noteId
pmNodeFromInlineSpan (InlineImage image) = PMNode $ PM.InlineNode $ PM.InlineImage $ treeImageToPMImage image
pmNodeFromInlineSpan (PandocInline _) = UnrepresentableNode

treeImageToPMImage :: RichText.Image -> PM.Image
treeImageToPMImage (RichText.Image attr alts (imgUrl, imgTtl)) =
  PM.Image
    { PM.src = imgUrl,
      PM.alt = textToMaybe (Pandoc.stringify alts),
      PM.imageTitle = textToMaybe imgTtl,
      PM.imagePandocAttributes = fromPandocAttr attr
    }
  where
    textToMaybe t = if T.null t then Nothing else Just t

pmImageToTreeImage :: PM.Image -> RichText.Image
pmImageToTreeImage (PM.Image imgSrc imgAlt imgTitle pandocAttributes) = RichText.Image (toPandocAttr pandocAttributes) altInlines (imgSrc, fromMaybe T.empty imgTitle)
  where
    altInlines = [Pandoc.Str trimmedAlt | not (T.null trimmedAlt)]
    -- The alt is trimmed because, with a leading space, Pandoc writes `![](a.png){alt=" x"}` and reads it back as an image followed by the text `{alt=" x"}`.
    trimmedAlt = maybe T.empty T.strip imgAlt

fromPandocAttr :: Pandoc.Attr -> PM.PandocAttributes
fromPandocAttr (attrIdentifier, attrClasses, attrKeyValues) = PM.PandocAttributes {PM.identifier = attrIdentifier, PM.classes = attrClasses, PM.keyValues = attrKeyValues}

toPandocAttr :: PM.PandocAttributes -> Pandoc.Attr
toPandocAttr pandocAttributes = (PM.identifier pandocAttributes, PM.classes pandocAttributes, PM.keyValues pandocAttributes)

-- TODO: Use ProseMirror schema as a parameter
treeBlockNodeToPMBlockNode :: RichText.BlockNode -> PMTreeNode
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.Plain _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.Paragraph, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.Para _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.Paragraph, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.Header level attr _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.Heading (PM.HeadingLevel level) (fromPandocAttr attr), PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.CodeBlock attr _)) =
  let (language, pandocAttributes) = fromCodeBlockPandocAttr attr
   in PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.CodeBlock language pandocAttributes, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.RawBlock (Pandoc.Format format) _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.RawBlock $ PM.RawBlockFormat format, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.Table {})) = UnrepresentableNode
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.LineBlock _)) = UnrepresentableNode
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.DefinitionList _)) = UnrepresentableNode
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.BulletList _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.BulletList, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.OrderedList (start, _, _) _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.OrderedList (PM.OrderedListStart start), PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.ListItem _) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.ListItem, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.BlockQuote _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.BlockQuote, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.Div _ _)) = WrapperBlockNode
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.HorizontalRule)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.HorizontalRule, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.PandocBlock (Pandoc.Figure attr _ _)) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.Figure (fromPandocAttr attr), PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.FigureContent _) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.FigureContent, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.Caption _) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.Caption, PM.content = Nothing}
treeBlockNodeToPMBlockNode (RichText.NoteContent (NoteId noteId) _) = PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = PM.NoteContent $ PM.NoteId noteId, PM.content = Nothing}

fromCodeBlockPandocAttr :: Pandoc.Attr -> (Maybe CodeBlockLanguage, PM.PandocAttributes)
fromCodeBlockPandocAttr (attrIdentifier, attrClasses, attrKeyValues) = case attrClasses of
  [] -> (Nothing, fromPandocAttr (attrIdentifier, [], attrKeyValues))
  -- The language is Pandoc's first class, so the Pandoc attributes hold the classes after it.
  language : otherClasses -> (Just (PM.CodeBlockLanguage language), fromPandocAttr (attrIdentifier, otherClasses, attrKeyValues))

toCodeBlockPandocAttr :: Maybe CodeBlockLanguage -> PM.PandocAttributes -> Pandoc.Attr
toCodeBlockPandocAttr language pandocAttributes = toPandocAttr pandocAttributes {PM.classes = languageClass <> PM.classes pandocAttributes}
  where
    languageClass = maybe [] (\(PM.CodeBlockLanguage languageName) -> [languageName]) language

-- TODO: Use ProseMirror schema as a parameter
treeTextSpanNodeToPMTextNode :: RichText.TextSpan -> PM.TextNode
treeTextSpanNodeToPMTextNode textSpan = PM.PMText {PM.text = value textSpan, PM.marks = (fmap . fmap) treeMarkToPMMark (nonEmpty $ marks textSpan)}

treeMarkToPMMark :: RichText.Mark -> PM.Mark
treeMarkToPMMark RichText.EmphMark = PM.Emphasis
treeMarkToPMMark RichText.StrongMark = PM.Strong
treeMarkToPMMark (RichText.LinkMark (RichText.Link attr (linkUrl, linkTitle))) = PM.LinkMark PM.Link {PM.url = linkUrl, PM.linkTitle = linkTitle, PM.linkPandocAttributes = fromPandocAttr attr}
treeMarkToPMMark (RichText.CodeMark attr) = PM.Code (fromPandocAttr attr)

pmTreeFromPMDoc :: PM.PMDoc -> PMTree
pmTreeFromPMDoc (PM.PMDoc rootNode) = unfoldTree pmTreeFromPMDocUnfolder rootNode

pmTreeFromPMDocUnfolder :: PM.Node -> (PMTreeNode, [PM.Node])
pmTreeFromPMDocUnfolder (PM.BlockNode (PM.PMBlock bl children)) =
  (PMNode $ PM.BlockNode $ PM.PMBlock {PM.block = bl, PM.content = Nothing}, concat $ maybeToList children)
pmTreeFromPMDocUnfolder inlineNode@(PM.InlineNode _) = (PMNode inlineNode, [])

pmTreeToGroupedInlinesTree :: PMTree -> Either String (Tree GroupedInlinesTree.DocNode)
pmTreeToGroupedInlinesTree = foldTree pmNodeToGroupedInlinesNodeFolder

pmNodeToGroupedInlinesNodeFolder :: PMTreeNode -> [Either String (Tree GroupedInlinesTree.DocNode)] -> Either String (Tree GroupedInlinesTree.DocNode)
pmNodeToGroupedInlinesNodeFolder pmTreeNode eitherSubtrees = do
  childTrees <- sequenceA eitherSubtrees
  pmNodeToGroupedInlinesNode pmTreeNode childTrees
  where
    pmNodeToGroupedInlinesNode :: PMTreeNode -> [Tree GroupedInlinesTree.DocNode] -> Either String (Tree GroupedInlinesTree.DocNode)
    -- The doc's metadata isn't read into the tree.
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.Doc _) _))) childTrees =
      Right $ Node GroupedInlinesTree.Root [Node GroupedInlinesTree.Metadata [], Node GroupedInlinesTree.Body childTrees]
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.Paragraph) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.Para []) (concatAdjacentInlineNodes childTrees)
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.Heading (PM.HeadingLevel level) pandocAttributes) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.Header level (toPandocAttr pandocAttributes) []) (concatAdjacentInlineNodes childTrees)
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.CodeBlock language pandocAttributes) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.CodeBlock (toCodeBlockPandocAttr language pandocAttributes) T.empty) (concatAdjacentInlineNodes childTrees)
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.RawBlock (PM.RawBlockFormat format)) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.RawBlock (Pandoc.Format format) T.empty) (concatAdjacentInlineNodes childTrees)
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.BulletList) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.BulletList []) childTrees
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.OrderedList (PM.OrderedListStart start)) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.OrderedList (start, Pandoc.DefaultStyle, Pandoc.DefaultDelim) []) childTrees
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.ListItem) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.ListItem []) (compactListIfPossible $ concatAdjacentInlineNodes childTrees)
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.BlockQuote) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.BlockQuote []) (concatAdjacentInlineNodes childTrees)
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.HorizontalRule) _))) _ =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.HorizontalRule) []
    pmNodeToGroupedInlinesNode (PMNode (PM.InlineNode (PM.InlineImage img))) _ =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.InlineNode $ GroupedInlinesTree.InlineContent [RichText.InlineImage $ pmImageToTreeImage img]) []
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.Figure pandocAttributes) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.Figure (toPandocAttr pandocAttributes) Pandoc.emptyCaption []) childTrees
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock PM.FigureContent _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.FigureContent []) childTrees
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock PM.Caption _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.Caption (Pandoc.Caption Nothing [])) childTrees
    pmNodeToGroupedInlinesNode (PMNode (PM.BlockNode (PM.PMBlock (PM.NoteContent (PM.NoteId noteId)) _))) childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.NoteContent (RichText.NoteId noteId) []) (concatAdjacentInlineNodes childTrees)
    pmNodeToGroupedInlinesNode WrapperBlockNode childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.Div Pandoc.nullAttr []) (concatAdjacentInlineNodes childTrees)
    -- In the case of inline nodes we produce an `InlineNode` with a list of a single inline span when processing the node.
    -- When processing container blocks we are concatenating adjacent inline nodes, so we end up with a single `InlineNode` containing a list of inline spans.
    pmNodeToGroupedInlinesNode (PMNode (PM.InlineNode (PM.NoteRef (PM.NoteId noteId)))) _ =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.InlineNode $ GroupedInlinesTree.InlineContent [RichText.NoteRef (RichText.NoteId noteId)]) []
    pmNodeToGroupedInlinesNode (PMNode (PM.InlineNode (PM.InlineText textNode))) _ =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.InlineNode $ GroupedInlinesTree.InlineContent [RichText.InlineText $ pmTextNodeToTreeTextSpan textNode]) []
    pmNodeToGroupedInlinesNode WrapperInlineNode childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.InlineNode $ GroupedInlinesTree.InlineContent []) (concatAdjacentInlineNodes childTrees)
    -- Technically, we should never get unrepresentable nodes as input. TODO: Handle this case better, maybe with an error.
    pmNodeToGroupedInlinesNode UnrepresentableNode childTrees =
      Right $ Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.RawBlock "prosemirror" T.empty) (concatAdjacentInlineNodes childTrees)

pmTextNodeToTreeTextSpan :: PM.TextNode -> RichText.TextSpan
pmTextNodeToTreeTextSpan (PM.PMText t pmMarks) = RichText.TextSpan t (map toTreeMark $ maybeNonEmptyToList pmMarks)
  where
    maybeNonEmptyToList :: Maybe (NonEmpty a) -> [a]
    maybeNonEmptyToList = maybe [] toList

    toTreeMark :: PM.Mark -> RichText.Mark
    toTreeMark PM.Strong = RichText.StrongMark
    toTreeMark PM.Emphasis = RichText.EmphMark
    toTreeMark (PM.LinkMark (PM.Link url title pandocAttributes)) = RichText.LinkMark $ RichText.Link (toPandocAttr pandocAttributes) (url, title)
    toTreeMark (PM.Code pandocAttributes) = RichText.CodeMark (toPandocAttr pandocAttributes)

concatAdjacentInlineNodes :: [Tree GroupedInlinesTree.DocNode] -> [Tree GroupedInlinesTree.DocNode]
concatAdjacentInlineNodes = foldr mergeOrAppendAdjacent []
  where
    mergeOrAppendAdjacent :: Tree GroupedInlinesTree.DocNode -> [Tree GroupedInlinesTree.DocNode] -> [Tree GroupedInlinesTree.DocNode]
    mergeOrAppendAdjacent x [] = [x]
    -- Merge adjacent inline nodes
    mergeOrAppendAdjacent (Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.InlineNode inlineNode1)) childTrees1) ((Node (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.InlineNode inlineNode2)) childTrees2) : rest) =
      Node (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.InlineNode $ (inlineNode1 <> inlineNode2)) (childTrees1 <> childTrees2) : rest
    -- Do not merge in any other case
    mergeOrAppendAdjacent x rest = x : rest

-- Making a list compact requires mapping `Para` blocks to `Plain` ones.
-- We want to do this when a list has a single paragraph child, optionally followed by one or more list siblings.
compactListIfPossible :: [Tree GroupedInlinesTree.DocNode] -> [Tree GroupedInlinesTree.DocNode]
compactListIfPossible childTrees = case childTrees of
  [] -> []
  -- This is the case where the list has a single tree (single-child case).
  (Node root children : rest) | shouldConvertParaToPlain childTrees -> Node (paraToPlain root) children : rest
  _ -> childTrees
  where
    shouldConvertParaToPlain :: [Tree GroupedInlinesTree.DocNode] -> Bool
    shouldConvertParaToPlain trees = case trees of
      [] -> False
      [t] -> isParaTree t
      (t : rest) -> isParaTree t && all isListTree rest

    isParaTree :: Tree GroupedInlinesTree.DocNode -> Bool
    isParaTree (Node root _) = isParaNode root

    isListTree :: Tree GroupedInlinesTree.DocNode -> Bool
    isListTree (Node root _) = isListNode root

    isParaNode :: GroupedInlinesTree.DocNode -> Bool
    isParaNode (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.PandocBlock (Pandoc.Para _)))) = True
    isParaNode _ = False

    isListNode :: GroupedInlinesTree.DocNode -> Bool
    isListNode (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.PandocBlock (Pandoc.BulletList _)))) = True
    isListNode (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.PandocBlock (Pandoc.OrderedList _ _)))) = True
    isListNode (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.PandocBlock (Pandoc.DefinitionList _)))) = True
    isListNode _ = False

    paraToPlain :: GroupedInlinesTree.DocNode -> GroupedInlinesTree.DocNode
    paraToPlain (GroupedInlinesTree.RichTextNode (GroupedInlinesTree.BlockNode (RichText.PandocBlock (Pandoc.Para children)))) =
      (GroupedInlinesTree.RichTextNode $ GroupedInlinesTree.BlockNode $ RichText.PandocBlock $ Pandoc.Plain children)
    paraToPlain node = node
