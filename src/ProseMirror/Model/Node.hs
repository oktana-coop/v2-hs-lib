{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}

module ProseMirror.Model.Node (Node (..), BlockNode (..), Block (..), InlineNode (..), TextNode (..), NodeType (..), HeadingLevel (..), OrderedListStart (..), CodeBlockLanguage (..), RawBlockFormat (..), NoteId (..), Image (..), FrontMatter, nodeType, isRootBlockNode, isAtomNode, isLeafBlockNode, isLeafNode, nodeSize, contentSize, textLength, wrapChildrenToBlock) where

import Data.Aeson (FromJSON (parseJSON), Object, ToJSON (toJSON), Value (..), object, withObject, withScientific, withText, (.:), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser)
import Data.Char (ord)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Text as T
import ProseMirror.Model.Mark (Mark)
import ProseMirror.Model.PandocAttributes (PandocAttributes, emptyPandocAttributes, pandocAttributesPairs, parsePandocAttributes)
import ProseMirror.Utils.Json (parseNonEmpty)

type FrontMatter = T.Text

data Image = Image {src :: T.Text, alt :: Maybe T.Text, imageTitle :: Maybe T.Text, imagePandocAttributes :: PandocAttributes} deriving (Show, Eq)

instance FromJSON Image where
  parseJSON = withObject "Image" $ \v -> do
    imgSrc <- v .: "src" >>= parseNonEmpty "src"
    imgAlt <- v .:? "alt"
    imgTitle <- v .:? "title"
    pandocAttributes <- parsePandocAttributes v
    pure Image {src = imgSrc, alt = imgAlt, imageTitle = imgTitle, imagePandocAttributes = pandocAttributes}

instance ToJSON Image where
  toJSON img = object (["src" .= src img, "alt" .= alt img, "title" .= imageTitle img] <> pandocAttributesPairs (imagePandocAttributes img))

data TextNode = PMText {text :: T.Text, marks :: Maybe (NonEmpty Mark)} deriving (Show, Eq)

instance ToJSON TextNode where
  toJSON textNode =
    object $
      catMaybes
        [ Just $ "type" .= T.pack "text",
          Just $ "text" .= text textNode,
          fmap ("marks" .=) (marks textNode)
        ]

newtype HeadingLevel = HeadingLevel Int deriving (Show, Eq)

instance FromJSON HeadingLevel where
  parseJSON = withScientific "HeadingLevel" $ \n -> do
    let level = floor n
    if level >= 1 && level <= 6
      then pure $ HeadingLevel level
      else fail "Invalid heading level"

newtype CodeBlockLanguage = CodeBlockLanguage T.Text deriving (Show, Eq)

-- The number the list starts counting from.
newtype OrderedListStart = OrderedListStart Int deriving (Show, Eq)

instance FromJSON OrderedListStart where
  parseJSON = withScientific "OrderedListStart" $ \n -> pure $ OrderedListStart (floor n)

instance FromJSON CodeBlockLanguage where
  parseJSON = withText "CodeBlockLanguage" $ \language -> pure $ CodeBlockLanguage language

newtype RawBlockFormat = RawBlockFormat T.Text deriving (Show, Eq)

instance FromJSON RawBlockFormat where
  parseJSON = withText "RawBlockFormat" $ \t -> do
    format <- parseNonEmpty "format" t
    pure $ RawBlockFormat format

newtype NoteId = NoteId T.Text deriving (Show, Eq)

instance FromJSON NoteId where
  parseJSON = withText "NoteId" $ \t -> do
    noteId <- parseNonEmpty "noteId" t
    pure $ NoteId noteId

data NodeType
  = DocType
  | TextType
  | ParagraphType
  | HeadingType
  | CodeBlockType
  | RawBlockType
  | BlockQuoteType
  | BulletListType
  | OrderedListType
  | ListItemType
  | HorizontalRuleType
  | ImageType
  | FigureType
  | FigureContentType
  | CaptionType
  | NoteRefType
  | NoteContentType
  deriving (Show, Eq)

instance FromJSON NodeType where
  parseJSON :: Value -> Parser NodeType
  parseJSON = withText "BlockType" $ \t -> case t of
    "doc" -> pure DocType
    "text" -> pure TextType
    "paragraph" -> pure ParagraphType
    "heading" -> pure HeadingType
    "code_block" -> pure CodeBlockType
    "raw_block" -> pure RawBlockType
    "blockquote" -> pure BlockQuoteType
    "bullet_list" -> pure BulletListType
    "ordered_list" -> pure OrderedListType
    "list_item" -> pure ListItemType
    "horizontal_rule" -> pure HorizontalRuleType
    "image" -> pure ImageType
    "figure" -> pure FigureType
    "figure_content" -> pure FigureContentType
    "caption" -> pure CaptionType
    "note_ref" -> pure NoteRefType
    "note_content" -> pure NoteContentType
    _ -> fail "Invalid block type"

instance ToJSON NodeType where
  toJSON :: NodeType -> Value
  toJSON bt = case bt of
    DocType -> String "doc"
    TextType -> String "text"
    ParagraphType -> String "paragraph"
    HeadingType -> String "heading"
    CodeBlockType -> String "code_block"
    RawBlockType -> String "raw_block"
    BlockQuoteType -> String "blockquote"
    BulletListType -> String "bullet_list"
    OrderedListType -> String "ordered_list"
    ListItemType -> String "list_item"
    HorizontalRuleType -> String "horizontal_rule"
    ImageType -> String "image"
    FigureType -> String "figure"
    FigureContentType -> String "figure_content"
    CaptionType -> String "caption"
    NoteRefType -> String "note_ref"
    NoteContentType -> String "note_content"

data Block = Doc (Maybe FrontMatter) | Paragraph | Heading HeadingLevel PandocAttributes | CodeBlock (Maybe CodeBlockLanguage) PandocAttributes | RawBlock RawBlockFormat | BlockQuote | BulletList | OrderedList OrderedListStart | ListItem | HorizontalRule | Figure PandocAttributes | FigureContent | Caption | NoteContent NoteId deriving (Show, Eq)

data BlockNode = PMBlock {block :: Block, content :: Maybe [Node]} deriving (Show, Eq)

-- Mirrors PM's inline group: a text run plus the inline-typed nodes that carry attrs.
-- These are leaf nodes — they don't hold child content — so this is a flat sum, not a record.
data InlineNode = InlineText TextNode | InlineImage Image | NoteRef NoteId deriving (Show, Eq)

data Node = BlockNode BlockNode | InlineNode InlineNode deriving (Show, Eq)

nodeType :: Node -> NodeType
nodeType (BlockNode (PMBlock (Doc _) _)) = DocType
nodeType (BlockNode (PMBlock Paragraph _)) = ParagraphType
nodeType (BlockNode (PMBlock (Heading _ _) _)) = HeadingType
nodeType (BlockNode (PMBlock (CodeBlock _ _) _)) = CodeBlockType
nodeType (BlockNode (PMBlock (RawBlock _) _)) = RawBlockType
nodeType (BlockNode (PMBlock BlockQuote _)) = BlockQuoteType
nodeType (BlockNode (PMBlock BulletList _)) = BulletListType
nodeType (BlockNode (PMBlock (OrderedList _) _)) = OrderedListType
nodeType (BlockNode (PMBlock ListItem _)) = ListItemType
nodeType (BlockNode (PMBlock HorizontalRule _)) = HorizontalRuleType
nodeType (BlockNode (PMBlock (Figure _) _)) = FigureType
nodeType (BlockNode (PMBlock FigureContent _)) = FigureContentType
nodeType (BlockNode (PMBlock Caption _)) = CaptionType
nodeType (BlockNode (PMBlock (NoteContent _) _)) = NoteContentType
nodeType (InlineNode (InlineText _)) = TextType
nodeType (InlineNode (InlineImage _)) = ImageType
nodeType (InlineNode (NoteRef _)) = NoteRefType

-- In ProseMirror nodes like note refs and images which don't have directly editable content
-- and should be treated as a single unit in the view have the `atom` property set to `true`.
-- https://prosemirror.net/docs/ref/#model.NodeSpec.atom
isAtomNode :: Node -> Bool
isAtomNode (InlineNode (InlineImage _)) = True
isAtomNode (InlineNode (NoteRef _)) = True
isAtomNode _ = False

isLeafBlockNode :: Node -> Bool
isLeafBlockNode (BlockNode (PMBlock HorizontalRule _)) = True
isLeafBlockNode _ = False

isLeafNode :: Node -> Bool
isLeafNode (InlineNode _) = True
isLeafNode node = isLeafBlockNode node

-- The size of a node in ProseMirror's indexing scheme:
-- https://prosemirror.net/docs/ref/#model.Node.nodeSize
nodeSize :: Node -> Int
-- The number of characters for text
nodeSize (InlineNode (InlineText textNode)) = textLength (text textNode)
nodeSize node
  -- One for other leaf nodes
  | isLeafNode node = 1
  -- The size of the content plus two (the open and close tokens) for non-leaf nodes
  | otherwise = contentSize node + 2

-- The size of a node's content, i.e. of its children. Leaves have none.
-- https://prosemirror.net/docs/ref/#model.Fragment.size
contentSize :: Node -> Int
contentSize (BlockNode (PMBlock _ children)) = sum (map nodeSize (fromMaybe [] children))
contentSize (InlineNode _) = 0

-- ProseMirror positions are JavaScript string offsets: a text node's size is its `text.length`, which
-- counts UTF-16 code units. Characters above U+FFFF (e.g. emojis) are surrogate pairs there and
-- take two positions, whereas `T.length` would count them once.
textLength :: T.Text -> Int
textLength = T.foldl' (\count c -> count + (if ord c > 0xFFFF then 2 else 1)) 0

instance FromJSON Node where
  parseJSON = withObject "Node" $ \v -> do
    nType <- (v .: "type" :: Parser NodeType)
    children <- v .:? "content"
    case nType of
      DocType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        case nAttrs of
          Just attrs -> do
            frontMatter <- (attrs .:? "frontMatter" :: Parser (Maybe FrontMatter))
            pure $ BlockNode $ PMBlock {block = Doc frontMatter, content = children}
          Nothing -> pure $ BlockNode $ PMBlock {block = Doc Nothing, content = children}
      TextType -> do
        nText <- v .: "text" >>= parseNonEmpty "text"
        nMarks <- v .:? "marks"
        pure $ InlineNode $ InlineText $ PMText {text = nText, marks = nMarks}
      ParagraphType -> pure $ BlockNode $ PMBlock {block = Paragraph, content = children}
      HeadingType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        case nAttrs of
          Just attrs -> do
            level <- (attrs .: "level" :: Parser HeadingLevel)
            pandocAttributes <- parsePandocAttributes attrs
            pure $ BlockNode $ PMBlock {block = Heading level pandocAttributes, content = children}
          Nothing -> fail "Could not find heading attrs"
      CodeBlockType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        case nAttrs of
          Just attrs -> do
            language <- (attrs .:? "language" :: Parser (Maybe CodeBlockLanguage))
            pandocAttributes <- parsePandocAttributes attrs
            pure $ BlockNode $ PMBlock {block = CodeBlock language pandocAttributes, content = children}
          Nothing -> pure $ BlockNode $ PMBlock {block = CodeBlock Nothing emptyPandocAttributes, content = children}
      RawBlockType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        case nAttrs of
          Just attrs -> do
            format <- (attrs .: "format" :: Parser RawBlockFormat)
            pure $ BlockNode $ PMBlock {block = RawBlock format, content = children}
          Nothing -> fail "Could not find raw block attrs"
      BlockQuoteType -> pure $ BlockNode $ PMBlock {block = BlockQuote, content = children}
      BulletListType -> pure $ BlockNode $ PMBlock {block = BulletList, content = children}
      OrderedListType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        start <- maybe (pure Nothing) (.:? "order") nAttrs
        pure $ BlockNode $ PMBlock {block = OrderedList (fromMaybe (OrderedListStart 1) start), content = children}
      ListItemType -> pure $ BlockNode $ PMBlock {block = ListItem, content = children}
      HorizontalRuleType -> pure $ BlockNode $ PMBlock {block = HorizontalRule, content = Nothing}
      ImageType -> do
        nAttrs <- v .:? "attrs"
        case nAttrs of
          Just attrs -> fmap (InlineNode . InlineImage) (parseJSON attrs)
          Nothing -> fail "Could not find image attrs"
      FigureType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        pandocAttributes <- maybe (pure emptyPandocAttributes) parsePandocAttributes nAttrs
        pure $ BlockNode $ PMBlock {block = Figure pandocAttributes, content = children}
      FigureContentType -> pure $ BlockNode $ PMBlock {block = FigureContent, content = children}
      CaptionType -> pure $ BlockNode $ PMBlock {block = Caption, content = children}
      NoteRefType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        case nAttrs of
          Just attrs -> do
            noteId <- (attrs .: "noteId" :: Parser NoteId)
            pure $ InlineNode $ NoteRef noteId
          Nothing -> fail "Could not find note ref attrs"
      NoteContentType -> do
        nAttrs <- (v .:? "attrs" :: Parser (Maybe Object))
        case nAttrs of
          Just attrs -> do
            noteId <- (attrs .: "noteId" :: Parser NoteId)
            pure $ BlockNode $ PMBlock {block = NoteContent noteId, content = children}
          Nothing -> fail "Could not find note ref attrs"

instance ToJSON Node where
  toJSON (InlineNode inlineNode) = toJSON inlineNode
  toJSON (BlockNode (PMBlock bl children)) = case bl of
    Doc Nothing -> object ["type" .= toJSON DocType, "content" .= children]
    Doc frontMatter -> object ["type" .= toJSON DocType, "content" .= children, "attrs" .= object ["frontMatter" .= toJSON frontMatter]]
    Paragraph -> object ["type" .= toJSON ParagraphType, "content" .= children]
    Heading (HeadingLevel level) pandocAttributes -> objectWithAttrs HeadingType (("level" .= toJSON level) : pandocAttributesPairs pandocAttributes)
    CodeBlock language pandocAttributes -> objectWithAttrs CodeBlockType (codeBlockLanguagePairs language <> pandocAttributesPairs pandocAttributes)
    RawBlock (RawBlockFormat format) -> object ["type" .= toJSON RawBlockType, "content" .= children, "attrs" .= object ["format" .= toJSON format]]
    BlockQuote -> object ["type" .= toJSON BlockQuoteType, "content" .= children]
    BulletList -> object ["type" .= toJSON BulletListType, "content" .= children]
    -- The schema defaults `order` to 1, so a list starting there is written without attributes.
    OrderedList (OrderedListStart 1) -> object ["type" .= toJSON OrderedListType, "content" .= children]
    OrderedList (OrderedListStart start) -> object ["type" .= toJSON OrderedListType, "content" .= children, "attrs" .= object ["order" .= toJSON start]]
    ListItem -> object ["type" .= toJSON ListItemType, "content" .= children]
    HorizontalRule -> object ["type" .= toJSON HorizontalRuleType, "content" .= (Nothing :: Maybe [Node])]
    Figure pandocAttributes -> objectWithAttrs FigureType (pandocAttributesPairs pandocAttributes)
    FigureContent -> object ["type" .= toJSON FigureContentType, "content" .= children]
    Caption -> object ["type" .= toJSON CaptionType, "content" .= children]
    NoteContent (NoteId noteId) -> object ["type" .= toJSON NoteContentType, "content" .= children, "attrs" .= object ["noteId" .= toJSON noteId]]
    where
      -- A node without attributes is written without `attrs`.
      objectWithAttrs :: NodeType -> [Pair] -> Value
      objectWithAttrs nType attrsPairs = object (["type" .= toJSON nType, "content" .= children] <> ["attrs" .= object attrsPairs | not (null attrsPairs)])

      codeBlockLanguagePairs :: Maybe CodeBlockLanguage -> [Pair]
      codeBlockLanguagePairs = maybe [] (\(CodeBlockLanguage language) -> ["language" .= toJSON language])

instance ToJSON InlineNode where
  toJSON (InlineText textNode) = toJSON textNode
  toJSON (InlineImage img) = object ["type" .= toJSON ImageType, "attrs" .= toJSON img]
  toJSON (NoteRef (NoteId noteId)) = object ["type" .= toJSON NoteRefType, "attrs" .= object ["noteId" .= toJSON noteId]]

isRootBlockNode :: Node -> Bool
isRootBlockNode blockNode = nodeType blockNode == DocType

wrapChildrenToBlock :: BlockNode -> [Node] -> BlockNode
wrapChildrenToBlock (PMBlock bl Nothing) children = PMBlock bl (Just children)
wrapChildrenToBlock (PMBlock bl (Just existingChildren)) newChildren = PMBlock bl (Just (existingChildren <> newChildren))
