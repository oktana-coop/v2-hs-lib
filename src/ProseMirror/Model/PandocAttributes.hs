{-# LANGUAGE OverloadedStrings #-}

module ProseMirror.Model.PandocAttributes (PandocAttributes (..), emptyPandocAttributes, pandocAttributesPairs, parsePandocAttributes) where

import Data.Aeson (Object, (.!=), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser)
import qualified Data.Text as T

data PandocAttributes = PandocAttributes {identifier :: T.Text, classes :: [T.Text], keyValues :: [(T.Text, T.Text)]} deriving (Show, Eq)

emptyPandocAttributes :: PandocAttributes
emptyPandocAttributes = PandocAttributes T.empty [] []

-- An empty field is left out.
pandocAttributesPairs :: PandocAttributes -> [Pair]
pandocAttributesPairs pandocAttributes =
  ["id" .= identifier pandocAttributes | not (T.null (identifier pandocAttributes))]
    <> ["classes" .= classes pandocAttributes | not (null (classes pandocAttributes))]
    <> ["attributes" .= keyValues pandocAttributes | not (null (keyValues pandocAttributes))]

-- A missing or null field is empty.
parsePandocAttributes :: Object -> Parser PandocAttributes
parsePandocAttributes v =
  PandocAttributes
    <$> v .:? "id" .!= T.empty
    <*> v .:? "classes" .!= []
    <*> v .:? "attributes" .!= []
