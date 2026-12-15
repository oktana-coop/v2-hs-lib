{-# LANGUAGE OverloadedStrings #-}

module Utils.Pandoc (isYamlMetadataError, withLog, hasLinksToEmptyFragment, headingIds, filterHeadingIds, equalWhenStringified) where

import Data.Maybe (maybeToList)
import Data.Monoid (Any (..))
import qualified Data.Set as Set
import qualified Data.Text as T
import Text.Pandoc (PandocError (PandocParseError))
import Text.Pandoc.Class (PandocMonad, getLog)
import Text.Pandoc.Definition (Block (Header), Inline (Image, Link), Pandoc)
import Text.Pandoc.Logging (LogMessage)
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Walk (query, walk)

-- Pandoc says only in its error's text that a YAML metadata block isn't valid, wherever the block is in the
-- document.
isYamlMetadataError :: PandocError -> Bool
isYamlMetadataError (PandocParseError message) = "Error parsing YAML metadata" `T.isPrefixOf` message
isYamlMetadataError _ = False

withLog :: (PandocMonad m) => m a -> m (a, [LogMessage])
withLog action = liftA2 (,) action getLog

hasLinksToEmptyFragment :: Pandoc -> Bool
hasLinksToEmptyFragment = getAny . query (Any . targetsEmptyFragment)
  where
    targetsEmptyFragment :: Inline -> Bool
    targetsEmptyFragment (Link _ _ (target, _)) = target == "#"
    targetsEmptyFragment (Image _ _ (target, _)) = target == "#"
    targetsEmptyFragment _ = False

headingIds :: Pandoc -> Set.Set T.Text
headingIds = Set.fromList . query (maybeToList . headingId)
  where
    headingId :: Block -> Maybe T.Text
    headingId (Header _ (identifier, _, _) _) | not (T.null identifier) = Just identifier
    headingId _ = Nothing

filterHeadingIds :: (T.Text -> Bool) -> Pandoc -> Pandoc
filterHeadingIds shouldKeep = walk filterHeadingId
  where
    filterHeadingId :: Block -> Block
    filterHeadingId (Header level (identifier, classes, keyValues) inlines)
      | not (shouldKeep identifier) = Header level ("", classes, keyValues) inlines
    filterHeadingId block = block

equalWhenStringified :: [Inline] -> [Inline] -> Bool
equalWhenStringified a b = stringify a == stringify b
