module Conversion.RoundTrip (tests) where

import Control.Monad (when)
import Conversion.Normalization.Golden (NormalizationCase, htmlImageNormalizationCases, inputPath, normalizedPath)
import Conversion.Utils (toTextFormat)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Format (Format (Automerge, Markdown, Pandoc, ProseMirror))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (<.>), (</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Test.Tasty (TestTree)
import Test.Tasty.Hspec (testSpec)
import Utils (TextNormalizer, normalizeJson)

tests :: IO TestTree
tests = testSpec "Round-Trip Conversion" spec

spec :: Spec
spec = do
  describe "Markdown -> ProseMirror -> Markdown" $ do
    let inputFiles = map buildMdFilePathForCase ["apostrophes-and-dashes", "attributes/basic", "blockquote", "captions/basic", "code-blocks", "headings-and-paragraphs", "horizontal-rule", "images-and-figures/basic", "images-and-figures/complex-figures", "marks", "lists", "meta/basic", "meta/unsorted-keys", "meta/numeric-keys", "notes", "ordered-list-start", "quotes/basic", "raw-blocks", "raw-markdown-blocks"]
    -- roundTripTestForInputFile returns a monadic action (Spec is a monad)
    -- mapM_ combines these `Spec` actions into a single `Spec`.
    -- We use mapM_ because we don't care about the returned value, just the effect of these tests.
    mapM_ (roundTripTestForInputFile Markdown ProseMirror id) inputFiles
  describe "ProseMirror -> Markdown -> ProseMirror" $ do
    let inputFiles = map buildPmFilePathForCase ["apostrophes-and-dashes", "attributes/basic", "blockquote", "captions/basic", "code-blocks", "headings-and-paragraphs", "horizontal-rule", "images-and-figures/basic", "marks", "lists", "meta/basic", "meta/unsorted-keys", "meta/numeric-keys", "notes", "quotes/basic", "raw-blocks", "raw-markdown-blocks"]
    -- roundTripTestForInputFile returns a monadic action (Spec is a monad)
    -- mapM_ combines these `Spec` actions into a single `Spec`.
    -- We use mapM_ because we don't care about the returned value, just the effect of these tests.
    mapM_ (roundTripTestForInputFile ProseMirror Markdown normalizeJson) inputFiles
  describe "Markdown -> Automerge -> Markdown" $ do
    let inputFiles = map buildMdFilePathForCase ["apostrophes-and-dashes", "attributes/basic", "blockquote", "captions/basic", "code-blocks", "headings-and-paragraphs", "horizontal-rule", "images-and-figures/basic", "images-and-figures/complex-figures", "marks", "lists", "meta/basic", "meta/unsorted-keys", "meta/numeric-keys", "quotes/basic", "raw-blocks", "raw-markdown-blocks"]
    mapM_ (roundTripTestForInputFile Markdown Automerge id) inputFiles
  describe "Markdown with HTML figures and images -> ProseMirror -> Markdown" $
    mapM_ (normalizationTestForCase ProseMirror) htmlImageNormalizationCases
  describe "Markdown with HTML figures and images -> Automerge -> Markdown" $
    mapM_ (normalizationTestForCase Automerge) htmlImageNormalizationCases
  describe "Normalized HTML figures and images -> ProseMirror -> Markdown" $
    mapM_ (roundTripTestForInputFile Markdown ProseMirror id . normalizedPath) htmlImageNormalizationCases
  describe "Normalized HTML figures and images -> Automerge -> Markdown" $
    mapM_ (roundTripTestForInputFile Markdown Automerge id . normalizedPath) htmlImageNormalizationCases

buildMdFilePathForCase :: FilePath -> FilePath
buildMdFilePathForCase caseSubFolder = baseDir </> "doc.md"
  where
    baseDir = "test/Conversion/MdToPm" </> caseSubFolder

buildPmFilePathForCase :: FilePath -> FilePath
buildPmFilePathForCase caseSubFolder = baseDir </> "pm.json"
  where
    baseDir = "test/Conversion/PmToMd" </> caseSubFolder

-- The case's input doesn't come back as it was written: it comes back as the normalized document, whichever
-- format it goes through.
normalizationTestForCase :: Format -> NormalizationCase -> Spec
normalizationTestForCase intermediaryFormat normalizationCase = it (inputPath normalizationCase) $ do
  inputText <- TIO.readFile (inputPath normalizationCase)
  normalizedText <- TIO.readFile (normalizedPath normalizationCase)
  intermediaryFormatText <- toTextFormat Markdown intermediaryFormat inputText
  toTextFormat intermediaryFormat Markdown intermediaryFormatText `shouldReturn` normalizedText

roundTripTestForInputFile :: Format -> Format -> TextNormalizer -> FilePath -> Spec
roundTripTestForInputFile ioFormat intermediaryFormat normalizer filePath = it filePath $ do
  inputText <- TIO.readFile filePath
  let normalizedInput = normalizer inputText
  intermediaryFormatText <- toTextFormat ioFormat intermediaryFormat inputText
  outputText <- toTextFormat intermediaryFormat ioFormat intermediaryFormatText
  let normalizedOutput = normalizer outputText

  -- Write files on failure to keep test-output clean
  when (normalizedInput /= normalizedOutput) (writeTestArtifactsToFiles normalizedInput intermediaryFormatText normalizedOutput)

  normalizedInput `shouldBe` normalizedOutput
  where
    writeTestArtifactsToFiles :: T.Text -> T.Text -> T.Text -> IO ()
    writeTestArtifactsToFiles input intermediary output = do
      let caseDir = takeDirectory filePath
      let logDir = "failed-round-trip-tests" </> caseDir

      createDirectoryIfMissing True logDir
      TIO.writeFile (logDir </> "input" <.> getFormatExtension ioFormat) input
      TIO.writeFile (logDir </> "intermediary" <.> getFormatExtension intermediaryFormat) intermediary
      TIO.writeFile (logDir </> "output" <.> getFormatExtension ioFormat) output

    getFormatExtension :: Format -> String
    getFormatExtension Markdown = "md"
    getFormatExtension ProseMirror = "json"
    getFormatExtension Automerge = "json"
    getFormatExtension Pandoc = "txt"
    -- TODO: If needed, handle more formats.
    getFormatExtension _ = undefined
