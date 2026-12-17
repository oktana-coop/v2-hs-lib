module Conversion.MdToPm.Golden (tests) where

import Conversion (Format (..))
import Conversion.Utils (readFileAndConvert)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Utils (normalizeJson)

tests :: IO TestTree
tests = do
  return $
    testGroup
      "Markdown → ProseMirror (Golden)"
      [ goldenCase "apostrophes-and-dashes",
        testGroup
          "attributes"
          [ goldenCase $ "attributes" </> "basic"
          ],
        goldenCase "blockquote",
        testGroup
          "captions"
          [ goldenCase $ "captions" </> "basic",
            goldenCase $ "captions" </> "note"
          ],
        goldenCase "code-blocks",
        goldenCase "headings-and-paragraphs",
        goldenCase "horizontal-rule",
        testGroup
          "images-and-figures"
          [ goldenCase $ "images-and-figures" </> "basic",
            goldenCase $ "images-and-figures" </> "basic-html",
            goldenCase $ "images-and-figures" </> "attributes-html",
            -- Only a figure of one image, with no caption or a caption of one paragraph, is read as a figure.
            goldenCase $ "images-and-figures" </> "complex-figures"
          ],
        goldenCase "inline-breaks",
        goldenCase "marks",
        goldenCase "lists",
        testGroup
          "meta"
          [ goldenCase $ "meta" </> "basic",
            goldenCase $ "meta" </> "unsorted-keys",
            goldenCase $ "meta" </> "later-yaml-blocks",
            goldenCase $ "meta" </> "ignored-keys",
            goldenCase $ "meta" </> "only-ignored-keys",
            goldenCase $ "meta" </> "numeric-keys",
            goldenCase $ "meta" </> "front-matter-only"
          ],
        goldenCase "notes",
        goldenCase "ordered-list-start",
        testGroup
          "quotes"
          [ goldenCase $ "quotes" </> "basic",
            -- Curly quote characters in the Markdown parse as `Quoted` just like straight ones.
            goldenCase $ "quotes" </> "normalization"
          ],
        goldenCase "raw-blocks",
        goldenCase "raw-markdown-blocks"
      ]

goldenCase :: FilePath -> TestTree
goldenCase caseSubFolderPath =
  let baseDir = "test/Conversion/MdToPm" </> caseSubFolderPath
      mdInput = baseDir </> "doc.md"
      pandocGolden = baseDir </> "pandoc.txt"
      pmGolden = baseDir </> "pm.json"
   in testGroup
        caseSubFolderPath
        [ goldenVsString
            "pandoc"
            pandocGolden
            (readFileAndConvert Markdown Pandoc id mdInput),
          goldenVsString
            "prosemirror"
            pmGolden
            (readFileAndConvert Markdown ProseMirror normalizeJson mdInput)
        ]
