module Conversion.PmToMd.Golden (tests) where

import Conversion (Format (..))
import Conversion.Utils (readFileAndConvert)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)

tests :: IO TestTree
tests = do
  return $
    testGroup
      "ProseMirror → Markdown (Golden)"
      [ goldenCase "apostrophes-and-dashes",
        testGroup
          "attributes"
          [ goldenCase $ "attributes" </> "basic",
            -- A heading keeps its identifier when its text changes, and one without an identifier gets none.
            goldenCase $ "attributes" </> "renamed-headings",
            -- The identifier moved to the figure lets Pandoc write the figure as `![…](…){…}`, not as HTML.
            goldenCase $ "attributes" </> "lone-image-given-caption",
            -- The figure's identifier moves back to the image.
            goldenCase $ "attributes" </> "figure-without-caption-and-alt"
          ],
        goldenCase "blockquote",
        testGroup
          "captions"
          [ goldenCase $ "captions" </> "basic",
            -- A caption without text isn't written.
            goldenCase $ "captions" </> "empty",
            goldenCase $ "captions" </> "equal-to-alt",
            -- The alt is trimmed because, with a leading space, Pandoc writes `![](a.png){alt=" x"}` and reads it back as an image followed by the text `{alt=" x"}`.
            goldenCase $ "captions" </> "whitespace-around-alt"
          ],
        goldenCase "code-blocks",
        goldenCase "headings-and-paragraphs",
        goldenCase "horizontal-rule",
        testGroup
          "images-and-figures"
          [ goldenCase $ "images-and-figures" </> "basic"
          ],
        goldenCase "marks",
        goldenCase "lists",
        testGroup
          "meta"
          [ goldenCase $ "meta" </> "basic",
            goldenCase $ "meta" </> "unsorted-keys",
            goldenCase $ "meta" </> "numeric-keys"
          ],
        goldenCase "notes",
        testGroup
          "quotes"
          [ goldenCase $ "quotes" </> "basic",
            -- Curly quote characters in the PM text reach the writer as plain `Str`
            -- text (no `Quoted` node is reconstructed). Then, the writer normalizes them
            -- to straight quotes because Pandoc's Ext_smart extension is on in the writer options.
            goldenCase $ "quotes" </> "normalization"
          ],
        goldenCase "raw-blocks",
        goldenCase "raw-markdown-blocks"
      ]

goldenCase :: FilePath -> TestTree
goldenCase caseSubFolderPath =
  let baseDir = "test/Conversion/PmToMd" </> caseSubFolderPath
      pmInput = baseDir </> "pm.json"
      pandocGolden = baseDir </> "pandoc.txt"
      mdGolden = baseDir </> "doc.md"
   in testGroup
        caseSubFolderPath
        [ goldenVsString
            "pandoc"
            pandocGolden
            (readFileAndConvert ProseMirror Pandoc id pmInput),
          goldenVsString
            "markdown"
            mdGolden
            (readFileAndConvert ProseMirror Markdown id pmInput)
        ]