{-# LANGUAGE OverloadedStrings #-}

module Conversion.HeadingIds (tests) where

import Conversion.Utils (toTextFormat)
import qualified Data.Text as T
import Format (Format (Html, Markdown))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Tasty (TestTree)
import Test.Tasty.Hspec (testSpec)

tests :: IO TestTree
tests = testSpec "Heading Identifiers" spec

spec :: Spec
spec = do
  describe "Markdown -> Markdown" $ do
    it "keeps an explicit identifier" $ do
      output <- toTextFormat Markdown Markdown "## Setup {#setup}\n"
      output `shouldBe` "## Setup {#setup}\n"

    it "adds no identifier to a heading without one" $ do
      output <- toTextFormat Markdown Markdown "## Install {.guide}\n"
      output `shouldBe` "## Install {.guide}\n"

    it "writes {-} as {.unnumbered}" $ do
      output <- toTextFormat Markdown Markdown "# Preface {-}\n"
      output `shouldBe` "# Preface {.unnumbered}\n"

    it "writes implicit references to a heading without an identifier, before and after it, as links to its derived identifier" $ do
      output <-
        toTextFormat Markdown Markdown $
          T.unlines
            [ "See [Install], [Install][] and [the steps][Install].",
              "",
              "## Install",
              "",
              "Then [Install] again."
            ]
      output
        `shouldBe` T.unlines
          [ "See [Install](#install), [Install](#install) and [the steps](#install).",
            "",
            "## Install",
            "",
            "Then [Install](#install) again."
          ]

    it "writes an implicit reference to a heading with an explicit identifier as a link to it" $ do
      output <-
        toTextFormat Markdown Markdown $
          T.unlines
            [ "## Setup {#setup}",
              "",
              "See [Setup]."
            ]
      output
        `shouldBe` T.unlines
          [ "## Setup {#setup}",
            "",
            "See [Setup](#setup)."
          ]

    it "keeps an explicit identifier equal to the derived one in a document with a reference to a heading without one" $ do
      output <-
        toTextFormat Markdown Markdown $
          T.unlines
            [ "## Setup {#setup}",
              "",
              "## Install",
              "",
              "See [Install]."
            ]
      output
        `shouldBe` T.unlines
          [ "## Setup {#setup}",
            "",
            "## Install",
            "",
            "See [Install](#install)."
          ]

    it "adds no identifiers to headings with the same text" $ do
      let input =
            T.unlines
              [ "## Notes",
                "",
                "## Notes",
                "",
                "Back to [the top](#)."
              ]
      output <- toTextFormat Markdown Markdown input
      output `shouldBe` input

    it "links to the identifier Pandoc derives when an explicit identifier takes a heading's name" $ do
      output <-
        toTextFormat Markdown Markdown $
          T.unlines
            [ "## Overview {#install}",
              "",
              "## Install",
              "",
              "See [Install]."
            ]
      output
        `shouldBe` T.unlines
          [ "## Overview {#install}",
            "",
            "## Install",
            "",
            "See [Install](#install-1)."
          ]

    it "writes the identifier Pandoc derives for a heading when a later heading has it as its explicit identifier" $ do
      output <-
        toTextFormat Markdown Markdown $
          T.unlines
            [ "## Install",
              "",
              "## Other {#install}",
              "",
              "See [Install]."
            ]
      output
        `shouldBe` T.unlines
          [ "## Install {#install}",
            "",
            "## Other {#install}",
            "",
            "See [Install](#install)."
          ]

    it "keeps a link to #" $ do
      let input =
            T.unlines
              [ "## Install",
                "",
                "Back to [the top](#)."
              ]
      output <- toTextFormat Markdown Markdown input
      output `shouldBe` input

  describe "Markdown -> HTML" $
    it "derives identifiers and resolves references to them" $ do
      output <-
        toTextFormat Markdown Html $
          T.unlines
            [ "## Install",
              "",
              "See [Install]."
            ]
      output
        `shouldBe` T.intercalate
          "\n"
          [ "<h2 id=\"install\">Install</h2>",
            "<p>See <a href=\"#install\">Install</a>.</p>"
          ]
