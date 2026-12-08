import Conversion.Embed as ConversionEmbed (tests)
import Conversion.Errors as ConversionErrors (tests)
import Conversion.FrontMatter as ConversionFrontMatter (tests)
import Conversion.Golden as ConversionGolden (tests)
import Conversion.HeadingIds as ConversionHeadingIds (tests)
import Conversion.MetaKeyOrder as ConversionMetaKeyOrder (tests)
import Conversion.ReaderAgreement as ConversionReaderAgreement (tests)
import Conversion.RoundTrip as ConversionRoundTrip (tests)
import DiffPatch.Errors as DiffPatchErrors (tests)
import DiffPatch.Golden as DiffPatchGolden (tests)
import Query.Spec as QuerySpec (tests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = do
  conversionGoldenTests <- ConversionGolden.tests
  conversionRoundTripTests <- ConversionRoundTrip.tests
  conversionMetaKeyOrderTests <- ConversionMetaKeyOrder.tests
  conversionEmbedTests <- ConversionEmbed.tests
  conversionErrorsTests <- ConversionErrors.tests
  conversionFrontMatterTests <- ConversionFrontMatter.tests
  conversionReaderAgreementTests <- ConversionReaderAgreement.tests
  conversionHeadingIdsTests <- ConversionHeadingIds.tests
  diffPatchGoldenTests <- DiffPatchGolden.tests
  diffPatchErrorsTests <- DiffPatchErrors.tests
  queryTests <- QuerySpec.tests
  defaultMain $ testGroup "Tests" [conversionGoldenTests, conversionRoundTripTests, conversionMetaKeyOrderTests, conversionEmbedTests, conversionErrorsTests, conversionFrontMatterTests, conversionReaderAgreementTests, conversionHeadingIdsTests, diffPatchGoldenTests, diffPatchErrorsTests, queryTests]
