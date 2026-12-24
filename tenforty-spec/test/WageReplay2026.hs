-- | A bridge from the private Haskell admission tests to the Rust tests.
-- Only the graph, prepared inputs and refusals cross this boundary.
module WageReplay2026 (spec, writeReplay) where

import Control.Monad (forM, unless)
import Data.Aeson (Value, eitherDecodeFileStrict, encode, object, toJSON, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import TenForty (FilingStatus (Single))
import Test.Hspec
import US1040Core_2026 (TaxRoute (Ordinary))
import WageAdmission2026
import WageReturn2026 (Confirmation (..))

directory :: FilePath
directory = "../tests/fixtures/wages-2026/"

requests :: IO [(T.Text, WageRequest)]
requests = do
  regular <- lines <$> readFile (directory ++ "cases.csv")
  amt <- lines <$> readFile "../tests/fixtures/form6251-2026/cases.csv"
  let confirmed = Map.fromList [(x, True) | x <- [Under65, NotBlind, NotClaimable, ResidentAllYear, NoDependents, OneW2, WagesOnly, StandardDeduction, NoAdjustments, NoAdditionalDeductions, NoCredits, NoOtherTaxes, NoForm1062]]
      ruledOut = Map.fromList [(x, True) | x <- [NoQualifyingChildForEIC, NoOtherAMTItems, NoForm2555, NoForm4972, NoForm8978, NoScheduleJ, NoSchedule2Line1z, NoForeignTaxCredit, NoForm4137Tips, NoForm8919Wages, NoRailroadCompensation]]
      request amount = WageRequest (Just Single) (Just Ordinary) confirmed ruledOut (Just amount) (Just (min amount 200000))
      control = request 50000
  unless (length regular == 22 && length amt == 24) (fail "Expected 21 wage and 23 AMT cases")
  wages <- forM (drop 1 regular ++ drop 1 amt) $ \row ->
    case T.splitOn "," (T.pack row) of
      key : amount : _ -> pure (key, request (read (T.unpack amount)))
      _ -> fail ("Malformed wage case " ++ row)
  pure $
    wages
      ++ [ ("missing-box5", control {box5 = Nothing}),
           ("missing-amt", control {exclusions = Map.delete NoOtherAMTItems ruledOut}),
           ("missing-method", control {taxRoute = Nothing}),
           ("missing-household", control {household = Map.empty}),
           ("high-box5", control {box5 = Just 200000.01}),
           ("negative-box5", control {box5 = Just (-0.01)}),
           ("box5-limit", control {box5 = Just 200000}),
           ("box5-zero", control {box5 = Just 0})
         ]

replay :: IO Value
replay = do
  cases <- requests
  let prepared = [(key, req, admitWages req) | (key, req) <- cases]
      graphs = [toJSON g | (_, _, Right (g, _)) <- prepared]
  shared <- case graphs of
    first : rest | length graphs == 30 && all (== first) rest -> pure first
    _ -> fail "Expected 30 admitted requests with a single shared graph"
  let record (key, req, outcome) =
        object
          [ "id" .= key,
            "box1" .= box1 req,
            "box5" .= box5 req,
            case outcome of
              Left reason -> "refusal" .= reason
              Right (_, values) -> "inputs" .= values
          ]
  actual <- eitherDecodeFileStrict "development/us_tax_graph_2026.json"
  actual `shouldBe` Right shared
  pure (toJSON (map record prepared))

writeReplay :: IO ()
writeReplay = replay >>= \value -> BL.writeFile (directory ++ "requests.json") (encode value <> "\n")

spec :: Spec
spec = describe "2026 W-2 Rust replay" $
  it "matches the live graph and every admission, prepared input and refusal" $ do
    expected <- replay
    actual <- eitherDecodeFileStrict (directory ++ "requests.json")
    actual `shouldBe` Right expected
