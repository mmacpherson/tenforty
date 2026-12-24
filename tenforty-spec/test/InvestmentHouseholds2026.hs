module InvestmentHouseholds2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import WageAdmission2026 (checkResults)
import WagePolicy2026 (Household (..), box1Floor, statusFor)
import WageReturn2026 (Credit (NoCredit), assembleWages)

spec :: Spec
spec = describe "2026 wages with taxable interest and ordinary dividends" $ do
  it "keeps investments out of earned income and Medicare wages" $
    forM_ [(OneOwner, [75000, 76000]), (TwoOwners, [40000, 35000, 41000, 35000])] $ \(h, boxes) -> do
      (g, base) <- either fail pure (assembleWages h NoCredit boxes)
      let value = evalGraphWithInputs g (statusFor h)
      forM_ [(1500, 0), (0, 1500), (1111.11, 388.89)] $ \(interest, dividends) -> do
        let inputs = Map.insert "us_schedule_b_L1" interest (Map.insert "us_schedule_b_L5" dividends base)
        forM_ ["wages_L1z", "wages_EarnedA", "wages_EarnedB", "wages_Medicare", "us_form_8959_L4"] $ \label -> do
          findNodeByName (cgNodes g) label `shouldNotBe` Nothing
          value inputs label `shouldBe` value base label
        value inputs "wages_L2b" `shouldBe` interest
        value inputs "wages_L3b" `shouldBe` dividends
        value inputs "wages_L9" `shouldBe` value base "wages_L9" + interest + dividends
  it "guards the first cent above the status-specific NIIT ceiling" $
    forM_ [(OneOwner, [198000, 198000]), (TwoOwners, [40000, 208000, 40000, 208000])] $ \(h, boxes) -> do
      (g, base) <- either fail pure (assembleWages h NoCredit boxes)
      let result amount = checkResults h (g, Map.insert "us_schedule_b_L1" 1420.11 (Map.insert "us_schedule_b_L5" amount base))
      result 579.89 `shouldBe` Right ()
      result 579.90 `shouldBe` Left "Nonzero wages_OverNIIT"
  it "checks the Schedule B carries and the investment income boundary" $ do
    contents <- readFile "../tests/fixtures/interest-dividends-2026/cases.csv"
    case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
      header : rows | length rows == 31 -> forM_ rows $ \row -> do
        unless (length row == length header) (fail "Malformed investment case")
        let fields = Map.fromList (zip header row)
            field k = fields Map.! k
            amount k = read (field k) :: Double
        h <- case field "status" of
          "single" -> pure OneOwner
          "joint" -> pure TwoOwners
          other -> fail ("Unexpected status " ++ other)
        let wages = amount "wages_primary" : [amount "wages_spouse" | h == TwoOwners]
            medicare = wages
        (g, base) <- either fail pure (assembleWages h NoCredit (wages ++ medicare))
        let inputs = Map.fromList [("us_schedule_b_L1", amount "interest"), ("us_schedule_b_L5", amount "ordinary_dividends"), ("wages_L3a", amount "qualified_dividends")] <> base
            result
              | sum wages < fromIntegral (box1Floor h) = Left "box1"
              | amount "qualified_dividends" /= 0 = Left "qualified"
              | otherwise = checkResults h (g, inputs)
        case field "admit" of
          "yes" -> do
            result `shouldBe` Right ()
            forM_ [("SB_L4", "us_schedule_b_L4"), ("SB_L6", "us_schedule_b_L6"), ("F1040_L9", "wages_L9"), ("F1040_L16", "us_1040_L16"), ("F1040_L24a", "us_1040_L24a")] $ \(column, label) -> do
              findNodeByName (cgNodes g) label `shouldNotBe` Nothing
              let actual = evalGraphWithInputs g (statusFor h) inputs label
              unless (abs (actual - amount column) <= 1e-8) (expectationFailure (show (field "id", column, field column, actual)))
          "no" ->
            result
              `shouldBe` Left
                ( case field "id" of
                    "S3-hi" -> "Nonzero wages_OverNIIT"
                    "J3-hi" -> "Nonzero wages_OverNIIT"
                    "S4-wage" -> "box1"
                    "J4-wage" -> "box1"
                    "S4-qdiv" -> "qualified"
                    other -> error ("Unexpected refusal " ++ other)
                )
          _ -> fail "Unknown admission flag"
      _ -> fail "Unexpected investment fixture count"
