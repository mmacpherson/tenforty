module InvestmentHouseholds2026 (spec) where

import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import WageAdmission2026 (checkResults)
import WagePolicy2026 (Household (..), statusFor)
import WageReturn2026 (Credit (NoCredit), assembleWages)

spec :: Spec
spec = describe "2026 wages with taxable interest and ordinary dividends" $ do
  it "keeps investments out of earned income and Medicare wages" $
    forM_ [(OneOwner, [75000, 76000]), (TwoOwners, [40000, 35000, 41000, 35000])] $ \(h, boxes) -> do
      (g, base) <- either fail pure (assembleWages h NoCredit boxes)
      let value inputs = evalGraphWithInputs g (statusFor h) inputs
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
