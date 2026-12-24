module Form8812Spec2026 (spec) where

import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import JointWages2026
import TenForty
import Test.Hspec
import US1040Core_2026 (TaxRoute (Ordinary))
import WageAdmission2026
import WagePolicy2026
import WageReturn2026

type Prepared = (ComputationGraph, Map.Map T.Text Double)

yes :: (Ord k) => [k] -> Map.Map k Bool
yes keys = Map.fromList [(k, True) | k <- keys]

admit :: FilingStatus -> Double -> Maybe Double -> Map.Map T.Text Double -> Either String Prepared
admit status wages spouseWages amounts = case spouseWages of
  Nothing -> admitWagesWith variant primary
  Just b -> admitJointWith variant primary (SpouseW2 (Just True) (Just True) (Just True) (Just True) (Just b) (Just b))
  where
    primary = WageRequest (Just status) (Just Ordinary) (yes dependentConfirmations) (yes dependentExclusions) (Just wages) (Just wages)
    variant = Dependents (yes dependentFacts) amounts

spec :: Spec
spec = describe "2026 Schedule 8812 Part I" $ do
  it "requires explicit counts and refuses a provisional amount that disagrees with line 18" $ do
    let supplied = Map.fromList [("us_form_8812_L4", 1), ("us_form_8812_L6", 0), ("us_form_8812_L13", 0)]
        refuse values = case admit HeadOfHousehold 75000 Nothing values of
          Left msg -> pure msg
          Right _ -> expectationFailure "Unexpected admission" >> pure ""
    forM_ dependentKeys $ \k -> refuse (Map.delete k supplied) `shouldReturn` "Missing or unexpected dependent amount"
    forM_ [-1, 0, 1.5, 4, 0 / 0, 1 / 0] $ \bad -> refuse (Map.insert "us_form_8812_L4" bad supplied) `shouldReturn` "Invalid dependent counts or credit limit"
    refuse supplied `shouldReturn` "Nonzero us_form_8812_Mismatch"
