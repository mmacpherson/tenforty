-- | Both owners have exactly one W-2. The first WageRequest supplies
-- return-wide declarations plus the first owner's personal facts.
module JointWages2026 (SpouseW2 (..), admitJoint, admitJointWith) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TenForty
import WageAdmission2026
import WagePolicy2026
import WageReturn2026

data SpouseW2 = SpouseW2
  { spouseUnder65 :: Maybe Bool,
    spouseNotBlind :: Maybe Bool,
    spouseNotClaimable :: Maybe Bool,
    spouseResidentAllYear :: Maybe Bool,
    spouseOneW2 :: Maybe Bool,
    spouseBox1 :: Maybe Double,
    spouseBox5 :: Maybe Double
  }

-- Validate cents before adding. A split across W-2s must not move
-- a household across a cutoff because of binary addition.
cents :: Integer -> String -> Maybe Double -> Either String Integer
cents ceilingDollars label supplied = do
  x <- maybe (Left ("Missing " ++ label)) Right supplied
  unless (x >= 0 && x <= fromIntegral ceilingDollars) (Left ("Invalid " ++ label))
  let n = round (x * 100)
  unless (fromIntegral n / 100 == x) (Left ("Require whole cents for " ++ label))
  pure n

admitJoint :: WageRequest -> SpouseW2 -> Either String (ComputationGraph, Map.Map Text Double)
admitJoint = admitJointWith NoCredit

admitJointWith :: Credit -> WageRequest -> SpouseW2 -> Either String (ComputationGraph, Map.Map Text Double)
admitJointWith credit primary spouse = do
  unless (filingStatus primary == Just (statusFor TwoOwners)) (Left "Require joint filing")
  checkExclusions credit (exclusions primary)
  checkHousehold credit (taxRoute primary) (household primary)
  let spouseValues = Map.fromList [(Under65, spouseUnder65 spouse), (NotBlind, spouseNotBlind spouse), (NotClaimable, spouseNotClaimable spouse), (ResidentAllYear, spouseResidentAllYear spouse), (OneW2, spouseOneW2 spouse)]
  forM_ (spouseFacts TwoOwners) $ \item ->
    unless (Map.lookup item spouseValues == Just (Just True)) (Left ("Require spouse confirmation: " ++ show item))
  a <- cents (box1Ceiling TwoOwners) "primary box 1" (box1 primary)
  b <- cents (box1Ceiling TwoOwners) "spouse box 1" (spouseBox1 spouse)
  c <- cents (box5Ceiling TwoOwners) "primary box 5" (box5 primary)
  d <- cents (box5Ceiling TwoOwners) "spouse box 5" (spouseBox5 spouse)
  unless (a > 0 && b > 0) (Left "Require positive wages for both owners")
  -- Publication 1040 (2026), EIC Table, joint no-child or three-child cutoff.
  let minimumWage = if withDependents credit then dependentFloor TwoOwners else box1Floor TwoOwners
  unless (a + b >= 100 * minimumWage) (Left "Outside the joint zero-EIC range")
  unless (a + b <= 100 * box1Ceiling TwoOwners) (Left "Outside the joint box 1 range")
  -- Form 8959 lines 1–7 combine both boxes. Withholding by one employer
  -- above $200,000 goes through Part V to line 25c, after total tax.
  unless (c + d >= 100 * box5Floor TwoOwners && c + d <= 100 * box5Ceiling TwoOwners) (Left "Outside the joint Medicare wage range")
  prepared <- assembleWages TwoOwners credit (map amount [a, b, c, d])
  checkResults TwoOwners prepared
  pure prepared
  where
    amount n = fromIntegral n / 100
