-- | Both owners have exactly one W-2. The first WageRequest supplies
-- return-wide declarations plus the first owner's personal facts.
module JointWages2026 (SpouseW2 (..), admitJoint) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import FederalChains2026 (connect)
import TenForty
import USForm8959_2026 (usForm8959_2026)
import WageAdmission2026
import WageReturn2026

data SpouseW2 = SpouseW2
  { spouseUnder65 :: Maybe Bool,
    spouseNotBlind :: Maybe Bool,
    spouseNotClaimable :: Maybe Bool,
    spouseOneW2 :: Maybe Bool,
    spouseBox1 :: Maybe Double,
    spouseBox5 :: Maybe Double
  }

-- Validate cents before adding. A split across W-2s must not move
-- a household across a cutoff because of binary addition.
cents :: String -> Maybe Double -> Either String Integer
cents label supplied = do
  x <- maybe (Left ("Missing " ++ label)) Right supplied
  unless (x >= 0 && x <= 250000) (Left ("Invalid " ++ label))
  let n = round (x * 100)
  unless (fromIntegral n / 100 == x) (Left ("Require whole cents for " ++ label))
  pure n

admitJoint :: WageRequest -> SpouseW2 -> Either String (ComputationGraph, Map.Map Text Double)
admitJoint primary spouse = do
  unless (filingStatus primary == Just MarriedJoint) (Left "Require joint filing")
  checkExclusions (exclusions primary)
  checkHousehold (taxRoute primary) (household primary)
  forM_ [spouseUnder65, spouseNotBlind, spouseNotClaimable, spouseOneW2] $ \confirmed ->
    unless (confirmed spouse == Just True) (Left "Require spouse eligibility and one W-2")
  a <- cents "primary box 1" (box1 primary)
  b <- cents "spouse box 1" (spouseBox1 spouse)
  c <- cents "primary box 5" (box5 primary)
  d <- cents "spouse box 5" (spouseBox5 spouse)
  unless (a > 0 && b > 0) (Left "Require positive wages for both owners")
  -- Publication 1040 (2026), EIC Table, joint no-child footnote.
  unless (a + b >= 2682000) (Left "Outside the joint zero-EIC range")
  unless (a + b <= 25000000) (Left "Outside the joint box 1 range")
  -- Form 8959 lines 1–7 combine both boxes. Withholding by one employer
  -- above $200,000 goes through Part V to line 25c, after total tax.
  unless (c + d <= 25000000) (Left "Outside the joint Medicare wage range")
  source <- either (Left . show) Right jointLines
  medicare <- either (Left . show) Right usForm8959_2026
  linked <- connect medicare [("L1", lineRef "wages" "Medicare")]
  let boxes = zip ["wages_First", "wages_Second", "wages_FirstMed", "wages_SecondMed"] (map (\n -> fromIntegral n / 100) [a, b, c, d])
      zeros = [("us_form_8959_" <> k, 0) | k <- ["L2", "L3", "L8", "SE6"]]
  prepared <- assembleWages source (Just linked) (boxes ++ zeros)
  requireZeroLine MarriedJoint "us_form_6251_A11" prepared
  requireZeroLine MarriedJoint "us_form_8959_L12" prepared
  pure prepared

jointLines :: Either FormError Form
jointLines = form "wages" 2026 $ do
  a <- keyInput "First" "primary" "Primary W-2 box 1"
  b <- keyInput "Second" "spouse" "Spouse W-2 box 1"
  c <- keyInput "FirstMed" "primary_medicare" "Primary W-2 box 5"
  d <- keyInput "SecondMed" "spouse_medicare" "Spouse W-2 box 5"
  -- Admission has checked each amount is in whole cents. Restore the
  -- cent sum after binary addition solely to remove floating-point noise.
  -- This implements no tax rounding rule.
  let combine x y = roundE ((x .+. y) .*. rate 100) .*. rate 0.01
  wages <- interior "L1a" "wages" (combine a b)
  _ <- keyOutput "L9" "income" "Total income" wages
  _ <- keyOutput "L12e" "deduction" "Basic joint standard deduction" (dollars 32200)
  _ <- keyOutput "Medicare" "combined" "Form 8959 line 1" (combine c d)
  outputs ["L9", "L12e", "Medicare"]
