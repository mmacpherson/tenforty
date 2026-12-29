-- | Single W-2, ordinary route only. Line 24a estimates total tax,
-- not a refund or balance due. These are supplied facts, not eligibility tests.
-- Form 1040 (2026), pp. 1–2, lines 1a, 1z, 9 and 12e
-- https://www.irs.gov/pub/irs-pdf/f1040.pdf
-- Rev. Proc. 2025-32 §4.14, basic standard deduction
-- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf
module WageReturn2026 (Confirmation (..), Credit (..), withDependents, prepareWages, checkHousehold, assembleWages) where

import Control.Monad (forM_, unless, when)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Refundable2026 (refundableInputs)
import TenForty
import US1040Core_2026 (TaxRoute)
import USForm6251_2026 (checkBand)
import WageForms2026 (boxInputs, excludedInputs, requiredBoxes)
import WagePolicy2026
import YearCatalog

data Credit = CareSaver (Map.Map DependentFact Bool) (Map.Map SaverFact Bool) (Map.Map SaverFact Bool) (Map.Map Text Double) | Care (Map.Map DependentFact Bool) (Map.Map Text Double) | Dependents (Map.Map DependentFact Bool) (Map.Map Text Double) | Hsa (Map.Map HsaFact Bool) (Map.Map Text Double) | NoCredit | Saver (Map.Map SaverFact Bool) (Map.Map SaverFact Bool) (Map.Map Text Double)

withDependents :: Credit -> Bool
withDependents Dependents {} = True
withDependents Care {} = True
withDependents CareSaver {} = True
withDependents _ = False

prepareWages :: Maybe FilingStatus -> Maybe TaxRoute -> Map.Map Confirmation Bool -> Maybe Double -> Either String (ComputationGraph, Map.Map Text Double)
prepareWages status route facts box1 = do
  unless (status == Just (statusFor OneOwner)) (Left "Require Single filing status")
  checkHousehold NoCredit route facts
  wages <- maybe (Left "Missing W-2 box 1") Right box1
  unless (wages > 0 && not (isInfinite wages)) (Left "Require finite positive W-2 box 1")
  checkBand wages
  -- Arithmetic-only examples supply box 1 alone. Admission below the
  -- Medicare limit is tested separately with explicit Medicare wages.
  assembleWages OneOwner NoCredit [wages, 0]

checkHousehold :: Credit -> Maybe TaxRoute -> Map.Map Confirmation Bool -> Either String ()
checkHousehold credit route facts = do
  unless (route == Just requiredRoute) (Left "Require ordinary tax route")
  required <- case credit of
    Dependents {} -> pure dependentConfirmations
    Care {} -> pure dependentConfirmations
    CareSaver {} -> pure dependentConfirmations
    NoCredit -> pure confirmations
    Hsa {} -> do
      unless (Map.notMember NoAdjustments facts) (Left "Unexpected NoAdjustments with Form 8889")
      pure hsaConfirmations
    Saver {} -> do
      unless (Map.notMember NoCredits facts) (Left "Unexpected NoCredits with Form 8880")
      pure saverConfirmations
  forM_ required $ \confirmation ->
    unless (Map.lookup confirmation facts == Just True) (Left ("Require confirmation: " ++ show confirmation))
  when (withDependents credit) $ unless (Map.size facts == length required) (Left "Unexpected dependent household confirmation")

wageGraph :: Either String ComputationGraph
wageGraph = do
  BuiltYear _ _ _ g <- selectYear "2026" >>= validateYear
  pure g

assembleWages :: Household -> Credit -> [Double] -> Either String (ComputationGraph, Map.Map Text Double)
assembleWages h credit amounts = do
  g <- wageGraph
  let keys = requiredBoxes h
  unless (length amounts == length keys) (Left "Missing or unexpected W-2 box")
  variant <- prepareVariant h credit
  let inactive = filter (`notElem` keys) boxInputs
      values = variant <> Map.fromList (zip keys amounts ++ [(k, 0) | k <- inactive ++ [socialSecurityBox, secondBox] ++ investmentKeys ++ seKeys ++ refundableInputs ++ excludedInputs])
  unless (Map.size values == length (cgInputs g)) (Left "Unexpected wage graph inputs")
  pure (g, values)

prepareVariant :: Household -> Credit -> Either String (Map.Map Text Double)
prepareVariant h credit = do
  active <- case credit of
    Dependents facts amounts -> do
      confirm (dependentFactsFor h) facts
      checked <- checkDependents dependentKeys amounts
      when (h == Survivor && checked Map.! "us_form_8812_L6" /= 0) (Left "Require qualifying children only")
      pure checked
    Care facts amounts -> do
      confirm careFacts facts
      checkCare amounts
    CareSaver facts primary spouse amounts -> do
      unless (h == TwoOwners) (Left "Require joint filing for combined credits")
      confirm combinedCareFacts facts
      confirm combinedSaverFacts primary
      confirm (saverSpouseFacts h) spouse
      let (savings, family) = Map.partitionWithKey (\k _ -> k `elem` saverKeys h) amounts
      checked <- checkCare family
      contributions <- validate (saverKeys h) savings
      pure (checked <> contributions)
    NoCredit -> pure Map.empty
    Hsa facts amounts -> do
      confirm hsaFacts facts
      validate (hsaKeys h) amounts
    Saver primary spouse amounts -> do
      confirm saverFacts primary
      confirm (saverSpouseFacts h) spouse
      validate (saverKeys h) amounts
  pure (active <> Map.fromList [(key, 0) | key <- saverKeys TwoOwners ++ hsaKeys TwoOwners ++ dependentKeys ++ careKeys TwoOwners, Map.notMember key active])
  where
    checkCare amounts = do
      checked <- checkDependents (dependentKeys ++ careKeys h) amounts
      let people = checked Map.! "us_form_2441_Persons"
          expenses = checked Map.! "us_form_2441_L2d"
      unless (people >= 1 && people <= checked Map.! "us_form_8812_L4" && whole people && checked Map.! "us_form_8812_L6" == 0) (Left "Require eligible children only")
      unless (expenses > 0 && valid expenses) (Left "Require positive care expenses in cents")
      unless (all (== 0) [checked Map.! k | (k, _, field) <- careAmounts h, field == "w2_box10"]) (Left "Dependent care benefits require Part III")
      pure checked
    whole x = x == fromInteger (floor x)
    checkDependents keys amounts = do
      unless (Map.size amounts == length keys && all (`Map.member` amounts) keys) (Left "Missing or unexpected dependent amount")
      let counts = map (amounts Map.!) dependentCountKeys
      unless (all (\x -> x >= 0 && not (isInfinite x)) amounts && all whole counts && sum counts >= 1 && sum counts <= fromIntegral maxDependents) (Left "Invalid dependent counts or credit limit")
      pure amounts
    confirm required supplied = do
      forM_ required $ \key -> unless (Map.lookup key supplied == Just True) (Left ("Require confirmation: " ++ show key))
      unless (length required == Map.size supplied) (Left "Unexpected variant confirmation")
    valid x = x >= 0 && not (isInfinite (x * 100)) && fromInteger (round (x * 100)) / 100 == x
    validate required amounts = do
      unless (Map.size amounts == length required && all (`Map.member` amounts) required) (Left "Missing or unexpected variant amount")
      unless (all valid amounts) (Left "Expected finite nonnegative amounts in whole cents")
      pure amounts
