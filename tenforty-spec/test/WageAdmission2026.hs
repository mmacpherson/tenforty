-- | Conservative test-only subset of the single W-2 arithmetic.
-- We still require the caller to establish the ordinary route.
module WageAdmission2026 (WageRequest (..), Exclusion (..), admitWages, admitWagesWith, checkExclusions, checkResults, checkMixedResults) where

import Control.Monad (forM_, unless, when)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty (ComputationGraph (..), FilingStatus, FormId, LineId, unFormId, unLineId)
import US1040Core_2026 (TaxRoute)
import WagePolicy2026
import WageReturn2026 (Credit (..), assembleWages, checkHousehold, withDependents)

data WageRequest = WageRequest
  { filingStatus :: Maybe FilingStatus,
    taxRoute :: Maybe TaxRoute,
    household :: Map.Map Confirmation Bool,
    exclusions :: Map.Map Exclusion Bool,
    box1 :: Maybe Double,
    box5 :: Maybe Double
  }

admitWages :: WageRequest -> Either String (ComputationGraph, Map.Map Text Double)
admitWages = admitWagesWith NoCredit

admitWagesWith :: Credit -> WageRequest -> Either String (ComputationGraph, Map.Map Text Double)
admitWagesWith credit request = do
  let h = case credit of
        Dependents {} | filingStatus request == Just (statusFor Survivor) -> Survivor
        _ | withDependents credit && filingStatus request == Just (statusFor Head) -> Head
        _ -> OneOwner
      minimumWage = if withDependents credit then dependentFloor h else box1Floor h
  unless (filingStatus request == Just (statusFor h)) (Left "Require Single filing status")
  checkExclusions credit (exclusions request)
  wages <- maybe (Left "Missing W-2 box 1") Right (box1 request)
  medicare <- maybe (Left "Missing W-2 box 5") Right (box5 request)
  -- 2026 Publication 1040 EIC Table, nonjoint no-child or three-child cutoff.
  -- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf §4.06(1)
  unless (wages >= fromIntegral minimumWage) (Left "Outside the verified zero-EIC range")
  -- Test scope ceiling, independent of the Medicare wage threshold.
  unless (wages <= fromIntegral (box1Ceiling h)) (Left "Outside the verified box 1 range")
  -- https://www.irs.gov/pub/irs-pdf/f8959.pdf lines 1–7.
  -- Box 6 withholding goes through Part V to line 25c, a payment
  -- outside our line 24a total tax endpoint.
  unless (medicare >= fromIntegral (box5Floor h) && medicare <= fromIntegral (box5Ceiling h)) (Left "Outside the verified Medicare wage range")
  when (withDependents credit) $ unless (all (\x -> fromInteger (round (100 * x)) / 100 == x) [wages, medicare]) (Left "Require whole cents")
  checkHousehold credit (taxRoute request) (household request)
  prepared <- assembleWages h credit [wages, medicare]
  checkResults h prepared
  pure prepared

requireZeroLine :: FilingStatus -> String -> (ComputationGraph, Map.Map Text Double) -> Either String ()
requireZeroLine status label (g, values) = do
  let description = if label == "us_form_6251_A11" then "Form 6251 line 11" else label
  case findNodeByName (cgNodes g) label of
    Nothing -> Left ("Missing " ++ description)
    Just _ -> unless (evalGraphWithInputs g status values label == 0) (Left ("Nonzero " ++ description))

checkExclusions :: Credit -> Map.Map Exclusion Bool -> Either String ()
checkExclusions credit supplied = do
  let required = if withDependents credit then dependentExclusions else requiredExclusions
  when (withDependents credit) $
    unless (Map.size supplied == length required) (Left "Unexpected dependent exclusion")
  forM_ required $ \item ->
    unless (Map.lookup item supplied == Just True) (Left ("Require confirmation: " ++ show item))

checkResults :: Household -> (ComputationGraph, Map.Map Text Double) -> Either String ()
checkResults = checkGuards zeroChecks

checkMixedResults :: Household -> (ComputationGraph, Map.Map Text Double) -> Either String ()
checkMixedResults = checkGuards (filter (/= wageMedicare) zeroChecks)

checkGuards :: [(FormId, LineId)] -> Household -> (ComputationGraph, Map.Map Text Double) -> Either String ()
checkGuards guards h prepared = forM_ guards $ \(owner, lid) ->
  requireZeroLine (statusFor h) (T.unpack (unFormId owner <> "_" <> unLineId lid)) prepared
