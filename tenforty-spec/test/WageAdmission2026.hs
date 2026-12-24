-- | Conservative test-only subset of the single W-2 arithmetic.
-- We still require the caller to establish the ordinary route.
module WageAdmission2026 (WageRequest (..), Exclusion (..), admitWages, requireZeroAMT, checkExclusions, requireZeroLine) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty (ComputationGraph (..), FilingStatus (Single))
import US1040Core_2026 (TaxRoute)
import WageReturn2026 (Confirmation, prepareWages)

-- No dependents does not establish that the filer has no EIC child.
data Exclusion
  = NoQualifyingChildForEIC
  | NoOtherAMTItems
  | NoForm2555
  | NoForm4972
  | NoForm8978
  | NoScheduleJ
  | NoSchedule2Line1z
  | NoForeignTaxCredit
  | NoForm4137Tips
  | NoForm8919Wages
  | NoRailroadCompensation
  deriving (Bounded, Enum, Eq, Ord, Show)

data WageRequest = WageRequest
  { filingStatus :: Maybe FilingStatus,
    taxRoute :: Maybe TaxRoute,
    household :: Map.Map Confirmation Bool,
    exclusions :: Map.Map Exclusion Bool,
    box1 :: Maybe Double,
    box5 :: Maybe Double
  }

admitWages :: WageRequest -> Either String (ComputationGraph, Map.Map Text Double)
admitWages request = do
  unless (filingStatus request == Just Single) (Left "Require Single filing status")
  checkExclusions (exclusions request)
  wages <- maybe (Left "Missing W-2 box 1") Right (box1 request)
  medicare <- maybe (Left "Missing W-2 box 5") Right (box5 request)
  -- 2026 Publication 1040 EIC Table, no-child column, nonjoint footnote.
  -- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf §4.06(1)
  unless (wages >= 19540) (Left "Outside the verified zero-EIC range")
  -- Test scope ceiling, independent of the Medicare wage threshold.
  unless (wages <= 200000) (Left "Outside the verified box 1 range")
  -- https://www.irs.gov/pub/irs-pdf/f8959.pdf lines 1–7.
  -- Box 6 withholding goes through Part V to line 25c, a payment
  -- outside our line 24a total tax endpoint.
  unless (medicare >= 0 && medicare <= 200000) (Left "Outside the verified Medicare wage range")
  prepared <- prepareWages (filingStatus request) (taxRoute request) (household request) (Just wages)
  requireZeroAMT prepared
  pure prepared

requireZeroAMT :: (ComputationGraph, Map.Map Text Double) -> Either String ()
requireZeroAMT = requireZeroLine Single "us_form_6251_A11"

requireZeroLine :: FilingStatus -> String -> (ComputationGraph, Map.Map Text Double) -> Either String ()
requireZeroLine status label (g, values) = do
  let description = if label == "us_form_6251_A11" then "Form 6251 line 11" else label
  case findNodeByName (cgNodes g) label of
    Nothing -> Left ("Missing " ++ description)
    Just _ -> unless (evalGraphWithInputs g status values label == 0) (Left ("Nonzero " ++ description))

checkExclusions :: Map.Map Exclusion Bool -> Either String ()
checkExclusions supplied =
  forM_ [minBound .. maxBound] $ \item ->
    unless (Map.lookup item supplied == Just True) (Left ("Require confirmation: " ++ show item))
