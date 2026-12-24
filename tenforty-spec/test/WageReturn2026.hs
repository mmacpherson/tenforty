-- | Single W-2, ordinary route only. Line 24a estimates total tax,
-- not a refund or balance due. These are supplied facts, not eligibility tests.
-- Form 1040 (2026), pp. 1–2, lines 1a, 1z, 9 and 12e
-- https://www.irs.gov/pub/irs-pdf/f1040.pdf
-- Rev. Proc. 2025-32 §4.14, basic standard deduction
-- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf
module WageReturn2026 (Confirmation (..), prepareWages, checkHousehold, assembleWages) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TenForty
import US1040Core_2026 (TaxRoute)
import USForm6251_2026 (checkBand)
import WageForms2026 (boxInputs, excludedInputs, requiredBoxes)
import WagePolicy2026
import YearCatalog

prepareWages :: Maybe FilingStatus -> Maybe TaxRoute -> Map.Map Confirmation Bool -> Maybe Double -> Either String (ComputationGraph, Map.Map Text Double)
prepareWages status route facts box1 = do
  unless (status == Just (statusFor OneOwner)) (Left "Require Single filing status")
  checkHousehold route facts
  wages <- maybe (Left "Missing W-2 box 1") Right box1
  unless (wages > 0 && not (isInfinite wages)) (Left "Require finite positive W-2 box 1")
  checkBand wages
  -- Arithmetic-only examples supply box 1 alone. Admission below the
  -- Medicare limit is tested separately with explicit Medicare wages.
  assembleWages OneOwner [wages, 0]

checkHousehold :: Maybe TaxRoute -> Map.Map Confirmation Bool -> Either String ()
checkHousehold route facts = do
  unless (route == Just requiredRoute) (Left "Require ordinary tax route")
  forM_ confirmations $ \confirmation ->
    unless (Map.lookup confirmation facts == Just True) (Left ("Require confirmation: " ++ show confirmation))

wageGraph :: Either String ComputationGraph
wageGraph = do
  BuiltYear _ _ _ g <- selectYear "2026" >>= validateYear
  pure g

assembleWages :: Household -> [Double] -> Either String (ComputationGraph, Map.Map Text Double)
assembleWages h amounts = do
  g <- wageGraph
  let keys = requiredBoxes h
  unless (length amounts == length keys) (Left "Missing or unexpected W-2 box")
  let inactive = filter (`notElem` keys) boxInputs
      values = Map.fromList (zip keys amounts ++ [(k, 0) | k <- inactive ++ excludedInputs])
  unless (Map.size values == length (cgInputs g)) (Left "Unexpected wage graph inputs")
  pure (g, values)
