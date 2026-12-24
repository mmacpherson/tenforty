-- | Conservative test-only subset of the single W-2 arithmetic.
-- We still require the caller to establish the ordinary route.
module WageAdmission2026 (WageRequest (..), Exclusion (..), admitWages) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TenForty (ComputationGraph, FilingStatus (Single))
import US1040Core_2026 (TaxRoute)
import WageReturn2026 (Confirmation, prepareWages)

-- No dependents does not establish that the filer has no EIC child.
data Exclusion
  = NoQualifyingChildForEIC
  | NoOtherAMTItems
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
  forM_ [minBound .. maxBound] $ \item ->
    unless (Map.lookup item (exclusions request) == Just True) (Left ("Require confirmation: " ++ show item))
  wages <- maybe (Left "Missing W-2 box 1") Right (box1 request)
  medicare <- maybe (Left "Missing W-2 box 5") Right (box5 request)
  -- 2026 Publication 1040 EIC Table, no-child column, nonjoint footnote.
  -- https://www.irs.gov/pub/irs-drop/rp-25-32.pdf §4.06(1)
  unless (wages >= 19540) (Left "Outside the verified zero-EIC range")
  -- https://www.irs.gov/pub/irs-pdf/f6251.pdf lines 1a–6. Adding back
  -- the basic deduction leaves box 1. Above the exemption we stop,
  -- even where the actual AMT might still be zero.
  unless (wages <= 90100) (Left "Outside the verified AMT range")
  -- https://www.irs.gov/pub/irs-pdf/f8959.pdf lines 1–7.
  -- Box 6 withholding goes through Part V to line 25c, a payment
  -- outside our line 24a total tax endpoint.
  unless (medicare >= 0 && medicare <= 200000) (Left "Outside the verified Medicare wage range")
  prepareWages (filingStatus request) (taxRoute request) (household request) (Just wages)
