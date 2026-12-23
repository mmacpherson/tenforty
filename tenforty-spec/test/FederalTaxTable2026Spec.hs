-- | Live verification of the TY2026 ordinary federal Tax Table and Tax
-- Computation Worksheet (tenforty-aqx.2.2) directly against 'compileForm' and
-- 'ReferenceEvaluator', with no generated JSON graph fixture.
--
-- Independent evidence sources (retrieved 2026-12-22):
--   - Published table rows: tests/fixtures/federal_tax_table/irs_tax_table_2026.csv
--     (IRS Publication 1040 (2026), pp. 2-13,
--     https://www.irs.gov/pub/irs-pdf/p1040.pdf#page=2,
--     SHA-256 c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9).
--   - Published Tax Computation Worksheet (all 21 bands, Sections A-D):
--     IRS Publication 1040 (2026), pp. 14-15
--     (https://www.irs.gov/pub/irs-pdf/p1040.pdf#page=14 and #page=15).
--   - Indexed rate-schedule thresholds below $100,000:
--     IRS Rev. Proc. 2025-32 (https://www.irs.gov/pub/irs-drop/rp-25-32.pdf).
module FederalTaxTable2026Spec (spec) where

import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs)
import TenForty
import Test.Hspec
import US1040TaxTable_2026 (us1040TaxTable2026)

data CsvRow = CsvRow
  { rowAtLeast :: !Int,
    rowLessThan :: !Int,
    rowSingle :: !Int,
    rowJoint :: !Int,
    rowSeparate :: !Int,
    rowHoh :: !Int
  }

parseCsvLine :: String -> CsvRow
parseCsvLine csvLine =
  case map read (splitComma csvLine) of
    [lo, hi, s, j, mfs, hoh] -> CsvRow lo hi s j mfs hoh
    _ -> error ("Malformed irs_tax_table_2026.csv row: " ++ csvLine)

splitComma :: String -> [String]
splitComma [] = [""]
splitComma (',' : xs) = "" : splitComma xs
splitComma (x : xs) =
  case splitComma xs of
    (y : ys) -> (x : y) : ys
    [] -> [[x]]

loadRows2026 :: IO [CsvRow]
loadRows2026 = do
  contents <- readFile "../tests/fixtures/federal_tax_table/irs_tax_table_2026.csv"
  let dataLines =
        drop 1 $
          filter (\l -> not (null l) && take 1 l /= "#") (lines contents)
  pure (map parseCsvLine dataLines)

expectedForStatus :: FilingStatus -> CsvRow -> Int
expectedForStatus Single = rowSingle
expectedForStatus MarriedJoint = rowJoint
expectedForStatus MarriedSeparate = rowSeparate
expectedForStatus HeadOfHousehold = rowHoh
expectedForStatus QualifyingWidow = rowJoint

data WorksheetBand = WorksheetBand
  { wbLabel :: String,
    wbStatuses :: [FilingStatus],
    wbLower :: Double,
    wbUpper :: Maybe Double,
    wbRate :: Double,
    wbSubtract :: Double
  }

-- | All 21 published 2026 Tax Computation Worksheet bands (Sections A-D),
-- IRS Publication 1040 (2026), pp. 14-15. Qualifying surviving spouse uses
-- Section B (joint).
worksheetBands2026 :: [WorksheetBand]
worksheetBands2026 =
  [ -- Section A: Single (p. 14)
    WorksheetBand "A1 Single [100k, 105.7k]" [Single] 100000 (Just 105700) 0.22 5288.00,
    WorksheetBand "A2 Single (105.7k, 201.775k]" [Single] 105700 (Just 201775) 0.24 7402.00,
    WorksheetBand "A3 Single (201.775k, 256.225k]" [Single] 201775 (Just 256225) 0.32 23544.00,
    WorksheetBand "A4 Single (256.225k, 640.6k]" [Single] 256225 (Just 640600) 0.35 31230.75,
    WorksheetBand "A5 Single (640.6k, inf)" [Single] 640600 Nothing 0.37 44042.75,
    -- Section B: Married filing jointly or Qualifying surviving spouse (p. 14)
    WorksheetBand "B1 MFJ/QSS [100k, 100.8k]" [MarriedJoint, QualifyingWidow] 100000 (Just 100800) 0.12 496.00,
    WorksheetBand "B2 MFJ/QSS (100.8k, 211.4k]" [MarriedJoint, QualifyingWidow] 100800 (Just 211400) 0.22 10576.00,
    WorksheetBand "B3 MFJ/QSS (211.4k, 403.55k]" [MarriedJoint, QualifyingWidow] 211400 (Just 403550) 0.24 14804.00,
    WorksheetBand "B4 MFJ/QSS (403.55k, 512.45k]" [MarriedJoint, QualifyingWidow] 403550 (Just 512450) 0.32 47088.00,
    WorksheetBand "B5 MFJ/QSS (512.45k, 768.7k]" [MarriedJoint, QualifyingWidow] 512450 (Just 768700) 0.35 62461.50,
    WorksheetBand "B6 MFJ/QSS (768.7k, inf)" [MarriedJoint, QualifyingWidow] 768700 Nothing 0.37 77835.50,
    -- Section C: Married filing separately (p. 14)
    WorksheetBand "C1 MFS [100k, 105.7k]" [MarriedSeparate] 100000 (Just 105700) 0.22 5288.00,
    WorksheetBand "C2 MFS (105.7k, 201.775k]" [MarriedSeparate] 105700 (Just 201775) 0.24 7402.00,
    WorksheetBand "C3 MFS (201.775k, 256.225k]" [MarriedSeparate] 201775 (Just 256225) 0.32 23544.00,
    WorksheetBand "C4 MFS (256.225k, 384.35k]" [MarriedSeparate] 256225 (Just 384350) 0.35 31230.75,
    WorksheetBand "C5 MFS (384.35k, inf)" [MarriedSeparate] 384350 Nothing 0.37 38917.75,
    -- Section D: Head of household (p. 15)
    WorksheetBand "D1 HoH [100k, 105.7k]" [HeadOfHousehold] 100000 (Just 105700) 0.22 7099.00,
    WorksheetBand "D2 HoH (105.7k, 201.75k]" [HeadOfHousehold] 105700 (Just 201750) 0.24 9213.00,
    WorksheetBand "D3 HoH (201.75k, 256.2k]" [HeadOfHousehold] 201750 (Just 256200) 0.32 25353.00,
    WorksheetBand "D4 HoH (256.2k, 640.6k]" [HeadOfHousehold] 256200 (Just 640600) 0.35 33039.00,
    WorksheetBand "D5 HoH (640.6k, inf)" [HeadOfHousehold] 640600 Nothing 0.37 45851.00
  ]

spec :: Spec
spec = describe "TY2026 ordinary federal Tax Table and Tax Computation Worksheet (tenforty-aqx.2.2)" $ do
  let graph = case us1040TaxTable2026 of
        Right frm -> compileForm frm
        Left err -> error ("us1040TaxTable2026 failed to build: " ++ show err)
      evalTax status ti =
        evalGraphWithInputs graph status (Map.singleton (T.pack "L15") ti) "L16"

  it "matches all 2,062 published IRS Tax Table rows at lower edge, midpoint, and upper edge - $0.01 across all 5 statuses" $ do
    rows <- loadRows2026
    length rows `shouldBe` 2062
    let mismatches =
          [ (status, ti, got, want)
          | status <- allFilingStatuses,
            row <- rows,
            let lo = fromIntegral (rowAtLeast row) :: Double
                hi = fromIntegral (rowLessThan row) :: Double
                want = fromIntegral (expectedForStatus status row) :: Double,
            ti <- [lo, (lo + hi) / 2, hi - 0.01],
            let got = evalTax status ti,
            got /= want
          ]
    take 10 mismatches `shouldBe` []

  it "switches cleanly at the $100,000 table/worksheet seam for all 5 filing statuses" $ do
    -- Published table last row ($99,950-<$100,000, Pub. 1040 p. 13) vs
    -- first worksheet row ($100,000, $100,001, $100,025, Pub. 1040 pp. 14-15).
    let seamCases =
          [ (Single, 16707.0, 16712.0, 16712.22, 16717.50),
            (MarriedJoint, 11501.0, 11504.0, 11504.12, 11507.00),
            (MarriedSeparate, 16707.0, 16712.0, 16712.22, 16717.50),
            (HeadOfHousehold, 14896.0, 14901.0, 14901.22, 14906.50),
            (QualifyingWidow, 11501.0, 11504.0, 11504.12, 11507.00)
          ]
    forM_ seamCases $ \(status, at99999_99, at100k, at100001, at100025) -> do
      evalTax status 99999.99 `shouldBe` at99999_99
      abs (evalTax status 100000.0 - at100k) `shouldSatisfy` (< 1e-9)
      abs (evalTax status 100001.0 - at100001) `shouldSatisfy` (< 1e-9)
      abs (evalTax status 100025.0 - at100025) `shouldSatisfy` (< 1e-9)

  it "matches all 21 published 2026 Tax Computation Worksheet bands at boundaries, +$0.01, and interiors" $ do
    -- ReferenceEvaluator evaluates in IEEE-754 Double (~15-17 significant digits).
    -- Comparing progressive bracket summation against (ti * rate - subtract) at
    -- incomes up to ~$868k incurs at most a few ULPs (~1e-10), well below 1e-7.
    let doubleRoundoffTol = 1e-7 :: Double
    length worksheetBands2026 `shouldBe` 21
    forM_ worksheetBands2026 $ \wb -> do
      let probes = case wbUpper wb of
            Just hi ->
              let loProbes =
                    if wbLower wb == 100000
                      then [100000, 100000.01]
                      else [wbLower wb + 0.01, wbLower wb + 1]
                  midProbe = (wbLower wb + hi) / 2
               in loProbes ++ [midProbe, hi]
            Nothing ->
              [wbLower wb + 0.01, wbLower wb + 1, wbLower wb + 100000]
      forM_ (wbStatuses wb) $ \status ->
        forM_ probes $ \ti -> do
          let want = ti * wbRate wb - wbSubtract wb
              got = evalTax status ti
          if abs (got - want) < doubleRoundoffTol
            then pure ()
            else
              expectationFailure $
                wbLabel wb
                  ++ " ("
                  ++ show status
                  ++ ") at "
                  ++ show ti
                  ++ ": expected "
                  ++ show want
                  ++ ", got "
                  ++ show got
