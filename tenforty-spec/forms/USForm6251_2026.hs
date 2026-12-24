-- | Form 6251 (2026), page 1, wage households with the
-- basic standard deduction. No other preferences, adjustments or credits.
-- https://www.irs.gov/pub/irs-pdf/f6251.pdf
module USForm6251_2026 (prepare6251, wageAMT, checkBand, firstBandLimit) where

import Control.Monad (unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TenForty

-- The add-back restores the standard deduction only, leaving QBI deducted. This first-band guard also
-- keeps line 4 below the $500,000 exemption phaseout.
firstBandLimit :: Integer
firstBandLimit = 244500

checkBand :: Double -> Either String ()
checkBand wages =
  unless (wages >= 0 && wages - 90100 <= fromIntegral firstBandLimit) (Left "Outside Form 6251 first rate band")

-- Supply the same Form 1040 expressions in the isolated and combined graphs.
amtLines :: Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> FormBuilder (Expr Dollars)
amtLines agi deduction deductions regular = do
  let zero = dollars 0
  a1a <- interior "A1a" "deductions" (deductions .-. zero) -- Schedule 1-A line 43 excluded
  a1b <- interior "A1b" "signed_income" (agi .-. a1a)
  a2a <- interior "A2a" "add_back" deduction
  a4 <- interior "A4" "amt_income" (a1b .+. a2a)
  -- Line 5 in filing status order. The isolated input wrapper remains
  -- Single-only. The joint SE guard checks line 6 after the QBI deduction.
  a5 <- interior "A5" "exemption" (byStatusE (fmap dollars (byStatus 90100 140200 70100 90100 140200)))
  a6 <- interior "A6" "taxable_excess" (a4 `subtractNotBelowZero` a5)
  -- Line 7 halves the first band for separate filers. This also
  -- keeps them below the line 4 special add-back.
  let band = dollars (fromIntegral firstBandLimit)
      limit = byStatusE (byStatus band band (dollars 122250) band band)
  _ <- interior "OverBand" "excess_over_first_band" (a6 `subtractNotBelowZero` limit)
  a7 <- interior "A7" "first_band_tax" (a6 .*. rate 0.26)
  a9 <- interior "A9" "tentative_minimum_tax" (a7 .-. zero) -- No line 8 credit
  a10 <- interior "A10" "regular_tax" (max0 regular)
  interior "A11" "amt" (a9 `subtractNotBelowZero` a10)

-- The 1040 exports only upstream lines to 6251. Its line 17 consumes
-- the result through Schedule 2, downstream of regular tax on line 16.
wageAMT :: Either FormError Form
wageAMT = form "us_form_6251" 2026 $ do
  let fromReturn lid = importForm (lineRef "us_1040" lid)
  _ <- amtLines (fromReturn "L11a") (fromReturn "L12e") (fromReturn "L14") (fromReturn "L16")
  outputs ["A11", "OverBand"]

prepare6251 :: Double -> Double -> Either String (ComputationGraph, Map.Map Text Double)
prepare6251 wages regular = do
  checkBand wages
  unless (regular >= 0 && not (isInfinite regular)) (Left "Invalid regular tax")
  frm <- either (Left . show) Right $ form "us_form_6251" 2026 $ do
    agi <- keyInput "AGI" "wages" "Form 1040 line 11b"
    tax <- keyInput "Tax" "regular" "Form 1040 line 16"
    let deduction = dollars 16100
    _ <- amtLines agi deduction deduction tax
    outputs ["A1a", "A1b", "A2a", "A4", "A5", "A6", "A7", "A9", "A10", "A11"]
  pure (compileForm frm, Map.fromList [("AGI", wages), ("Tax", regular)])
