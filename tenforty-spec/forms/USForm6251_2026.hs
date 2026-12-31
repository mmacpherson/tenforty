-- | Form 6251 (2026), page 1, wage households with the
-- standard deduction or allowed Schedule A taxes and an ISO adjustment.
-- https://www.irs.gov/pub/irs-pdf/f6251.pdf
module USForm6251_2026 (prepare6251, wageAMT, checkBand, firstBandLimit) where

import Control.Monad (unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TenForty
import USScheduleD_2026 (partIII)

-- The add-back restores the standard deduction only, leaving QBI deducted. This first-band guard also
-- keeps line 4 below the $500,000 exemption phaseout.
firstBandLimit :: Integer
firstBandLimit = 244500

checkBand :: Double -> Either String ()
checkBand wages =
  unless (wages >= 0 && wages - 90100 <= fromIntegral firstBandLimit) (Left "Outside Form 6251 first rate band")

-- Supply the same Form 1040 expressions in the isolated and combined graphs.
amtLines :: ((Expr Dollars -> Expr Dollars) -> Expr Dollars -> FormBuilder (Expr Dollars)) -> Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> FormBuilder (Expr Dollars)
amtLines method difference iso senior agi deduction deductions regular = do
  a1a <- interior "A1a" "deductions" (deductions .-. senior)
  a1b <- interior "A1b" "signed_income" (agi .-. a1a)
  a2a <- interior "A2a" "add_back" deduction
  -- 2026 Form 6251 instructions p. 9, line 4. Apply the separate-filer
  -- adjustment once to the subtotal before calculating the exemption.
  before <- interior "Before" "before_addback" (a1b .+. a2a .+. iso .+. difference)
  let adjustment = smallerOf (dollars 70100) ((before `subtractNotBelowZero` dollars 640200) .*. rate 0.5)
      nil = dollars 0
      threshold = byStatusE (fmap dollars (byStatus 500000 1000000 500000 500000 1000000))
      exemption = byStatusE (fmap dollars (byStatus 90100 140200 70100 90100 140200))
  separate <- interior "SeparateAdjustment" "separate_addback" (byStatusE (byStatus nil nil adjustment nil nil))
  a4 <- interior "A4" "amt_income" (before .+. separate)
  a5 <- interior "A5" "exemption" (exemption `subtractNotBelowZero` ((a4 `subtractNotBelowZero` threshold) .*. rate 0.5))
  a6 <- interior "A6" "taxable_excess" (a4 `subtractNotBelowZero` a5)
  let band = dollars (fromIntegral firstBandLimit)
      limit = byStatusE (byStatus band band (dollars 122250) band band)
  _ <- interior "OverBand" "excess_over_first_band" (a6 `subtractNotBelowZero` limit)
  let flat x = x .*. rate 0.26 .+. (x `subtractNotBelowZero` limit) .*. rate 0.02
  a7 <- method flat a6 >>= interior "A7" "income_tax"
  a9 <- interior "A9" "tentative_minimum_tax" (a7 .-. dollars 0) -- No line 8 credit
  a10 <- interior "A10" "regular_tax" (max0 regular)
  interior "A11" "amt" (a9 `subtractNotBelowZero` a10)

-- The 1040 exports only upstream lines to 6251. Its line 17 consumes
-- the result through Schedule 2, downstream of regular tax on line 16.
wageAMT :: Either FormError Form
wageAMT = form "us_form_6251" 2026 $ do
  let fromReturn lid = importForm (lineRef "us_1040" lid)
  iso <- keyInput "A2i" "iso" "Incentive stock option adjustment"
  _ <- amtLines partIII (importForm (lineRef "us_schedule_a" "Difference")) iso (importForm (lineRef "us_schedule_1a" "L43")) (fromReturn "L11a") (importForm (lineRef "us_schedule_a" "AddBack")) (fromReturn "L14") (fromReturn "L16" .+. importForm (lineRef "us_schedule_2" "L1a"))
  outputs ["A11", "OverBand", "SeparateAdjustment"]

prepare6251 :: Double -> Double -> Either String (ComputationGraph, Map.Map Text Double)
prepare6251 wages regular = do
  checkBand wages
  unless (regular >= 0 && not (isInfinite regular)) (Left "Invalid regular tax")
  frm <- either (Left . show) Right $ form "us_form_6251" 2026 $ do
    agi <- keyInput "AGI" "wages" "Form 1040 line 11b"
    tax <- keyInput "Tax" "regular" "Form 1040 line 16"
    let deduction = dollars 16100
    _ <- amtLines (pure .) (dollars 0) (dollars 0) (dollars 0) agi deduction deduction tax
    outputs ["A1a", "A1b", "A2a", "A4", "A5", "A6", "A7", "A9", "A10", "A11"]
  pure (compileForm frm, Map.fromList [("AGI", wages), ("Tax", regular)])
