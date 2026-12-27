-- | 2026 Form 1040 lines 27a and 28. Confirmed wage and active
-- business households through the individual credit transfers.
module Refundable2026 (refundable, partII, payroll, refundableInputs, netOfHalfSE) where

import Data.Text (Text)
import TenForty
import USScheduleEIC_2026 (wageEIC)

-- Pub 15 (2026), pp. 1–2. Employee rates in basis points. This slice
-- stipulates equal boxes 1, 3 and 5 and a single half-up cent calculation
-- per earner. The $95,000 household ceiling is below the $184,500 base.
payroll :: Bool -> [(Text, Text, Text, Int)]
payroll joint =
  [("B4A", "primary", "w2_box4", 620), ("B6A", "primary", "w2_box6", 145)]
    ++ [x | joint, x <- [("B4B", "spouse", "w2_box4", 620), ("B6B", "spouse", "w2_box6", 145)]]

refundableInputs :: [Text]
refundableInputs = "refunds_L18a" : ["refunds_" <> k | (k, _, _, _) <- payroll True]

-- https://www.irs.gov/pub/irs-pdf/f1040s8.pdf p. 2. The scope excludes
-- Puerto Rico, combat pay, railroad and Additional Medicare withholding.
-- L18a is provisional pending final instructions. Arithmetic after a stop
-- is internal: only the zero carry is meaningful. IIB marks lines 21-26.
partII :: Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> FormBuilder (Expr Dollars)
partII cap available earned withheld other eic = do
  excess <- interior "L19" "excess" (earned `subtractNotBelowZero` dollars 2500)
  ordinary <- interior "L20" "earned_credit" (excess .*. rate 0.15)
  let zero = dollars 0
  branch <- interior "IIB" "taken" (ifGte cap (dollars 5100) (ifGte ordinary available zero (dollars 1)) zero)
  taxes <- interior "L23" "taxes" (withheld .+. other)
  net <- interior "L25" "net" (taxes `subtractNotBelowZero` eic)
  larger <- interior "L26" "larger" (greaterOf ordinary net)
  interior "L27" "additional" (smallerOf available (ifPos branch larger ordinary))

-- Credit rates, EIC rows and the 8812 phase-out switch at exact dollar
-- boundaries. Gross inputs have whole cents. Line 15 needs ten decimal
-- places (profit times .9235 times .153 divided by two). Subtract in
-- those units below $900,000, covering every credit threshold here
-- within 2^53. Above that keep the unscaled amount.
netOfHalfSE :: Expr Dollars -> Expr Dollars -> Expr Dollars
netOfHalfSE gross deduction =
  let cents = roundE (gross .*. rate 100)
      units = cents .*. rate 1e8 .-. roundE (deduction .*. rate 1e10)
      raw = gross .-. deduction
   in ifGte (greaterOf gross (dollars 0 .-. gross)) (dollars 900000) raw (dollars 1 .*. (units ./. dollars 1e10))

refundable :: Either FormError Form
refundable = form "refunds" 2026 $ do
  older <- keyInput "OtherQC" "older" "Additional qualifying children for EIC only"
  let children = importForm (lineRef "us_form_8812" "L4")
      eicCount = children .+. older
      wages = importForm (lineRef "wages" "L1z")
      -- Draft Worksheet B and the Schedule 8812 Earned Income Chart.
      -- One active Schedule C per owner, without optional methods.
      earnedFrom pay = netOfHalfSE (pay .+. importForm (lineRef "us_schedule_1" "L3")) (importForm (lineRef "us_schedule_1" "L15"))
      remaining = importForm (lineRef "us_form_8812" "L12")
      used = importForm (lineRef "us_form_8812" "L14")
  -- Pub 596 Worksheet 1. Losses cannot offset other investment categories.
  -- Sum in cents so the inclusive $12,200 limit survives split inputs.
  let cents x = roundE (x .*. rate 100)
      sources = [lineRef "wages" "L2a", lineRef "us_schedule_b" "L4", lineRef "us_schedule_b" "L6", lineRef "us_schedule_d" "L16", lineRef "us_schedule_1" "L5"]
      total = sumOf (map (cents . max0 . importForm) sources)
  investment <- interior "Investment" "income" (dollars 1 .*. (total ./. dollars 100))
  barred <- keyInput "Barred" "ineligible" "Age or separated-spouse condition failed"
  let agi = importForm (lineRef "us_1040" "L11a")
      threshold = byStatusE (fmap dollars (byStatus 23890 31160 23890 23890 23890))
      childless = byStatusE (fmap dollars (byStatus 10860 18140 10860 10860 10860))
  earnings <- interior "Earned" "total" (earnedFrom wages)
  first <- interior "A2" "earned" (wageEIC earnings eicCount)
  second <- interior "A5" "agi" (wageEIC agi eicCount)
  -- Below the step 5 threshold AGI can be smaller than wages after a loss.
  let lookupCredit = ifGte agi (ifPos eicCount threshold childless) (smallerOf first second) first
  credit <- keyOutput "L27a" "eic" "Form 1040 earned income credit" (ifPos barred (dollars 0) (ifGte (dollars 12200) investment lookupCredit (dollars 0)))
  unused <- interior "L16a" "unused" (remaining `subtractNotBelowZero` used)
  cap <- interior "L16b" "cap" (children .*. rate 1700)
  available <- interior "L17" "available" (smallerOf unused cap)
  wageInput <- keyInput "L18a" "earned" "Wage component of provisional Schedule 8812 earned income"
  earned <- interior "ACTCEarned" "combined" (max0 (earnedFrom wageInput))
  boxes <- mapM (\(k, owner, field, _) -> keyInput (LineId k) (owner <> "_" <> field) "W-2 withholding") (payroll True)
  held <- interior "L21" "withheld" (foldr (.+.) (dollars 0) boxes)
  -- Schedule 2 lines 16c and 17c are excluded.
  other <- interior "L22" "other" (importForm (lineRef "us_schedule_1" "L15") .+. dollars 0)
  offset <- interior "L24" "offset" (credit .+. dollars 0)
  additional <- partII cap available earned held other offset
  _ <- keyOutput "L28" "actc" "Provisional Form 1040 additional child tax credit" (additional .+. dollars 0)
  outputs ["L27a", "L28"]
