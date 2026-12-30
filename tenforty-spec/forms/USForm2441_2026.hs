-- | 2026 Form 2441, Part II, for an eligible filer with positive AGI.
-- Supply qualified 2026 expenses incurred and paid in 2026, the qualifying
-- person count (at least one) and earned incomes after any elections or deemed earnings.
-- This slice excludes prior-year expenses (line 9b) and Part III benefits.
-- https://www.irs.gov/pub/irs-pdf/f2441.pdf#page=1
module USForm2441_2026 (usForm2441_2026, wageCare) where

import TenForty

-- Instructions p. 5, 2026 Phaseout Schedule. Each "but not over" limit
-- includes the endpoint. Only the second phaseout differs for joint filers.
-- https://www.irs.gov/pub/irs-pdf/i2441.pdf#page=5
careRate :: Expr Dollars -> Expr Rate
careRate agi =
  let first = [15000, 17000 .. 43000]
      second = [75000, 77000 .. 103000]
      cutoff x = byStatusE (fmap dollars (byStatus x (2 * x) x x x))
      limits = map dollars first ++ map cutoff second
      band (upper, pct) = ifGte upper agi (rate (pct / 100))
   in foldr band (rate 0.20) (zip limits [50, 49 .. 21])

usForm2441_2026 :: Either FormError Form
usForm2441_2026 = form "us_form_2441" 2026 $ partII >> outputs ["L11"]

-- Benefits require Part III. Retain both owner inputs as a refusal guard
-- so that an unsupported benefit cannot be treated as an expense.
wageCare :: Either FormError Form
wageCare = form "us_form_2441" 2026 $ do
  partII
  a <- keyInput "Box10A" "primary_benefits" "Primary W-2 box 10"
  b <- keyInput "Box10B" "spouse_benefits" "Spouse W-2 box 10"
  _ <- keyOutput "Benefits" "benefits" "Dependent care benefits" (a .+. b)
  outputs ["L11", "Benefits", "L9c"]

partII :: FormBuilder ()
partII = do
  people <- keyInput "Persons" "qualifying_persons" "Number of qualifying persons"
  expenses <- keyInput "L2d" "qualified_expenses" "Total of line 2, column (d)"
  let cap = ifGte people (dollars 2) (dollars 6000) (dollars 3000)
  l3 <- interior "L3" "limited_expenses" (smallerOf expenses cap)
  l4 <- keyInput "L4" "earned_income" "Filer's earned income"
  spouse <- keyInput "Spouse" "spouse_earned_income" "Spouse's earned income if filing jointly"
  l5 <- interior "L5" "second_income_limit" (byStatusE (byStatus l4 spouse l4 l4 l4))
  l6 <- interior "L6" "credit_base" (max0 (smallerOf l3 (smallerOf l4 l5)))
  l7 <- keyInput "L7" "agi" "Form 1040, line 11a"
  let l8 = careRate l7
  l9a <- interior "L9a" "current_year_credit" (l6 .*. l8)
  l9c <- interior "L9c" "total_credit" l9a -- No line 9b expenses in this slice.

  -- Credit Limit Worksheet, lines 1–3. A stop leaves no available credit.
  tax <- keyInput "Tax18" "tax_before_credits" "Form 1040, line 18"
  foreignTax <- keyInput "S3L1" "foreign_tax_credit" "Schedule 3, line 1"
  adjustment <- keyInput "S3L6l" "form_8978_credit" "Schedule 3, line 6l"
  l10 <- interior "L10" "tax_limit" (tax `subtractNotBelowZero` (foreignTax .+. adjustment))
  _ <- keyOutput "L11" "dependent_care_credit" "Credit for Schedule 3, line 2" (smallerOf l9c l10)
  pure ()
