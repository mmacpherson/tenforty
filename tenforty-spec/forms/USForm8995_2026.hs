-- | Provisional 2026 Form 8995 for active Schedule C businesses only.
-- https://www.irs.gov/pub/irs-dft/f8995--dft.pdf
-- https://www.irs.gov/pub/irs-dft/i8995--dft.pdf
module USForm8995_2026 (simpleBusiness) where

import TenForty

simpleBusiness :: Either FormError Form
simpleBusiness = form "us_form_8995" 2026 $ do
  use <- keyInput "Active" "active" "Compute provisional line 13b for active businesses"
  let zero = dollars 0
      basis owner se = importForm (lineRef "us_schedule_1" owner) .-. importForm (lineRef se "L13")
      limit = byStatusE (fmap dollars (byStatus 201750 403500 201775 201750 201750))
  first <- interior "L1i" "filer" (basis "FirstBusiness" "us_schedule_se")
  second <- interior "L1ii" "spouse" (basis "SecondBusiness" "us_schedule_se_b")
  total <- interior "L2" "total" (first .+. second)
  positive <- interior "L4" "positive" (max0 total)
  component <- interior "L5" "component" (positive .*. rate 0.2)
  before <- interior "L11" "before" (importForm (lineRef "us_1040" "L11a") .-. importForm (lineRef "us_1040" "L12e"))
  taxable <- interior "L13" "taxable" (max0 before)
  cap <- interior "L14" "limit" (taxable .*. rate 0.2)
  limited <- interior "L15" "limited" (smallerOf component cap)
  -- Per-owner cents times .9235, a three-place rate and half the tax
  -- give at most ten places. Recover them before testing equality.
  let units x = roundE (x .*. rate 1e10)
  minimumAmount <- interior "L16" "minimum" (ifGte (units total) (units (dollars 1000)) (dollars 400) zero)
  deduction <- interior "L17" "deduction" (greaterOf limited minimumAmount)
  _ <- interior "L18" "loss" (smallerOf total zero)
  _ <- keyOutput "Over" "threshold" "Requires 8995-A" (ifPos use (units before `subtractNotBelowZero` units limit) zero)
  _ <- keyOutput "Applied" "applied" "Form 1040 line 13b" (ifPos use deduction (importForm (lineRef "se_scope" "Supplied")))
  outputs ["Applied", "Over"]
