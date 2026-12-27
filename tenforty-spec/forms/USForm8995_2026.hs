-- | Provisional 2026 Form 8995 for active Schedule C businesses only.
-- https://www.irs.gov/pub/irs-dft/f8995--dft.pdf
-- https://www.irs.gov/pub/irs-dft/i8995--dft.pdf
-- https://www.irs.gov/pub/irs-dft/f8995a--dft.pdf Parts II–IV
-- https://www.irs.gov/pub/irs-dft/f8995aa--dft.pdf lines 5–11
module USForm8995_2026 (simpleBusiness) where

import TenForty

simpleBusiness :: Either FormError Form
simpleBusiness = form "us_form_8995" 2026 $ do
  use <- keyInput "Active" "active" "Compute provisional line 13b for active businesses"
  single <- keyInput "One" "one" "One business with zero W-2 wages paid and zero UBIA"
  service <- keyInput "SSTB" "sstb" "Specified service trade or business"
  let zero = dollars 0
      basis owner se = importForm (lineRef "us_schedule_1" owner) .-. importForm (lineRef se "L13")
      limit = byStatusE (fmap dollars (byStatus 201750 403500 201775 201750 201750))
  first <- interior "L1i" "filer" (basis "FirstBusiness" "us_schedule_se")
  second <- interior "L1ii" "spouse" (basis "SecondBusiness" "us_schedule_se_b")
  total <- interior "L2" "total" (first .+. second)
  positive <- interior "L4" "positive" (max0 total)
  component <- interior "L5" "component" (positive .*. rate 0.2)
  -- No non-itemizer charity. The section 68 screen still excludes
  -- affected elections, so line 12e is before any overall reduction.
  before <- interior "L11" "before" (importForm (lineRef "us_1040" "L11a") .-. importForm (lineRef "us_1040" "L12e") .-. importForm (lineRef "us_schedule_1a" "L44"))
  gain <-
    interior "L12" "net_capital_gain" $
      importForm (lineRef "wages" "L3a") .+. max0 (smallerOf (importForm (lineRef "us_schedule_d" "L15")) (importForm (lineRef "us_schedule_d" "L16")))
  taxable <- interior "L13" "taxable" (before `subtractNotBelowZero` gain)
  cap <- interior "L14" "limit" (taxable .*. rate 0.2)
  -- A cent of profit times .9235, a three-place rate and half the tax
  -- leave at most ten places. At the routing cutoffs (<= $403,500)
  -- scaled values fit below 2^53. Far above them only the sign matters.
  let units x = roundE (x .*. rate 1e10)
  excess <- interior "A22" "excess" (before `subtractNotBelowZero` limit)
  spanAmount <- interior "A23" "range" (byStatusE (fmap dollars (byStatus 75000 150000 75000 75000 75000)))
  -- With no business wages or UBIA the entire component is subject
  -- to the phase-in. An SSTB first reduces QBI itself on Schedule A.
  reduction <- interior "A24" "per_dollar" (dollars 1 .*. minE (rate 1) (excess ./. spanAmount))
  let remaining = rate 1 .-. (reduction ./. dollars 1)
  active <- interior "A2" "active" (ifPos service (positive .*. remaining) positive)
  tentative <- interior "A3" "tentative" (active .*. rate 0.2)
  phased <- interior "A26" "phased" (tentative .*. remaining)
  let over = units before `subtractNotBelowZero` units limit
  limited <- interior "L15" "limited" (smallerOf (ifPos over phased component) cap)
  -- Provisional 8995-A lines 40–41. Apply 199A(d)(3) to the amount
  -- tested under 199A(i), including on the declining SSTB boundary.
  -- The phase-in ratio can introduce non-terminating fractions.
  let minimumTest x cutoff = ifGte x cutoff (dollars 400) zero
      ordinaryMinimum = minimumTest (units positive) (units (dollars 1000))
  minimumAmount <- interior "L16" "minimum" (ifPos (ifPos service over zero) (minimumTest active (dollars 1000)) ordinaryMinimum)
  deduction <- interior "L17" "deduction" (greaterOf limited minimumAmount)
  _ <- interior "L18" "loss" (smallerOf total zero)
  _ <- keyOutput "Over" "threshold" "Requires unsupported 8995-A" (ifPos use (ifPos single zero over) zero)
  _ <- keyOutput "Applied" "applied" "Form 1040 line 13b" (ifPos use deduction (importForm (lineRef "se_scope" "Supplied")))
  outputs ["Applied", "Over"]
