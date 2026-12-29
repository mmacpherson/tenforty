-- | Provisional 2026 Forms 8995 and 8995-A for active Schedule C businesses only.
-- https://www.irs.gov/pub/irs-dft/f8995--dft.pdf
-- https://www.irs.gov/pub/irs-dft/i8995--dft.pdf
-- https://www.irs.gov/pub/irs-dft/f8995a--dft.pdf Parts II–IV
-- https://www.irs.gov/pub/irs-dft/f8995aa--dft.pdf lines 5–11
module USForm8995_2026 (simpleBusiness) where

import TenForty

simpleBusiness :: Either FormError Form
simpleBusiness = form "us_form_8995" 2026 $ do
  use <- keyInput "Active" "active" "Compute provisional line 13b for active businesses"
  single <- keyInput "One" "one" "One business"
  service <- keyInput "SSTB" "sstb" "Specified service trade or business"
  paid <- keyInput "Paid" "business_wages" "Business W-2 wages already reflected in profit"
  property <- keyInput "UBIA" "qualified_property" "Unadjusted basis immediately after acquisition"
  let zero = dollars 0
      basis owner se = importForm (lineRef "us_schedule_1" owner) .-. importForm (lineRef se "L13")
  limit <- interior "A21" "threshold" $ byStatusE (fmap dollars (byStatus 201750 403500 201775 201750 201750))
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
  excess <- interior "A22" "excess" (before `subtractNotBelowZero` limit)
  spanAmount <- interior "A23" "range" (byStatusE (fmap dollars (byStatus 75000 150000 75000 75000 75000)))
  -- Schedule A lines 9–13 scale all three SSTB inputs before Part II.
  reduction <- interior "A24" "per_dollar" (dollars 1 .*. minE (rate 1) (excess ./. spanAmount))
  applicable <- interior "SA10" "applicable" (dollars 1 .-. reduction)
  let adjust x = ifPos service (x .*. (applicable ./. dollars 1)) x
      -- Schedule C (8995-A): a loss business contributes no wages or UBIA.
      qualifying x = ifPos positive (adjust x) zero
  active <- interior "A2" "active" (adjust positive)
  tentative <- interior "A3" "tentative" (active .*. rate 0.2)
  wages <- interior "A4" "wages" (qualifying paid)
  half <- interior "A5" "half" (wages .*. rate 0.5)
  quarter <- interior "A6" "quarter" (wages .*. rate 0.25)
  basisAmount <- interior "A7" "property" (qualifying property)
  propertyLimit <- interior "A8" "property_limit" (basisAmount .*. rate 0.025)
  combined <- interior "A9" "combined" (quarter .+. propertyLimit)
  wageLimit <- interior "A10" "limit" (greaterOf half combined)
  constrained <- interior "A11" "constrained" (smallerOf tentative wageLimit)
  -- Part III phases in only the amount over the wage and property limit.
  difference <- interior "A19" "difference" (tentative `subtractNotBelowZero` wageLimit)
  phasedReduction <- interior "A25" "reduction" (difference .*. (reduction ./. dollars 1))
  phased <- interior "A26" "phased" (tentative .-. phasedReduction)
  partIII <- interior "PartIII" "required" (ifPos excess (ifGte spanAmount excess (ifPos difference (dollars 1) zero) zero) zero)
  transfer <- interior "A12" "transfer" (ifPos partIII phased zero)
  allowed <- interior "A13" "allowed" (greaterOf constrained transfer)
  limited <- interior "L15" "limited" (smallerOf (ifPos excess allowed component) cap)
  -- Provisional 8995-A lines 40–41. Apply 199A(d)(3) to the amount
  -- tested under 199A(i), including on the declining SSTB boundary.
  -- The phase-in ratio can introduce non-terminating fractions.
  minimumAmount <- interior "L16" "minimum" (ifGte active (dollars 1000) (dollars 400) zero)
  deduction <- interior "L17" "deduction" (greaterOf limited minimumAmount)
  _ <- interior "L18" "loss" (smallerOf total zero)
  _ <- keyOutput "Over" "threshold" "Requires unsupported 8995-A" (ifPos use (ifPos single zero excess) zero)
  _ <- keyOutput "Applied" "applied" "Form 1040 line 13b" (ifPos use deduction (importForm (lineRef "se_scope" "Supplied")))
  outputs ["Applied", "Over"]
