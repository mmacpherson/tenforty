-- | 2026 Form 8889, Parts I and II. One owner under 55 with the same
-- eligible coverage all year, no separate spouse HSA, no carryovers.
-- Supply the amounts after applying the line-specific exclusions.
-- A positive excepted amount represents a checked line 17a. It is the
-- portion of line 16 covered by the exception, not a checkbox value.
-- https://www.irs.gov/pub/irs-pdf/f8889.pdf (p. 1)
-- https://www.irs.gov/pub/irs-pdf/i8889.pdf (lines 9, 13 and 14–17)
module USForm8889_2026 (usForm8889_2026) where

import TenForty

usForm8889_2026 :: Either FormError Form
usForm8889_2026 = form "us_form_8889" 2026 $ do
  family <- keyInput "L1" "family_coverage" "1 for family coverage, 0 for self-only"
  personal <- keyInput "L2" "personal_contributions" "Personal contributions excluding employer and cafeteria plan amounts"
  l3 <- interior "L3" "coverage_limit" (ifPos family (dollars 8750) (dollars 4400))
  msa <- keyInput "L4" "archer_msa" "Applicable Archer MSA contributions"
  l5 <- interior "L5" "adjusted_limit" (l3 `subtractNotBelowZero` msa)
  -- Line 6 takes the full limit and line 7 is zero in this scope.
  let l8 = l5
  employer <- keyInput "L9" "employer_contributions" "Employer contributions including cafeteria plan contributions"
  funding <- keyInput "L10" "qualified_funding" "Qualified HSA funding distributions"
  l11 <- interior "L11" "other_funding" (employer .+. funding)
  l12 <- interior "L12" "remaining_limit" (l8 `subtractNotBelowZero` l11)
  _ <- keyOutput "L13" "hsa_deduction" "HSA deduction for Schedule 1 line 13" (smallerOf personal l12)

  total <- keyInput "L14a" "total_distributions" "Distributions from all HSAs"
  excluded <- keyInput "L14b" "excluded_distributions" "Rollovers and timely withdrawn excess contributions and earnings included in line 14a"
  l14c <- interior "L14c" "net_distributions" (total .-. excluded)
  medical <- keyInput "L15" "qualified_expenses" "Distributions for qualified medical expenses"
  l16 <- keyOutput "L16" "taxable_distributions" "Income for Schedule 1 line 8f" (l14c `subtractNotBelowZero` medical)
  excepted <- keyInput "Excepted" "excepted_distributions" "Portion of line 16 exempt from the additional tax"
  _ <- keyOutput "L17b" "additional_tax" "Additional tax for Schedule 2 line 13c" ((l16 `subtractNotBelowZero` excepted) .*. rate 0.20)
  outputs ["L13", "L16", "L17b"]
