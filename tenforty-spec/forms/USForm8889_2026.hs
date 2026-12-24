-- | 2026 Form 8889, Parts I and II. One owner under 55 with the same
-- eligible coverage all year, no separate spouse HSA, no carryovers.
-- Supply the amounts after applying the line-specific exclusions.
-- A positive excepted amount represents a checked line 17a. It is the
-- portion of line 16 covered by the exception, not a checkbox value.
-- https://www.irs.gov/pub/irs-pdf/f8889.pdf (p. 1)
-- https://www.irs.gov/pub/irs-pdf/i8889.pdf (lines 9, 13 and 14–17)
module USForm8889_2026 (usForm8889_2026, wageHSA) where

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

-- | Two copies of Part I, using the full-year chart in the 2026
-- instructions pp. 4–8. A joint return can have just a primary HSA.
-- Age is measured at year end. Box 12 code W already excludes cafeteria
-- amounts from wages. No distributions, Archer MSA or qualified funding.
-- https://www.irs.gov/pub/irs-pdf/i8889.pdf
wageHSA :: Either FormError Form
wageHSA = form "us_form_8889" 2026 $ do
  familyA <- keyInput "FamilyA" "family_a" "Primary family coverage flag"
  familyB <- keyInput "FamilyB" "family_b" "Spouse family coverage flag"
  both <- keyInput "Both" "two_hsas" "Both spouses have HSAs"
  share <- keyInput "Share" "primary_allocation" "Primary share if dividing the family limit, otherwise zero"
  let z = dollars 0
      one = dollars 1
      joint x = byStatusE (byStatus z x z z z)
      family = ifPos (familyA .+. familyB) one z
      split = ifPos both family z
      familyLimit = dollars 8750
      cents x = roundE (x .*. rate 100) .*. rate 0.01
      invalidFlag x = ifPos x (ifPos (x .-. one) one (one .-. x)) z
      owner suffix active allocation = do
        let lid n = LineId ("L" <> n <> suffix)
            ownerLine n name x = interior (lid n) (name <> suffix) (ifPos active x z)
        older <- keyInput (LineId ("Older" <> suffix)) ("age55" <> suffix) "Age 55 or older"
        personal <- keyInput (lid "2") ("direct" <> suffix) "Direct contributions"
        employer <- keyInput (lid "9") ("employer" <> suffix) "Box 12 code W"
        let extra = ifPos older (dollars 1000) z
            catchUp = joint (ifPos family extra z)
        l3 <- ownerLine "3" "limit" (ifPos family familyLimit (dollars 4400) .+. extra .-. catchUp)
        l5 <- ownerLine "5" "after_msa" l3
        l6 <- ownerLine "6" "allocation" (ifPos split allocation l5)
        l7 <- ownerLine "7" "catch_up" catchUp
        l8 <- ownerLine "8" "available" (l6 .+. l7)
        l11 <- ownerLine "11" "funding" employer
        l12 <- ownerLine "12" "remaining" (cents (l8 `subtractNotBelowZero` l11))
        l13 <- ownerLine "13" "deduction" (smallerOf personal l12)
        let excess = sumOf [cents (employer `subtractNotBelowZero` l8), cents (personal `subtractNotBelowZero` l12)]
        pure (l13, excess, invalidFlag older, older)
  (a, ea, fa, _) <- owner "A" one share
  (b, eb, fb, olderB) <- owner "B" both (cents (familyLimit .-. share))
  -- Whole-cent amounts only. Remove binary noise before testing excess
  -- and before subtracting the combined deduction from gross income.
  _ <- keyOutput "Deduction" "combined" "Combined line 13" (cents (a .+. b))
  _ <-
    keyOutput "Invalid" "facts" "Invalid flag or allocation" $
      sumOf [fa, fb, invalidFlag both, invalidFlag familyA, invalidFlag familyB, ifPos both z (familyB .+. olderB), ifPos split (share `subtractNotBelowZero` familyLimit) share]
  _ <- keyOutput "Excess" "unmodeled" "Excess requiring employer reconciliation or Form 5329" (ea .+. eb)
  outputs ["Deduction", "Invalid", "Excess"]
