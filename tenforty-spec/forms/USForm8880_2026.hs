-- | 2026 Form 8880, credit for qualified retirement savings contributions.
-- Supply qualifying contributions for eligible people only, the applicable
-- AGI after any line 8 adjustments, and distributions after exclusions.
-- https://www.irs.gov/pub/irs-pdf/f8880.pdf pp. 1–2, retrieved 2026-12-24 UTC.
module USForm8880_2026 (usForm8880_2026, wageForm8880) where

import TenForty

-- Line 9. The upper AGI bound for each rate is inclusive. A qualifying
-- surviving spouse uses the same column as a single filer.
saverRate :: Expr Dollars -> Expr Rate
saverRate agi =
  let limit single joint headOfHousehold =
        byStatusE (fmap dollars (byStatus single joint single headOfHousehold single))
   in ifGte (limit 24250 48500 36375) agi (rate 0.5) $
        ifGte (limit 26250 52500 39375) agi (rate 0.2) $
          ifGte (limit 40250 80500 60375) agi (rate 0.1) (rate 0)

usForm8880_2026 :: Either FormError Form
usForm8880_2026 = saverForm id

-- Wage admission requires whole cents. Remove binary subtraction noise
-- before the line 7 stop test (e.g. 0.10 + 0.20 minus 0.30).
-- Line 10, including fractions of a cent, remains unrounded.
wageForm8880 :: Either FormError Form
wageForm8880 = saverForm (\net -> roundE (net .*. rate 100) .*. rate 0.01)

saverForm :: (Expr Dollars -> Expr Dollars) -> Either FormError Form
saverForm normalize = form "us_form_8880" 2026 $ do
  let jointOnly amount = byStatusE (byStatus zero amount zero zero zero)
      zero = dollars 0
  l1a <- keyInput "L1a" "ira_able" "Filer's qualifying IRA and ABLE contributions"
  l1b <- keyInput "L1b" "spouse_ira_able" "Spouse's qualifying IRA and ABLE contributions"
  l2a <- keyInput "L2a" "plan" "Filer's qualifying deferrals and plan contributions"
  l2b <- keyInput "L2b" "spouse_plan" "Spouse's qualifying deferrals and plan contributions"
  l3a <- interior "L3a" "contributions" (l1a .+. l2a)
  l3b <- interior "L3b" "spouse_contributions" (jointOnly (l1b .+. l2b))

  -- Instructions p. 2, line 4. Include a distribution in both columns
  -- only if the couple also filed jointly for the year of receipt.
  shared <- keyInput "Shared" "joint_distributions" "Distributions that count against both spouses"
  onlyA <- keyInput "OnlyA" "filer_distributions" "Distributions that count only against the filer"
  onlyB <- keyInput "OnlyB" "spouse_distributions" "Distributions that count only against the spouse"
  l4a <- interior "L4a" "distributions_a" (onlyA .+. jointOnly shared)
  l4b <- interior "L4b" "distributions_b" (jointOnly (onlyB .+. shared))
  l5a <- interior "L5a" "net_contributions" (normalize (l3a `subtractNotBelowZero` l4a))
  l5b <- interior "L5b" "spouse_net_contributions" (normalize (l3b `subtractNotBelowZero` l4b))
  l6a <- interior "L6a" "limited_contributions" (smallerOf l5a (dollars 2000))
  l6b <- interior "L6b" "spouse_limited_contributions" (smallerOf l5b (dollars 2000))
  l7 <- interior "L7" "credit_base" (l6a .+. l6b)
  l8 <- keyInput "L8" "agi" "Form 1040 line 11a with any required adjustments"
  -- A named dollar line holds the credit per dollar for the line 9 stop.
  l9 <- interior "L9" "per_dollar" (dollars 1 .*. saverRate l8)
  l10 <- interior "L10" "tentative_credit" (l7 .*. (l9 ./. dollars 1))

  -- Credit Limit Worksheet, p. 2. A stop leaves zero available credit.
  tax <- keyInput "Tax18" "tax_before_credits" "Form 1040 line 18"
  s1 <- keyInput "S1" "foreign_tax_credit" "Schedule 3 line 1"
  s2 <- keyInput "S2" "dependent_care_credit" "Schedule 3 line 2"
  s3 <- keyInput "S3" "education_credit" "Schedule 3 line 3"
  s6d <- keyInput "S6d" "elderly_disabled_credit" "Schedule 3 line 6d"
  s6l <- keyInput "S6l" "form_8978_credit" "Schedule 3 line 6l"
  l11 <- interior "L11" "tax_limit" (tax `subtractNotBelowZero` sumOf [s1, s2, s3, s6d, s6l])
  _ <- keyOutput "L12" "savers_credit" "Credit for Schedule 3 line 4" (smallerOf l10 l11)
  outputs ["L12"]
