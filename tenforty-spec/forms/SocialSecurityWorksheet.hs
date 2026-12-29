{-# LANGUAGE OverloadedStrings #-}

-- | The Social Security Benefits Worksheet—Lines 6a and 6b (Form 1040
-- instructions, 2024 and 2025 p.32; the same text both years except that
-- 2025's line 3 cites line 7a for line 7).
--
-- Every line keeps its exact amount: the worksheet prints no rounding step.
-- A married-filing-separately filer who lived with the spouse at any time in
-- the year skips lines 8 through 15 and enters 85% of line 7 on line 16 (a
-- base amount of zero, Pub. 915 p.3).
module SocialSecurityWorksheet
  ( SocialSecurityLines (..),
    socialSecurityWorksheet,
  )
where

import TenForty

-- | The amounts the worksheet reads from the return.
data SocialSecurityLines = SocialSecurityLines
  { -- | Line 1: box 5 of all Forms SSA-1099 and RRB-1099 (Form 1040 line 6a).
    ssBenefits :: Expr Dollars,
    -- | Line 3: Form 1040 lines 1z, 2b, 3b, 4b, 5b, 7 and 8.
    ssOtherIncome :: Expr Dollars,
    -- | Line 4: Form 1040 line 2a, tax-exempt interest.
    ssTaxExemptInterest :: Expr Dollars,
    -- | Line 6: Schedule 1 lines 11 through 20, 23 and 25.
    ssAdjustments :: Expr Dollars,
    -- | Positive when a married-filing-separately filer lived with the
    -- spouse at any time in the year; read on that status only.
    ssLivedWithSpouse :: Expr Dollars
  }

-- | Lines 1-18 as interior lines named SSWS_L1 .. SSWS_L18; returns line 18,
-- the taxable benefits for Form 1040 line 6b, or 0 without benefits: the
-- instructions use the worksheet only for a filer with line 6a benefits, and
-- the selection keeps a return without them from evaluating it at all.
socialSecurityWorksheet :: SocialSecurityLines -> FormBuilder (Expr Dollars)
socialSecurityWorksheet ss = do
  l1 <- interior "SSWS_L1" "ssws_benefits" (ssBenefits ss)
  l2 <- interior "SSWS_L2" "ssws_half_benefits" (l1 .*. rate 0.5)
  l3 <- interior "SSWS_L3" "ssws_other_income" (ssOtherIncome ss)
  l4 <- interior "SSWS_L4" "ssws_tax_exempt_interest" (ssTaxExemptInterest ss)
  l5 <- interior "SSWS_L5" "ssws_combined_income" (sumOf [l2, l3, l4])
  l6 <- interior "SSWS_L6" "ssws_adjustments" (ssAdjustments ss)
  -- Line 7: "Is the amount on line 6 less than the amount on line 5?" No:
  -- none of the benefits are taxable.
  l7 <- interior "SSWS_L7" "ssws_provisional_income" (l5 `subtractNotBelowZero` l6)
  livedWith <-
    interior "SSWS_LivedWithSpouse" "ssws_mfs_lived_with_spouse" $
      byStatusE
        ( byStatus
            (dollars 0)
            (dollars 0)
            (ifPos (ssLivedWithSpouse ss) (dollars 1) (dollars 0))
            (dollars 0)
            (dollars 0)
        )
  -- Line 8: the base amount.
  l8 <-
    interior "SSWS_L8" "ssws_base_amount" $
      byStatusE (byStatus (dollars 25000) (dollars 32000) (dollars 25000) (dollars 25000) (dollars 25000))
  -- Line 9: "Is the amount on line 8 less than the amount on line 7?" No:
  -- none of the benefits are taxable.
  l9 <- interior "SSWS_L9" "ssws_over_base" (l7 `subtractNotBelowZero` l8)
  l10 <-
    interior "SSWS_L10" "ssws_second_tier" $
      byStatusE (byStatus (dollars 9000) (dollars 12000) (dollars 9000) (dollars 9000) (dollars 9000))
  l11 <- interior "SSWS_L11" "ssws_over_second_tier" (l9 `subtractNotBelowZero` l10)
  l12 <- interior "SSWS_L12" "ssws_first_tier" (smallerOf l9 l10)
  l13 <- interior "SSWS_L13" "ssws_half_first_tier" (l12 .*. rate 0.5)
  l14 <- interior "SSWS_L14" "ssws_first_tier_taxable" (smallerOf l2 l13)
  l15 <- interior "SSWS_L15" "ssws_second_tier_taxable" (l11 .*. rate 0.85)
  l16 <-
    interior "SSWS_L16" "ssws_taxable_before_cap" $
      ifPos livedWith (l7 .*. rate 0.85) (l14 .+. l15)
  l17 <- interior "SSWS_L17" "ssws_benefit_cap" (l1 .*. rate 0.85)
  l18 <- interior "SSWS_L18" "ssws_taxable_benefits" (smallerOf l16 l17)
  pure (ifPos l1 l18 (dollars 0))
