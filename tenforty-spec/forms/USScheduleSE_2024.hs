{-# LANGUAGE OverloadedStrings #-}

module USScheduleSE_2024
  ( usScheduleSE_2024,
    usScheduleSESpouse_2024,
  )
where

import Data.Text (Text)
import Tables2024
import TenForty

-- | The filer's Schedule SE. On a joint return where both spouses have
-- self-employment income, each spouse files a separate Schedule SE
-- (i1040sse, "Joint Returns"); the second instance is the spouse's.
usScheduleSE_2024 :: Either FormError Form
usScheduleSE_2024 = scheduleSE "us_schedule_se" browserInput "se-filer-profit" "se-filer-ss-wages" keyInput

-- | The spouse's Schedule SE on a joint return. Its own line 2 profit and
-- its own line 8a covered wages; the return combines the two schedules.
-- Its other input lines (farm profit, benefits, optional method) have no
-- input for the spouse: they are zero.
usScheduleSESpouse_2024 :: Either FormError Form
usScheduleSESpouse_2024 = scheduleSE "us_schedule_se_b" pythonInput "spouse-business-income" "spouse-ss-wages" noSpouseInput

noSpouseInput :: LineId -> Text -> Text -> FormBuilder (Expr Dollars)
noSpouseInput lid name _ = interior lid name (dollars 0)

scheduleSE :: FormId -> [Surface] -> Text -> Text -> (LineId -> Text -> Text -> FormBuilder (Expr Dollars)) -> Either FormError Form
scheduleSE ident surfaces profitConcept wagesConcept otherInput = form ident 2024 $ do
  -- Part I: Self-Employment Tax (Short Schedule SE)
  -- Note: This implements the short form. Long form (Part II) has additional calculations.

  -- Line 1a: Net farm profit or loss from Schedule F
  l1a <- otherInput "L1a" "farm_profit" "Net farm profit or loss from Schedule F, line 34"

  -- Line 1b: Social security retirement/disability benefits (for certain filers)
  l1b <- otherInput "L1b" "ss_benefits_received" "Social security retirement or disability benefits"

  -- Line 2: Net profit or loss from Schedule C
  l2 <- keyInput "L2" "business_profit" "Net profit or loss from Schedule C, line 31"
  bindsConcept surfaces "L2" profitConcept

  -- Line 3: Combine lines 1a, 1b, and 2
  l3 <-
    interior "L3" "net_se_earnings" $
      l1a .+. l1b .+. l2

  -- Line 4a: "If line 3 is more than zero, multiply line 3 by 92.35%
  -- (0.9235). Otherwise, enter amount from line 3."
  l4a <-
    interior "L4a" "adjusted_se_earnings" $
      ifPos l3 (l3 .*. lit seNetEarningsRate2024) l3

  -- Line 4b: If you elected optional methods, enter total from Part II, line 4b
  l4b <- otherInput "L4b" "optional_method" "Optional method SE income from Part II"

  -- Line 4c: Combine lines 4a and 4b, signed. "If less than $400, stop;
  -- you don't owe self-employment tax."
  l4c <-
    interior "L4c" "total_se_earnings" $
      l4a .+. l4b

  -- The line 4c stop rule: under $400 there is no self-employment tax and
  -- no line 6, which is what Form 8959 line 8 reads (IRC 1402(b)(2)). The
  -- tax lines below read this stopped figure, never the signed line 4c.
  l4cTaxable <-
    interior "L4c_taxable" "se_earnings_subject_to_tax" $
      ifGte l4c (lit 400) l4c (dollars 0)

  -- Line 5: Enter total W-2 wages subject to social security tax
  l5 <- keyInput "L5" "w2_ss_wages" "Total W-2 wages subject to social security tax"
  bindsConcept surfaces "L5" wagesConcept

  -- Line 6: Social Security wage base for the year
  l6 <-
    interior "L6" "ss_wage_base" $
      lit ssWageBase2024

  -- Line 7: Subtract line 5 from line 6. If zero or less, enter -0- on line 10.
  l7 <-
    interior "L7" "remaining_wage_base" $
      l6 `subtractNotBelowZero` l5

  -- Line 8a: Enter the smaller of line 4c or line 7
  l8a <-
    interior "L8a" "ss_taxable_se" $
      smallerOf l4cTaxable l7

  -- Line 8b: Multiply line 8a by 12.4% (0.124) - Social Security tax rate
  l8b <-
    interior "L8b" "ss_tax" $
      l8a .*. lit seTaxRate2024

  -- Line 9: Multiply line 4c by 2.9% (0.029) - Medicare tax rate
  l9 <-
    interior "L9" "medicare_tax" $
      l4cTaxable .*. lit seMedicareRate2024

  -- Line 10: Total self-employment tax. Add lines 8b and 9
  l10 <-
    keyOutput "L10" "se_tax" "Self-employment tax" $
      -- No SE tax when net earnings (line 4c, after the 92.35% factor)
      -- are under $400 (IRC 1402(b)(2), Schedule SE line 4c stop rule).
      ifGte l4c (lit 400) (l8b .+. l9) (dollars 0)

  -- Line 11: Deductible part of SE tax. Multiply line 10 by 50%
  _l11 <-
    keyOutput "L11" "se_tax_deduction" "Deductible part of self-employment tax" $
      l10 .*. lit 0.5

  outputs ["L2", "L3", "L4a", "L4c", "L4c_taxable", "L5", "L8a", "L8b", "L9", "L10", "L11"]
