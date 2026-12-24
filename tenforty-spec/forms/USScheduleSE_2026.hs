-- | 2026 Schedule SE, Part I, regular method for one nonfarm earner.
-- Supply that person's line 2 profit or loss and line 8a covered wages
-- and tips. No farm or church employee income, optional methods, or
-- additional amounts from Forms 4137 and 8919. See ScheduleSE2026Spec.
module USScheduleSE_2026 (usScheduleSE_2026, scheduleSEFor, wageBase, earningsFloor) where

import TenForty

wageBase, earningsFloor :: Integer
wageBase = 184500
earningsFloor = 400

usScheduleSE_2026 :: Either FormError Form
usScheduleSE_2026 = scheduleSEFor "us_schedule_se"

scheduleSEFor :: FormId -> Either FormError Form
scheduleSEFor ident = form ident 2026 $ do
  profit <- keyInput "L2" "business_profit" "Net nonfarm profit or loss"
  wages <- keyInput "L8a" "w2_ss_wages" "This earner's Social Security wages and tips"

  -- Line 3 equals line 2 and line 4c equals line 4a in this scope.
  adjusted <-
    interior "L4a" "adjusted_se_earnings" $
      ifPos profit (profit .*. lit 0.9235) profit
  earnings <-
    keyOutput "L6" "se_earnings_subject_to_tax" "Earnings after the line 4c stop rule" $
      ifGte adjusted (dollars (fromIntegral earningsFloor)) adjusted (dollars 0)

  remaining <-
    interior "L9" "remaining_wage_base" $
      dollars (fromIntegral wageBase) `subtractNotBelowZero` wages
  socialSecurity <-
    interior "L10" "ss_tax" $
      smallerOf earnings remaining .*. lit 0.124
  medicare <-
    interior "L11" "medicare_tax" $
      earnings .*. lit 0.029
  tax <-
    keyOutput "L12" "se_tax" "Self-employment tax" $
      socialSecurity .+. medicare
  _ <-
    keyOutput "L13" "se_tax_deduction" "Deductible half of self-employment tax" $
      tax .*. lit 0.5
  outputs ["L6", "L12", "L13"]
