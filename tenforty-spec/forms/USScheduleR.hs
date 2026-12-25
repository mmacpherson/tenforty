{-# LANGUAGE OverloadedStrings #-}

-- | Schedule R (Form 1040), Credit for the Elderly or the Disabled, Part III,
-- for 2024 and 2025 (the two years' forms are line-for-line the same; line
-- 14 cites Form 1040 line 11 in 2024 and line 11a in 2025).
--
-- Only the age route is computed, from the Form 1040 age boxes:
--
-- * box 1: single, head of household or qualifying surviving spouse, 65 or
--   older ($5,000 on line 10, $7,500 on line 15);
-- * box 3: married filing jointly, both spouses 65 or older ($7,500,
--   $10,000);
-- * box 7: married filing jointly, one spouse 65 or older and the other
--   under 65 and not retired on permanent and total disability ($5,000,
--   $10,000);
-- * box 8: married filing separately, 65 or older, and lived apart from the
--   spouse all year ($3,750, $5,000). A separate filer who lived with the
--   spouse at any time in the year cannot take the credit.
--
-- The disability boxes (2, 4, 5, 6 and 9) and line 11 are not computed: no
-- input says a filer under 65 retired on permanent and total disability.
-- Line 13b (nontaxable veterans' and other non-Code federal pensions) has
-- no public input and is zero unless the graph's own input line is set; it
-- can only lower the credit. Every line keeps its
-- exact amount (Schedule R prints no rounding step).
module USScheduleR
  ( usScheduleR,
  )
where

import FormRefs
import TenForty

usScheduleR :: Int -> Either FormError Form
usScheduleR year = form "us_schedule_r" year $ do
  let filer65 = importForm us1040Filer65
      spouse65 = importForm us1040Spouse65
      livedWithSpouse = importForm us1040LivedWithSpouse
      single = ifPos filer65 (dollars 5000) (dollars 0)
      joint =
        ifPos
          filer65
          (ifPos spouse65 (dollars 7500) (dollars 5000))
          (ifPos spouse65 (dollars 5000) (dollars 0))
      separate = ifPos filer65 (ifPos livedWithSpouse (dollars 0) (dollars 3750)) (dollars 0)

  -- Line 10: the initial amount for the box checked in Part I.
  l10 <- interior "L10" "initial_amount" $ byStatusE (byStatus single joint separate single single)
  -- Line 12: line 10, since line 11 (taxable disability income) is
  -- completed only for the disability boxes, which are not computed.
  l12 <- interior "L12" "initial_amount_limited" l10

  -- Line 13a: nontaxable Social Security, "generally the difference between
  -- the amounts entered on Form 1040 or 1040-SR, line 6a and line 6b".
  l13a <-
    interior "L13a" "nontaxable_social_security" $
      importForm us1040L6a `subtractNotBelowZero` importForm us1040L6b
  -- Line 13b: nontaxable veterans' pensions and other pensions, annuities
  -- or disability benefits excluded under a law other than the Internal
  -- Revenue Code. No input carries them, so the line is 0; leaving out a
  -- qualifying amount overstates the credit.
  l13b <- interior "L13b" "nontaxable_pensions" (dollars 0)
  l13c <- interior "L13c" "nontaxable_total" (l13a .+. l13b)

  l14 <- interior "L14" "agi" $ importForm us1040L11
  l15 <-
    interior "L15" "agi_threshold" $
      byStatusE (byStatus (dollars 7500) (dollars 10000) (dollars 5000) (dollars 7500) (dollars 7500))
  -- Line 16: "If zero or less, enter -0-".
  l16 <- interior "L16" "agi_excess" (l14 `subtractNotBelowZero` l15)
  l17 <- interior "L17" "half_agi_excess" (l16 .*. rate 0.5)
  l18 <- interior "L18" "reductions" (l13c .+. l17)
  -- Line 19: "If zero or less, stop; you can't take the credit."
  l19 <- interior "L19" "reduced_amount" (l12 .-. l18)
  l20 <- interior "L20" "tentative_credit" (ifPos l19 (l19 .*. rate 0.15) (dollars 0))

  -- Credit Limit Worksheet: line 1 is Form 1040 line 18; line 2 is Schedule 3
  -- lines 1, 2 and 6l (6l has no input, so it is zero).
  clw1 <- interior "CLW_L1" "clw_tax" $ importForm us1040L18
  clw2 <-
    interior "CLW_L2" "clw_prior_credits" $
      importForm usSchedule3L1 .+. importForm usSchedule3L2
  l21 <- interior "L21" "credit_limit" (clw1 `subtractNotBelowZero` clw2)

  _l22 <-
    keyOutput "L22" "elderly_disabled_credit" "Credit for the elderly or the disabled (to Schedule 3, line 6d)" $
      smallerOf l20 l21

  outputs ["L10", "L13a", "L14", "L19", "L20", "L21", "L22"]
