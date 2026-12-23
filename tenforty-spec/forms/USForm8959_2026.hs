-- | 2026 Form 8959, Parts I–IV. The two Schedule 2 amounts are separate
-- starting in 2026. Part V withholding reconciliation is excluded.
-- https://www.irs.gov/pub/irs-pdf/f8959.pdf p. 1, lines 1–18
-- https://www.irs.gov/pub/irs-pdf/i8959.pdf pp. 1, 4 (Oct 30, 2026)
module USForm8959_2026 (usForm8959_2026) where

import TenForty

usForm8959_2026 :: Either FormError Form
usForm8959_2026 = form "us_form_8959" 2026 $ do
  let threshold = byStatusE (fmap lit (byStatus 200000 250000 125000 200000 200000))
  l1 <- keyInput "L1" "medicare_wages" "Medicare wages and tips from Form W-2, box 5"
  l2 <- keyInput "L2" "unreported_tips" "Unreported tips from Form 4137, line 6"
  l3 <- keyInput "L3" "wages_8919" "Wages from Form 8919, line 6"
  l4 <- interior "L4" "total_medicare_wages" $ l1 .+. l2 .+. l3
  l5 <- interior "L5" "threshold" threshold
  l6 <- interior "L6" "excess_wages" $ l4 `subtractNotBelowZero` l5
  l7 <- keyOutput "L7" "additional_medicare_wages" "Additional Medicare Tax on Medicare wages" $ l6 .*. lit 0.009

  l8 <- keyInput "L8" "rrta_compensation" "RRTA compensation and tips from Form W-2, box 14a, and Form CT-2, line 2"
  l9 <- interior "L9" "threshold_rrta" threshold
  l10 <- interior "L10" "excess_rrta" $ l8 `subtractNotBelowZero` l9
  l11 <- keyOutput "L11" "additional_medicare_rrta" "Additional Medicare Tax on RRTA compensation" $ l10 .*. lit 0.009
  _ <- keyOutput "L12" "additional_medicare_wages_rrta" "Tax on Medicare wages and RRTA compensation for Schedule 2, line 17b" $ l7 .+. l11

  se <- keyInput "SE6" "schedule_se_income" "Schedule SE, Part I, line 6 (exclude losses before combining schedules)"
  l13 <- interior "L13" "se_income" $ max0 se
  l14 <- interior "L14" "threshold_se" threshold
  l15 <- interior "L15" "wages_for_se_calc" l4
  l16 <- interior "L16" "remaining_threshold" $ l14 `subtractNotBelowZero` l15
  l17 <- interior "L17" "se_subject_to_tax" $ l13 `subtractNotBelowZero` l16
  _ <- keyOutput "L18" "additional_medicare_se" "Tax on self-employment income for Schedule 2, line 11" $ l17 .*. lit 0.009
  outputs ["L4", "L7", "L11", "L12", "L18"]
