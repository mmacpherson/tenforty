-- | Age route, boxes 1, 3, 7 and 8. Social Security is the only exclusion.
-- https://www.irs.gov/pub/irs-pdf/f1040sr.pdf p.2
-- https://www.irs.gov/pub/irs-pdf/i1040sr.pdf Credit Limit Worksheet
module USScheduleR_2026 (ageCredit) where

import TenForty

ageCredit :: Either FormError Form
ageCredit = form "us_schedule_r" 2026 $ do
  apart <- keyInput "Apart" "apart" "Separate filer lived apart from spouse throughout the year"
  let age key = importForm (lineRef "us_schedule_1a" key)
      filer = age "Filer65"
      spouse = age "Spouse65"
      both = ifPos filer spouse (dollars 0)
      joint = ifPos both (dollars 7500) (dollars 5000)
      eligible = byStatusE (byStatus filer (filer .+. spouse) (ifPos apart filer (dollars 0)) filer filer)
      initial = byStatusE (byStatus (dollars 5000) joint (dollars 3750) (dollars 5000) (dollars 5000))
  amount <- interior "L10" "initial" (ifPos eligible initial (dollars 0))
  threshold <- interior "L15" "threshold" (byStatusE (fmap dollars (byStatus 7500 10000 5000 7500 7500)))
  excess <- interior "L16" "excess" (importForm (lineRef "us_1040" "L11a") `subtractNotBelowZero` threshold)
  half <- interior "L17" "half" (excess .*. rate 0.5)
  untaxed <- interior "L13a" "untaxed" (importForm (lineRef "wages" "Untaxed") .+. dollars 0)
  reduction <- interior "L18" "reduction" (untaxed .+. half)
  balance <- interior "L19" "balance" (amount .-. reduction)
  credit <- interior "L20" "credit" (max0 balance .*. rate 0.15)
  -- Schedule 3 lines 1 and 6l are excluded. Line 2 has priority.
  available <- interior "L21" "limit" (importForm (lineRef "us_1040" "L18") `subtractNotBelowZero` importForm (lineRef "us_schedule_3" "L2"))
  _ <- keyOutput "L22" "allowed" "Credit for the elderly" (smallerOf credit available)
  outputs ["Apart", "L22"]
