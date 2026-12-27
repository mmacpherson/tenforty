-- | Schedule 8812 Part I only. The caller establishes dependent eligibility. Worksheet A remains provisional pending the final
-- instructions. This never computes ACTC or any payment or refund.
-- https://www.irs.gov/pub/irs-pdf/f1040s8.pdf (2026, p. 1)
module USForm8812_2026 (partI, wageCredits) where

import TenForty

partI :: FormBuilder (Expr Dollars, Expr Dollars)
partI = withLimit id

withLimit :: (Expr Dollars -> Expr Dollars) -> FormBuilder (Expr Dollars, Expr Dollars)
withLimit choose = do
  agi <- keyInput "L1" "agi" "Form 1040 line 11b"
  -- No excluded Puerto Rico income, Form 2555 or Form 4563.
  let zero = dollars 0
  adjustments <- interior "L2d" "exclusions" zero
  modified <- interior "L3" "modified" (agi .+. adjustments)
  children <- keyInput "L4" "children" "Eligible children under 17 with required SSNs"
  ctc <- interior "L5" "child_credit" (children .*. rate 2200)
  others <- keyInput "L6" "others" "Eligible other dependents not on line 4"
  odc <- interior "L7" "other_credit" (others .*. rate 500)
  total <- interior "L8" "combined" (ctc .+. odc)
  threshold <- interior "L9" "threshold" (byStatusE (fmap dollars (byStatus 200000 400000 200000 200000 200000)))
  let excess = modified `subtractNotBelowZero` threshold
      full = floorE (dollars 1 .*. (excess ./. dollars 1000)) .*. rate 1000
  rounded <- interior "L10" "excess" (full .+. ifPos (excess .-. full) (dollars 1000) zero)
  reduction <- interior "L11" "reduction" (rounded .*. rate 0.05)
  remaining <- interior "L12" "remaining" (total `subtractNotBelowZero` reduction)
  supplied <- keyInput "L13" "supplied_limit" "Provisional Credit Limit Worksheet A result"
  limit <- interior "Limit" "worksheet_a" (choose supplied)
  -- At the line 12 stop only the zero carry to Form 1040 is meaningful.
  _ <- keyOutput "L14" "credit" "Form 1040 line 19" (smallerOf remaining limit)
  pure (children .+. others, limit)

wageCredits :: Either FormError Form
wageCredits = form "us_form_8812" 2026 $ do
  -- In the no-other-credit slice we accept a supplied limit only when
  -- it equals line 18. Cent wages times two-decimal rates can have four
  -- decimal places. Recover that exact decimal before comparing the input.
  tax <- keyInput "Tax18" "before_credits" "Form 1040 line 18"
  -- With no other offsets the provisional limit uses the remaining
  -- tax after the supported Schedule 3 credits.
  credits <- keyInput "Credits" "prior_credits" "Schedule 3 line 8"
  automatic <- keyInput "AutoLimit" "compute" "Compute provisional Worksheet A on the supported credit set"
  let available = tax `subtractNotBelowZero` credits
  (count, limit) <- withLimit (ifPos automatic available)
  let canonical = dollars 1 .*. (roundE (available .*. rate 10000) ./. dollars 10000)
      difference = (limit `subtractNotBelowZero` canonical) .+. (canonical `subtractNotBelowZero` limit)
  _ <- keyOutput "Mismatch" "provisional_limit" "Supplied limit disagrees with line 18" (ifPos automatic (dollars 0) (ifPos count difference limit))
  outputs ["L4", "L12", "L14", "Mismatch"]
