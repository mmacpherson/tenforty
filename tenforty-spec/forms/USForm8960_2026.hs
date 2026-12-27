-- | Form 8960 page 1, interest, dividends allowed investment gains or losses and passive rent.
-- https://www.irs.gov/pub/irs-pdf/f8960.pdf
-- https://www.law.cornell.edu/uscode/text/26/1411 (b), (d)
module USForm8960_2026 (investmentTax) where

import TenForty
import WagePolicy2026 (Household (..), investmentLimit)

investmentTax :: Either FormError Form
investmentTax = form "us_form_8960" 2026 $ do
  let threshold = byStatus OneOwner TwoOwners Separate Head Survivor
      interest = importForm (lineRef "us_schedule_b" "L4")
      dividends = importForm (lineRef "us_schedule_b" "L6")
      passive = importForm (lineRef "us_schedule_1" "L5")
      business = importForm (lineRef "us_schedule_1" "L3")
  -- Draft instructions p.2 exclude active Schedule C earnings. With
  -- no other businesses the net on line 4c is exactly passive rent.
  _ <- keyOutput "L4a" "combined" "Schedule C and passive rent" (business .+. passive)
  _ <- keyOutput "L4b" "excluded" "Exclude active Schedule C income" (dollars 0 .-. business)
  gain <- interior "L5a" "gain" (importForm (lineRef "us_schedule_d" "Allowed"))
  income <- interior "L8" "net" (sumOf [interest, dividends, passive, gain])
  investment <- interior "L12" "investment" (max0 income)
  -- No section 911 exclusion or allocable deductions.
  limit <- interior "L14" "threshold" (byStatusE (fmap (dollars . fromIntegral . investmentLimit) threshold))
  excess <- interior "L15" "excess" (importForm (lineRef "us_1040" "L11a") `subtractNotBelowZero` limit)
  base <- interior "L16" "base" (smallerOf investment excess)
  _ <- keyOutput "L17" "tax" "Net investment income tax" (base .*. rate 0.038)
  outputs ["L4a", "L4b", "L17"]
