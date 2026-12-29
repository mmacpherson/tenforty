-- | Schedule A line 5e for filers without section 911, 931 or 933 exclusions.
-- https://www.law.cornell.edu/uscode/text/26/164 (b)(6)-(7)
-- https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf pp. 7-8
module USScheduleA_2026 (itemizedDeductions, itemizedInputs) where

import Data.Text (Text)
import TenForty

itemizedInputs :: [Text]
itemizedInputs = ["us_schedule_a_Use", "us_schedule_a_L5d", "us_schedule_a_Other", "us_schedule_a_Alternative", "us_schedule_a_SpouseItemizes"]

itemizedDeductions :: Either FormError Form
itemizedDeductions = form "us_schedule_a" 2026 $ do
  choice <- keyInput "Use" "use" "0 standard, 1 forced Schedule A, 2 larger deduction"
  paid <- keyInput "L5d" "paid" "State and local taxes before the federal limitation"
  other <- keyInput "Other" "other" "Allowed non-tax deductions before section 68"
  alternative <- keyInput "Alternative" "alternative" "Non-tax deductions allowed for AMT"
  unavailable <- keyInput "SpouseItemizes" "unavailable" "MFS spouse itemizes, Form 1040 line 12b"
  let base = importForm (lineRef "wages" "L12e")
      agi = importForm (lineRef "us_1040" "L11a")
  standard <- interior "Standard" "available" (ifPos unavailable (dollars 0) base)
  initial <- interior "SW1" "initial" (dollars 40400)
  threshold <- interior "SW5" "threshold" (byStatusE (fmap dollars (byStatus 505000 505000 252500 505000 505000)))
  excess <- interior "SW6" "excess" (agi `subtractNotBelowZero` threshold)
  reduction <- interior "SW7" "reduction" (excess .*. rate 0.30)
  reduced <- interior "SW8" "reduced" (initial .-. reduction)
  floored <- interior "SW9" "floored" (greaterOf reduced (dollars 10000))
  -- Halve only after applying the common floor. The same expression
  -- covers the direct path at and below the MAGI threshold.
  let cap = floored .*. byStatusE (byStatus (rate 1) (rate 1) (rate 0.5) (rate 1) (rate 1))
  taxes <- interior "L5e" "allowed" (smallerOf paid cap)
  total <- interior "L18" "itemized" (taxes .+. other)
  -- The SALT phase-down now includes AGI after fractional SE tax.
  -- A dependent’s standard deduction can also be fractional.
  let difference = total .-. standard
      auto = ifPos difference (dollars 1) (dollars 0)
  use <- interior "Selected" "selected" (ifPos unavailable (dollars 1) (ifGte choice (dollars 2) auto choice))
  -- Exclude any row that needs the overall limitation until the
  -- section 68 calculation and AMT treatment are settled.
  start <- interior "IDW5" "start" (byStatusE (fmap dollars (byStatus 640600 768700 384350 640600 768700)))
  -- Draft i1040sca p.15. QBI uses the pre-limitation election below,
  -- then enters the section 68 screen with the Schedule 1-A deduction.
  adjustments <- interior "IDW3" "adjustments" (importForm (lineRef "us_schedule_1a" "L44") .+. importForm (lineRef "us_form_8995" "Applied"))
  measure <- interior "IDW4" "measure" (agi .-. adjustments)
  -- With no components Auto always takes an available standard deduction.
  -- Keep the screen for forced elections, including a spouse who itemizes.
  let components = greaterOf paid (greaterOf other alternative)
      screen = ifGte choice (dollars 2) components choice
  _ <- keyOutput "Over" "over" "Above the overall deduction threshold" (ifPos (greaterOf screen unavailable) (measure `subtractNotBelowZero` start) (dollars 0))
  _ <- keyOutput "Applied" "applied" "Form 1040 line 12e" (ifPos use total standard)
  _ <- keyOutput "AddBack" "add_back" "Form 6251 line 2a" (ifPos use taxes standard)
  _ <- keyOutput "Difference" "difference" "Form 6251 line 3 non-tax adjustments" (ifPos use (other .-. alternative) (dollars 0))
  _ <- keyOutput "Elect" "elect" "Schedule A line 19" (ifPos use (ifPos (dollars 0 .-. difference) (dollars 1) (dollars 0)) (dollars 0))
  outputs ["L5e", "L18", "Selected", "Applied", "AddBack", "Difference", "Elect", "Over"]
