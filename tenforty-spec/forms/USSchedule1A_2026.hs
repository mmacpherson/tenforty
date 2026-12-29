-- | Schedule 1-A, 2026. https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf
-- Eligible employee amounts are already in wages. No Part I additions,
-- self-employed amounts, Form 4137, or business use of the vehicle.
module USSchedule1A_2026 (schedule1A) where

import TenForty

schedule1A :: Either FormError Form
schedule1A = form "us_schedule_1a" 2026 $ do
  let zero = dollars 0
      joint x y = byStatusE (byStatus x y x x x)
      allowed x = byStatusE (byStatus x x zero x x)
      steps excess = floorE (dollars 1 .*. (excess ./. dollars 1000))
  agi <- interior "L1" "agi" (importForm (lineRef "us_1040" "L11a"))
  magi <- interior "L3" "magi" (agi .+. zero)
  let threshold = joint (dollars 150000) (dollars 300000)

  tips <- keyInput "L4a" "qualified_tips" "Eligible W-2 tips"
  tipCap <- interior "L9" "tips_cap" (smallerOf tips (allowed (dollars 25000)))
  tipExcess <- interior "L12" "tips_excess" (magi .-. threshold)
  tipSteps <- interior "L13" "tips_steps" (steps (max0 tipExcess))
  tipReduction <- interior "L14" "tips_reduction" (tipSteps .*. rate 100)
  tipDeduction <- interior "L15" "tips" (tipCap `subtractNotBelowZero` tipReduction)

  overtime <- keyInput "L16a" "qualified_overtime" "Eligible W-2 overtime"
  overtimeCap <- interior "L21" "overtime_cap" (smallerOf overtime (allowed (joint (dollars 12500) (dollars 25000))))
  overtimeExcess <- interior "L24" "overtime_excess" (magi .-. threshold)
  overtimeSteps <- interior "L25" "overtime_steps" (steps (max0 overtimeExcess))
  overtimeReduction <- interior "L26" "overtime_reduction" (overtimeSteps .*. rate 100)
  overtimeDeduction <- interior "L27" "overtime" (overtimeCap `subtractNotBelowZero` overtimeReduction)

  car <- keyInput "L28a" "vehicle_interest" "Eligible personal vehicle loan interest"
  carCap <- interior "L30" "vehicle_cap" (smallerOf car (dollars 10000))
  carExcess <- interior "L33" "vehicle_excess" (magi .-. joint (dollars 100000) (dollars 200000))
  let count = steps (max0 carExcess)
  carSteps <- interior "L34" "vehicle_steps" (count .+. ifPos (carExcess .-. count .*. rate 1000) (dollars 1) zero)
  carReduction <- interior "L35" "vehicle_reduction" (carSteps .*. rate 200)
  carDeduction <- interior "L36" "vehicle" (carCap `subtractNotBelowZero` carReduction)

  filer <- keyInput "Filer65" "filer_65" "Filer born before 2 January 1962"
  spouse <- keyInput "Spouse65" "spouse_65" "Spouse born before 2 January 1962"
  excess <- interior "L39" "senior_excess" (magi .-. joint (dollars 75000) (dollars 150000))
  reduction <- interior "L40" "senior_reduction" (max0 excess .*. rate 0.06)
  amount <- interior "L41" "per_senior" (dollars 6000 `subtractNotBelowZero` reduction)
  first <- interior "L42a" "filer" (allowed (ifPos filer amount zero))
  second <- interior "L42b" "spouse" (joint zero (ifPos spouse amount zero))
  senior <- keyOutput "L43" "senior" "Enhanced senior deduction" (first .+. second)
  _ <- keyOutput "L44" "additional" "Additional deductions" (sumOf [tipDeduction, overtimeDeduction, carDeduction, senior])
  outputs ["L15", "L27", "Filer65", "Spouse65", "L43", "L44"]
