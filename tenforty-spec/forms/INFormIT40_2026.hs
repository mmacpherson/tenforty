-- | Full-year Indiana residents, IT-40 (R28/9-26) and CT-40.
-- https://forms.in.gov/Download.aspx?id=17336 pp.5,12,19,26,51-53
module INFormIT40_2026 (it40, indianaInputs) where

import Data.Text (Text)
import TenForty

indianaInputs :: [Text]
indianaInputs = map ("in_it40_" <>) ["Treasury", "Ohio", "After2011", "Rent", "Property", "FirstYear", "MarionA", "MarionB", "WageA", "Transfer"]

it40 :: Either FormError Form
it40 = form "in_it40" 2026 $ do
  treasury <- keyInput "Treasury" "interest" "Taxable interest on qualifying U.S. government obligations"
  ohio <- keyInput "Ohio" "interest" "Interest on Ohio obligations exempt from federal tax"
  taxable <- keyInput "After2011" "acquired" "Ohio obligations acquired after December 31, 2011"
  rent <- keyInput "Rent" "rent" "Eligible principal residence rent"
  property <- keyInput "Property" "tax" "Eligible principal residence property tax"
  first <- keyInput "FirstYear" "children" "First eligible year children also marked F on IN-DEP"
  marionA <- keyInput "MarionA" "residence" "Filer lived in Marion rather than Hamilton on January 1"
  marionB <- keyInput "MarionB" "residence" "Second CT-40 column uses Marion rather than Hamilton"
  wageA <- keyInput "WageA" "wages" "Filer's wages when two counties apply"
  transfer <- keyInput "Transfer" "elected" "Elect to offset one negative CT-40 column against the other"
  let fed f l = importForm (lineRef f l)
      zero = dollars 0
      limit s j m = byStatusE (fmap dollars (byStatus s j m s s))
      agi = roundE (fed "us_1040" "L11a")
      unemployment = fed "us_schedule_1" "L7"
      benefits = fed "wages" "L6b"
      agedA = fed "us_schedule_1a" "Filer65"
      agedB = fed "us_schedule_1a" "Spouse65"
      blind = fed "wages" "FilerBlind"
      children = fed "us_form_8812" "L4"
  added <- interior "L2" "municipal" (ifPos taxable ohio zero)
  total <- interior "L3" "income" (agi .+. added)
  renter <- interior "S2a" "renter" (smallerOf rent (limit 3000 3000 1500))
  owner <- interior "S2b" "owner" (smallerOf property (limit 2500 2500 1250))
  ucBase <- interior "U3" "threshold" (limit 12000 18000 0)
  excess <- interior "U4" "excess" (max0 (agi .-. ucBase))
  half <- interior "U5" "half" (roundE (excess .*. rate 0.5))
  reduction <- interior "U6" "reduction" (smallerOf unemployment half)
  uc <- interior "U7" "deduction" (unemployment .-. reduction)
  deductions <- interior "L4" "deductions" (sumOf [renter, owner, roundE treasury, roundE benefits, uc])
  adjusted <- interior "L5" "adjusted" (total .-. deductions)
  -- Schedule 3 lines 1-5. All dependents in this slice qualify for E.
  personal <- interior "S31" "personal" (limit 1000 2000 1000)
  dependent <- interior "S32" "dependents" (children .*. rate 1000)
  additional <- interior "S33" "children" ((children .+. first) .*. rate 1500)
  boxes <- interior "Boxes" "count" (sumOf [agedA, agedB, blind, fed "wages" "SpouseBlind"])
  ageBlind <- interior "S34" "age_blind" (boxes .*. rate 1000)
  cutoff <- interior "Cutoff" "threshold" (limit 40000 40000 20000)
  let senior count65 = ifPos (cutoff .-. agi) (count65 .*. rate 500) zero
  ageExtra <- interior "S35" "senior" (senior (agedA .+. agedB))
  exemptions <- interior "L6" "exemptions" (sumOf [personal, dependent, additional, ageBlind, ageExtra])
  base <- interior "L7" "taxable" (adjusted .-. exemptions)
  state <- interior "L8" "state" (roundE (max0 base .*. rate 0.0295))
  -- CT-40 chart (https://forms.in.gov/Download.aspx?id=17279).
  -- The two-county cases have only wages after Treasury interest cancels.
  -- At the supplied positive bases Marion can absorb every child exemption.
  let split = ifPos (marionA .-. marionB) (dollars 1) (max0 (marionB .-. marionA))
      childPieces = dependent .+. additional
      ownedA = dollars 1000 .+. (agedA .+. blind) .*. rate 1000 .+. senior agedA .+. ifPos marionA childPieces zero
  exemptA <- interior "ExA" "primary" (ifPos split ownedA exemptions)
  _ <- interior "ExB" "spouse" (exemptions .-. exemptA)
  rawA <- interior "RawA" "primary" (ifPos split (wageA .-. exemptA) base)
  rawB <- interior "RawB" "spouse" (base .-. rawA)
  let column own other = ifPos split (ifPos transfer (max0 (own .+. minE zero other)) own) own
      county flag = ifPos flag (rate 0.0202) (rate 0.011)
  a <- interior "C1A" "primary" (column rawA rawB)
  b <- interior "C1B" "spouse" (column rawB rawA)
  taxA <- interior "C3A" "primary" (roundE (max0 a .*. county marionA))
  taxB <- interior "C3B" "spouse" (roundE (max0 b .*. county marionB))
  local <- interior "L9" "county" (taxA .+. taxB)
  liability <- interior "L11" "liability" (state .+. local)
  credit <- interior "L12" "refundable" (ifPos (dollars 70244 .-. agi) (roundE (fed "refunds" "L27a" .*. rate 0.10)) zero)
  net <- interior "Net" "balance" (liability .-. credit)
  _ <- interior "L16" "refund" (max0 (credit .-. liability))
  _ <- interior "L23" "owed" (max0 net)
  outputs ["L7", "L8", "L9", "L11", "L12", "Net"]
