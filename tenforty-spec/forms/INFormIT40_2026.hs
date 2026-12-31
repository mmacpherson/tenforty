-- | Full-year Indiana residents, IT-40 (R25/9-26) and CT-40.
-- https://forms.in.gov/Download.aspx?id=17336 pp.5,12,19,26,51-53
module INFormIT40_2026 (it40, indianaInputs) where

import Control.Monad (foldM)
import Data.Text (Text, pack)
import TenForty

indianaInputs :: [Text]
indianaInputs = map ("in_it40_" <>) ["Treasury", "Ohio", "After2011", "Rent", "Property", "FirstYear", "CountyA", "CountyB", "AllocatedA", "EqualBusiness", "Place", "UnitsA", "UiA", "Dependents", "Children", "WageA", "Transfer"]

-- Published CT-40 chart, page 2, https://forms.in.gov/Download.aspx?id=17279
-- Rates in millionths, in county-code order from Adams (01) to Whitley (92).
countyRate :: Expr Dollars -> Expr Dollars
countyRate code = foldl pick (dollars 0) (zip [1 :: Integer ..] millionths)
  where
    pick lower (n, amount) = ifGte code (dollars (fromIntegral n)) (dollars (amount / 1000000)) lower
    millionths = [16000, 15900, 17500, 17900, 25000, 17025, 25234, 24733, 29500, 20000, 23500, 26500, 16500, 15000, 14000, 24500, 21300, 15000, 12000, 20000, 28200, 18900, 21000, 17000, 28800, 13000, 27500, 23500, 11000, 19400, 10000, 17000, 20200, 23500, 19500, 21000, 28640, 25000, 10300, 25000, 14000, 17000, 10000, 16500, 15000, 14500, 17500, 22500, 20200, 12500, 25000, 25400, 21400, 26500, 27200, 10000, 17500, 20000, 17500, 25000, 26500, 14000, 12000, 5000, 14500, 28500, 23000, 30000, 23800, 21500, 17500, 21600, 17000, 8000, 17100, 19900, 17000, 14500, 12800, 26000, 27500, 12500, 15000, 20000, 29000, 21200, 10000, 20000, 12500, 21000, 23200, 16829]

it40 :: Either FormError Form
it40 = form "in_it40" 2026 $ do
  treasury <- keyInput "Treasury" "interest" "Taxable interest on qualifying U.S. government obligations"
  ohio <- keyInput "Ohio" "interest" "Interest on Ohio obligations exempt from federal tax"
  taxable <- keyInput "After2011" "acquired" "Ohio obligations acquired after December 31, 2011"
  rent <- keyInput "Rent" "rent" "Eligible principal residence rent"
  property <- keyInput "Property" "tax" "Eligible principal residence property tax"
  first <- keyInput "FirstYear" "children" "Children eligible for any taxpayer for the first time this year, marked F on IN-DEP"
  countyA <- keyInput "CountyA" "county" "Filer January 1 Indiana residence code"
  countyB <- keyInput "CountyB" "county" "Spouse January 1 Indiana residence code, or filer code for one column"
  allocatedA <- keyInput "AllocatedA" "allocated" "Filer share of bank interest, dividends, stock gains and taxable private distributions"
  equalBusiness <- keyInput "EqualBusiness" "equal" "Split net Schedule C income equally across CT-40 columns"
  manual <- keyInput "Place" "manual" "Use the supplied placement of whole dependent exemptions"
  unitsA <- keyInput "UnitsA" "amount" "Dependent exemptions assigned to the filer"
  uiA <- keyInput "UiA" "unemployment" "Filer share of unemployment after Schedule 2 line 10"
  dependents <- keyInput "Dependents" "count" "Indiana Schedule 3 dependent count"
  children <- keyInput "Children" "count" "IN-DEP box E count"
  wageA <- keyInput "WageA" "wages" "Filer's wages when two counties apply"
  transfer <- keyInput "Transfer" "elected" "Elect to offset one negative CT-40 column against the other"
  let fed f l = importForm (lineRef f l)
      zero = dollars 0
      limit s j m = byStatusE (fmap dollars (byStatus s j m s s))
      unemployment = fed "us_schedule_1" "L7"
      benefits = fed "wages" "L6b"
      agedA = fed "us_schedule_1a" "Filer65"
      agedB = fed "us_schedule_1a" "Spouse65"
      blind = fed "wages" "FilerBlind"
  agi <- interior "L1" "agi" (roundE (fed "us_1040" "L11a"))
  taxableBenefits <- interior "S25" "benefits" (roundE benefits)
  added <- interior "L2" "municipal" (ifPos taxable ohio zero)
  total <- interior "L3" "income" (agi .+. added)
  renter <- interior "S2a" "renter" (smallerOf rent (limit 3000 3000 1500))
  owner <- interior "S2b" "owner" (smallerOf property (limit 2500 2500 1250))
  ucBase <- interior "U3" "threshold" (limit 12000 18000 0)
  excess <- interior "U4" "excess" (max0 (agi .-. ucBase))
  half <- interior "U5" "half" (roundE (excess .*. rate 0.5))
  reduction <- interior "U6" "reduction" (smallerOf unemployment half)
  uc <- interior "U7" "deduction" (unemployment .-. reduction)
  deductions <- interior "L4" "deductions" (sumOf [renter, owner, roundE treasury, taxableBenefits, uc])
  adjusted <- interior "L5" "adjusted" (total .-. deductions)
  -- Schedule 3 lines 1-5.
  personal <- interior "S31" "personal" (limit 1000 2000 1000)
  dependent <- interior "S32" "dependents" (dependents .*. rate 1000)
  additional <- interior "S33" "children" ((children .+. first) .*. rate 1500)
  boxes <- interior "Boxes" "count" (sumOf [agedA, agedB, blind, fed "wages" "SpouseBlind"])
  ageBlind <- interior "S34" "age_blind" (boxes .*. rate 1000)
  cutoff <- interior "Cutoff" "threshold" (limit 40000 40000 20000)
  let senior count65 = ifPos (cutoff .-. agi) (count65 .*. rate 500) zero
  ageExtra <- interior "S35" "senior" (senior (agedA .+. agedB))
  exemptions <- interior "L6" "exemptions" (sumOf [personal, dependent, additional, ageBlind, ageExtra])
  base <- interior "L7" "taxable" (adjusted .-. exemptions)
  state <- interior "L8" "state" (roundE (max0 base .*. rate 0.0295))
  -- Schedule CT-40, booklet pp. 52-53. Each owner keeps their own
  -- personal, age and blindness exemptions. Treasury and taxable benefits
  -- cancel in the recipient's column. Joint housing costs split equally.
  rateA <- interior "RateA" "county" (countyRate countyA)
  rateB <- interior "RateB" "county" (countyRate countyB)
  let split = max0 (countyA .-. countyB) .+. max0 (countyB .-. countyA)
      own = dollars 1000 .+. (agedA .+. blind) .*. rate 1000 .+. senior agedA
      business = ifPos equalBusiness ((fed "us_schedule_1" "L3" .-. fed "us_schedule_se" "L13" .-. fed "us_schedule_se_b" "L13") .*. rate 0.5) (fed "us_schedule_1" "FirstBusiness" .-. fed "us_schedule_se" "L13")
      -- Allocate the unrounded income. Each CT-40 entry rounds separately
      -- after the offset, so their sum need not equal IT-40 line 7.
      combined = fed "us_1040" "L11a" .-. benefits .-. treasury .-. renter .-. owner .-. exemptions
      incomeA = wageA .+. allocatedA .+. business .+. uiA .-. (renter .+. owner) .*. rate 0.5
      signedRound x = roundE (max0 x) .-. roundE (max0 (zero .-. x))
      column x y = ifPos split (ifPos transfer (roundE (max0 (x .+. minE zero y))) (signedRound x)) x
      tax r x = roundE (max0 x .*. (r ./. dollars 1))
      cost x =
        let y = combined .-. x
         in tax rateA (column x y) .+. tax rateB (column y x)
  available <- interior "Available" "primary" (incomeA .-. own)
  -- Use whole $1,000 and $1,500 pieces, including the first-year piece.
  -- Minimize the sum after rounding each column, for the stated election.
  -- Start with everything in B. On equal tax keep the earlier allocation.
  initial <- interior "Initial" "county" (cost available)
  let consider (best, placement) (i, j) = do
        let label prefix = LineId (prefix <> pack (show i <> show j))
            unit n = dollars (fromIntegral n)
            amount = unit (1000 * i + 1500 * j)
            valid = ifGte dependents (unit i) (ifGte (children .+. first) (unit j) (dollars 1) zero) zero
        candidate <- interior (label "Cost") "county" (ifPos valid (cost (available .-. amount)) initial)
        chosen <- interior (label "Share") "primary" (ifPos (best .-. candidate) amount placement)
        lower <- interior (label "Min") "county" (smallerOf candidate best)
        pure (lower, chosen)
  (_, minimumA) <- foldM consider (initial, zero) [(i, j) | i <- [0 .. 4 :: Integer], j <- [0 .. 5], i + j > 0]
  exemptA <- interior "ExA" "primary" (ifPos split (own .+. ifPos manual unitsA minimumA) exemptions)
  _ <- interior "ExB" "spouse" (exemptions .-. exemptA)
  rawA <- interior "RawA" "primary" (ifPos split (incomeA .-. exemptA) base)
  rawB <- interior "RawB" "spouse" (ifPos split (combined .-. rawA) zero)
  a <- interior "C1A" "primary" (column rawA rawB)
  b <- interior "C1B" "spouse" (column rawB rawA)
  taxA <- interior "C3A" "primary" (tax rateA a)
  taxB <- interior "C3B" "spouse" (tax rateB b)
  local <- interior "L9" "county" (taxA .+. taxB)
  liability <- interior "L11" "liability" (state .+. local)
  -- Schedule 5 lines 5 and 6, booklet p. 30. Separate filers in scope
  -- lived together. Both spouses in a joint return lived in Indiana all year.
  let seniors = agedA .+. agedB
      band low middle high = ifGte agi (dollars 3000) (dollars high) (ifGte agi (dollars 1000) (dollars middle) (dollars low))
      unified = ifGte seniors (dollars 2) (band 140 90 80) (band 100 50 40)
      eligible = smallerOf seniors (limit 1 1 0)
  elderly <- interior "S55" "elderly" (ifPos eligible (ifGte agi (dollars 10000) zero unified) zero)
  eic <- interior "S56" "eic" (ifPos (dollars 70244 .-. agi) (roundE (fed "refunds" "L27a" .*. rate 0.10)) zero)
  credit <- interior "L12" "refundable" (elderly .+. eic)
  net <- interior "Net" "balance" (liability .-. credit)
  _ <- interior "L16" "refund" (max0 (credit .-. liability))
  _ <- interior "L23" "owed" (max0 net)
  outputs ["L7", "L8", "L9", "L11", "L12", "Net"]
