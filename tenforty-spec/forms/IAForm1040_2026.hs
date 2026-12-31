-- | IA 1040 steps 3–6, 41-145 and 41-146 (2026).
-- https://revenue.iowa.gov/taxes/tax-guidance/individual-income-tax/1040-expanded-instructions
module IAForm1040_2026 (ia1040, iowaInputs) where

import Data.Text (Text)
import TenForty

iowaInputs :: [Text]
iowaInputs = map ("ia_1040_" <>) ["Senior", "Boxes", "Dependents", "Treasury", "Municipal", "Retirement", "PartnerIncome", "PartnerTaxable", "School", "Books", "CapDeduction", "ColumnB"]

ia1040 :: Either FormError Form
ia1040 = form "ia_1040" 2026 $ do
  let amount k = keyInput k "amount"
      cell k = interior k "amount"
      fed f k = importForm (lineRef f k)
      zero = dollars 0
      one = dollars 1
      status s j m h q = byStatusE (fmap dollars (byStatus s j m h q))
      single = status 1 0 0 0 0
      separate = status 0 0 1 0 0
      regular x = roundE (max0 x .*. rate 0.038)
  senior <- amount "Senior" "At least one adult 65 by December 31"
  boxes <- amount "Boxes" "Age and blindness boxes claimed"
  dependents <- amount "Dependents" "Federal dependent count"
  treasury <- amount "Treasury" "Direct federal obligation interest"
  muni <- amount "Municipal" "Federally exempt interest taxable in Iowa"
  pension <- amount "Retirement" "Eligible Iowa retirement subtraction"
  partner <- amount "PartnerIncome" "Separate spouse line 1g"
  partnerTaxable <- amount "PartnerTaxable" "Separate spouse line 4"
  capped <- amount "CapDeduction" "Limit the line 1d add-back to nonnegative line 1c"
  columnB <- amount "ColumnB" "This separate return receives the worksheet remainder"
  district <- amount "School" "Combined district and EMS percentage"
  books <- amount "Books" "Eligible K-12 purchases for one child"
  deduction <- cell "L1d" (roundE (fed "us_1040" "L12e"))
  enhanced <- cell "L1f" (roundE (fed "us_schedule_1a" "L43"))
  -- Step 4 explicitly restores a negative amount when federal line 15 is zero.
  base <- cell "L2" (roundE (fed "us_1040" "L11a" .-. fed "us_1040" "L14"))
  changes <- cell "L3" (muni .-. sumOf [treasury, pension, roundE (fed "wages" "L6b")])
  taxable <- cell "L4" (base .+. changes)
  let addBack = ifPos capped (smallerOf deduction (max0 (roundE (fed "us_1040" "L11a")))) deduction
  income <- cell "Adjusted" (sumOf [taxable, addBack, enhanced])
  let combined = income .+. partner
      individual = ifPos single (ifPos senior (dollars 24000) (dollars 9000)) (dollars 9000)
      family = ifPos senior (dollars 32000) (dollars 13500)
      exempt = ifPos single (ifGte individual income one zero) (ifPos separate (ifGte (dollars 9000) income (ifGte (dollars 13500) combined one zero) zero) (ifGte family income one zero))
  _ <- cell "Exempt" exempt
  ordinary <- cell "Regular" (regular taxable)
  alternate <- cell "Alternate" (roundE ((combined `subtractNotBelowZero` family) .*. rate 0.043))
  -- Worksheet 41-145 lines 9–10 use the filer's share to 0.1%.
  -- Column B always receives line 6 less line 10, even on a half-dollar tie.
  let columnA = ifPos columnB partner income
      mills = ifPos combined (roundE (dollars 1000 .*. (columnA ./. combined))) zero
      split amountToDivide enter =
        let line10 = enter (amountToDivide .*. (mills ./. dollars 1000))
         in ifPos columnB (amountToDivide .-. line10) line10
      combinedRegular = roundE ((max0 taxable .+. max0 partnerTaxable) .*. rate 0.038)
      paired = ifPos (combinedRegular .-. alternate) (split alternate roundE) ordinary
  tax <- cell "L5" (ifPos exempt zero (ifPos single ordinary (ifPos separate paired (smallerOf ordinary alternate))))
  credits <- cell "L8" (((status 1 2 1 2 1 .+. dependents) .*. rate 40) .+. boxes .*. rate 20)
  tuition <- cell "L9" (roundE (smallerOf books (dollars 2000) .*. rate 0.25))
  total <- cell "L11" (credits .+. tuition)
  let balance = tax `subtractNotBelowZero` total
  reduced <- cell "L12" (ifPos single (smallerOf balance (income `subtractNotBelowZero` individual)) balance)
  net <- cell "L18" (reduced .+. zero)
  surtax <- cell "L19" (roundE (net .*. (district ./. dollars 100)))
  state <- cell "L20" (net .+. surtax)
  let careBand lower fraction = ifGte taxable (dollars lower) (rate fraction)
      careRate = careBand 90000 0 (careBand 40000 0.30 (careBand 35000 0.40 (careBand 25000 0.50 (careBand 20000 0.55 (careBand 10000 0.65 (rate 0.75))))))
      careRaw = fed "us_form_2441" "L9c" .*. careRate
      eicRaw = fed "refunds" "L27a" .*. rate 0.15
  care <- cell "L24" (roundE careRaw)
  eic <- cell "L25" (roundE eicRaw)
  _ <- cell "Net" (state .-. eic .-. care)
  -- The alternative rounds each reported total from the unrounded chain.
  let exactOrdinary = max0 taxable .*. rate 0.038
      exactAlternate = (combined `subtractNotBelowZero` family) .*. rate 0.043
      exactPair = ifPos ((exactOrdinary .+. max0 partnerTaxable .*. rate 0.038) .-. exactAlternate) (split exactAlternate id) exactOrdinary
      exactTax = ifPos exempt zero (ifPos single exactOrdinary (ifPos separate exactPair (smallerOf exactOrdinary exactAlternate)))
      exactBalance = max0 (exactTax .-. credits .-. (smallerOf books (dollars 2000) .*. rate 0.25))
      exactNet = ifPos single (smallerOf exactBalance (income `subtractNotBelowZero` individual)) exactBalance
      exactLocal = exactNet .*. (district ./. dollars 100)
      exactState = exactNet .+. exactLocal
      exactDue = exactState .-. eicRaw .-. careRaw
  _ <- cell "L19Once" (roundE exactLocal)
  _ <- cell "L20Once" (roundE exactState)
  _ <- cell "NetOnce" (ifPos exactDue (roundE exactDue) (zero .-. roundE (zero .-. exactDue)))
  outputs ["L2", "L4", "L5", "L12", "L19", "L20", "L25", "Net"]
