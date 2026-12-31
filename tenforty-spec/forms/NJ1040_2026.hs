-- | Full-year residents, NJ-1040 and Worksheets A–D, F, G and H.
-- https://nj.gov/treasury/taxation/pdf/current/1040i.pdf (2026)
module NJ1040_2026 (nj1040_2026, njInputs) where

import Data.List.NonEmpty (NonEmpty (..), (<|))
import Data.Text (Text)
import StateTaxTable
import TenForty

njInputs :: [Text]
njInputs = map ("nj_1040_" <>) ["Age62", "Partner62", "PartnerPension", "EligibleOther", "Students", "OtherDependents", "UnderSix", "Treasury", "OtherMuni", "Medical", "Property", "Rent", "AgeOnly", "OtherUnearned", "SpecialEligible", "WageAdd", "IraA", "IraB", "ValueA", "ValueB", "BasisA", "BasisB", "Contributed", "Recovered", "Employer", "Expected"]

-- Page 63, columns 1/3 and 2/4/5 respectively.
single, joint :: Table
single = schedule "nj_single_2026" [(20000, 0.014), (35000, 0.0175), (40000, 0.035), (75000, 0.05525)]
joint = schedule "nj_joint_2026" [(20000, 0.014), (50000, 0.0175), (70000, 0.0245), (80000, 0.035), (150000, 0.05525)]

schedule :: TableId -> [(Amount Dollars, Amount Rate)] -> Table
schedule name lower = case mkBracketTable brackets of
  Right t -> TableBracket name t
  Left err -> error err
  where
    brackets = foldr (\(cap, r) rest -> bracket cap r <| rest) (bracket 500000 0.0637 :| [bracket 1000000 0.0897, TopBracket 0.1075]) lower
    bracket x = Bracket (byStatus x x x x x)

cents :: Expr Dollars -> Expr Dollars
cents x = dollars 1 .*. (roundE (x .*. rate 100) ./. dollars 100)

nj1040_2026 :: Either FormError Form
nj1040_2026 = form "nj_1040" 2026 $ do
  defineTable single
  defineTable joint
  age <- keyInput "Age62" "primary" "Filer age 62 or older"
  partner <- keyInput "Partner62" "spouse" "Joint spouse age 62 or older"
  other <- keyInput "PartnerPension" "pension" "Joint spouse share of taxable pension"
  eligibleOther <- keyInput "EligibleOther" "other_income" "Older spouse non-pension income on mixed-age joint returns, own nonnegative share limited to the joint category net by default"
  students <- keyInput "Students" "college" "Dependent students qualifying for line 12"
  others <- keyInput "OtherDependents" "count" "Dependents on lines 10 and 11 beyond federal CTC children"
  young <- keyInput "UnderSix" "count" "Dependents born in 2021 or later on lines 10 and 11"
  treasury <- keyInput "Treasury" "interest" "Direct US obligation interest"
  muni <- keyInput "OtherMuni" "interest" "Other-state municipal bond interest"
  medical <- keyInput "Medical" "paid" "Eligible unreimbursed medical expenses"
  property <- keyInput "Property" "paid" "Principal residence property tax before sharing"
  rent <- keyInput "Rent" "paid" "Eligible rent before sharing"
  ageOnly <- keyInput "AgeOnly" "childless" "Childless, all nonfinancial EIC conditions except age satisfied"
  residual <- keyInput "OtherUnearned" "unearned" "Other taxable unearned income included in NJ total income"
  specialEligible <- keyInput "SpecialEligible" "eligible" "Special Exclusion qualification established for the household"
  njWageAdd <- keyInput "WageAdd" "resident" "New Jersey box 16 excess over federal wages"
  njIraA <- keyInput "IraA" "resident" "Filer traditional IRA distributions"
  njIraB <- keyInput "IraB" "resident" "Spouse traditional IRA distributions"
  njValueA <- keyInput "ValueA" "resident" "Filer year-end IRA value"
  njValueB <- keyInput "ValueB" "resident" "Spouse year-end IRA value"
  njBasisA <- keyInput "BasisA" "resident" "Filer opening NJ IRA basis"
  njBasisB <- keyInput "BasisB" "resident" "Spouse opening NJ IRA basis"
  njContributed <- keyInput "Contributed" "resident" "Employee NJ pension contributions"
  njRecovered <- keyInput "Recovered" "resident" "Prior NJ pension basis recovery"
  njEmployer <- keyInput "Employer" "resident" "Employer also contributed"
  njExpected <- keyInput "Expected" "resident" "Stipulated pension expected return"
  let fed f k = importForm (lineRef f k)
      zero = dollars 0
      pair a b = byStatusE (byStatus a b a b b)
      amount s j m = byStatusE (fmap dollars (byStatus s j m s s))
      income = fed "us_schedule_1"
      annual = fed "wages" "L5b"
      proportion x y = ifPos y (dollars 1 .*. (x ./. y)) zero
      -- NJ-1040 p. 15, Worksheet C separately for each owner.
      ira prefix gross value basis = do
        let entry n = interior (LineId (prefix <> n)) "ira"
        assets <- entry "3" (value .+. gross)
        earnings <- entry "5" (assets .-. basis)
        fraction <- entry "6" (proportion earnings assets)
        included <- entry "7" (gross .*. (fraction ./. dollars 1))
        recovered <- entry "8" (gross .-. included)
        _ <- entry "Remaining" (basis .-. recovered)
        pure (included, recovered)
  wages <- interior "L15" "wages" (fed "wages" "L1z" .+. njWageAdd)
  (iraA, exemptA) <- ira "CA" njIraA njValueA njBasisA
  (iraB, exemptB) <- ira "CB" njIraB njValueB njBasisB
  -- Pages 13–14, level payments for a full year. Use the original
  -- contribution for the method test and the unrecovered amount for the limit.
  receipts <- interior "A1" "receipts" (annual .*. rate 3)
  difference <- interior "A3" "difference" (receipts .-. njContributed)
  three <- interior "ThreeYear" "method" (ifPos njEmployer (ifGte difference zero (dollars 1) zero) zero)
  ratio <- interior "B3" "fraction" (proportion njContributed njExpected)
  let opening = njContributed .-. njRecovered
  recovered <- interior "RecoveredNow" "excluded" (smallerOf opening (ifPos three annual (annual .*. (ratio ./. dollars 1))))
  _ <- interior "RemainingBasis" "pension" (opening .-. recovered)
  annuity <- interior "TaxablePension" "pension" (annual .-. recovered)
  pension <- interior "L20a" "taxable" (annuity .+. iraA .+. iraB)
  _ <- interior "L20b" "excluded" (recovered .+. exemptA .+. exemptB)
  let eligible = age .+. partner
      aged = fed "us_schedule_1a" "Filer65" .+. fed "us_schedule_1a" "Spouse65"
      dependents = fed "us_form_8812" "L4" .+. others
  exemptions <- interior "L13" "exemptions" (amount 1000 2000 1000 .+. (aged .+. fed "wages" "FilerBlind" .+. students) .*. rate 1000 .+. dependents .*. rate 1500)
  taxable <- interior "L16a" "interest" (fed "us_schedule_b" "L4" .-. treasury .+. muni)
  _ <- interior "L16b" "exempt" (fed "wages" "L2a" .-. muni .+. treasury)
  business <- interior "L18" "business" (max0 (income "L3"))
  gain <- interior "L19" "dispositions" (max0 (fed "us_schedule_d" "L16"))
  rental <- interior "L23" "rental" (max0 (income "L5"))
  total <- interior "L27" "total" (sumOf [wages, taxable, fed "us_schedule_b" "L6", business, gain, pension, rental, residual])
  -- GIT-1 & 2 pp. 21-26. The line 28a percentage uses eligible
  -- pensions. Worksheet D uses household line 27, then limits the
  -- exclusion to the older spouse's remaining income on mixed-age joint returns.
  let chart basis =
        ifPos
          eligible
          ( ifGte
              (dollars 100000)
              total
              (amount 75000 100000 50000)
              ( ifGte
                  (dollars 125000)
                  total
                  (basis .*. byStatusE (fmap rate (byStatus 0.375 0.5 0.25 0.375 0.375)))
                  (ifGte (dollars 150000) total (basis .*. byStatusE (fmap rate (byStatus 0.1875 0.25 0.125 0.1875 0.1875))) zero)
              )
          )
          zero
  let qualifying household spouse = ifPos age (household .-. spouse) zero .+. ifPos partner spouse zero
  owned <- interior "ExA" "eligible" (qualifying pension (other .+. iraB))
  cap <- interior "ExB" "limit" (chart owned)
  excluded <- interior "L28a" "pension" (cents (smallerOf owned cap))
  -- Page 4: round the return entry, keeping Worksheet D line 1 exact.
  maximumD <- interior "D1" "maximum" (chart total)
  unused <- interior "D3" "unused" (maximumD .-. excluded)
  earnings <- interior "D8" "earnings" (wages .+. business)
  remaining <- interior "Remaining" "eligible_other" ((eligibleOther .+. owned) `subtractNotBelowZero` excluded)
  let onlyOne = byStatusE (byStatus zero (ifPos age (ifPos partner zero (dollars 1)) partner) zero zero zero)
      unclaimed = ifPos onlyOne (smallerOf remaining (max0 unused)) (max0 unused)
  d9 <- interior "D9" "unclaimed" (ifGte (dollars 3000) earnings unclaimed zero)
  special <- interior "Special" "exclusion" (ifPos specialEligible (amount 3000 6000 3000) zero)
  extra <- interior "L28b" "other" (cents (d9 .+. special))
  deduction <- interior "L28c" "excluded" (excluded .+. extra)
  raw <- interior "Gross" "before_floor" (total .-. deduction)
  gross <- interior "L29" "gross" (max0 raw)
  let threshold = pair (dollars 10000) (dollars 20000)
      filed x = ifPos (gross .-. threshold) x zero
  _ <- interior "Required" "filing" (filed (dollars 1))
  floorF <- interior "F2" "floor" (gross .*. rate 0.02)
  expenses <- interior "L31" "medical" (max0 (medical .-. floorF))
  -- Schedule NJ-BUS-2, no prior loss carryforward.
  positive <- interior "B7" "positive" (business .+. rental)
  signed <- interior "B6b" "combined" (income "L3" .+. income "L5")
  net <- interior "B8" "net" (max0 signed)
  _ <- interior "B12" "carry" (minE signed zero)
  loss <- interior "B9" "loss" (positive .-. net)
  adjustment <- interior "L35" "adjustment" (ifGte (dollars 500000) gross (loss .*. rate 0.5) (ifGte (dollars 1000000) gross (loss .*. rate 0.25) zero))
  deductions <- interior "L38" "deductions" (sumOf [exemptions, expenses, adjustment])
  base <- interior "L39" "income" (filed (max0 (gross .-. deductions)))
  -- Same-home separate filers split both the payment and the limit.
  let share = byStatusE (fmap rate (byStatus 1 1 0.5 1 1))
  tenant <- interior "G8" "tenant" (rent .*. share)
  paid <- interior "L40a" "property" (filed (property .*. share .+. tenant .*. rate 0.18))
  limited <- interior "H2" "limited" (smallerOf paid (amount 15000 15000 7500))
  let tax x = filed (pair (onTable single x) (onTable joint x))
      onTable t x = stateTaxTable [GridRows 100000 50 25] (tableId t) (cents (bracketTax (tableId t) x)) x
      credit = amount 50 50 25
  with <- interior "H5A" "deducted" (max0 (base .-. limited))
  taxA <- interior "H6A" "deduction" (tax with)
  taxB <- interior "H6B" "credit" (tax base)
  savings <- interior "H7" "saving" (taxB .-. taxA)
  taken <- interior "L41" "deduction" (ifGte savings credit limited zero)
  taxableIncome <- interior "L42" "taxable" (base .-. taken)
  liability <- interior "L43" "tax" (ifGte savings credit taxA taxB)
  relief <- interior "L56" "credit" (ifPos paid (ifGte savings credit zero credit) zero)
  -- Pages 42-43. AgeOnly requires age 18+, no dependent claim and
  -- no qualifying child. Retain the federal financial tests.
  -- NJ-1040 p. 42 requires the full six months apart for separate filers.
  let separate = ifPos ageOnly zero (fed "refunds" "Apart")
      njEligible = ifPos (amount 0 0 1) separate (dollars 1)
      njCredit = ifPos ageOnly (ifPos (fed "refunds" "BeforeBar") (dollars 266) zero) (fed "refunds" "L27a" .*. rate 0.4)
  eic <- interior "L58" "eic" (ifPos njEligible njCredit zero)
  -- NJ-1040 p. 44. The worksheet uses zero for a blank line 42.
  let band ceiling' value = ifGte (dollars ceiling') taxableIncome (dollars value)
      perChild = band 30000 1250 (band 40000 1000 (band 50000 750 (band 60000 500 (band 80000 250 zero))))
  childCredit <- interior "L65" "child" (amount 1 1 0 .*. (young ./. dollars 1) .*. (perChild ./. dollars 1))
  refunds <- interior "L66" "refunds" (relief .+. eic .+. childCredit)
  balance <- interior "Net" "balance" (liability .-. refunds)
  _ <- interior "L67" "due" (max0 balance)
  _ <- interior "L68" "overpayment" (max0 (refunds .-. liability))
  outputs ["L29", "L42", "L43", "L66", "L67", "L68", "Net"]
