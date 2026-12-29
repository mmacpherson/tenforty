-- | Full-year residents, 2026 Virginia Form 760 and Schedule ADJ.
-- https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2026-760-instructions.pdf
module VAForm760_2026 (va760, virginiaInputs) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import TenForty

virginiaInputs :: [Text]
virginiaInputs = map ("va_760_" <>) ["Treasury", "OtherMuni", "FlatA", "FlatB", "PartnerWages", "PartnerInterest", "PartnerPension", "PartnerUI", "PartnerBenefits", "PartnerAddition", "PartnerTreasury", "SeparateVagi", "StatePaid", "Property", "Mortgage", "ForgoAge", "SeparateAfagi", "PartnerInvestments", "PartnerOther", "AdditionalClaims", "DependentVagi", "CreditOption"]

-- Page 36. Use the same schedule for both columns of the STA worksheet.
schedule :: Table
schedule = case mkBracketTable (b 3000 0.02 :| [b 5000 0.03, b 17000 0.05, TopBracket 0.0575]) of
  Right t -> TableBracket "va_brackets_2026" t
  Left err -> error err
  where
    b cap = Bracket (byStatus cap cap cap cap cap)

va760 :: Either FormError Form
va760 = form "va_760" 2026 $ do
  defineTable schedule
  treasury <- keyInput "Treasury" "interest" "Direct US obligation interest in federal AGI"
  addition <- keyInput "OtherMuni" "interest" "Federally exempt other-state bond interest"
  flatA <- keyInput "FlatA" "primary" "Filer born on or before January 1, 1939"
  flatB <- keyInput "FlatB" "spouse" "Joint spouse born on or before January 1, 1939"
  wageB <- keyInput "PartnerWages" "wages" "Joint spouse wages"
  interestB <- keyInput "PartnerInterest" "interest" "Joint spouse taxable interest including US obligations"
  pensionB <- keyInput "PartnerPension" "pension" "Joint spouse taxable pension"
  uiB <- keyInput "PartnerUI" "unemployment" "Joint spouse unemployment"
  benefitsB <- keyInput "PartnerBenefits" "gross" "Social Security received by the joint spouse"
  addB <- keyInput "PartnerAddition" "addition" "Joint spouse other-state interest"
  treasuryB <- keyInput "PartnerTreasury" "subtraction" "Joint spouse Treasury interest"
  separate <- keyInput "SeparateVagi" "vagi" "Separate spouse VAGI for Schedule ADJ"
  additionalClaims <- keyInput "AdditionalClaims" "count" "Dependent exemptions beyond federal child credit children"
  dependentVagi <- keyInput "DependentVagi" "income" "Dependent income included on Schedule ADJ line 10"
  option <- keyInput "CreditOption" "choice" "Schedule ADJ option: 0 greater, 1 neither, 2 low income, 3 refundable"
  statePaid <- keyInput "StatePaid" "income_tax" "State income tax included in itemized expenses"
  property <- keyInput "Property" "real_estate" "Real estate tax"
  mortgage <- keyInput "Mortgage" "interest" "Allowed home mortgage interest"
  vaForgoAge <- keyInput "ForgoAge" "resident" "Forgo age deduction and older exemptions for Schedule ADJ credits"
  vaSeparateAfagi <- keyInput "SeparateAfagi" "resident" "Other spouse adjusted federal AGI for the separate age worksheet"
  partnerOther <- keyInput "PartnerOther" "income" "Joint spouse allowed Schedule E rental and cash prize income"
  vaPartnerInvestments <- keyInput "PartnerInvestments" "resident" "Joint spouse taxable dividends, IRA distributions and allowed capital gains or losses"
  let zero = dollars 0
      one = dollars 1
      limits a j m = byStatusE (fmap dollars (byStatus a j m a a))
      joint = limits 0 1 0
      fed f k = importForm (lineRef f k)
      claim = ifPos vaForgoAge zero
      a65 = claim (fed "us_schedule_1a" "Filer65")
      b65 = claim (fed "us_schedule_1a" "Spouse65")
      aBoxes = a65 .+. claim (fed "wages" "FilerBlind")
      bBoxes = b65 .+. claim (fed "wages" "SpouseBlind")
      tax x = roundE (bracketTax (tableId schedule) (max0 x))
  agi <- interior "L1" "agi" (roundE (fed "us_1040" "L11a"))
  base <- interior "L3" "base" (agi .+. addition)
  ss <- interior "L5" "social_security" (roundE (fed "wages" "L6b"))
  let ui = fed "us_schedule_1" "L7"
  sub <- interior "L7" "subtractions" (treasury .+. ui)
  -- Age worksheet, pp. 10-12. Each line 4 box is a whole-dollar entry.
  people <- interior "Claimants" "income_tested" (a65 .+. b65 .-. claim flatA .-. claim flatB)
  afagi <- interior "Afagi" "adjusted" (agi .-. ss .+. vaSeparateAfagi)
  excess <- interior "Excess" "over_limit" (afagi `subtractNotBelowZero` limits 50000 75000 75000)
  allowed <- interior "Allowed" "allowance" ((people .*. rate 12000) `subtractNotBelowZero` excess)
  let perPerson = ifGte people (dollars 2) (roundE (allowed .*. rate 0.5)) allowed
      deduction aged flat = ifPos (claim flat) (dollars 12000) (ifPos aged perPerson zero)
  ageA <- interior "AgeA" "primary" (deduction a65 flatA)
  ageB <- interior "AgeB" "spouse" (deduction b65 flatB)
  age <- interior "L4" "age" (ageA .+. ageB)
  subs <- interior "L8" "subtractions" (age .+. ss .+. sub)
  vagi <- interior "L9" "vagi" (base .-. subs)
  -- Schedule A lines 17-19. Only taxes and mortgage interest in scope.
  let elected = fed "us_schedule_a" "Selected"
      threshold = byStatusE (fmap dollars (byStatus 340750 408900 204450 374800 408900))
      incomeTax = smallerOf statePaid (limits 40400 40400 20200)
      expenses = incomeTax .+. property .+. mortgage
  over <- interior "Pease7" "excess" (agi `subtractNotBelowZero` threshold)
  reduction <- interior "Pease9" "reduction" (smallerOf (expenses .*. rate 0.8) (over .*. rate 0.03))
  mills <- interior "Mills" "thousandths" (ifPos expenses (roundE (dollars 1000 .*. (reduction ./. expenses))) zero)
  a17 <- interior "A17" "total" (roundE (expenses .-. reduction))
  a18 <- interior "A18" "state" (roundE (incomeTax .-. incomeTax .*. (mills ./. dollars 1000)))
  itemized <- interior "L10" "itemized" (ifPos elected (a17 `subtractNotBelowZero` a18) zero)
  standard <- interior "L11" "standard" (ifPos elected zero (limits 8750 17500 8750))
  count <- interior "Count" "personal" (one .+. joint .+. fed "us_form_8812" "L4" .+. additionalClaims)
  boxes <- interior "Boxes" "additional" (aBoxes .+. bBoxes)
  exemptions <- interior "L12" "exemptions" (count .*. rate 930 .+. boxes .*. rate 800)
  deductions <- interior "L14" "deductions" (itemized .+. standard .+. exemptions)
  ti <- interior "L15" "income" (vagi .-. deductions)
  filed <- interior "Required" "required" (ifGte vagi (limits 11950 23900 11950) one zero)
  regular <- interior "L16" "regular" (ifPos filed (tax ti) zero)
  -- Separate VAGI and spouse tax adjustment, pp. 13-14.
  -- Allocate the rounded taxable amount in proportion to benefits.
  -- The same share enters and leaves separate VAGI.
  let gross = fed "wages" "Untaxed" .+. fed "wages" "L6b"
      ssB = ifPos gross (ss .-. roundE (ss .*. ((gross .-. benefitsB) ./. gross))) zero
      businessB = fed "us_schedule_1" "SecondBusiness" .-. fed "us_schedule_se_b" "L13"
  -- Separate-income worksheet line 10 follows each Schedule SE owner.
  fagiB <- interior "FagiB" "spouse" (roundE (sumOf [wageB, interestB, pensionB, ssB, uiB, vaPartnerInvestments, partnerOther, businessB]))
  subB <- interior "SubB" "spouse" (sumOf [ageB, ssB, treasuryB, uiB])
  separateB <- interior "VagiB" "spouse" (fagiB .+. addB .-. subB)
  separateA <- interior "VagiA" "primary" (vagi .-. separateB)
  let adjusted x flags = x .-. (dollars 930 .+. flags .*. rate 800)
  smaller <- interior "Sta5" "smaller" (smallerOf (adjusted separateA aBoxes) (adjusted separateB bBoxes))
  remainder <- interior "Sta6" "remaining" (ti `subtractNotBelowZero` smaller)
  half <- interior "Sta7" "half" (ti .*. rate 0.5)
  first <- interior "Sta8" "lower" (tax (smallerOf smaller half))
  second <- interior "Sta9" "higher" (tax (greaterOf remainder half))
  combined <- interior "Sta10" "combined" (first .+. second)
  let cap = dollars 259
      computed = smallerOf cap (regular `subtractNotBelowZero` combined)
      shortcut = smallerOf (smaller .-. dollars 17000) (ti .-. dollars 34000)
      applies = smallerOf joint (smallerOf smaller (ti .-. dollars 3000))
  sta <- interior "L17" "adjustment" (ifPos applies (ifPos shortcut cap computed) zero)
  net <- interior "L18" "net" (regular .-. sta)
  -- Schedule ADJ pp. 26-27. Favor the refundable payment on positive ties.
  family <- interior "Family" "members" (count .+. limits 0 0 1)
  familyIncome <- interior "FamilyVagi" "income" (vagi .+. separate .+. dependentVagi)
  poverty <- interior "Poverty" "guideline" (dollars 15960 .+. (family .-. one) .*. rate 5680)
  let permitted = ifPos boxes zero
  lic <- interior "Adj13" "low_income" (permitted (ifGte poverty familyIncome (count .*. rate 300) zero))
  eic <- interior "Adj14" "federal" (permitted (fed "refunds" "L27a"))
  credit <- interior "Adj16b" "eitc" (roundE (eic .*. rate 0.2))
  limited <- interior "Limited" "allowed" (smallerOf lic net)
  _ <- interior "Tie" "tie" (ifPos credit (ifGte limited credit (ifGte credit limited one zero) zero) zero)
  let choose low refundable automatic = ifPos option (ifGte option (dollars 3) refundable (ifGte option (dollars 2) low zero)) automatic
  chosen <- interior "L23" "credit" (choose limited credit (greaterOf limited credit))
  nonref <- interior "Nonref" "nonrefundable" (choose limited zero (ifPos (limited .-. credit) limited zero))
  _ <- interior "After" "after" (net .-. nonref)
  _ <- interior "Refundable" "payment" (chosen .-. nonref)
  _ <- interior "L27" "due" (net `subtractNotBelowZero` chosen)
  _ <- interior "L28" "overpayment" (chosen `subtractNotBelowZero` net)
  outputs ["L9", "L15", "L16", "L17", "L18", "L23", "After", "Refundable", "L27", "L28"]
