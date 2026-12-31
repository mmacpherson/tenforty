{-# LANGUAGE OverloadedStrings #-}

-- | Virginia Form 760, resident return, lines 1-18 (2024 and 2025).
--
-- Sources, by year: Form 760 Resident Individual Income Tax Instructions,
-- https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf
-- and .../2025-760-instructions.pdf (printed pages; same positions both
-- years), and Form 760 itself.
--
-- * Filing status (p. 8; tax.virginia.gov/filing-status): federal Single, Head
--   of Household and Qualifying Widow(er) file Virginia Filing Status 1.
-- * Rounding (p. 9): every amount entered is rounded to the nearest dollar,
--   50 cents up. Line 16 is "round to whole dollars" on the form.
-- * Exemptions (p. 8): Section A is $930 for you, your spouse on Filing Status
--   2 only (form label "Spouse if Filing Status 2"), and each dependent;
--   Section B is $800 per 65-or-over or blind box. 65 or over means 65 on or
--   before January 1 of the following year, the same people as the federal
--   65-or-older test.
-- * Age deduction (pp. 9-10, worksheet p. 10): born on or before January 1,
--   1939, $12,000 each; born January 2, 1939 through January 1, 1960 (2024)
--   or 1961 (2025), $12,000 per income-based claimant, reduced $1 per $1 of
--   AFAGI over $50,000 (Single) or the married couple's joint AFAGI over
--   $75,000. AFAGI is FAGI with conformity adjustments, less taxable Social
--   Security and Tier 1 benefits; tenforty's inputs carry neither.
-- * Deductions (p. 11): itemize on Virginia exactly when the federal return
--   itemized (Virginia Schedule A line 19); otherwise the standard deduction.
-- * Line 9 threshold (pp. 3, 11): below $11,950 (Filing Status 1 and 3) or
--   $23,900 (Filing Status 2) the tax on lines 16 and 18 is $0.
-- * Line 16 (p. 13): the tax table or the rate schedule (p. 35), at the
--   filer's option; this computes the rate schedule.
-- * Line 17, Spouse Tax Adjustment (pp. 12-13): Filing Status 2 only, from the
--   STA Worksheet using the spouse's VAGI, at most $259.
-- * Line 23 and Schedule ADJ lines 10-17 (p. 24): the Credit for Low-Income
--   Individuals ($300 per Section A exemption when family VAGI is at or under
--   the poverty guideline), for 2024 the nonrefundable 20% earned income
--   credit, and the refundable earned income credit (15% for 2024, 20% for
--   2025). Nobody on a return claiming the age deduction or the 65-or-over
--   exemption may claim any of them. The filer takes the option worth more;
--   only a nonrefundable credit enters state_total_tax.
module VirginiaForm760
  ( VirginiaYear (..),
    virginiaForm760,
  )
where

import Data.Text (Text)
import FormRefs
import TenForty

data VirginiaYear = VirginiaYear
  { vyYear :: Int,
    -- | Poverty guideline for one exemption, and the step per additional one.
    vyPovertyGuideline :: Rational,
    vyPovertyStep :: Rational,
    -- | Schedule ADJ line 15: the nonrefundable earned income credit rate
    -- (2024: 20%; 2025: reserved, 0).
    vyNonrefundableEitcRate :: Rational,
    -- | Schedule ADJ line 16b: the refundable earned income credit rate.
    vyRefundableEitcRate :: Rational,
    -- | Federal AGI at and above which no federal earned income credit is
    -- possible: the three-child completed phase-out, Single and Joint.
    vyEitcLimitSingle :: Rational,
    vyEitcLimitJoint :: Rational,
    vyBrackets :: Table,
    vyStandardDeduction :: ByStatus (Amount Dollars),
    vyPersonalExemption :: Amount Dollars,
    vyAgeOrBlindExemption :: Amount Dollars,
    vyInstructions :: Text
  }

virginiaForm760 :: VirginiaYear -> Either FormError Form
virginiaForm760 year = form "va_760" (vyYear year) $ do
  let table = vyBrackets year
      tableName = tableId table
      scheduleTax income = roundE (bracketTax tableName income)
      source = vyInstructions year
      jointOnly value = byStatusE (byStatus (dollars 0) value (dollars 0) (dollars 0) (dollars 0))
      count flag = ifTrue flag (dollars 1) (dollars 0)
      zeroIfAbsent = [(status, ZeroIfAbsent) | status <- allFilingStatuses]
  defineTable table
  -- Reported only on an Auto return with federal itemized expenses: with none,
  -- the standard deduction is the only election and there is nothing to choose.
  let deductionChoice = importForm us1040DeductionChoice
  _ <- interior "ReportFederalOptimum" "report_federal_optimum" (ifPos (importForm usScheduleAL17) (ifPos deductionChoice (dollars 0) (ifPos (dollars 0 .-. deductionChoice) (dollars 0) (dollars 1))) (dollars 0))
  reportedWhenLine "va.itemized_deductions.federal_optimum" "standard_or_itemized" "ReportFederalOptimum" False "Auto chooses the federal deduction using federal amounts, then applies that election to Virginia, which must follow it. It does not optimize combined federal and Virginia tax. Compare explicit Standard and Itemized elections with the prepared Virginia Schedule A amount when choosing a joint federal/state election."

  l1 <- keyOutput "L1" "federal_agi" "Federal adjusted gross income" (roundE (importForm us1040L11))
  otherAdditions <- roundE <$> rawFact DollarsUnit "L2" "additions" "Additions from Schedule ADJ line 3 other than line 1 interest, which state_facts.VA.taxable_exempt_interest supplies"
  exemptInterest <- interior "ExemptInterestRounded" "tax_exempt_interest_rounded" (roundE (importForm us1040L2a))
  taxableExempt <- stateFact DollarsUnit "AdjL1Prepared" "taxable_exempt_interest" taxableExemptInterestDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Virginia taxes (other states' obligations), which the federal amount does not identify.")
  adjL1 <- interior "AdjL1" "other_state_obligation_interest" (roundE taxableExempt)
  requireThat (Require "va_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "AdjL1") (IntegerLine "ExemptInterestRounded")] "state_facts.VA.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  l2 <- interior "L2Total" "total_additions" (otherAdditions .+. adjL1)
  l3 <- interior "L3" "fagi_plus_additions" (l1 .+. l2)

  -- Lines 5 and 6: the part of federal Schedule 1 other income that Virginia
  -- does not tax. taxable_social_security is the Social Security part of it
  -- (line 5); the rest is entered on line 6.
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part Virginia taxes, which the federal aggregate does not identify.")
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  exemptOther <- interior "ExemptOtherIncome" "exempt_other_income" (otherPositive `subtractNotBelowZero` taxableOtherRounded)
  taxableSocialSecurity <- stateFact DollarsUnit "TaxableSocialSecurity" "taxable_social_security" taxableSocialSecurityDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "taxable_social_security")
  socialSecurityRounded <- interior "TaxableSocialSecurityRounded" "taxable_social_security_rounded" (roundE taxableSocialSecurity)
  requireThat (Require "va_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.VA.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  requireThat (Require "va_taxable_social_security_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableSocialSecurityRounded") (IntegerDifference (IntegerLine "Schedule1IncomePositive") (IntegerLine "TaxableOtherIncomeRounded"))] "state_facts.VA.taxable_social_security cannot exceed the part of schedule_1_income Virginia does not tax (schedule_1_income less taxable_other_income).")
  rawSocialSecurity <- roundE <$> rawFact DollarsUnit "L5" "social_security" "Taxable Social Security and Tier 1 Railroad Retirement benefits not in schedule_1_income. Exclude benefits already subtracted from federal Form 1040 line 6b."
  rawRefund <- roundE <$> rawFact DollarsUnit "L6" "state_tax_refund" "State income tax refund or overpayment credit not in schedule_1_income"
  l5 <- interior "L5Total" "social_security_subtraction" (roundE (importForm us1040L6b) .+. rawSocialSecurity .+. socialSecurityRounded)
  l6 <- interior "L6Total" "state_tax_refund_subtraction" (rawRefund .+. (exemptOther .-. socialSecurityRounded))

  -- Line 4: age deduction. Married filing separately is refused below, because
  -- its income test uses both spouses' AFAGI.
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "You 65 or over box: age 65 on or before January 1 of the following year"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Spouse 65 or over box (Filing Status 2)"
  filerBorn1939 <- stateFact BoolUnit "FilerBornBefore1939" "filer_born_on_or_before_january_1_1939" filerBornDescription [(status, SilentBaseline False source uncommonBorn1939) | status <- allFilingStatuses] False source
  spouseBorn1939 <- stateFact BoolUnit "SpouseBornBefore1939" "spouse_born_on_or_before_january_1_1939" spouseBornDescription [(status, SilentBaseline False source uncommonBorn1939) | status <- [MarriedJoint, MarriedSeparate]] False source
  let spouseAge = jointOnly (count spouse65)
      spouseFlat = jointOnly (count spouseBorn1939)
      flatClaimants = count filerBorn1939 .+. spouseFlat
      incomeClaimants = (count filer65 .-. count filerBorn1939) .+. (spouseAge .-. spouseFlat)
      incomeLimit = byStatusE (byStatus (dollars 50000) (dollars 75000) (dollars 75000) (dollars 50000) (dollars 50000))
  -- AFAGI: federal AGI less taxable Social Security and Tier 1 benefits.
  ageExcess <- interior "AgeIncomeExcess" "age_income_excess" ((l1 .-. l5) `excessOf` incomeLimit)
  let incomeBased = max0 ((incomeClaimants .*. rate 12000) .-. ageExcess)
      -- Worksheet line 15 and Dollar Amounts (pp. 9–10): enter
      -- each spouse's half in a separate whole-dollar box.
      entered = ifGte incomeClaimants (dollars 2) (roundE (incomeBased .*. rate 0.5) .*. rate 2) incomeBased
  l4 <- interior "L4" "age_deduction" ((flatClaimants .*. rate 12000) .+. entered)
  l7 <- roundE <$> rawFact DollarsUnit "L7" "subtractions" "Subtractions from Schedule ADJ line 7"
  l8 <- interior "L8" "total_subtractions" (sumOf [l4, l5, l6, l7])
  l9 <- keyOutput "L9" "va_agi" "Virginia adjusted gross income" (l3 .-. l8)

  -- Lines 10-11: Virginia follows the federal election, even where the
  -- other deduction would be larger.
  itemized <- roundE <$> stateFact DollarsUnit "L10_prepared" "itemized_deductions" "Prepared Virginia Schedule A line 19" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False source
  let federalItemized = importForm us1040UsesItemized
  l10 <- interior "L10" "itemized_deductions" (ifPos federalItemized itemized (dollars 0))
  l11 <- interior "L11" "standard_deduction" (ifPos federalItemized (dollars 0) (byStatusE (fmap lit (vyStandardDeduction year))))

  -- Line 12: Section A plus Section B. dependent_exemptions is the legacy
  -- Section A total including the personal base; the greater is taken.
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Dependents claimed on the federal return (Section A Dependents box)"
  sectionATotal <- roundE <$> factFor DollarsUnit "L12A_total" "section_a_total" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total Section A dollars including you and, on Filing Status 2, your spouse"
  let sectionABoxes = sumOf [dollars 1, jointOnly (dollars 1), max0 (asDollars dependents)]
      personal = lit (vyPersonalExemption year)
      ageOrBlind = lit (vyAgeOrBlindExemption year)
  mandatory <- interior "MandatoryExemptions" "mandatory_exemptions" (sectionABoxes .*. (personal ./. dollars 1))
  sectionA <- interior "L12A" "section_a" (greaterOf mandatory sectionATotal)
  sectionB <- interior "L12B" "section_b" ((count filer65 .+. spouseAge) .*. (ageOrBlind ./. dollars 1))
  l12 <- interior "L12" "exemptions" (sectionA .+. sectionB)
  l13 <- roundE <$> rawFact DollarsUnit "L13" "adj_deductions" "Deductions from Schedule ADJ line 9"
  l14 <- interior "L14" "total_deductions" (sumOf [l10, l11, l12, l13])
  l15 <- keyOutput "L15" "va_taxable_income" "Virginia taxable income (not below zero)" (l9 `subtractNotBelowZero` l14)

  filingThreshold <- interior "FilingThreshold" "filing_threshold" (byStatusE (byStatus (dollars 11950) (dollars 23900) (dollars 11950) (dollars 11950) (dollars 11950)))
  l16 <- keyOutput "L16" "va_tax" "Tax from the rate schedule, whole dollars" (ifGte l9 filingThreshold (scheduleTax l15) (dollars 0))

  -- Line 17: Spouse Tax Adjustment Worksheet, Filing Status 2.
  spouseVagi <- stateFact DollarsUnit "SpouseVAGI" "spouse_virginia_adjusted_gross_income" spouseVagiDescription [(MarriedJoint, Required)] True source
  let filerVagi = l9 .-. spouseVagi
      filerSeparate = filerVagi .-. (personal .+. count filer65 .*. (ageOrBlind ./. dollars 1))
      spouseSeparate = spouseVagi .-. (personal .+. count spouse65 .*. (ageOrBlind ./. dollars 1))
      smaller = minE filerSeparate spouseSeparate
      half = l15 .*. rate (1 / 2)
      remainder = l15 `subtractNotBelowZero` smaller
      separateTax = scheduleTax (minE smaller half) .+. scheduleTax (maxE remainder half)
      computedAdjustment = minE (dollars 259) (l16 `subtractNotBelowZero` separateTax)
      maximumAdjustment = ifPos (smaller .-. dollars 17000) (ifPos (l15 .-. dollars 34000) (dollars 259) computedAdjustment) computedAdjustment
      adjustment = ifPos filerSeparate (ifPos spouseSeparate (ifPos (l15 .-. dollars 3000) maximumAdjustment (dollars 0)) (dollars 0)) (dollars 0)
  l17 <- interior "L17" "spouse_tax_adjustment" (jointOnly adjustment)
  l18 <- keyOutput "L18" "net_tax" "Net amount of tax" (l16 .-. l17)

  -- Schedule ADJ lines 10-17, Form 760 line 23. Family VAGI is line 9: the
  -- return's VAGI, with dependents taken to have no Virginia income (reported).
  -- Status 3 lacks spouse VAGI for line 13. Line 14 allocates the EIC by
  -- qualifying earnings, all the filer's on a federal separate return.
  -- Any age deduction or 65-or-over exemption on the return disqualifies it.
  let disqualified = ifPos (sectionB .+. l4) (dollars 1) (dollars 0)
      separate = byStatusE (byStatus (dollars 0) (dollars 0) (dollars 1) (dollars 0) (dollars 0))
      eligible = ifPos disqualified (dollars 0) (dollars 1 .-. separate)
      povertyFor count = dollars (vyPovertyGuideline year) .+. ((count .-. dollars 1) .*. rate (vyPovertyStep year))
      ownBoxes = dollars 1 .+. jointOnly (dollars 1)
  creditCount <- interior "AdjL12" "credit_exemptions" (greaterOf sectionABoxes (floorE ((sectionATotal .+. dollars (1 / 2)) .*. (dollars 1 ./. personal))))
  guideline <- interior "AdjPovertyGuideline" "poverty_guideline" (povertyFor creditCount)
  adjL13 <- interior "AdjL13" "low_income_credit" (ifPos eligible (ifGte guideline l9 (creditCount .*. rate 300) (dollars 0)) (dollars 0))
  federalEitc <- interior "FederalEitc" "federal_eitc" (roundE (importForm usScheduleEicEitc))
  adjL14 <- interior "AdjL14" "federal_eitc_claimed" (ifPos disqualified (dollars 0) federalEitc)
  adjL15 <- interior "AdjL15" "nonrefundable_eitc" (roundE (adjL14 .*. rate (vyNonrefundableEitcRate year)))
  adjL16a <- interior "AdjL16a" "nonrefundable_option" (greaterOf adjL13 adjL15)
  adjL16b <- interior "AdjL16b" "refundable_eitc" (roundE (adjL14 .*. rate (vyRefundableEitcRate year)))
  nonrefundableOption <- interior "NonrefundableOption" "nonrefundable_option_allowed" (minE adjL16a (max0 l18))
  refundableChosen <- interior "RefundableChosen" "refundable_option_chosen" (ifPos (adjL16b .-. nonrefundableOption) (dollars 1) (dollars 0))
  _ <- keyOutput "L23" "low_income_or_eic_credit" "Credit for Low-Income Individuals or Virginia earned income credit (Schedule ADJ line 17)" (ifPos refundableChosen adjL16b nonrefundableOption)
  nonrefundableCredit <- interior "L23Nonrefundable" "nonrefundable_credit" (ifPos refundableChosen (dollars 0) nonrefundableOption)
  _ <- keyOutput "RefundableCredit" "refundable_eic" "Refundable Virginia earned income credit, a payment outside state_total_tax" (ifPos refundableChosen adjL16b (dollars 0))
  _ <- keyOutput "TaxAfterCredits" "tax_after_nonrefundable_credits" "Line 18 less the nonrefundable line 23 credit" (l18 .-. nonrefundableCredit)

  -- Indicator lines for the reported assumptions.
  taxDue <- interior "TaxDue" "tax_due_indicator" (ifPos l18 (dollars 1) (dollars 0))
  _ <- interior "ReportDependentIncome" "report_dependent_income" (ifPos (creditCount .-. ownBoxes) (ifPos adjL13 taxDue (dollars 0)) (dollars 0))
  _ <- interior "ReportSeparateSpouseIncome" "report_separate_spouse_income" (ifPos separate (ifPos disqualified (dollars 0) (ifGte (povertyFor (creditCount .+. dollars 1)) l9 taxDue (dollars 0))) (dollars 0))
  let eitcLimit = byStatusE (byStatus (dollars (vyEitcLimitSingle year)) (dollars (vyEitcLimitJoint year)) (dollars (vyEitcLimitSingle year)) (dollars (vyEitcLimitSingle year)) (dollars (vyEitcLimitSingle year)))
  _ <- interior "ReportEicUndetermined" "report_eic_undetermined" (ifPos disqualified (dollars 0) (ifGte l1 eitcLimit (dollars 0) (ifPos separate (dollars 1) taxDue)))
  _ <- interior "ReportAgeBenefitsTaken" "report_age_benefits_taken" (ifPos (dollars 1 .-. separate) (ifPos sectionB (ifPos federalEitc (dollars 1) (ifGte guideline (l9 .+. l4) (dollars 1) (dollars 0))) (dollars 0)) (dollars 0))
  _ <- interior "ReportFilerBornLater" "report_filer_born_later" (ifPos ageExcess (ifTrue (present "FilerBornBefore1939") (dollars 0) (count filer65)) (dollars 0))
  _ <- interior "ReportSpouseBornLater" "report_spouse_born_later" (ifPos ageExcess (ifTrue (present "SpouseBornBefore1939") (dollars 0) spouseAge) (dollars 0))
  _ <- interior "ReportUsObligationIncome" "report_us_obligation_income" (ifPos (importForm us1040L2b .+. importForm us1040L3b) (dollars 1) (dollars 0))
  _ <- interior "ReportNoSocialSecurity" "report_no_social_security" (ifPos exemptOther (ifPos ageExcess (ifTrue (present "TaxableSocialSecurity") (dollars 0) (ifPos incomeClaimants (dollars 1) (dollars 0))) (dollars 0)) (dollars 0))

  _ <- keyOutput "L15BracketRate" "va_bracket_rate" "Rate-schedule bracket at taxable income" (dollars 1 .*. bracketRateAt table l15)

  requireThat (Require "va_mfs_age_deduction" [MarriedSeparate] [] [] [Equal (IntegerDifference (IntegerLine "Filer65") (IntegerLine "FilerBornBefore1939")) (IntegerLiteral 0), Equal (IntegerDifference (IntegerLine "Spouse65") (IntegerLine "SpouseBornBefore1939")) (IntegerLiteral 0)] "Virginia married filing separately with filer_65_or_older or spouse_65_or_older is computed only for a person born on or before January 1, 1939, whose $12,000 age deduction has no income test: pass state_facts.VA(filer_born_on_or_before_january_1_1939=True) or spouse_born_on_or_before_january_1_1939=True if that is so. For anyone born later the deduction tests the couple's joint adjusted federal AGI, and the spouse's income is not an input here: compute the couple as Married/Joint with state_facts.VA(spouse_virginia_adjusted_gross_income=...), or prepare the separate Virginia return elsewhere.")
  requireThat (Require "va_filer_born_1939_is_65" allFilingStatuses [] ["FilerBornBefore1939"] [Equal (IntegerLine "Filer65") (IntegerLiteral 1)] "state_facts.VA.filer_born_on_or_before_january_1_1939=True requires filer_65_or_older=True.")
  requireThat (Require "va_spouse_born_1939_is_65" [MarriedJoint, MarriedSeparate] [] ["SpouseBornBefore1939"] [Equal (IntegerLine "Spouse65") (IntegerLiteral 1)] "state_facts.VA.spouse_born_on_or_before_january_1_1939=True requires spouse_65_or_older=True.")
  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] True "Nonzero federal itemized expenses require the prepared Virginia Schedule A line 19 amount.")
  -- RequiredWhen above rules out an omitted amount with any nonzero federal expense.
  reportedWhen
    "va.itemized_deductions.zero_assumed"
    "state_facts.VA.itemized_deductions"
    (ReportInteger 0)
    (ReportAll [ReportForcedItemized, ReportNot (ReportStatePresent "itemized_deductions")])
    "Virginia follows the federal itemizing election (Form 760 lines 10-11). The federal itemized deductions supplied are zero, so Virginia Schedule A line 19 is taken as zero. Pass state_facts.VA(itemized_deductions=...) to give a different amount."
  planningNeedsOwner "va_perturbation_ownership" [MarriedJoint] ["wages", "taxable-interest", "ordinary-dividends", "qualified-dividends", "short-term-gain", "long-term-gain", "business-income", "rental-income", "other-schedule-1-income"] "VA MFJ state/total-tax income derivatives and solves need to know which spouse owns the hypothetical change, because the Spouse Tax Adjustment depends on the spouse's VAGI, which is a fixed fact. Explicit federal-only outputs are supported."
  publicOutput "state_adjusted_gross_income" "L9"
  publicOutput "state_taxable_income" "L15"
  publicOutput "state_total_tax" "TaxAfterCredits"
  publicOutput "state_tax_bracket" "L15BracketRate"
  outputs ["L1", "L4", "L9", "L12", "L15", "L16", "L17", "L18", "L23", "RefundableCredit"]
  reportedWhenLine "va.credit.dependents_without_virginia_income" "" "ReportDependentIncome" False "The Credit for Low-Income Individuals takes family VAGI as this return's Virginia AGI (Form 760 line 9): the dependents are taken to have no Virginia income of their own. Schedule ADJ line 10 adds each dependent's VAGI; if a dependent had income, family VAGI is larger and the credit may not apply."
  reportedWhenLine "va.credit.married_separate_spouse_income" "" "ReportSeparateSpouseIncome" False "No Credit for Low-Income Individuals is computed on a married-filing-separately return: Schedule ADJ line 10 adds the spouse's VAGI to family VAGI, and it is not an input. The filer's own VAGI is at or under the poverty guideline, so the credit ($300 per exemption, against the tax) may be available; only one spouse may claim it."
  reportedWhenLine "va.credit.refundable_eic_chosen" "" "RefundableChosen" False "Virginia's refundable earned income credit (Schedule ADJ line 16b) is worth more than the nonrefundable option, so Schedule ADJ line 17 and Form 760 line 23 take it. It is paid like a payment, so state_total_tax is line 18 with no line 23 credit; the refundable credit is the stated percentage of federal_earned_income_credit (2024: 15%, 2025: 20%)."
  reportedWhenLine "va.credit.federal_eic_not_determined" "eitc_eligible" "ReportEicUndetermined" True "The federal earned income credit is not determined, so Virginia's earned income credit options (Schedule ADJ lines 14-16b) are computed as 0: only an available low-income credit enters state_total_tax. With a federal credit, the filer may take a larger nonrefundable credit (2024) or the refundable credit instead. Supply eitc_eligible, num_eitc_children and applicable separate-parent facts to compute them."
  reportedWhenLine "va.credit.age_benefits_claimed" "" "ReportAgeBenefitsTaken" False "The return claims the age deduction and the 65-or-over exemption, which bar the Credit for Low-Income Individuals and both Virginia earned income credits. Virginia lets the filer give up the age benefits to claim a credit instead; that alternative is not computed. Here it might be worth comparing: the return has a federal earned income credit, or its VAGI before the age deduction is at or under the poverty guideline."
  reportedWhenLine "va.age_deduction.filer_born_after_january_1_1939" "state_facts.VA.filer_born_on_or_before_january_1_1939" "ReportFilerBornLater" False "The filer's age deduction is income-tested and reduced by income: the filer is taken to have been born after January 1, 1939. Someone born on or before that date gets $12,000 with no income test; pass state_facts.VA(filer_born_on_or_before_january_1_1939=True) if so."
  reportedWhenLine "va.age_deduction.spouse_born_after_january_1_1939" "state_facts.VA.spouse_born_on_or_before_january_1_1939" "ReportSpouseBornLater" False "The spouse's age deduction is income-tested and reduced by income: the spouse is taken to have been born after January 1, 1939. Someone born on or before that date gets $12,000 with no income test; pass state_facts.VA(spouse_born_on_or_before_january_1_1939=True) if so."
  reportedWhenLine "va.schedule_adj.line_4.no_us_obligation_income" "" "ReportUsObligationIncome" False "Schedule ADJ line 4, the subtraction for interest, dividends and gains from U.S. obligations (Treasury bills, notes and bonds, savings bonds, and fund dividends from them), is taken as 0: no input says how much of taxable_interest or ordinary_dividends came from them. Virginia does not tax that income, so if any of it did, Virginia tax is overstated by up to 5.75% of that amount (tenforty-s48h.91)."
  reportedWhenLine "va.age_deduction.no_social_security_in_exempt_income" "state_facts.VA.taxable_social_security" "ReportNoSocialSecurity" False "The age deduction's income test uses adjusted federal AGI, which excludes taxable Social Security and Tier 1 benefits. None of the exempt part of schedule_1_income is taken to be Social Security, so the test uses the full federal AGI and the deduction may be understated. Pass state_facts.VA(taxable_social_security=...) with the Social Security part."
  where
    filerBornDescription = "True when the filer was born on or before January 1, 1939: the Virginia age deduction is then $12,000 with no income test (Form 760 instructions, Line 4). Requires filer_65_or_older=True. Absent means born later: the income-based age deduction applies to a filer 65 or older, reported where income reduced it. On married filing separately it is how a 65-or-older filer is computed at all."
    spouseBornDescription = "True when the spouse was born on or before January 1, 1939. On a Filing Status 2 return the spouse's age deduction is then $12,000 with no income test; on married filing separately the spouse claims it on their own return, and the fact only lets spouse_65_or_older be computed. Requires spouse_65_or_older=True. Absent means born later, reported where income reduced the deduction."
    uncommonBorn1939 = "Filers 86 or older are an uncommon special circumstance the caller knows; the difference arises only above the income-based phase-out start."
    taxableExemptInterestDescription = "The part of tax_exempt_interest (federal Form 1040 line 2a) that Virginia taxes: interest and exempt-interest dividends from obligations of other states and their subdivisions, added on Schedule ADJ line 1 and so on Form 760 line 2. Interest on Virginia and U.S. obligations stays exempt. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it. At most tax_exempt_interest."
    taxableOtherIncomeDescription = "The part of schedule_1_income (federal Schedule 1 other income) that Virginia taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. Virginia does not tax Social Security and Tier 1 Railroad Retirement benefits (Form 760 line 5) or state income tax refunds (line 6): the rest of a positive schedule_1_income is subtracted on those lines, the taxable_social_security part on line 5 and the remainder on line 6. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say how Virginia treats it."
    taxableSocialSecurityDescription = "The part of schedule_1_income that is taxable Social Security or Tier 1 Railroad Retirement benefits, nonnegative, at most schedule_1_income less taxable_other_income. It is subtracted on Form 760 line 5 and lowers the adjusted federal AGI that the age deduction's income test uses (instructions, Line 4). Optional: absent means none of the exempt part is Social Security, which is reported where it can lower an income-tested age deduction."
    spouseVagiDescription = "The spouse's Virginia adjusted gross income on a Filing Status 2 (joint) return: the amount entered in the Line 17 box, column 2 of the Spouse Tax Adjustment Worksheet line 1 (separate VAGI worksheet line 19). It includes the spouse's share of income, additions and subtractions, including the spouse's age deduction. The filer's VAGI is line 9 less this amount. Finite signed whole dollars; explicit 0 (a one-earner couple) is supplied, None is missing and refused. The Spouse Tax Adjustment is computed from it, at most $259."
