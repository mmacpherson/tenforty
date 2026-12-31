{-# LANGUAGE OverloadedStrings #-}

module MEME1040_2024
  ( meme1040_2024,
  )
where

import FormRefs
import MEME1040Facts
import MaineTax
import TablesME2024
import TenForty

meme1040_2024 :: Either FormError Form
meme1040_2024 = form "me_1040me" 2024 $ do
  defineTable maineBracketsTable2024

  -- Line 1: Federal AGI (imported from US 1040)
  let federalAgi = roundE (importForm us1040L11)
  l1 <- keyOutput "L1" "federal_agi" "Federal adjusted gross income" federalAgi

  -- Lines 2-5: Maine additions to income
  -- Schedule 1A line 1: interest from bonds of other states and their
  -- municipalities, excluded federally; Maine bonds stay exempt.
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "TaxableExemptInterest" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False scheduleSource
  exemptRounded <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  taxableExemptRounded <- interior "TaxableExemptInterestRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False taxableExemptInterestRequirement)
  requireThat (Require "me_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableExemptInterestRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.ME.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  l2 <- interior "L2" "other_state_bond_interest" (smallerOf taxableExemptRounded exemptRounded)
  l3 <- roundE <$> rawFact DollarsUnit "L3" "me_addition_529_excess" "529 plan contributions exceeding annual limit"
  l4 <- roundE <$> rawFact DollarsUnit "L4" "me_addition_pension_military" "Pension/military income included in federal return"
  l5 <- roundE <$> rawFact DollarsUnit "L5" "me_addition_other" "Other Maine additions"

  -- Schedule 1A line 3: MainePERS pick-up contributions, left out of
  -- federal wages and added back.
  mainePers <- stateFact DollarsUnit "MainePersContributions" "public_employee_414h_contributions" mainePersDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False scheduleSource
  declare (NonnegativePublicAmount "public_employee_414h_contributions")
  s1aL3 <- interior "S1A_L3" "mainepers_contributions" (roundE mainePers)

  l6 <-
    interior "L6" "me_total_additions" $
      sumOf [l2, l3, l4, l5, s1aL3]

  -- Line 7: Maine income
  l7 <-
    interior "L7" "me_income" $
      l1 .+. l6

  -- Lines 8-14: Maine subtractions from income
  l8 <- roundE <$> rawFact DollarsUnit "L8" "me_sub_pension_exclusion" "Pension income (up to $10,000)"
  l9 <- roundE <$> rawFact DollarsUnit "L9" "me_sub_military_pay" "Military pay and retirement"
  l10 <- roundE <$> rawFact DollarsUnit "L10" "me_sub_social_security" "Social security and railroad retirement benefits. Exclude benefits already subtracted from federal Form 1040 line 6b."
  l11 <- roundE <$> rawFact DollarsUnit "L11" "me_sub_state_refund" "State/local income tax refunds"
  l12 <- roundE <$> rawFact DollarsUnit "L12" "me_sub_529_earnings" "Maine 529 plan earnings"
  l13 <- roundE <$> rawFact DollarsUnit "L13" "me_sub_student_loan" "Student loan payments"
  l14 <- roundE <$> rawFact DollarsUnit "L14" "me_sub_other" "Other Maine subtractions"

  -- Schedule 1S lines 2 and 3 (and line 4 for pension income carried
  -- there): the exempt part of federal Schedule 1 other income, stated by
  -- the filer as the part Maine taxes.
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False scheduleSource
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  otherSubtracted <- interior "Schedule1IncomeSubtracted" "schedule_1_income_subtracted" (otherPositive `subtractNotBelowZero` taxableOtherRounded)
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False taxableOtherIncomeRequirement)
  requireThat (Require "me_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.ME.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")

  l15 <-
    interior "L15" "me_total_subtractions" $
      sumOf [l8, l9, roundE (importForm us1040L6b), l10, l11, l12, l13, l14, otherSubtracted]

  -- Line 16: Maine adjusted gross income
  l16 <-
    keyOutput "L16" "me_agi" "Maine adjusted gross income" $
      l7 .-. l15

  -- Line 17-19: Deductions
  -- Use larger of itemized or standard deduction
  itemized <- roundE <$> stateFact DollarsUnit "L17_itemized" "itemized_deductions" (itemizedDeductionsDescription "$35,250") [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.maine.gov/revenue/tax-return-forms/individual-income-tax-2024"
  -- Line 17: the federal standard deduction (federal Form 1040 line 12), the
  -- base amount plus a fixed amount per box checked on lines 12a-12d: 65 or
  -- older and blind, for the filer and for the spouse. The spouse's boxes
  -- count on a joint return, and on a separate return only when the
  -- spouse's exemption is claimed (the chart's MFS note), as the federal
  -- chart reads spouse_65_or_older and spouse_blind.
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Form 1040ME line 12a: filer 65 or older"
  filerBlind <- factFor BoolUnit "FilerBlind" "filer_blind" "filer-blind" allFilingStatuses [Python, Raw] "Form 1040ME line 12b: filer blind"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Form 1040ME line 12c: spouse 65 or older"
  spouseBlind <- factFor BoolUnit "SpouseBlind" "spouse_blind" "spouse-blind" allFilingStatuses [Python, Raw] "Form 1040ME line 12d: spouse blind"
  let perBox = byStatusE (fmap lit meAdditionalStandardDeduction2024)
      box checked = ifTrue checked perBox (dollars 0)
      spouseBox checked = byStatusE (byStatus (dollars 0) (box checked) (box checked) (dollars 0) (dollars 0))
  additionalStdDed <-
    interior "AddStdDed" "me_additional_std_deduction" $
      sumOf [box filer65, box filerBlind, spouseBox spouse65, spouseBox spouseBlind]
  stdDed <-
    interior "StdDed" "me_std_deduction" $
      byStatusE (fmap lit meStandardDeduction2024) .+. additionalStdDed
  deductionBeforePhaseout <-
    interior "DeductionBeforePhaseout" "deduction_before_phaseout" $
      ifPos (importForm us1040UsesItemized) (greaterOf itemized stdDed) stdDed

  -- Line 17 phase-out worksheet (Worksheet for Standard/Itemized
  -- Deductions): four-place line 5 rounded half up, whole-dollar line 7.
  l19 <-
    interior "L19" "deduction" $
      phaseoutWorksheet
        meStandardDeductionPhaseoutThreshold2024
        meStandardDeductionPhaseoutRange2024
        l16
        deductionBeforePhaseout

  -- Line 20: Maine AGI minus deductions
  l20 <-
    interior "L20" "me_agi_minus_deductions" $
      l16 `subtractNotBelowZero` l19

  -- Line 21: Personal exemption deduction (official Form 1040ME line 18).
  -- \$5,000 per line-13 exemption: one, or two on a joint return; dependents
  -- feed a credit instead. The legacy input is TOTAL pre-phase-out dollars
  -- (worksheet line 6) including that base, so take the greater of the two
  -- rather than adding them. Returns where the filer or spouse can be
  -- claimed as another's dependent are outside the supported domain: line 13
  -- then drops below the base (0 for a claimable Single/MFS/HoH/QSS filer; 0
  -- or 1 on MFJ), which max() cannot express (tenforty-avr.3).
  -- 2024 Form 1040ME instructions, PDF p.4 = printed p.4 (line 13, line 18 and
  -- its phase-out worksheet); 36 M.R.S. 5126-A.
  exemptionTotal <- roundE <$> factFor DollarsUnit "L21" "total_exemptions" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total exemption dollars before phase-out, including taxpayer/spouse"
  mandatoryExemptions <-
    interior "MandatoryExemptions" "mandatory_exemptions" $
      byStatusE (fmap lit mePersonalExemptionBase2024)
  exemptionsBeforePhaseout <-
    interior "L21_total" "total_exemptions_before_phaseout" $
      greaterOf mandatoryExemptions exemptionTotal

  -- Phase-out worksheet (Worksheet for Phaseout of Personal Exemption
  -- Deduction Amount): four-place line 5 rounded half up, whole-dollar line 7.
  l21 <-
    interior "L21_allowed" "exemptions_after_phaseout" $
      phaseoutWorksheet
        mePersonalExemptionPhaseoutThreshold2024
        mePersonalExemptionPhaseoutRange2024
        l16
        exemptionsBeforePhaseout

  -- Line 22: Maine taxable income
  _l22 <-
    keyOutput "L22" "me_taxable_income" "Maine taxable income" $
      l20 `subtractNotBelowZero` l21

  -- Line 23: Same as L22 (for tax computation)
  l23 <- interior "L23" "me_taxable_for_computation" $ line "L22"

  -- Line 24 (official line 20): the tax table below \$100,000, the printed
  -- rate schedule at and above it (MaineTax).
  l24 <-
    keyOutput "L24" "me_bracket_tax" "Maine income tax (tax table or rate schedule)" $
      maineIncomeTax maineSchedule2024 "me_brackets_2024" l23

  -- Lines 25-28: Credits
  l25 <- roundE <$> rawFact DollarsUnit "L25" "me_tax_credit_property" "Property tax fairness credit"
  l26 <- roundE <$> rawFact DollarsUnit "L26" "me_tax_credit_seed_capital" "Seed capital investment credit"
  l27 <- roundE <$> rawFact DollarsUnit "L27" "me_tax_credit_child_care" "Child care credit"
  l28 <- roundE <$> rawFact DollarsUnit "L28" "me_tax_credit_other_nonrefundable" "Other Maine nonrefundable credits"

  l29 <-
    interior "L29" "me_total_credits" $
      sumOf [l25, l26, l27, l28]

  -- Line 30: Tax after credits
  l30 <-
    interior "L30" "me_tax_after_credits" $
      l24 `subtractNotBelowZero` l29

  -- Line 31: Other taxes
  l31 <- roundE <$> rawFact DollarsUnit "L31" "me_other_taxes" "Other Maine taxes"

  -- Line 32: Total Maine tax
  l32 <-
    keyOutput "L32" "me_total_tax" "Total Maine tax" $
      l30 .+. l31

  -- Lines 33-35: Refundable credits
  l33 <- roundE <$> rawFact DollarsUnit "L33" "me_sales_tax_credit" "Sales tax fairness credit"
  l34 <- roundE <$> rawFact DollarsUnit "L34" "me_eic" "Maine earned income credit"
  l35 <- roundE <$> rawFact DollarsUnit "L35" "me_refundable_credit_other" "Other Maine refundable credits"

  l36 <-
    keyOutput "L36" "me_total_refundable_credits" "Total refundable credits" $
      sumOf [l33, l34, l35]

  -- Lines 37-39: Payments
  l37 <- roundE <$> rawFact DollarsUnit "L37" "me_withholding" "Maine income tax withheld"
  l38 <- roundE <$> rawFact DollarsUnit "L38" "me_estimated_payments" "Estimated tax payments"
  l39 <- roundE <$> rawFact DollarsUnit "L39" "me_extension_payment" "Amount paid with extension"

  l40 <-
    keyOutput "L40" "me_total_payments" "Total Maine tax payments" $
      sumOf [l37, l38, l39]

  -- Total payments + refundable credits
  l41 <-
    keyOutput "L41" "me_total_payments_and_credits" "Total payments and refundable credits" $
      l40 .+. l36

  -- Refund or amount owed
  _overpayment <-
    keyOutput "L42" "me_overpayment" "Amount overpaid" $
      l41 `excessOf` l32

  _amountOwed <-
    keyOutput "L43" "me_amount_owed" "Amount you owe" $
      l32 `subtractNotBelowZero` l41

  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] True itemizedDeductionsRequirement)

  -- Reported readings, each only where it can matter for this return.
  let choice = importForm us1040DeductionChoice
  _ <- interior "ReportFederalOptimum" "report_federal_optimum" (ifPos (importForm usScheduleAL17) (ifPos choice (dollars 0) (ifPos (dollars 0 .-. choice) (dollars 0) (dollars 1))) (dollars 0))
  _ <- interior "ReportUsObligationIncome" "report_us_obligation_income" (ifPos (importForm us1040L2b .+. importForm us1040L3b) (ifPos l32 (dollars 1) (dollars 0)) (dollars 0))
  _ <- interior "ReportMainePers" "report_mainepers_contributions" (ifPos (importForm us1040L1z) (ifTrue (present "MainePersContributions") (dollars 0) (dollars 1)) (dollars 0))
  reportedWhenLine "me.schedule_1a.line_3.no_mainepers_contributions" "state_facts.ME.public_employee_414h_contributions" "ReportMainePers" False mainePersAbsentText
  reportedWhenLine "me.itemized_deductions.federal_optimum" "standard_or_itemized" "ReportFederalOptimum" False federalOptimumText
  reportedWhenLine "me.schedule_1s.line_1.us_obligation_interest_taxed" "" "ReportUsObligationIncome" False usObligationText
  publicOutput "state_adjusted_gross_income" "L16"
  publicOutput "state_taxable_income" "L22"
  publicOutput "state_total_tax" "L32"

  outputs
    [ "L1",
      "L16",
      "L22",
      "L24",
      "L32",
      "L36",
      "L40",
      "L41",
      "L42",
      "L43"
    ]
