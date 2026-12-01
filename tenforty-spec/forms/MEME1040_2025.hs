{-# LANGUAGE OverloadedStrings #-}

module MEME1040_2025
  ( meme1040_2025,
  )
where

import FormRefs
import MaineTax
import TablesME2025
import TenForty

meme1040_2025 :: Either FormError Form
meme1040_2025 = form "me_1040me" 2025 $ do
  reportedConvention "me.itemized_deductions.federal_optimum" "standard_or_itemized" "Auto" "Auto chooses the federal deduction using federal amounts, then applies that election to Maine. It does not optimize combined federal and Maine tax. Compare explicit Standard and Itemized elections with prepared Maine itemized deductions when choosing a joint federal/state election."
  defineTable maineBracketsTable2025

  -- Line 1: Federal AGI (imported from US 1040)
  let federalAgi = roundE (importForm us1040L11)
  l1 <- keyOutput "L1" "federal_agi" "Federal adjusted gross income" federalAgi

  -- Lines 2-5: Maine additions to income
  l2 <- roundE <$> rawFact DollarsUnit "L2" "me_addition_municipal_bond_interest" "Interest on non-ME municipal bonds"
  l3 <- roundE <$> rawFact DollarsUnit "L3" "me_addition_529_excess" "529 plan contributions exceeding annual limit"
  l4 <- roundE <$> rawFact DollarsUnit "L4" "me_addition_pension_military" "Pension/military income included in federal return"
  l5 <- roundE <$> rawFact DollarsUnit "L5" "me_addition_other" "Other Maine additions"

  l6 <-
    interior "L6" "me_total_additions" $
      sumOf [l2, l3, l4, l5]

  -- Line 7: Maine income
  l7 <-
    interior "L7" "me_income" $
      l1 .+. l6

  -- Lines 8-14: Maine subtractions from income
  l8 <- roundE <$> rawFact DollarsUnit "L8" "me_sub_pension_exclusion" "Pension income (up to $10,000)"
  l9 <- roundE <$> rawFact DollarsUnit "L9" "me_sub_military_pay" "Military pay and retirement"
  l10 <- roundE <$> rawFact DollarsUnit "L10" "me_sub_social_security" "Social security and railroad retirement benefits"
  l11 <- roundE <$> rawFact DollarsUnit "L11" "me_sub_state_refund" "State/local income tax refunds"
  l12 <- roundE <$> rawFact DollarsUnit "L12" "me_sub_529_earnings" "Maine 529 plan earnings"
  l13 <- roundE <$> rawFact DollarsUnit "L13" "me_sub_student_loan" "Student loan payments"
  l14 <- roundE <$> rawFact DollarsUnit "L14" "me_sub_other" "Other Maine subtractions"

  l15 <-
    interior "L15" "me_total_subtractions" $
      sumOf [l8, l9, l10, l11, l12, l13, l14]

  -- Line 16: Maine adjusted gross income
  l16 <-
    keyOutput "L16" "me_agi" "Maine adjusted gross income" $
      l7 .-. l15

  -- Line 17-19: Deductions
  -- Use larger of itemized or standard deduction
  itemized <- roundE <$> stateFact DollarsUnit "L17_itemized" "itemized_deductions" "Prepared Maine Schedule 2 line 7 before AGI phaseout" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.maine.gov/revenue/tax-return-forms/individual-income-tax-2025"
  stdDed <-
    interior "StdDed" "me_std_deduction" $
      byStatusE (fmap lit meStandardDeduction2025)
  deductionBeforePhaseout <-
    interior "DeductionBeforePhaseout" "deduction_before_phaseout" $
      ifPos (importForm us1040UsesItemized) (greaterOf itemized stdDed) stdDed

  -- Line 17 phase-out worksheet (Worksheet for Standard/Itemized
  -- Deductions): four-place line 5 rounded half up, whole-dollar line 7.
  l19 <-
    interior "L19" "deduction" $
      phaseoutWorksheet
        meStandardDeductionPhaseoutThreshold2025
        meStandardDeductionPhaseoutRange2025
        l16
        deductionBeforePhaseout

  -- Line 20: Maine AGI minus deductions
  l20 <-
    interior "L20" "me_agi_minus_deductions" $
      l16 `subtractNotBelowZero` l19

  -- Line 21: Personal exemption deduction (official Form 1040ME line 18).
  -- \$5,150 per line-13 exemption: one, or two on a joint return; dependents
  -- feed a credit instead. The legacy input is TOTAL pre-phase-out dollars
  -- (worksheet line 6) including that base, so take the greater of the two
  -- rather than adding them. Returns where the filer or spouse can be
  -- claimed as another's dependent are outside the supported domain: line 13
  -- then drops below the base (0 for a claimable Single/MFS/HoH/QSS filer; 0
  -- or 1 on MFJ), which max() cannot express (tenforty-avr.3).
  -- 2025 Form 1040ME instructions, PDF p.5 = printed p.4 (lines 13 and 18) and
  -- PDF p.6 = printed p.5 (phase-out worksheet); 36 M.R.S. 5126-A.
  exemptionTotal <- roundE <$> factFor DollarsUnit "L21" "total_exemptions" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total exemption dollars before phase-out, including taxpayer/spouse"
  mandatoryExemptions <-
    interior "MandatoryExemptions" "mandatory_exemptions" $
      byStatusE (fmap lit mePersonalExemptionBase2025)
  exemptionsBeforePhaseout <-
    interior "L21_total" "total_exemptions_before_phaseout" $
      greaterOf mandatoryExemptions exemptionTotal

  -- Phase-out worksheet (Worksheet for Phaseout of Personal Exemption
  -- Deduction Amount): four-place line 5 rounded half up, whole-dollar line 7.
  l21 <-
    interior "L21_allowed" "exemptions_after_phaseout" $
      phaseoutWorksheet
        mePersonalExemptionPhaseoutThreshold2025
        mePersonalExemptionPhaseoutRange2025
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
      maineIncomeTax maineSchedule2025 "me_brackets_2025" l23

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
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] True "Nonzero federal itemized expenses require the separately prepared state amount.")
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
