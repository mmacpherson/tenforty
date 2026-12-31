{-# LANGUAGE OverloadedStrings #-}

module ORForm40_2025
  ( orForm40_2025,
  )
where

import Data.Text (Text)
import FormRefs
import ORForm40Facts
import SeparateSpouseDeduction
import TablesOR2025
import TenForty

orSource :: Text
orSource = "https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2025.pdf"

orForm40_2025 :: Either FormError Form
orForm40_2025 = form "or_40" 2025 $ do
  defineTable oregonBracketsTable2025

  -- OR-40 instructions p.14 require whole-dollar entries before arithmetic.
  -- Line 7: Federal AGI (imported from US 1040)
  let federalAgi = roundE $ importForm us1040L11
  l7 <- keyOutput "L7" "federal_agi" "Federal adjusted gross income" federalAgi

  -- Lines 8-12: Oregon additions to income
  l8 <- roundE <$> rawFact DollarsUnit "L8" "or_addition_interest" "Interest from obligations of other states"
  l9 <- roundE <$> rawFact DollarsUnit "L9" "or_addition_federal_sub" "Federal income tax subtracted on last year's OR return"
  l10 <- roundE <$> rawFact DollarsUnit "L10" "or_addition_depreciation" "Depreciation adjustments"
  l11 <- roundE <$> rawFact DollarsUnit "L11" "or_addition_other" "Other additions to income"

  -- Schedule OR-ASC addition code 158: interest on other states' bonds
  -- that the federal return excludes; Oregon bonds stay exempt.
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "OtherStateBondInterest" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False orSource
  exemptRounded <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  taxableExemptRounded <- interior "OtherStateBondInterestRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  code158 <- interior "Code158" "other_state_bond_interest" (smallerOf taxableExemptRounded exemptRounded)

  l12 <-
    interior "L12" "or_total_additions" $
      sumOf [l8, code158, l9, l10, l11]

  -- Lines 13-19: Oregon subtractions from income
  l13 <- roundE <$> rawFact DollarsUnit "L13" "or_sub_state_refund" "State income tax refund from prior year"
  l14 <- roundE <$> rawFact DollarsUnit "L14" "or_sub_us_interest" "Interest from U.S. obligations"
  l15 <- roundE <$> rawFact DollarsUnit "L15" "or_sub_socsec" "Social Security included in federal AGI. Exclude benefits already subtracted from federal Form 1040 line 6b."
  l16 <- roundE <$> rawFact DollarsUnit "L16" "or_sub_federal_pension" "Federal pension income subtraction"
  l17 <- roundE <$> rawFact DollarsUnit "L17" "or_sub_military_pension" "Oregon active duty pay/military pension subtraction"

  excessPremiumRepayment <- roundE <$> rawFact DollarsUnit "ExcessPremiumRepayment" "excess_premium_repayment" "Excess advance premium tax credit repayment"
  additionalFederalIncomeTax <- roundE <$> rawFact DollarsUnit "AdditionalFederalIncomeTax" "additional_federal_income_tax" "Other federal income taxes eligible for subtraction"
  premiumTaxCredit <- roundE <$> rawFact DollarsUnit "PremiumTaxCredit" "premium_tax_credit" "Total premium tax credit from Form 8962 line 24"
  refundableAdoptionCredit <- roundE <$> rawFact DollarsUnit "RefundableAdoptionCredit" "refundable_adoption_credit" "Refundable adoption credit from federal Form 1040 line 30"
  let eligibleFederalTax =
        max0 $
          (roundE (importForm us1040L22) `subtractNotBelowZero` excessPremiumRepayment)
            .+. additionalFederalIncomeTax
            .-. roundE (importForm usForm8863L9)
            .-. premiumTaxCredit
            .-. refundableAdoptionCredit
      phaseoutStart = byStatusE $ fmap lit orFederalTaxSubtractionPhaseoutStart2025
      phaseoutBand = byStatusE $ lit <$> byStatus 5000 10000 5000 10000 10000
      cap = byStatusE $ fmap lit orFederalTaxSubtractionLimit2025
      capFraction =
        ifNeg (federalAgi .-. phaseoutStart) (lit 1) $
          ifNeg (federalAgi .-. phaseoutStart .-. phaseoutBand) (lit 0.8) $
            ifNeg (federalAgi .-. phaseoutStart .-. phaseoutBand .-. phaseoutBand) (lit 0.6) $
              ifNeg (federalAgi .-. phaseoutStart .-. phaseoutBand .-. phaseoutBand .-. phaseoutBand) (lit 0.4) $
                ifNeg (federalAgi .-. byStatusE (fmap lit orFederalTaxSubtractionPhaseoutEnd2025)) (lit 0.2) (lit 0)
  l18 <-
    keyOutput "L18" "federal_tax_subtraction" "Federal income tax subtraction (Table 4)" $
      roundE $
        smallerOf eligibleFederalTax (cap .*. capFraction)

  l19 <- roundE <$> rawFact DollarsUnit "L19" "or_sub_other" "Other subtractions from income"

  -- Federal Schedule 1 other income stays in Oregon income except what
  -- Oregon subtracts (Social Security, an Oregon refund, railroad
  -- retirement); the filer states the taxed part.
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False orSource
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  otherExempt <- interior "Schedule1IncomeExempt" "schedule_1_income_exempt" (otherPositive `subtractNotBelowZero` taxableOtherRounded)

  -- Schedule OR-ASC subtraction codes 390, 391 and 392: Oregon allows the
  -- federal deductions for tips, overtime and passenger vehicle loan interest
  -- (Publication OR-17, 2025, "Other items"). The senior deduction is not
  -- among them.
  code390 <- interior "Code390" "federal_tips_deduction" (roundE (importForm usSchedule1AL13))
  code391 <- interior "Code391" "federal_overtime_deduction" (roundE (importForm usSchedule1AL21))
  code392 <- interior "Code392" "federal_vehicle_loan_interest_deduction" (roundE (importForm usSchedule1AL30))

  l20 <-
    interior "L20" "or_total_subtractions" $
      sumOf [l13, l14, roundE (importForm us1040L6b), l15, l16, l17, l18, l19, otherExempt, code390, code391, code392]

  -- Line 21: Oregon taxable income before deductions
  l21 <-
    interior "L21" "or_income_before_deductions" $
      l7 .+. l12 .-. l20

  -- Line 22: Deduction (larger of OR itemized or OR standard)
  itemizedFact <- stateFact DollarsUnit "L22_itemized" "itemized_deductions" itemizedDeductionsDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False orSource
  itemized <- interior "ItemizedRounded" "or_itemized_rounded" (roundE itemizedFact)
  -- Line 17 adds $1,200 (single, head of household) or $1,000 (all other
  -- filers) for each box checked for age 65 or older (lines 17a and 17c).
  -- The spouse box counts on a joint or separate return, as on the federal
  -- return; blindness (lines 17b and 17d) has no input.
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "OR-40 line 17a, you were 65 or older"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "OR-40 line 17c, your spouse was 65 or older (joint or separate return)"
  let perBox = byStatusE $ lit <$> byStatus 1200 1000 1000 1200 1000
      agedBoxes =
        ifTrue filer65 (dollars 1) (dollars 0)
          .+. byStatusE (byStatus (dollars 0) (ifTrue spouse65 (dollars 1) (dollars 0)) (ifTrue spouse65 (dollars 1) (dollars 0)) (dollars 0) (dollars 0))
  agedAmount <- interior "StdDedAged" "or_std_deduction_age_65" (agedBoxes .*. perBox)
  stdBase <-
    interior "StdDedBase" "or_std_deduction_base" $
      byStatusE (fmap lit orStandardDeduction2025)
  stdDed <- interior "StdDed" "or_std_deduction" (stdBase .+. agedAmount)
  l22Choice <- separateSpouseDeduction "OR" "Oregon" "Form OR-40 line 16" "Oregon OR-40 instructions, Standard deduction, married filing separately (2024 and 2025): \"The standard deduction for married individuals filing separately is $0 if one spouse itemizes. This applies even if the standard deduction is more than your itemized deductions.\"" orSource itemized stdDed
  l22 <- interior "L22" "deduction" l22Choice

  -- Line 23: Oregon taxable income
  _l23 <-
    keyOutput "L23" "or_taxable_income" "Oregon taxable income" $
      roundE $
        l21 `subtractNotBelowZero` l22

  -- Line 24: Same as L23 (for tax computation)
  l24 <- interior "L24" "or_taxable_for_computation" $ line "L23"

  let chartCeiling = byStatusE $ lit <$> byStatus 125000 250000 125000 250000 250000
      chartBase = byStatusE $ lit <$> byStatus 4065 3756 4065 3756 3756
      topBase = byStatusE $ lit <$> byStatus 10627 21256 10627 21256 21256
      chartTax =
        ifPos
          (l24 .-. chartCeiling)
          (topBase .+. (l24 .-. chartCeiling) .*. rate 0.099)
          (chartBase .+. (l24 .-. lit 50000) .*. rate 0.0875)
  l25 <-
    keyOutput "L25" "or_bracket_tax" "Tax from Oregon tax table or rate chart" $
      ifNeg
        (l24 .-. lit 50000)
        (oregonTaxTable2025 l24)
        (roundE chartTax)

  regularExemptions <- factFor CountUnit "RegularExemptions" "dependent_count" "dependent-count" allFilingStatuses [Python, Raw] "OR-40 line 6c, total number of dependents"
  let regularBase = byStatusE $ lit <$> byStatus 1 2 1 1 1
      regularLimit = byStatusE $ lit <$> byStatus 100000 200000 100000 200000 200000
      regularCount = regularBase .+. max0 (asDollars regularExemptions)
  exemptionCredit <-
    interior "ExemptionCredit" "exemption_credit" $
      ifPos (federalAgi .-. regularLimit) (lit 0) (regularCount .*. rate 256)

  -- Lines 26-29: Credits
  l26 <- roundE <$> rawFact DollarsUnit "L26" "or_working_family_credit" "Working family household and dependent care credit"
  l27 <- roundE <$> rawFact DollarsUnit "L27" "or_political_contribution_credit" "Political contribution credit"
  l28 <- roundE <$> rawFact DollarsUnit "L28" "or_other_credits" "Other Oregon credits"

  l29 <-
    interior "L29" "or_total_credits" $
      sumOf [exemptionCredit, l26, l27, l28]

  -- Line 30: Tax after credits
  l30 <-
    interior "L30" "or_tax_after_credits" $
      l25 `subtractNotBelowZero` l29

  -- Line 31: Other Oregon taxes
  l31 <- roundE <$> rawFact DollarsUnit "L31" "or_other_taxes" "Other Oregon taxes"

  -- Line 32: Total Oregon tax
  _l32 <-
    keyOutput "L32" "or_total_tax" "Total Oregon tax" $
      l30 .+. l31

  -- The rate-schedule bracket that holds l24, as tax per dollar, with a
  -- threshold amount in the lower bracket. Line 25 prices the tax from the
  -- published table and charts; this reads the brackets they are built on.
  _ <-
    keyOutput "L24BracketRate" "or_bracket_rate" "Rate-schedule bracket at taxable income" $
      dollars 1 .*. bracketRateAt oregonBracketsTable2025 l24

  -- Indicator lines for the reported assumptions.
  let jointThreshold = byStatusE $ lit <$> byStatus 125000 200000 125000 200000 200000
  _ <- interior "ReportUsObligationIncome" "report_us_obligation_income" (ifPos (importForm us1040L2b .+. importForm us1040L3b) (ifPos (line "L32") (dollars 1) (dollars 0)) (dollars 0))
  _ <- interior "ReportLocalIncomeTax" "report_local_income_tax" (ifPos (line "L23" .-. jointThreshold) (dollars 1) (dollars 0))
  _ <- interior "ReportItemizedNotSupplied" "report_itemized_not_supplied" (ifTrue (present "L22_itemized") (dollars 0) (ifPos (importForm usScheduleAL17 .-. line "StdDed") (ifPos (line "L32") (dollars 1) (dollars 0)) (dollars 0)))
  reportedWhenLine "or.schedule_or_asc.code_315.us_obligation_interest_taxed" "" "ReportUsObligationIncome" False usObligationText
  reportedWhenLine "or.local_income_tax_not_included" "" "ReportLocalIncomeTax" False localIncomeTaxText
  reportedWhenLine "or.schedule_or_a.itemized_deductions_not_supplied" "state_facts.OR.itemized_deductions" "ReportItemizedNotSupplied" False itemizedNotSuppliedText

  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] True itemizedDeductionsRequirement)
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False taxableExemptInterestRequirement)
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False taxableOtherIncomeRequirement)
  requireThat (Require "or_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "OtherStateBondInterestRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.OR.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "or_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.OR.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")

  publicOutput "state_adjusted_gross_income" "L7"
  publicOutput "state_taxable_income" "L23"
  publicOutput "state_tax_bracket" "L24BracketRate"
  publicOutput "state_total_tax" "L32"
  outputs ["L25"]
