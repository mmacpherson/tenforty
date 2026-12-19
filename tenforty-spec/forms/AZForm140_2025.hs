{-# LANGUAGE OverloadedStrings #-}

module AZForm140_2025
  ( azForm140_2025,
  )
where

import Data.Text (Text)
import FormRefs
import TablesAZ2025
import TenForty

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Arizona taxes: interest from municipal bonds of states and their subdivisions other than Arizona, less any expenses to carry them that were not deductible federally (Form 140 instructions, Line 15 - Non-Arizona Municipal Interest). Interest from Arizona municipal bonds stays exempt. Added to Form 140 line 15. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which bonds paid it. 0 is allowed; at most tax_exempt_interest."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that Arizona taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. Arizona starts from federal adjusted gross income, so other income stays taxed unless Form 140 subtracts it: U.S. Social Security and railroad retirement benefits included federally (line 30) and the items on the Other Subtractions schedule (line 36). The rest of a positive schedule_1_income is subtracted. Form 140 has no subtraction for state income tax refunds, so a refund included federally is part of this amount. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say what it holds."

azForm140_2025 :: Either FormError Form
azForm140_2025 = form "az_140" 2025 $ do
  reportedConvention "az.itemized_deductions.separate_spouse_consistent" "filing_status" "Married/Sep" "Arizona married filing separately: both spouses must itemize or both take the standard deduction (Form 140 instructions 2025, page 5, Box 6: \"If one of you itemizes, you both must itemize.\"). This return takes the larger of state_facts.AZ.itemized_deductions and the standard deduction, assuming the spouse made the same choice. If the spouse takes the standard deduction, pass state_facts.AZ(itemized_deductions=0) so this return does too. If the spouse itemizes and this return's itemized deductions are below the standard deduction, this return must still itemize; tenforty does not compute that case and overstates the line 43 deduction by the difference."
  -- Every entry is a whole dollar, 50 cents rounding up (instructions, "Tips
  -- for Preparing Your Return", https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf).
  -- A federal qualifying surviving spouse files as head of household.

  -- Line 12: Federal Adjusted Gross Income (from US 1040 Line 11)
  let federalAgi = importForm us1040L11
  l12 <-
    keyOutput "L12" "federal_agi" "Federal adjusted gross income" $
      roundE federalAgi

  -- Line 13: Small Business Income (from Form 140-SBI)
  l13 <- roundE <$> rawFact DollarsUnit "L13" "small_business_income" "Small business income adjustment"

  -- Line 14: Modified Federal AGI
  l14 <-
    interior "L14" "modified_federal_agi" $
      l12 `subtractNotBelowZero` l13

  -- Lines 15-18: Additions to federal adjusted gross income
  l15 <- roundE <$> rawFact DollarsUnit "L15" "addition_interest" "Interest income from non-Arizona state/local bonds"
  -- Line 15 adds back interest from other states' municipal bonds that the
  -- federal return excludes; Arizona bonds stay exempt (instructions, Line 15).
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "L15TaxableExempt" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf"
  exemptRounded <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  taxableExemptRounded <- interior "L15TaxableExemptRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  l15Total <- interior "L15Total" "non_arizona_municipal_interest" (l15 .+. smallerOf taxableExemptRounded exemptRounded)
  l16 <- roundE <$> rawFact DollarsUnit "L16" "addition_depreciation" "Depreciation adjustment"
  l17 <- roundE <$> rawFact DollarsUnit "L17" "addition_other_1" "Other additions from Form 140-ADD line 38"
  l18 <- roundE <$> rawFact DollarsUnit "L18" "addition_other_2" "Other additions from Form 140-ADD line 39"

  -- Line 19: Subtotal (Modified AGI plus additions)
  l19 <-
    interior "L19" "subtotal_with_additions" $
      sumOf [l14, l15Total, l16, l17, l18]

  -- Lines 24-34c: Subtractions from income
  -- (Simplified - key common subtractions)
  -- Lines 23-24: 25% of the net long-term gain from assets verifiably acquired
  -- after December 31, 2011. Only the filer knows the acquisition dates.
  l23 <- stateFact DollarsUnit "L23" "post_2011_long_term_capital_gains" "Form 140 line 23: the amount from line 5 of the Form 140 Worksheet for Net Long-Term Capital Gain Subtraction for Assets Acquired After December 31, 2011, taken as given" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf"
  l24 <- interior "L24" "sub_post_2011_gain" $ roundE (roundE l23 .*. rate 0.25)
  l25 <- roundE <$> rawFact DollarsUnit "L25" "sub_ss_benefits" "Social Security benefits included in federal AGI"
  l26 <- roundE <$> rawFact DollarsUnit "L26" "sub_pension" "Pension/annuity income"
  l27 <- roundE <$> rawFact DollarsUnit "L27" "sub_military_pay" "Military pay"
  l28 <- roundE <$> rawFact DollarsUnit "L28" "sub_charitable" "Charitable deduction for standard deduction filers"
  l29 <- roundE <$> rawFact DollarsUnit "L29" "sub_529_withdrawal" "Arizona 529 plan withdrawals"
  l30 <- roundE <$> rawFact DollarsUnit "L30" "sub_tuition_org" "Tuition organization contributions"
  l31 <- roundE <$> rawFact DollarsUnit "L31" "sub_public_school" "Public school contributions and fees"
  l32 <- roundE <$> rawFact DollarsUnit "L32" "sub_foster_care" "Foster care expenses"
  l33 <- roundE <$> rawFact DollarsUnit "L33" "sub_adoption" "Adoption fees"
  l34 <- roundE <$> rawFact DollarsUnit "L34" "sub_other" "Other subtractions"

  -- Federal Schedule 1 other income stays in Arizona income except what Arizona
  -- subtracts: Social Security and railroad retirement benefits (line 30) and
  -- the Other Subtractions schedule (line 36). Form 140 has no subtraction for
  -- state income tax refunds.
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf"
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  otherExempt <- interior "Schedule1IncomeExempt" "schedule_1_income_exempt" (otherPositive `subtractNotBelowZero` taxableOtherRounded)

  -- Line 36, item V: the Middle Class Tax Cuts Package deductions, the federal
  -- Schedule 1-A tips, overtime, car loan interest and senior amounts
  -- (https://azdor.gov/forms/individual/middle-class-tax-cuts-package-mctcp-worksheet).
  -- Optional in the worksheet and always to the filer's benefit, so taken.
  mctcp <- interior "MCTCP" "sub_mctcp" $ roundE (importForm usSchedule1AL38)

  -- Line 35: Total subtractions
  l35 <-
    interior "L35" "total_subtractions" $
      sumOf [l24, l25, l26, l27, l28, l29, l30, l31, l32, l33, l34, otherExempt, mctcp]

  -- Line 36: Arizona gross income (Line 19 minus Line 35)
  l36 <-
    interior "L36" "az_gross_income" $
      l19 `subtractNotBelowZero` l35

  -- Lines 38-41: Exemptions (input as calculated amounts)
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Box 8, filer"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Box 8, spouse (joint return)"
  -- The blind amount (line 39) and the other exemptions (lines 40-41) have raw
  -- inputs only.
  l38 <-
    interior "L38" "exemption_age" $
      ifTrue filer65 (lit azAgeExemption2025) (dollars 0)
        .+. byStatusE (byStatus (dollars 0) (ifTrue spouse65 (lit azAgeExemption2025) (dollars 0)) (dollars 0) (dollars 0) (dollars 0))
  l39 <- roundE <$> rawFact DollarsUnit "L39" "exemption_dependents" "Blind exemptions (Form 140 line 39)"
  l40 <- roundE <$> rawFact DollarsUnit "L40" "exemption_qualifying_parents" "Other exemptions (Form 140 line 40)"
  l41 <- roundE <$> rawFact DollarsUnit "L41" "exemption_disabled" "Qualifying parents and grandparents exemptions (Form 140 line 41)"

  -- Line 42: Arizona adjusted gross income (after exemptions)
  let totalExemptions = sumOf [l38, l39, l40, l41]
  l42 <-
    keyOutput "L42" "az_agi" "Arizona adjusted gross income" $
      l36 `subtractNotBelowZero` totalExemptions

  -- Line 43: Itemized or standard deduction (greater of the two)
  l43_itemized <- stateFact DollarsUnit "L43_itemized" "itemized_deductions" "Prepared Form 140 line 43 Arizona itemized deductions" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf"
  l43_std <-
    interior "L43_std" "standard_deduction" $
      byStatusE (fmap lit azStandardDeduction2025)
  l43 <- interior "L43" "deduction_amount" $ greaterOf (roundE l43_itemized) l43_std

  -- Line 44: Increased standard deduction for charitable contributions
  l44 <- roundE <$> rawFact DollarsUnit "L44" "increased_std_deduction" "Increased standard deduction for charitable contributions"

  -- Line 45: Arizona taxable income
  l45 <-
    keyOutput "L45" "az_taxable_income" "Arizona taxable income" $
      l42 `subtractNotBelowZero` (l43 .+. l44)

  -- Line 46: Tax (2.5% flat rate)
  l46 <-
    keyOutput "L46" "az_tax" "Arizona income tax" $
      roundE (l45 .*. rate azTaxRate2025)

  l47 <- roundE <$> rawFact DollarsUnit "L47" "family_tax_credit" "Family tax credit"
  l48 <- roundE <$> rawFact DollarsUnit "L48" "other_tax_credits" "Other tax credits"

  -- Line 49: dependent tax credit (boxes 10a and 10b), reduced by Table V.
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Dependents in boxes 10a and 10b"
  under17 <- factFor CountUnit "Under17" "dependents_under_17" "ctc-qualifying-children" allFilingStatuses [Python, Raw] "Dependents under 17 (box 10a), taken as num_ctc_dependents: a child under 17 without an SSN is counted in box 10b instead"
  let dependentCount = asDollars dependents
      childCount = smallerOf (asDollars under17) dependentCount
  tableOne <-
    interior "DependentCreditBeforeReduction" "dependent_credit_before_reduction" $
      childCount
        .*. (lit azChildCredit2025 ./. dollars 1)
        .+. (dependentCount `subtractNotBelowZero` childCount)
        .*. (lit azOtherDependentCredit2025 ./. dollars 1)
  excessThousands <-
    interior "DependentCreditExcessThousands" "dependent_credit_excess_thousands" $
      floorE (dollars 1 .*. (((l12 `subtractNotBelowZero` byStatusE (fmap lit azDependentCreditThreshold2025)) .+. dollars 999) ./. dollars 1000))
  l49 <-
    interior "L49" "dependent_tax_credit" $
      roundE (tableOne .*. ((dollars 100 `subtractNotBelowZero` (excessThousands .*. rate 5)) ./. dollars 100))

  -- Line 50: family income tax credit (Worksheets I and II). Worksheet I line 8
  -- is line 42 with the line 38-41 exemptions added back.
  familyIncome <- interior "FamilyCreditIncome" "family_credit_income" $ l42 .+. totalExemptions
  let limitFor limits =
        foldr
          (\(count, limit) rest -> ifPos (dollars (fromIntegral count) .-. dependentCount) (lit limit) rest)
          (lit (last limits))
          (zip [1 :: Int ..] (init limits))
  incomeLimit <-
    interior "FamilyCreditLimit" "family_credit_income_limit" $
      byStatusE (fmap limitFor azFamilyCreditIncomeLimits2025)
  l50 <-
    interior "L50" "family_income_tax_credit" $
      ifPos
        (familyIncome .-. incomeLimit)
        (dollars 0)
        ( smallerOf
            ((dependentCount .+. byStatusE (fmap lit (byStatus 1 2 1 1 1))) .*. (lit azFamilyCreditPerPerson2025 ./. dollars 1))
            (byStatusE (fmap lit azFamilyCreditCap2025))
        )
  -- The raw family_tax_credit input replaces the computed line 50 when larger;
  -- other_tax_credits are the Form 301 credits (line 51).

  -- Line 52: Balance of tax after credits
  l52 <-
    keyOutput "L52" "tax_after_credits" "Balance of tax after credits" $
      l46 `subtractNotBelowZero` sumOf [l49, greaterOf l50 l47, l48]

  -- Line 53: Tax withheld
  l53 <- roundE <$> rawFact DollarsUnit "L53" "az_tax_withheld" "Arizona income tax withheld"

  -- Line 54: Estimated payments
  l54 <- roundE <$> rawFact DollarsUnit "L54" "estimated_payments" "Estimated tax payments"

  -- Line 55: Extension payment
  l55 <- roundE <$> rawFact DollarsUnit "L55" "extension_payment" "Extension payment"

  -- Line 56: Total payments
  l56 <-
    keyOutput "L56" "total_payments" "Total payments" $
      sumOf [l53, l54, l55]

  -- Line 59: Refund
  _ <-
    keyOutput "L59" "refund" "Refund" $
      l56 `excessOf` l52

  -- Line 61: Amount owed
  _ <-
    keyOutput "L61" "amount_owed" "Amount you owe" $
      l52 `subtractNotBelowZero` l56

  declare (NonnegativePublicAmount "itemized_deductions")
  declare (NonnegativePublicAmount "post_2011_long_term_capital_gains")
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Arizona taxes (interest from other states' municipal bonds, Form 140 line 15), which the federal amount does not identify.")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part Arizona taxes: Social Security and railroad retirement benefits are subtracted (Form 140 line 30), which the federal aggregate does not identify.")
  requireThat (Require "az_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "L15TaxableExemptRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.AZ.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "az_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.AZ.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "Nonzero federal itemized expenses require the separately prepared state amount.")
  publicOutput "state_adjusted_gross_income" "L42"
  publicOutput "state_taxable_income" "L45"
  publicOutput "state_total_tax" "L52"

  outputs
    [ "L12",
      "L42",
      "L45",
      "L46",
      "L52",
      "L56",
      "L59",
      "L61"
    ]
