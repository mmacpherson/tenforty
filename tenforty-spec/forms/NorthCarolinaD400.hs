{-# LANGUAGE OverloadedStrings #-}

-- | North Carolina Form D-400, full-year resident return, lines 6-15 and the
-- payment lines (2024 and 2025).
--
-- Sources, by year: D-401 Individual Income Tax Instructions,
-- https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open and
-- https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open
-- (printed pages; same positions both years).
--
-- * Rounding (p. 4): every amount is a whole dollar, 50 cents up.
-- * Line 7, Schedule S Part A (pp. 17-18): line 1 adds interest on other
--   states' obligations that federal AGI excludes; the federal amount does not
--   say which states' bonds paid it, so it is a required fact.
-- * Line 9, Schedule S Part B (pp. 18-20): line 17 deducts state and local
--   income tax refunds, line 19 taxable Social Security and railroad
--   retirement benefits, lines 20-21 Bailey and uniformed services retirement
--   benefits. Federal Schedule 1 other income can hold the first two, so the
--   North Carolina-taxable part is a required fact. Line 18, interest on U.S.
--   obligations, has no input (tenforty-s48h.91) and is reported.
-- * Line 10 (p. 13): the child deduction per qualifying child for whom a
--   federal child tax credit was allowed, by filing status and federal AGI.
-- * Line 11 (p. 14): the N.C. standard deduction or N.C. itemized deductions
--   (Schedule A), whichever is larger; no extra amount for age or blindness.
--   Married filing separately: the standard deduction is $12,750 "If spouse
--   does not claim itemized deductions" and 0 "If spouse claims itemized
--   deductions", and it is 0 for anyone "not eligible for the federal
--   standard deduction", which a separate filer is when the spouse itemizes
--   on the federal return (IRC 63(c)(6)(A)). One required fact covers both
--   (tenforty-nbkr).
-- * Lines 14-15 (p. 14): line 14 may be negative on the form; line 15 is the
--   flat rate times line 14, 0 when line 14 is zero or less. Public
--   state_taxable_income floors line 14 at 0 (tenforty-r91.7, approved
--   2026-10-02).
module NorthCarolinaD400
  ( northCarolinaD400,
  )
where

import Data.Text (Text)
import FormRefs
import NCChildDeduction
import SeparateSpouseDeduction (reportZeroItemized)
import TenForty

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that North Carolina taxes: interest from notes, bonds and other obligations of states and their political subdivisions other than North Carolina, including exempt-interest dividends from mutual funds to the extent they do not come from North Carolina obligations (D-400 Schedule S line 1). Interest from North Carolina obligations stays exempt. Added on D-400 line 7. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which bonds paid it. 0 is allowed; at most tax_exempt_interest."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that North Carolina taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. North Carolina starts from federal adjusted gross income and deducts on D-400 Schedule S Part B: state or local income tax refunds included federally (line 17), taxable Social Security and Tier 1 or Tier 2 railroad retirement benefits, including railroad unemployment and sickness benefits (line 19), and the other Part B items when they are inside schedule_1_income, such as Bailey retirement benefits (line 20) or uniformed services retirement pay (line 21). Unemployment compensation, gambling winnings and other income stay taxed. The rest of a positive schedule_1_income is deducted on D-400 line 9. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say what it holds."

spouseItemizesDescription :: Text
spouseItemizesDescription =
  "Married filing separately: True if your spouse claims itemized deductions on their N.C. return (D-400 Schedule A) or on their federal return; False if the spouse takes the standard deduction on both. False is valid. Either kind of itemizing makes your N.C. standard deduction 0: the D-401 chart (p. 14) gives a married-filing-separately filer $12,750 'If spouse does not claim itemized deductions' and 0 'If spouse claims itemized deductions', and 'If you are not eligible for the federal standard deduction, your N.C. standard deduction is ZERO', which a separate filer is when the spouse itemizes on the federal return (IRC 63(c)(6)(A); IRS Publication 501). When True, D-400 line 11 is your N.C. itemized deductions, state_facts.NC.itemized_deductions (0 when absent and you have no federal itemized expenses). If the spouse itemizes on the federal return, your federal return cannot take the standard deduction either: pass standard_or_itemized='Itemized'. Required on every Married/Sep return, because the two cases differ by up to $12,750 of N.C. taxable income and nothing else in the inputs says which applies."

itemizedDeductionsDescription :: Text
itemizedDeductionsDescription =
  "North Carolina itemized deductions, D-400 Schedule A line 10: qualified home mortgage interest plus real estate property taxes (property taxes at most $10,000, $5,000 married filing separately; the two together at most $20,000), charitable contributions allowed federally, medical and dental expenses over 7.5% of federal AGI, and claim-of-right repayments. They are not the federal amount: state and local income or sales taxes are not deductible. D-400 line 11 takes the larger of this and the N.C. standard deduction, whether or not the federal return itemizes. Required whenever the return has federal itemized expenses; 0 is allowed and means the standard deduction."

northCarolinaD400 :: Int -> Rational -> ByStatus (Amount Dollars) -> Text -> Either FormError Form
northCarolinaD400 year taxRate standardDeduction source = form "nc_d400" year $ do
  -- Line 6: Federal Adjusted Gross Income (from US 1040 Line 11)
  let federalAgi = importForm us1040L11
  l6 <-
    keyOutput "L6" "federal_agi" "Federal adjusted gross income" $
      roundE federalAgi

  -- Line 7: Additions to federal adjusted gross income (Schedule S Part A).
  -- The raw input carries Part A lines 2-15; line 1, other states' obligation
  -- interest, comes from the state fact.
  l7 <- rawFact DollarsUnit "L7" "additions" "Additions to federal adjusted gross income other than Schedule S line 1, which state_facts.NC.taxable_exempt_interest supplies"
  exemptInterest <- interior "ExemptInterestRounded" "tax_exempt_interest_rounded" (roundE (importForm us1040L2a))
  taxableExempt <- stateFact DollarsUnit "SchSL1Prepared" "taxable_exempt_interest" taxableExemptInterestDescription zeroIfAbsent False source
  schSL1 <- interior "SchSL1" "other_state_obligation_interest" (roundE taxableExempt)
  l7Total <- interior "L7Total" "total_additions" (roundE l7 .+. schSL1)

  -- Line 9: Deductions from federal adjusted gross income (Schedule S Part B).
  -- The raw input carries Part B items outside schedule_1_income; the part of
  -- a positive schedule_1_income that North Carolina does not tax is added.
  l8 <- rawFact DollarsUnit "L8" "deductions" "Deductions from federal adjusted gross income other than the untaxed part of schedule_1_income, which state_facts.NC.taxable_other_income determines. Exclude benefits already subtracted from federal Form 1040 line 6b."
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription zeroIfAbsent False source
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  exemptOther <- interior "ExemptOtherIncome" "exempt_other_income" (otherPositive `subtractNotBelowZero` taxableOtherRounded)
  l8Total <- interior "L8Total" "total_deductions" (roundE l8 .+. roundE (importForm us1040L6b) .+. exemptOther)

  qualifyingChildren <- factFor CountUnit "QualifyingChildren" "qualifying_children" "ctc-qualifying-children" allFilingStatuses [Python, Raw] "CTC qualifying-child count (D-400 line 10a)"
  l9 <-
    keyOutput "L9" "child_deduction" "Child deduction (D-400 line 10b)" $
      asDollars qualifyingChildren .*. (ncChildDeductionPerChild l6 ./. dollars 1)

  -- Line 11: NC Standard Deduction or NC Itemized Deductions, the larger.
  l10_itemized <- stateFact DollarsUnit "L10_itemized" "itemized_deductions" itemizedDeductionsDescription zeroIfAbsent False source
  spouseItemizes <- stateFact BoolUnit "SpouseItemizes" "spouse_claims_itemized_deductions" spouseItemizesDescription [(MarriedSeparate, Required)] False source
  reportZeroItemized "NC" "Form D-400 line 11" "Your spouse itemizes on a separate North Carolina or federal return."
  let separateStandard = ifTrue spouseItemizes (dollars 0) (lit (bsMarriedSeparate standardDeduction))
  l10_std <-
    interior "L10_std" "standard_deduction" $
      byStatusE ((fmap lit standardDeduction) {bsMarriedSeparate = separateStandard})
  l10 <- interior "L10" "deduction_amount" $ roundE (greaterOf l10_itemized l10_std)

  -- Lines 12b and 14: NC taxable income, (L6 + L7) - (L9 + L10b + L11),
  -- floored at 0 for the public output (tenforty-r91.7).
  let adjustedIncome = l6 .+. l7Total
  let totalDeductions = sumOf [l8Total, l9, l10]

  l11 <-
    keyOutput "L11" "nc_taxable_income" "North Carolina Taxable Income" $
      adjustedIncome `subtractNotBelowZero` totalDeductions

  -- Line 15: NC Tax
  l12 <-
    keyOutput "L12" "nc_tax" "North Carolina Income Tax" $
      roundE (l11 .*. rate taxRate)

  -- Payments and Credits
  -- Line 13: NC Income Tax Withheld
  l13 <- rawFact DollarsUnit "L13" "nc_tax_withheld" "North Carolina income tax withheld"

  -- Line 14: Other Tax Payments (Estimated, Extension, etc.)
  l14 <- rawFact DollarsUnit "L14" "other_payments" "Other tax payments"

  -- Line 15: Tax Credits
  l15 <- rawFact DollarsUnit "L15" "tax_credits" "Tax credits"

  -- Line 16: Total Payments and Credits
  l16 <-
    keyOutput "L16" "total_payments" "Total payments and credits" $
      sumOf [l13, l14, l15]

  -- Line 17: Tax Due
  _ <-
    keyOutput "L17" "tax_due" "Tax Due" $
      l12 `subtractNotBelowZero` l16

  -- Line 18: Overpayment
  _ <-
    keyOutput "L18" "overpayment" "Overpayment" $
      l16 `excessOf` l12

  declare (NonnegativePublicAmount "itemized_deductions")
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "Nonzero federal itemized expenses require the North Carolina itemized deductions from D-400 Schedule A line 10, which differ from the federal amount (no state income or sales tax; mortgage interest and property taxes together at most $20,000). Line 11 takes the larger of it and the N.C. standard deduction; 0 is valid and means the standard deduction.")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part North Carolina taxes (interest on other states' obligations, D-400 Schedule S line 1), which the federal amount does not identify. 0 is valid when all of it is from North Carolina obligations.")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part North Carolina taxes: state and local income tax refunds (D-400 Schedule S line 17) and taxable Social Security and railroad retirement benefits (line 19) are deducted, which the federal aggregate does not identify. 0 is valid when none of it is taxed.")
  requireThat (Require "nc_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "SchSL1") (IntegerLine "ExemptInterestRounded")] "state_facts.NC.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "nc_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.NC.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  publicOutput "state_adjusted_gross_income" "L6"
  publicOutput "state_taxable_income" "L11"
  publicOutput "state_total_tax" "L12"

  outputs
    [ "L6",
      "L9",
      "L11",
      "L12",
      "L16",
      "L17",
      "L18"
    ]
  where
    zeroIfAbsent = [(status, ZeroIfAbsent) | status <- allFilingStatuses]
