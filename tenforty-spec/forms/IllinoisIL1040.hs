{-# LANGUAGE OverloadedStrings #-}

-- | Illinois Form IL-1040, full-year resident, lines 1-19 (2024 and 2025),
-- with Schedule ICR Sections A and B.
--
-- Sources, by year: IL-1040 Instructions (Step 2 to Step 6, pp. 7-9),
-- Schedule M Instructions (lines 22, 25, 34, 35 and 37), Schedule ICR and its
-- instructions, Publication 120. Same line numbers both years.
--
-- * Rounding (instructions, "Should I round?"): whole dollars, 50 cents up;
--   amounts added together are rounded only in total.
-- * Line 2: all federally tax-exempt interest and dividends (federal Form
--   1040 line 2a) are added back. Schedule M lines 34 and 35 subtract only
--   the listed exempt obligations, which the federal amount does not
--   identify: state_facts.IL.taxable_exempt_interest is the rest.
-- * Lines 5-7: Social Security and qualified retirement income (line 5), an
--   Illinois refund (line 6) and Schedule M subtractions such as other
--   states' refunds (line 25) are subtracted. Inside schedule_1_income they
--   are what state_facts.IL.taxable_other_income leaves out.
-- * Line 10: the exemption allowance (the base, $1,000 per 65-or-older box,
--   the spouse's box on a joint return only, and Schedule IL-E/EITC dependents)
--   is zero when federal AGI is greater than $250,000 ($500,000 married filing
--   jointly). Blindness (line 10c) has no input.
-- * Line 12: line 11 times 4.95%.
-- * Line 16, Schedule ICR: 5% of the property tax paid on the principal
--   residence (Section A) and 25% of K-12 education expenses over $250, at most
--   $750 (Section B), nonrefundable, under the same federal AGI limits.
-- * Lines 15 and 17 (credit for tax paid to other states, Schedule 1299-C) and
--   line 13 (recapture) have no input and are 0.
module IllinoisIL1040
  ( IllinoisYear (..),
    illinoisIL1040,
  )
where

import Data.Text (Text)
import FormRefs
import TenForty

data IllinoisYear = IllinoisYear
  { ilYear :: Int,
    ilRate :: Rational,
    ilExemption :: Amount Dollars,
    ilInstructions :: Text
  }

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Illinois taxes. Illinois adds back all federally tax-exempt interest and dividends on IL-1040 line 2, including interest on Illinois state and local bonds and exempt-interest dividends from mutual funds. Schedule M subtracts only interest on the obligations its instructions list as exempt: bonds of listed Illinois authorities, such as the Illinois Housing Development Authority and the Illinois Sports Facilities Authority, owned directly and not through a mutual fund (line 34), and bonds of Guam, Puerto Rico, the U.S. Virgin Islands, American Samoa and the Northern Mariana Islands, and mutual mortgage insurance fund bonds (line 35). For most filers this is all of tax_exempt_interest. Required whenever tax_exempt_interest is nonzero. 0 is allowed; at most tax_exempt_interest. tenforty subtracts the rest of tax_exempt_interest on line 7 itself: do not count it again in other_subtractions."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that Illinois taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. Illinois starts from federal adjusted gross income and subtracts: federally taxed Social Security and railroad retirement benefits, and distributions from qualified employee benefit plans (including 401(k) plans), IRAs, self-employed retirement plans and government retirement and disability plans (IL-1040 line 5, Publication 120); an Illinois income tax refund (line 6); other states' income tax refunds and other recoveries of amounts deducted on a prior year's federal Schedule A (Schedule M line 25); and railroad sick pay and railroad unemployment compensation (Schedule M line 37). Leave those out. Unemployment compensation, gambling and lottery winnings, prizes and the rest are taxed and belong in this amount. The rest of a positive schedule_1_income is subtracted on lines 5 to 7; do not count it again in other_subtractions. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say what it holds."

otherSubtractionsDescription :: Text
otherSubtractionsDescription =
  "IL-1040 line 7, Other subtractions (Schedule M line 42), less what tenforty subtracts itself: the part of tax_exempt_interest that is not taxable_exempt_interest (Schedule M lines 34 and 35) and the part of a positive schedule_1_income that is not taxable_other_income. Leave those out, or they are subtracted twice. Include, for example, interest and dividends from U.S. Treasury bonds, bills, notes and savings bonds and U.S. agency obligations inside taxable_interest or ordinary_dividends (Schedule M line 22), Bright Start and Bright Directions contributions (line 13), Illinois ABLE contributions (line 20) and military pay (line 21). Government retirement or disability pay reported as federal wages (an IL-1040 line 5 amount) may be included here too. Supplying it, 0 included, states that the subtractions are complete, which ends the il.schedule_m.line_22.us_obligation_interest_taxed record. Zero if absent."

propertyTaxDescription :: Text
propertyTaxDescription =
  "Illinois property tax paid during the tax year on the principal residence the filer owned, with any adjoining lots (Schedule ICR line 4a), less the part deductible as a business expense (line 4e), nonnegative; 0 is allowed. Not a vacation home, rental property, vacant lot or property outside Illinois. Schedule ICR Section A credits 5% of it against Illinois tax, nonrefundable, and allows none when federal AGI is greater than $250,000 ($500,000 married filing jointly). Absent, no property tax credit is taken and il.schedule_icr.line_4.property_tax_credit_not_claimed is reported where the credit could reduce the tax."

educationExpensesDescription :: Text
educationExpensesDescription =
  "Qualified K-12 education expenses paid during the tax year (Schedule ICR line 7a, worksheet line 15): tuition, book fees and lab fees for a full-time student under 21 at the close of the school year who attended kindergarten through twelfth grade at an Illinois public or nonpublic school, or a home school, while the filer was the student's parent or legal guardian, nonnegative; 0 is allowed. Schedule ICR Section B credits 25% of the amount over $250, at most $750, nonrefundable, and allows none above the federal AGI limit ($250,000; $500,000 married filing jointly). Absent, no education expense credit is taken and il.schedule_icr.line_7.education_expense_credit_not_claimed is reported where a dependent could qualify and the credit could reduce the tax."

illinoisIL1040 :: IllinoisYear -> Either FormError Form
illinoisIL1040 year = form "il_1040" (ilYear year) $ do
  let source = ilInstructions year
      zeroIfAbsent = [(status, ZeroIfAbsent) | status <- allFilingStatuses]
      incomeLimit = byStatusE (fmap lit (byStatus 250000 500000 250000 250000 250000))
      withinIncomeLimit l1 = ifPos (l1 .-. incomeLimit) (dollars 0)

  -- Line 1: federal adjusted gross income (federal Form 1040 line 11).
  l1 <-
    keyOutput "L1" "federal_agi" "Federal adjusted gross income" $
      roundE (importForm us1040L11)

  -- Line 2: all federally tax-exempt interest and dividends (federal line 2a).
  l2 <- keyOutput "L2" "tax_exempt_interest" "Federally tax-exempt interest and dividend income" (roundE (importForm us1040L2a))
  taxableExempt <- stateFact DollarsUnit "TaxableExemptInterest" "taxable_exempt_interest" taxableExemptInterestDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Illinois taxes. Illinois adds back all federally tax-exempt interest, its own bonds included (IL-1040 line 2), and Schedule M subtracts only the listed exempt obligations (lines 34 and 35), which the federal amount does not identify. For most filers it is all of tax_exempt_interest.")
  taxableExemptRounded <- interior "TaxableExemptInterestRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  requireThat (Require "il_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableExemptInterestRounded") (IntegerLine "L2")] "state_facts.IL.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  exemptObligations <- interior "SchMExemptObligations" "listed_exempt_obligation_interest" (l2 `subtractNotBelowZero` taxableExemptRounded)

  -- Line 3: other additions (Schedule M line 12).
  l3 <- rawFact DollarsUnit "L3" "other_additions" "Other additions to income"

  l4 <-
    interior "L4" "total_income" $
      sumOf [l1, l2, roundE l3]

  -- IL-1040 line 5 includes federal line 6b. The raw retirement
  -- subtraction is additional to that amount and the Schedule 1 split.
  l5 <- rawFact DollarsUnit "L5" "retirement_subtraction" "Social Security benefits and certain retirement income not in schedule_1_income. Exclude benefits already subtracted from federal Form 1040 line 6b."
  l6 <- rawFact DollarsUnit "L6" "il_tax_refund" "Illinois Income Tax overpayment not in schedule_1_income"
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part Illinois taxes: Illinois subtracts taxable Social Security and qualified retirement income (IL-1040 line 5), an Illinois refund (line 6) and other states' refunds (Schedule M line 25), but not unemployment or gambling winnings, and the federal aggregate does not identify them.")
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  requireThat (Require "il_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.IL.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  exemptOther <- interior "Schedule1IncomeExempt" "schedule_1_income_exempt" (otherPositive `subtractNotBelowZero` taxableOtherRounded)

  -- Line 7: other subtractions (Schedule M line 42), net of what tenforty
  -- enters itself.
  l7 <- stateFact DollarsUnit "L7" "other_subtractions" otherSubtractionsDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "other_subtractions")

  l8 <-
    interior "L8" "total_subtractions" $
      sumOf [roundE (importForm us1040L6b), roundE l5, roundE l6, roundE l7, exemptObligations, exemptOther]

  -- Line 9: Illinois base income.
  l9 <-
    keyOutput "L9" "il_base_income" "Illinois base income" $
      l4 `subtractNotBelowZero` l8

  -- Line 10: the exemption allowance.
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Total federally claimed dependents (Schedule IL-E/EITC Step 2)"
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer age-65 exemption box (line 10b)"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Spouse age-65 exemption box (line 10b, married filing jointly only)"
  let personalCount = byStatusE (fmap lit (byStatus 1 2 1 1 1))
      exemptionCount = personalCount .+. asDollars dependents
      regularAllowance = lit (ilExemption year) .*. (exemptionCount ./. dollars 1)
      filerAgeAllowance = ifTrue filer65 (dollars 1000) (dollars 0)
      spouseAgeAllowance = byStatusE $ byStatus (dollars 0) (ifTrue spouse65 (dollars 1000) (dollars 0)) (dollars 0) (dollars 0) (dollars 0)
  l10 <-
    keyOutput "L10" "exemption_allowance" "Personal, dependent and age-65 exemptions" $
      withinIncomeLimit l1 (sumOf [regularAllowance, filerAgeAllowance, spouseAgeAllowance])

  -- Line 11: net income.
  l11 <-
    keyOutput "L11" "il_net_income" "Illinois net income" $
      l9 `subtractNotBelowZero` l10

  -- Line 12: tax. Line 13 (recapture) has no input, so line 14 is line 12.
  l12 <-
    keyOutput "L12" "il_tax" "Illinois income tax" $
      roundE (l11 .*. rate (ilRate year))
  l14 <- interior "L14" "income_tax" l12

  -- Schedule ICR. Line 2 (line 15, credit for tax paid to other states) has
  -- no input, so line 3 is line 14.
  propertyTax <- stateFact DollarsUnit "IcrL4f" "property_tax_paid" propertyTaxDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "property_tax_paid")
  icrL4g <- interior "IcrL4g" "property_tax_credit_amount" (roundE (roundE propertyTax .*. rate 0.05))
  icrL5 <- interior "IcrL5" "property_tax_credit" (withinIncomeLimit l1 (smallerOf l14 icrL4g))
  icrL6 <- interior "IcrL6" "tax_after_property_tax_credit" (l14 .-. icrL5)
  educationExpenses <- stateFact DollarsUnit "IcrL7a" "k12_education_expenses" educationExpensesDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "k12_education_expenses")
  icrL7c <- interior "IcrL7c" "education_expenses_over_250" (roundE educationExpenses `subtractNotBelowZero` dollars 250)
  icrL7d <- interior "IcrL7d" "education_expense_credit_amount" (smallerOf (roundE (icrL7c .*. rate 0.25)) (dollars 750))
  icrL8 <- interior "IcrL8" "education_expense_credit" (withinIncomeLimit l1 (smallerOf icrL6 icrL7d))
  l16 <- interior "L16" "schedule_icr_credits" (icrL5 .+. icrL8)

  -- Line 19: tax after nonrefundable credits (line 18 is line 16 here).
  l19 <-
    keyOutput "L19" "tax_after_nonrefundable_credits" "Tax after nonrefundable credits" $
      l14 `subtractNotBelowZero` l16

  _ <-
    interior "ReportPropertyTaxCredit" "report_property_tax_credit" $
      ifTrue (present "IcrL4f") (dollars 0) (withinIncomeLimit l1 (ifPos l14 (dollars 1) (dollars 0)))
  _ <-
    interior "ReportEducationCredit" "report_education_credit" $
      ifTrue (present "IcrL7a") (dollars 0) (withinIncomeLimit l1 (ifPos (asDollars dependents) (ifPos icrL6 (dollars 1) (dollars 0)) (dollars 0)))
  _ <-
    interior "ReportUsObligationIncome" "report_us_obligation_income" $
      ifTrue (present "L7") (dollars 0) (ifPos (importForm us1040L2b .+. importForm us1040L3b) (dollars 1) (dollars 0))
  reportedWhenLine "il.schedule_icr.line_4.property_tax_credit_not_claimed" "state_facts.IL.property_tax_paid" "ReportPropertyTaxCredit" False "No Illinois property tax credit (Schedule ICR Section A, IL-1040 line 16) is taken: no input carries the property tax paid on an Illinois principal residence the filer owns. Federal AGI is within the credit's limit and there is tax for it to reduce, so a homeowner owes less: 5% of the property tax paid, up to the tax. Pass state_facts.IL(property_tax_paid=...), 0 for a renter."
  reportedWhenLine "il.schedule_icr.line_7.education_expense_credit_not_claimed" "state_facts.IL.k12_education_expenses" "ReportEducationCredit" False "No Illinois K-12 education expense credit (Schedule ICR Section B, IL-1040 line 16) is taken: no input carries tuition, book and lab fees paid for a K-12 student at an Illinois school or home school. The return has dependents, federal AGI is within the credit's limit and tax remains, so a parent with such expenses owes less: 25% of the expenses over $250, at most $750. Pass state_facts.IL(k12_education_expenses=...), 0 if none."
  reportedWhenLine "il.schedule_m.line_22.us_obligation_interest_taxed" "state_facts.IL.other_subtractions" "ReportUsObligationIncome" False "Schedule M line 22 subtracts interest and dividends from U.S. Treasury bonds, bills, notes, savings bonds and U.S. agency obligations included in federal AGI. No input separates them from taxable_interest or ordinary_dividends, so none was subtracted: Illinois tax is too high by 4.95% of any such income (tenforty-s48h.91). Include it in state_facts.IL(other_subtractions=...); supplying that fact, 0 included, ends this record."

  -- Payments (lines 25-33), raw.
  withheld <- rawFact DollarsUnit "L25" "il_tax_withheld" "Illinois income tax withheld"
  estimated <- rawFact DollarsUnit "L26" "estimated_payments" "Estimated tax payments"
  otherPayments <- rawFact DollarsUnit "OtherPayments" "other_payments" "Pass-through withholding, pass-through entity tax credit and refundable credits (lines 27-30)"
  l31 <-
    keyOutput "L31" "total_payments" "Total payments and refundable credit" $
      sumOf [withheld, estimated, otherPayments]
  _ <-
    keyOutput "L32" "overpayment" "Overpayment" $
      l31 `excessOf` l19
  _ <-
    keyOutput "L33" "tax_due" "Tax due" $
      l19 `subtractNotBelowZero` l31

  publicOutput "state_adjusted_gross_income" "L9"
  publicOutput "state_taxable_income" "L11"
  publicOutput "state_total_tax" "L19"
  outputs ["L1", "L10", "L12", "L31", "L32", "L33"]
