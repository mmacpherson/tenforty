{-# LANGUAGE OverloadedStrings #-}

-- | Schedule CA (540) Part I entries the public inputs reach, shared by the
-- 2024 and 2025 Form 540.
--
-- Each is a state fact, because the federal amount does not say how
-- California treats it (Schedule CA (540) instructions, both years):
--
-- * Line 2, column C: interest on other states' and their municipalities'
--   obligations, from federal Form 1040 line 2a ("Enter in column C the
--   interest you identified as tax-exempt interest on your federal Form 1040
--   ... line 2a, and which you received from ... Non-California state bonds").
--
-- * Section B lines 1, 7 and 8b and Section A line 6, column B: California
--   does not tax a state income tax refund, unemployment compensation,
--   California lottery winnings or Social Security benefits. Federal Schedule 1 other income can hold any of them,
--   so the part California taxes is a fact and the rest is subtracted.
--
-- * Line 1, columns B and C: W-2 box 16 state wages against box 1. California
--   taxes employer health savings account contributions (box 12 code W,
--   "line 1h, column C") that box 1 leaves out.
module CaliforniaIncome
  ( scheduleCaPublicEntries,
    scheduleCaOtherColumns,
  )
where

import Data.Text (Text)
import FormRefs
import TenForty

zeroIfAbsent :: [(FilingStatus, Absence)]
zeroIfAbsent = [(status, ZeroIfAbsent) | status <- allFilingStatuses]

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that California taxes: interest and exempt-interest dividends from obligations of other states and their political subdivisions (non-California state and municipal bonds, District of Columbia obligations issued after December 27, 1973, and funds that do not meet California's 50% rule). It is added on Schedule CA (540) Part I line 2, column C, and so on Form 540 line 16. Interest on California obligations stays exempt. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it; 0 is allowed. At most tax_exempt_interest."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that California taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. California does not tax a state income tax refund (Schedule CA (540) Part I Section B line 1), unemployment compensation or Paid Family Leave (line 7), California lottery winnings (line 8b; lottery winnings from other states are taxed) or Social Security benefits (Section A line 6): the rest of a positive schedule_1_income is subtracted in column B and so on Form 540 line 14. A negative schedule_1_income is taken as California's, with this fact 0. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say how California treats it."

stateWagesDescription :: Text
stateWagesDescription =
  "Total state wages from W-2 box 16, all W-2s added (Form 540 line 12: \"your state wages from all states\"); nonnegative. Box 16 differs from box 1 where California taxes pay that federal law excludes, chiefly employer and pre-tax payroll health savings account contributions (W-2 box 12 code W), which Schedule CA (540) Part I line 1h adds in column C. The excess of box 16 over w2_income (box 1) is added in column C, and a shortfall subtracted in column B, reaching Form 540 lines 16 and 14. Absent, no wage adjustment is made, and a return with wages reports ca.schedule_ca.line_1.federal_wages."

incomeSubtractionsDescription :: Text
incomeSubtractionsDescription =
  "Schedule CA (540) Part I line 27, column B (subtractions from federal income), less the column B amounts tenforty enters itself from other inputs: federal Form 1040 line 6b, the part of a positive schedule_1_income that is not taxable_other_income (a state tax refund, unemployment, California lottery winnings, Social Security), and the amount by which state_wages falls short of w2_income. Leave those out: they are already subtracted, and included here they would be subtracted twice, which tenforty cannot detect because this is one total. Everything else in column B belongs here, such as interest on U.S. obligations (U.S. savings bonds, Treasury bills, notes and bonds) inside taxable_interest (line 2, column B). California lottery winnings are not: they are inside schedule_1_income (federal Schedule 1 line 8b), so leave them out of taxable_other_income instead. Supplying this fact, 0 included, states that column B is complete, which ends the ca.schedule_ca.line_2.us_obligation_interest_taxed record. Signed: the form's rule moves a negative column B to Form 540 line 16 as a positive amount ('If column B is a negative number, transfer the amount as a positive number to Form 540, line 16'). Zero if absent."

incomeAdditionsDescription :: Text
incomeAdditionsDescription =
  "Schedule CA (540) Part I line 27, column C (additions to federal income), less the column C amounts tenforty enters itself from other inputs: taxable_exempt_interest (other states' bond interest, line 2) and the amount by which state_wages exceeds w2_income (line 1, such as health savings account contributions). Leave those out: they are already added, and included here they would be added twice, which tenforty cannot detect because this is one total. Everything else in column C belongs here, such as the federal foreign earned income and housing exclusion (line 8d, column C). A section 529 plan rollover to a Roth IRA excluded federally also belongs here (line 8z, column C), but California adds a 2 1/2% tax on it (Form 540 line 63, form FTB 3805P), which tenforty does not compute. Signed: the form's rule moves a negative column C to Form 540 line 14 as a positive amount ('If column C is a negative number, transfer the amount as a positive number to Form 540, line 14'). Zero if absent."

-- | The rest of Schedule CA (540) Part I, as two signed totals: column B and
-- column C less what 'scheduleCaPublicEntries' enters (tenforty-s48h.84).
scheduleCaOtherColumns :: Text -> FormBuilder (Expr Dollars, Expr Dollars)
scheduleCaOtherColumns source = do
  subtractions <- stateFact DollarsUnit "ScheduleCaColumnB" "income_subtractions" incomeSubtractionsDescription zeroIfAbsent False source
  excludesBenefits <- stateFact BoolUnit "NetOfBenefits" "income_subtractions_exclude_social_security" "Set True when income_subtractions excludes the taxable benefits on federal Form 1040 line 6b. Required when you supply income_subtractions and positive social_security_benefits." zeroIfAbsent False source
  _ <-
    interior "BenefitsOverlap" "benefits_overlap" $
      ifTrue (present "ScheduleCaColumnB") (ifTrue excludesBenefits (dollars 0) (ifPos (importForm us1040L6a) (dollars 1) (dollars 0))) (dollars 0)
  requireThat (Require "ca_benefits_overlap" allFilingStatuses [] [] [Equal (IntegerLine "BenefitsOverlap") (IntegerLiteral 0)] "California subtracts federal line 6b automatically. Remove Social Security from state_facts.CA.income_subtractions and pass income_subtractions_exclude_social_security=True.")
  additions <- stateFact DollarsUnit "ScheduleCaColumnC" "income_additions" incomeAdditionsDescription zeroIfAbsent False source
  pure (roundE subtractions, roundE additions)

-- | Declare the facts and return the Schedule CA (540) Part I column B and
-- column C amounts they produce, in whole dollars, each nonnegative.
scheduleCaPublicEntries :: Text -> FormBuilder (Expr Dollars, Expr Dollars)
scheduleCaPublicEntries source = do
  _ <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE (importForm us1040L2a))
  taxableExempt <- stateFact DollarsUnit "ScheduleCaL2TaxableExempt" "taxable_exempt_interest" taxableExemptInterestDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part California taxes (other states' obligations), which the federal amount does not identify.")
  line2ColumnC <- interior "ScheduleCaL2ColumnC" "other_state_obligation_interest" (roundE taxableExempt)
  requireThat (Require "ca_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "ScheduleCaL2ColumnC") (IntegerLine "TaxExemptInterestRounded")] "state_facts.CA.taxable_exempt_interest cannot exceed tax_exempt_interest.")

  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part California taxes, which the federal aggregate does not identify: California does not tax a state income tax refund, unemployment compensation, California lottery winnings or Social Security benefits.")
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  exemptOther <- interior "ScheduleCaExemptOtherIncome" "exempt_other_income" (otherPositive `subtractNotBelowZero` taxableOtherRounded)
  requireThat (Require "ca_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.CA.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")

  stateWages <- stateFact DollarsUnit "ScheduleCaStateWages" "state_wages" stateWagesDescription zeroIfAbsent False source
  declare (NonnegativePublicAmount "state_wages")
  wageDifference <-
    interior "ScheduleCaWageDifference" "state_wages_less_federal" $
      ifTrue (present "ScheduleCaStateWages") (roundE stateWages .-. roundE (importForm us1040L1z)) (dollars 0)
  line1ColumnB <- interior "ScheduleCaL1ColumnB" "wage_subtraction" (max0 (neg wageDifference))
  line1ColumnC <- interior "ScheduleCaL1ColumnC" "wage_addition" (max0 wageDifference)

  pure (line1ColumnB .+. exemptOther, line1ColumnC .+. line2ColumnC)
