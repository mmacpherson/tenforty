module MSObligations
  ( taxpayerAgiDescription,
    spouseAgiDescription,
    agiSource,
    headOfFamilyDescription,
    headOfFamilySource,
    headOfFamilyBaseline,
    uncommonHeadOfFamily,
    declareMSObligations,
    msIncomeFacts,
    MSIncomeFacts (..),
    msItemizedFact,
    declareMSReadings,
  )
where

import Data.Text (Text)
import TenForty

taxpayerAgiDescription, spouseAgiDescription, agiSource, headOfFamilyDescription, headOfFamilySource, uncommonHeadOfFamily :: Text
taxpayerAgiDescription = "Taxpayer Column A. Actual Mississippi Form 80-105 line-13 AGI from the corresponding page-2 line-66 column, before deductions and exemptions, for a full-year joint or combined return. Finite signed whole dollars; explicit 0 is supplied, None is missing. Both taxpayer and spouse AGIs are required and used exactly. Neither column is inferred from household rounding. The sum is validated against the household entries within their source-derived per-entry rounding bound. The computation chooses the exact minimum lawful deduction/exemption allocation (2024/2025 instructions pp. 5/7). No default or assumption is used."
spouseAgiDescription = "Spouse Column B. Actual Mississippi Form 80-105 line-13 AGI from the corresponding page-2 line-66 column, before deductions and exemptions, for a full-year joint or combined return. Finite signed whole dollars; explicit 0 is supplied, None is missing. Both taxpayer and spouse AGIs are required and used exactly. Neither column is inferred from household rounding. The sum is validated against the household entries within their source-derived per-entry rounding bound. The computation chooses the exact minimum lawful deduction/exemption allocation (2024/2025 instructions pp. 5/7). No default or assumption is used."
agiSource = "Mississippi Form 80-105 page 2 and Form 80-100 instructions pp. 5-7, 2024 and 2025; docs/validation/derivations/ms-pr447-review-independent.md"
headOfFamilyDescription = "For federal Head_of_House or qualifying surviving spouse (Widow(er)), True asserts all Mississippi Head of Family conditions: maintaining the household and an actual federally qualifying dependent residing there for the required year. True selects MS Head of Family and requires num_dependents >= 1. False computes MS Single amounts; it does not certify lawful Single status. Still-married federal HoH filers may need an MS married return and prepared state handling instead. MS married HoF requires living apart from the spouse all year, not only the federal last-six-month test. Head_of_House has the documented resident-dependent baseline True when this fact is absent; a parent living elsewhere is a special circumstance supplied as False. No assumption is recorded for that baseline. Federal QSS or a positive dependent count alone never establishes QSS qualification. None is missing and refused for QSS. No dependent is synthesized."
headOfFamilySource = "MS Form 80-100 pp. 5-6; IRS QSS condition 2; docs/validation/derivations/ms-pr447-review-independent.md"
uncommonHeadOfFamily = "A qualifying parent who lives elsewhere is an uncommon federal Head of Household exception; supply False when this exception applies."

headOfFamilyBaseline :: Bool
headOfFamilyBaseline = True

declareMSObligations :: FormBuilder ()
declareMSObligations = do
  publicOutput "state_adjusted_gross_income" "L13"
  publicOutput "state_taxable_income" "L16"
  publicOutput "state_total_tax" "L21"
  rejects "ms_prepared_aggregate" ["state-adjustment", "dependent-exemption-amount"] "Mississippi Form 80-105 does not read these inputs. Dependent exemptions come from num_dependents ($1,500 each on line 10), with filer_65_or_older and spouse_65_or_older; pass dependent_exemptions=0. state_adjustment has no Mississippi line: give other income through state_facts.MS(taxable_other_income=...) and itemized deductions through state_facts.MS(itemized_deductions=...), and pass state_adjustment=0."
  planningNeedsOwner "ms_perturbation_ownership" [MarriedJoint] ["wages", "taxable-interest", "ordinary-dividends", "qualified-dividends", "short-term-gain", "long-term-gain", "business-income", "rental-income", "other-schedule-1-income"] "MS MFJ state/total-tax income derivatives and solves need to know which spouse owns the hypothetical change; the two fixed AGI facts do not identify that owner. Federal-only derivatives are supported. A federal-only solve holds the two AGI facts fixed, so it succeeds only while they stay consistent with the solved income; solve it with state=None to avoid that."
  requireThat (Require "ms_head_of_family_dependent" [HeadOfHousehold, QualifyingWidow] [] ["HeadOfFamilyEligible"] [LessEqual (IntegerLiteral 1) (IntegerLine "Dependents")] "MS Head of Family requires num_dependents >= 1: federal Head_of_House is taken as Mississippi Head of Family, which needs a qualifying dependent living in the home (Form 80-100 instructions pp. 5-6). Pass num_dependents with the number of dependents (at least 1). If the filer is federal head of household without a dependent of their own in the home, for example for a parent who lives elsewhere, pass state_facts=tenforty.state_facts.MS(head_of_family_eligible=False), which computes Mississippi Single amounts; see docs/states/MS.md.")
  let columns = IntegerSum [IntegerLine "TaxpayerAGI", IntegerLine "SpouseAGI"]
      reference = IntegerLine "L66"
      bound = IntegerLine "AGIConsistencyBound"
  requireThat (Require "ms_agi_fact_consistency" [MarriedJoint] ["TaxpayerAGI", "SpouseAGI"] [] [LessEqual (IntegerDifference columns reference) bound, LessEqual (IntegerDifference reference columns) bound] "MS line-13 AGI facts are inconsistent with the household entries' rounding bound. Supply both actual whole-dollar columns.")

msSource :: Text
msSource = "Mississippi Form 80-105 and Form 80-100 instructions, 2024 (Rev. 10/24) and 2025 (Rev. 12/25): https://www.dor.ms.gov/sites/default/files/Forms/Individual/80100241.pdf, https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100251%202.pdf"

stateWagesDescription, taxableExemptInterestDescription, taxableOtherIncomeDescription, itemizedDeductionsDescription :: Text
stateWagesDescription = "Total Mississippi state wages from W-2 box 16 (\"State wages, tips, etc.\"), all W-2s added; nonnegative; 0 is allowed. Form 80-105 line 38 takes wages from box 16 (instructions, Line 38), not box 1. When given it replaces w2_income on line 38; federal tax still uses w2_income. Absent, line 38 is w2_income and a return with wages reports ms.form_80105.line_38.federal_wages."
taxableExemptInterestDescription = "The part of tax_exempt_interest (federal Form 1040 line 2a) that Mississippi taxes: interest on obligations of other states, their cities and political subdivisions, and other countries (instructions, Line 43). Interest on Mississippi and U.S. obligations stays exempt. Added to the line 43 interest entry. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which bonds paid it. 0 is allowed; at most tax_exempt_interest."
taxableOtherIncomeDescription = "The part of schedule_1_income (federal Schedule 1 other income) that Mississippi taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. Mississippi builds income from its own lines and exempts in total Social Security, railroad retirement benefits, and retirement income from federal, state and private retirement systems (pensions, annuities, IRA and 401(k) distributions received on retirement) (instructions, Line 46). Mississippi casino gambling winnings are not Mississippi income. Include what Form 80-105 lines 45 to 48 tax: alimony received under a pre-2019 agreement, early or excess distributions taxable under Form 5329 and other non-retirement pension amounts, unemployment compensation, and Schedule N other income such as non-Mississippi gambling winnings, prizes and awards. Whole dollars: the sum of the whole-dollar entries on those lines. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say what it holds."
itemizedDeductionsDescription = "Mississippi itemized deductions, Form 80-108 Schedule A line 8, entered on Form 80-105 line 14: the federal Schedule A amounts without state income taxes or taxes in lieu of them (including tax withheld on Mississippi gaming winnings) and without Mississippi gaming losses (instructions, Line 14 and Schedule A). Nonnegative; 0 is allowed and means the standard deduction. Line 14 takes the larger of this amount and the standard deduction. Mississippi allows itemizing even when the federal return takes the standard deduction. Required whenever itemized_deductions, federal_itemized or state_and_local_taxes is nonzero, because the federal amount includes state income taxes Mississippi does not allow."

-- | The page-2 entries the natural inputs fill beyond their own lines:
-- line 38 from state_wages, line 43 with other states' bond interest, and
-- the taxable part of schedule_1_income as one line 45-48 entry.
data MSIncomeFacts = MSIncomeFacts
  { msWagesEntry :: Expr Dollars,
    msInterestEntry :: Expr Dollars,
    msOtherIncomeEntry :: Expr Dollars
  }

zeroIfAbsentAll :: [(FilingStatus, Absence)]
zeroIfAbsentAll = [(status, ZeroIfAbsent) | status <- allFilingStatuses]

msIncomeFacts :: Expr Dollars -> Expr Dollars -> FormBuilder MSIncomeFacts
msIncomeFacts federalWages interest = do
  stateWages <- stateFact DollarsUnit "StateWages" "state_wages" stateWagesDescription zeroIfAbsentAll False msSource
  declare (NonnegativePublicAmount "state_wages")
  wagesEntry <- interior "L38Entry" "wages_entry" (ifTrue (present "StateWages") stateWages federalWages)

  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "TaxableExemptInterest" "taxable_exempt_interest" taxableExemptInterestDescription zeroIfAbsentAll False msSource
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Mississippi taxes (interest on other states' and their subdivisions' obligations, Form 80-105 line 43), which the federal amount does not identify. Mississippi and U.S. obligations stay exempt; 0 is valid.")
  _ <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  _ <- interior "TaxableExemptInterestRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  requireThat (Require "ms_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableExemptInterestRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.MS.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  interestEntry <- interior "L43Entry" "interest_entry" (interest .+. smallerOf taxableExempt exemptInterest)

  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription zeroIfAbsentAll True msSource
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part Mississippi taxes on Form 80-105 lines 45 to 48, which the federal aggregate does not identify: Mississippi exempts Social Security, railroad retirement and retirement income (pensions, IRA and 401(k) distributions) in total, and Mississippi casino winnings. 0 is valid when none of it is taxable; it cannot exceed a positive schedule_1_income.")
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  _ <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  requireThat (Require "ms_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.MS.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  otherEntry <- interior "OtherIncomeEntry" "taxable_other_income_entry" (smallerOf taxableOther otherPositive)
  pure (MSIncomeFacts wagesEntry interestEntry otherEntry)

msItemizedFact :: FormBuilder (Expr Dollars)
msItemizedFact = do
  itemized <- stateFact DollarsUnit "L14a" "itemized_deductions" itemizedDeductionsDescription zeroIfAbsentAll False msSource
  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "Nonzero itemized_deductions, federal_itemized or state_and_local_taxes requires the Mississippi itemized deductions (Form 80-108 Schedule A line 8), which leave out state income taxes and Mississippi gaming losses. Line 14 takes the larger of it and the Mississippi standard deduction; 0 is valid and means the standard deduction.")
  pure itemized

usObligationText, federalWagesText :: Text
usObligationText = "Form 80-108 Part II subtracts interest on U.S. government obligations (Treasury bills, notes and bonds, savings bonds) from interest (Schedule B line 2) and the part of dividends paid from such interest (line 5). No input separates it from taxable_interest or ordinary_dividends, so none was subtracted: Mississippi tax is too high by the 4.7% (2024) or 4.4% (2025) rate on any such amount (tenforty-s48h.91)."
federalWagesText = "Form 80-105 line 38 takes wages from W-2 box 16 (state wages). state_wages was not given, so line 38 is w2_income (box 1). Where box 16 differs, pass state_facts.MS(state_wages=...)."

-- | Readings reported only where they can change Mississippi tax.
declareMSReadings :: Expr Dollars -> Expr Dollars -> Expr Dollars -> Expr Dollars -> FormBuilder ()
declareMSReadings federalWages interest dividends taxedBalance = do
  _ <- interior "ReportUsObligationIncome" "report_us_obligation_income" (ifPos (max0 interest .+. max0 dividends) (ifPos taxedBalance (dollars 1) (dollars 0)) (dollars 0))
  _ <- interior "ReportFederalWages" "report_federal_wages" (ifTrue (present "StateWages") (dollars 0) (ifPos federalWages (dollars 1) (dollars 0)))
  reportedWhenLine "ms.form_80108.part_ii.us_obligation_interest_taxed" "" "ReportUsObligationIncome" False usObligationText
  reportedWhenLine "ms.form_80105.line_38.federal_wages" "state_facts.MS.state_wages" "ReportFederalWages" False federalWagesText
