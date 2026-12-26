{-# LANGUAGE OverloadedStrings #-}

-- | The Ohio IT 1040 state facts' wording, shared by the 2024 and 2025 forms.
module OHIT1040Facts
  ( qualifyingIncomeDescription,
    jointFilingCreditSource,
    otherBusinessIncomeDescription,
    businessIncomeSource,
    rentalRequirement,
    taxableOtherIncomeDescription,
    taxableOtherIncomeRequirement,
    taxableExemptInterestDescription,
    taxableExemptInterestRequirement,
    adjustmentsSource,
    retirementIncomeDescription,
    creditsSource,
    usObligationText,
    eicUndeterminedText,
    retirementIncomeAbsentText,
  )
where

import Data.Text (Text)

qualifyingIncomeDescription :: Text
qualifyingIncomeDescription =
  "True when, on an Ohio married-filing-jointly return, each spouse separately \
  \has at least $500 of qualifying income: income included in Ohio adjusted \
  \gross income other than interest, dividends and distributions, capital \
  \gains, and rents and royalties. Amounts deducted on the Ohio Schedule of \
  \Adjustments (for example business income under the business income \
  \deduction, Social Security, state and local tax refunds) are not in Ohio \
  \AGI and do not count; wages do. It states a fact about the spouses' \
  \income, not whether the credit is allowed: the credit's percentage, its \
  \$650 cap and the 2025 MAGI limit are computed."

jointFilingCreditSource :: Text
jointFilingCreditSource =
  "R.C. 5747.05(E); Ohio IT 1040 booklet, Schedule of Credits line 12 \
  \(Joint Filing Credit), 2024 pp. 29-30 and 2025 p. 29; \
  \docs/validation/derivations/oh-joint-filing-credit-2024-2025.md"

otherBusinessIncomeDescription :: Text
otherBusinessIncomeDescription =
  "Ohio business income other than Schedule C that is included in federal \
  \AGI: Schedule of Business Income lines 1 and 3 to 9, signed. It adds to \
  \the Schedule C amount (self_employment_income) on line 10. Rental income \
  \belongs here only when renting is a trade or business (2025 IT 1040 \
  \booklet p. 11: a managed rental qualifies, a two-week home rental does \
  \not); so do K-1 or other business income carried in schedule_1_income \
  \and business capital gains. Required, explicit 0 allowed, with nonzero \
  \rental_income; otherwise 0 when absent."

businessIncomeSource :: Text
businessIncomeSource =
  "R.C. 5747.01(B); Ohio Schedule of Business Income and IT 1040 booklet \
  \pp. 11-12, 26-27, 2024 and 2025"

rentalRequirement :: Text
rentalRequirement =
  "Nonzero rental_income requires the Ohio business income other than \
  \Schedule C: rent is Ohio business income only when renting is a trade or \
  \business (2025 IT 1040 booklet p. 11)."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that is \
  \in Ohio adjusted gross income, nonnegative, at most a positive \
  \schedule_1_income; 0 is allowed. Ohio starts from federal AGI and deducts \
  \on the Schedule of Adjustments, among others, taxable state and local \
  \income tax refunds (line 15), taxable Social Security and certain \
  \railroad benefits (lines 16 and 17) and uniformed services retirement \
  \income; the rest of a positive schedule_1_income is deducted on IT 1040 \
  \line 2b. Unemployment compensation, gambling and lottery winnings, and \
  \pensions or K-1 business income carried in schedule_1_income stay in \
  \Ohio AGI and belong in this amount. A negative schedule_1_income stays \
  \in Ohio AGI, with this fact 0. Required whenever schedule_1_income is \
  \nonzero, because the federal aggregate does not say what it holds."

taxableOtherIncomeRequirement :: Text
taxableOtherIncomeRequirement =
  "Nonzero schedule_1_income requires the part in Ohio adjusted gross \
  \income: Ohio deducts state and local income tax refunds, Social Security \
  \and certain railroad benefits (Schedule of Adjustments lines 15 to 17), \
  \which the federal aggregate does not identify."

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest that Ohio taxes: interest and dividends \
  \on obligations of states other than Ohio and their political \
  \subdivisions (Schedule of Adjustments line 1), nonnegative, at most \
  \tax_exempt_interest; 0 is allowed. Interest on Ohio public obligations \
  \stays exempt. Added on IT 1040 line 2a. Required whenever \
  \tax_exempt_interest is nonzero, because the federal amount does not say \
  \which states issued the bonds."

taxableExemptInterestRequirement :: Text
taxableExemptInterestRequirement =
  "Nonzero tax_exempt_interest requires the part Ohio taxes (interest on \
  \other states' obligations, Schedule of Adjustments line 1), which the \
  \federal amount does not identify."

adjustmentsSource :: Text
adjustmentsSource =
  "R.C. 5747.01(A); Ohio Schedule of Adjustments and IT 1040 booklet, \
  \2024 and 2025: additions line 1, deductions lines 15 to 17"

retirementIncomeDescription :: Text
retirementIncomeDescription =
  "Retirement income included in Ohio adjusted gross income, for the \
  \retirement income credit (Schedule of Credits line 2, Table 2): \
  \benefits, annuities or distributions from a pension, profit-sharing or \
  \retirement plan, such as a traditional IRA or 401(k), received on \
  \account of retirement; on a joint return, both spouses' together; \
  \nonnegative; 0 is allowed. Amounts deducted on the Schedule of \
  \Adjustments, such as Social Security and uniformed services retirement \
  \income, do not count. The income itself must already be in federal AGI \
  \through another input. The credit is $25 to $200 per return when MAGI \
  \less exemptions is under $100,000. Give 0 if a lump sum retirement \
  \credit was ever taken. The credit has no age requirement. Absent means \
  \none: a return with at least $501 of taxable_other_income, \
  \taxable_ira_distributions and taxable_pensions together reports \
  \oh.schedule_of_credits.retirement_income_credit.not_claimed where the \
  \credit could lower the tax."

creditsSource :: Text
creditsSource =
  "R.C. 5747.055(B) and 5747.71; Ohio Schedule of Credits lines 2 and 13, \
  \IT 1040 booklet 2024 pp. 28-30 and 44, 2025 pp. 28-30 and 44"

usObligationText :: Text
usObligationText =
  "The Schedule of Adjustments deduction for interest and dividends on U.S. \
  \obligations (Treasury bills, notes and bonds, savings bonds, and fund \
  \dividends from them; 2024 line 25, 2025 line 26) is taken as 0: no input \
  \says how much of taxable_interest or ordinary_dividends came from them. \
  \Ohio does not tax that income, so if any of it did, Ohio tax is \
  \overstated by up to 3.125% of that amount (tenforty-s48h.91)."

eicUndeterminedText :: Text
eicUndeterminedText =
  "The federal earned income credit is not determined (eitc_eligible unset, \
  \or True without num_eitc_children), so the Ohio earned income credit \
  \(Schedule of Credits line 13: 30% of the federal credit, nonrefundable) \
  \is computed as 0. The return has dependents or files as head of \
  \household, federal AGI is under the federal credit's limit for three \
  \qualifying children, and Ohio tax remains, so the credit could lower \
  \state_total_tax. Pass eitc_eligible and num_eitc_children to compute it."

retirementIncomeAbsentText :: Text
retirementIncomeAbsentText =
  "No Ohio retirement income credit is computed (Schedule of Credits line \
  \2, Table 2: $25 to $200 per return). The credit is for income from a \
  \pension, profit-sharing or retirement plan (such as a traditional IRA or \
  \401(k)) received on account of retirement and included in Ohio AGI, at \
  \any age; Social Security and other amounts deducted on the Schedule of \
  \Adjustments do not count. Such income can come from \
  \taxable_ira_distributions, taxable_pensions and schedule_1_income, and \
  \this return keeps $501 or more of them in Ohio AGI (taxable_other_income \
  \may instead be unemployment compensation, gambling winnings or other \
  \income that earns no credit, and a distribution may not be on account of \
  \retirement). MAGI less \
  \exemptions is under $100,000 and Ohio tax remains, so the credit would \
  \lower the tax if part of that income is retirement income. Pass \
  \state_facts.OH(retirement_income=...) with the retirement income \
  \included in Ohio AGI (both spouses together on a joint return), or 0 if \
  \none of it is or a lump sum retirement credit was ever taken."
