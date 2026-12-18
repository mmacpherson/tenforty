{-# LANGUAGE OverloadedStrings #-}

-- | The Ohio IT 1040 state facts' wording, shared by the 2024 and 2025 forms.
module OHIT1040Facts
  ( qualifyingIncomeDescription,
    jointFilingCreditSource,
    otherBusinessIncomeDescription,
    businessIncomeSource,
    rentalRequirement,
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
