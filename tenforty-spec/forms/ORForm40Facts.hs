{-# LANGUAGE OverloadedStrings #-}

-- | The Oregon OR-40 state facts' wording and reported assumptions, shared by
-- the 2024 and 2025 forms.
module ORForm40Facts
  ( taxableExemptInterestDescription,
    taxableExemptInterestRequirement,
    taxableOtherIncomeDescription,
    taxableOtherIncomeRequirement,
    itemizedDeductionsDescription,
    itemizedDeductionsRequirement,
    usObligationText,
    localIncomeTaxText,
    itemizedNotSuppliedText,
  )
where

import Data.Text (Text)

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Oregon \
  \taxes: interest and dividends on bonds and notes of states other than \
  \Oregon and their political subdivisions (Schedule OR-ASC addition code \
  \158), nonnegative, at most tax_exempt_interest; 0 is allowed. Interest on \
  \Oregon bonds stays exempt. Added on OR-40 line 8. Required whenever \
  \tax_exempt_interest is nonzero, because the federal amount does not say \
  \which state issued the bonds."

taxableExemptInterestRequirement :: Text
taxableExemptInterestRequirement =
  "Nonzero tax_exempt_interest requires the part Oregon taxes (interest on \
  \other states' bonds, Schedule OR-ASC addition code 158), which the federal \
  \amount does not identify. Oregon bonds stay exempt."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that Oregon \
  \taxes, nonnegative, at most a positive schedule_1_income; 0 is allowed. \
  \Oregon starts from federal AGI and subtracts Social Security and tier 1 \
  \railroad retirement benefits included in it (OR-40 line 11), an Oregon \
  \income tax refund (line 12, federal Schedule 1 line 1) and the Schedule \
  \OR-ASC subtractions, such as tier 2 railroad retirement benefits: leave \
  \those out. Unemployment compensation, other states' and local income tax \
  \refunds, gambling winnings and other income stay taxed and belong in this \
  \amount. The rest of a positive schedule_1_income is subtracted. A negative \
  \schedule_1_income stays in Oregon income, with this fact 0. Required \
  \whenever schedule_1_income is nonzero, because the federal aggregate does \
  \not say what it holds."

taxableOtherIncomeRequirement :: Text
taxableOtherIncomeRequirement =
  "Nonzero schedule_1_income requires the part Oregon taxes: Oregon subtracts \
  \Social Security (OR-40 line 11), an Oregon income tax refund (line 12) and \
  \railroad retirement benefits (Schedule OR-ASC), but not unemployment or \
  \other states' refunds, and the federal aggregate does not identify them."

itemizedDeductionsDescription :: Text
itemizedDeductionsDescription =
  "Oregon itemized deductions, Schedule OR-A line 23 (OR-40 line 16), \
  \nonnegative; 0 is allowed. Schedule OR-A rebuilds the federal itemized \
  \deductions without Oregon income tax or Oregon withholding (line 5), with \
  \income and property taxes limited to $10,000 for 2024 and $40,000 for 2025 \
  \(half for married filing separately, line 9). Oregon takes the larger of \
  \this and its standard deduction (line 18), whatever the federal return \
  \does. Required whenever itemized_deductions, federal_itemized or \
  \state_and_local_taxes is nonzero, unless standard_or_itemized is \
  \'Standard'. Absent otherwise, Oregon takes its standard deduction, \
  \reported as or.schedule_or_a.itemized_deductions_not_supplied where the \
  \federal itemized total exceeds it."

itemizedDeductionsRequirement :: Text
itemizedDeductionsRequirement =
  "Nonzero federal itemized expenses require the Oregon itemized deductions, \
  \Schedule OR-A line 23: Oregon leaves out Oregon income tax (line 5), which \
  \the federal amounts do not separate, and takes the larger of Schedule OR-A \
  \and its small standard deduction (OR-40 line 18). 0 is valid when nothing \
  \is deductible for Oregon."

usObligationText :: Text
usObligationText =
  "Oregon subtracts interest and dividends from U.S. government bonds and \
  \notes included in federal income (Schedule OR-ASC subtraction code 315: \
  \savings bonds, Treasury bills, notes and bonds, and fund dividends paid \
  \from them). No input separates it from taxable_interest or \
  \ordinary_dividends, so none was subtracted: Oregon tax is too high by the \
  \marginal rate (4.75% to 9.9%) on any such income (tenforty-s48h.91)."

localIncomeTaxText :: Text
localIncomeTaxText =
  "state_total_tax is the Oregon income tax only (OR-40 line 31). Oregon \
  \taxable income is above $125,000 (single or married filing separately) or \
  \$200,000 (joint, head of household or qualifying surviving spouse), where \
  \two Portland-area income taxes begin. They are filed on separate returns \
  \with the City of Portland Revenue Division and are not computed: a \
  \full-year resident of the Metro district owes the Supportive Housing \
  \Services tax, 1% of Oregon taxable income above that threshold (Form \
  \MET-40), and a full-year Multnomah County resident owes the Preschool for \
  \All tax, 1.5% above it plus another 1.5% above $250,000 or $400,000 (Form \
  \MC-40). A filer who lives in neither owes neither."

itemizedNotSuppliedText :: Text
itemizedNotSuppliedText =
  "Oregon itemized deductions (Schedule OR-A line 23) were not supplied, so \
  \Oregon took its standard deduction (OR-40 line 17), although the federal \
  \itemized total, forced to the standard deduction federally with \
  \standard_or_itemized='Standard', is larger than it. Oregon takes the \
  \larger of the two whatever the federal return does, so Oregon tax may be \
  \too high by the marginal rate (4.75% to 9.9%) on the difference. Pass \
  \state_facts.OR(itemized_deductions=...), Schedule OR-A line 23, which \
  \leaves out Oregon income tax."
