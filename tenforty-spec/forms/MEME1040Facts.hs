{-# LANGUAGE OverloadedStrings #-}

-- | The Maine Form 1040ME state facts' and reported readings' wording, shared
-- by the 2024 and 2025 forms. Sources: 2024 Form 1040ME instruction booklet
-- (Schedule 1A p. 6, Schedule 1S pp. 7-8, Schedule A pp. 9-10), 2025 booklet
-- (the same sections, printed one page later), the Schedule 1A, 1S, 2 and A
-- forms and the credit worksheets for each year.
module MEME1040Facts
  ( scheduleSource,
    taxableExemptInterestDescription,
    taxableExemptInterestRequirement,
    taxableOtherIncomeDescription,
    taxableOtherIncomeRequirement,
    itemizedDeductionsDescription,
    itemizedDeductionsRequirement,
    federalOptimumText,
    usObligationText,
    earnedIncomeCreditText,
    mainePersDescription,
    mainePersAbsentText,
  )
where

import Data.Text (Text)

scheduleSource :: Text
scheduleSource =
  "36 M.R.S. 5122; Form 1040ME Schedules 1A and 1S and the 1040ME \
  \instruction booklet (Schedule 1A line 1; Schedule 1S lines 1 to 4), \
  \2024 and 2025"

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Maine \
  \taxes: interest from bonds of states other than Maine and of their \
  \municipalities (Form 1040ME Schedule 1A line 1: \"enter bond interest \
  \from City of New York but not Portland, Maine\"). Interest on Maine state \
  \and municipal bonds stays exempt. Added on Schedule 1A line 1 and so on \
  \Form 1040ME line 15a. Nonnegative, at most tax_exempt_interest; 0 is \
  \allowed. Required whenever tax_exempt_interest is nonzero, because the \
  \federal amount does not say which bonds paid it."

taxableExemptInterestRequirement :: Text
taxableExemptInterestRequirement =
  "Nonzero tax_exempt_interest requires the part Maine taxes (interest from \
  \bonds of other states and their municipalities, Schedule 1A line 1), \
  \which the federal amount does not identify. Maine bonds stay exempt."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that \
  \Maine taxes, nonnegative, at most a positive schedule_1_income; 0 is \
  \allowed. Maine starts from federal adjusted gross income, so other income \
  \stays taxed unless Form 1040ME Schedule 1S subtracts it. Leave out what \
  \Schedule 1S subtracts: state and local income tax refunds included in \
  \federal AGI, from any state (line 2); taxable Social Security benefits, \
  \railroad retirement benefits and Railroad Retirement Board unemployment \
  \and sick benefits (line 3); and the pension income deduction (line 4, its \
  \worksheet) for any eligible pension or IRA income carried here. Other \
  \unemployment compensation, gambling and lottery winnings and the rest \
  \are taxed and belong in this amount. The rest of a positive \
  \schedule_1_income is subtracted on Form 1040ME line 15b. A negative \
  \schedule_1_income stays in Maine income, with this fact 0. Required \
  \whenever schedule_1_income is nonzero, because the federal aggregate does \
  \not say what it holds."

taxableOtherIncomeRequirement :: Text
taxableOtherIncomeRequirement =
  "Nonzero schedule_1_income requires the part Maine taxes: Schedule 1S \
  \subtracts state income tax refunds (line 2) and Social Security and \
  \railroad retirement benefits (line 3) included in federal AGI, but not \
  \unemployment or lottery winnings, and the federal aggregate does not \
  \identify them."

itemizedDeductionsDescription :: Text -> Text
itemizedDeductionsDescription cap =
  "Maine itemized deductions, Form 1040ME Schedule 2 line 7, before the \
  \line 17 phase-out worksheet: federal Schedule A line 17 less the taxes on \
  \Schedule A line 5e and the other line 2 removals, plus real estate and \
  \personal property taxes (lines 3b and 3c), limited to "
    <> cap
    <> ", plus medical and dental expenses (line 2d), which the limit does \
       \not reach. Used only when the federal return itemizes, and only when \
       \larger than the Maine standard deduction. Nonnegative; 0 is allowed. \
       \Required when federal itemized expenses are nonzero, unless the \
       \standard deduction is elected."

itemizedDeductionsRequirement :: Text
itemizedDeductionsRequirement =
  "Nonzero federal itemized expenses require Maine Schedule 2 line 7: Maine \
  \removes state and local income or sales taxes from federal Schedule A \
  \line 17, adds back property taxes and limits the result ($35,250 for \
  \2024, $36,300 for 2025, medical expenses not limited). The federal \
  \amounts do not settle it."

federalOptimumText :: Text
federalOptimumText =
  "Auto chooses the federal deduction using federal amounts, then applies \
  \that election to Maine: Maine itemizes only when the federal return \
  \does. It does not optimize combined federal and Maine tax. Compare \
  \explicit Standard and Itemized elections with prepared Maine itemized \
  \deductions when choosing a joint federal/state election."

usObligationText :: Text
usObligationText =
  "Maine Form 1040ME Schedule 1S line 1 subtracts income from direct \
  \obligations of the U.S. Government (Series EE and HH savings bonds, \
  \Treasury bills and notes) included in federal AGI. No input separates it \
  \from taxable_interest or ordinary_dividends, so none was subtracted: \
  \Maine tax is too high by 5.8% to 7.15% of any such income ($58 to $71.50 \
  \per $1,000; tenforty-s48h.91)."

earnedIncomeCreditText :: Text
earnedIncomeCreditText =
  "The Maine earned income tax credit (Schedule A line 4) is 25% of the \
  \federal earned income credit, or 50% for a filer with no qualifying \
  \child. It is refundable for Maine residents, so it is paid like a \
  \payment: state_total_tax (Form 1040ME line 24, net tax) does not \
  \subtract it, and it is not computed."

mainePersDescription :: Text
mainePersDescription =
  "Maine Public Employees Retirement System (MainePERS) contributions for the \
  \year from a Maine state or municipal Form W-2 (Form 1040ME Schedule 1A \
  \line 3). Federal wages leave these pick-up contributions out, and Maine \
  \adds them back. Nonnegative; 0 is allowed and states there are none. \
  \Absent, none is added, and a return with wages reports \
  \me.schedule_1a.line_3.no_mainepers_contributions."

mainePersAbsentText :: Text
mainePersAbsentText =
  "Form 1040ME Schedule 1A line 3 adds the Maine Public Employees Retirement \
  \System contributions shown on a Maine state or municipal Form W-2, which \
  \federal wages leave out. None was added, because \
  \state_facts.ME.public_employee_414h_contributions is absent: a MainePERS \
  \member's Maine tax is too low by 5.8% to 7.15% of the contributions ($58 \
  \to $71.50 per $1,000). Pass the W-2 amount, or 0 to state that there are \
  \none."
