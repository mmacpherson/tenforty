module TablesAZ2024
  ( azTaxRate2024,
    azStandardDeduction2024,
    azAgeExemption2024,
    azChildCredit2024,
    azOtherDependentCredit2024,
    azDependentCreditThreshold2024,
    azFamilyCreditIncomeLimits2024,
    azFamilyCreditPerPerson2024,
    azFamilyCreditCap2024,
  )
where

import TenForty.Types

-- | 2024 Arizona State flat tax rate
-- Source: Arizona DOR Individual Income Tax Highlights (https://azdor.gov/forms/individual-income-tax-highlights)
-- Arizona uses a flat 2.5% tax rate on all taxable income for all filing statuses.
azTaxRate2024 :: Rational
azTaxRate2024 = 0.025

-- | 2024 Arizona standard deduction amounts
-- Order: Single, MFJ, MFS, HoH, QW
-- Source: Arizona Form 140 Instructions (2024)
-- Single: $14,600
-- MFJ: $29,200
-- MFS: $14,600
-- HoH, and a federal qualifying surviving spouse, who files Arizona
-- as head of household: $21,900
azStandardDeduction2024 :: ByStatus (Amount Dollars)
azStandardDeduction2024 = byStatus 14600 29200 14600 21900 21900

-- The rest is from the 2024 Form 140 instructions,
-- https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2024_140i.pdf

-- | Line 38, per filer (and joint-return spouse) aged 65 or over.
azAgeExemption2024 :: Amount Dollars
azAgeExemption2024 = 2100

-- | Line 49, per dependent under 17 (box 10a) and 17 or older (box 10b).
azChildCredit2024, azOtherDependentCredit2024 :: Amount Dollars
azChildCredit2024 = 100
azOtherDependentCredit2024 = 25

-- | Line 49 Table II: federal AGI above which the credit is reduced by 5% for
-- each $1,000 or part of it (Table V). Order: Single, MFJ, MFS, HoH, QW.
azDependentCreditThreshold2024 :: ByStatus (Amount Dollars)
azDependentCreditThreshold2024 = byStatus 200000 400000 200000 200000 200000

-- | Line 50 Worksheet I maximum income by number of dependents, from zero
-- upward; the last entry covers every larger family.
azFamilyCreditIncomeLimits2024 :: ByStatus [Amount Dollars]
azFamilyCreditIncomeLimits2024 =
  byStatus
    [10000]
    [20000, 20000, 23600, 27300, 31000]
    [10000]
    [20000, 20000, 20135, 23800, 25200, 26575]
    [20000, 20000, 20135, 23800, 25200, 26575]

-- | Line 50 Worksheet II: $40 per filer and dependent, up to the cap.
azFamilyCreditPerPerson2024 :: Amount Dollars
azFamilyCreditPerPerson2024 = 40

azFamilyCreditCap2024 :: ByStatus (Amount Dollars)
azFamilyCreditCap2024 = byStatus 120 240 120 240 240
