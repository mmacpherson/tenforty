module TablesAZ2025
  ( azTaxRate2025,
    azStandardDeduction2025,
    azAgeExemption2025,
    azChildCredit2025,
    azOtherDependentCredit2025,
    azDependentCreditThreshold2025,
    azFamilyCreditIncomeLimits2025,
    azFamilyCreditPerPerson2025,
    azFamilyCreditCap2025,
  )
where

import TenForty.Types

-- | 2025 Arizona State flat tax rate
-- Source: Arizona DOR Individual Income Tax Highlights (https://azdor.gov/forms/individual-income-tax-highlights)
-- Arizona continues to use a flat 2.5% tax rate on all taxable income for all filing statuses.
-- The Optional Tax Table and the X and Y Tax Table are now obsolete.
azTaxRate2025 :: Rational
azTaxRate2025 = 0.025

-- | 2025 Arizona standard deduction amounts
-- Order: Single, MFJ, MFS, HoH, QW
-- Source: Arizona DOR Individual Income Tax Highlights (https://azdor.gov/forms/individual-income-tax-highlights)
-- Single: $15,750
-- MFJ: $31,500
-- MFS: $15,750
-- HoH, and a federal qualifying surviving spouse, who files Arizona
-- as head of household: $23,625
azStandardDeduction2025 :: ByStatus (Amount Dollars)
azStandardDeduction2025 = byStatus 15750 31500 15750 23625 23625

-- The rest is from the 2025 Form 140 instructions,
-- https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf

-- | Line 38, per filer (and joint-return spouse) aged 65 or over.
azAgeExemption2025 :: Amount Dollars
azAgeExemption2025 = 2100

-- | Line 49, per dependent under 17 (box 10a) and 17 or older (box 10b).
azChildCredit2025, azOtherDependentCredit2025 :: Amount Dollars
azChildCredit2025 = 100
azOtherDependentCredit2025 = 25

-- | Line 49 Table II: federal AGI above which the credit is reduced by 5% for
-- each $1,000 or part of it (Table V). Order: Single, MFJ, MFS, HoH, QW.
azDependentCreditThreshold2025 :: ByStatus (Amount Dollars)
azDependentCreditThreshold2025 = byStatus 200000 400000 200000 200000 200000

-- | Line 50 Worksheet I maximum income by number of dependents, from zero
-- upward; the last entry covers every larger family.
azFamilyCreditIncomeLimits2025 :: ByStatus [Amount Dollars]
azFamilyCreditIncomeLimits2025 =
  byStatus
    [10000]
    [20000, 20000, 23600, 27300, 31000]
    [10000]
    [20000, 20000, 20135, 23800, 25200, 26575]
    [20000, 20000, 20135, 23800, 25200, 26575]

-- | Line 50 Worksheet II: $40 per filer and dependent, up to the cap.
azFamilyCreditPerPerson2025 :: Amount Dollars
azFamilyCreditPerPerson2025 = 40

azFamilyCreditCap2025 :: ByStatus (Amount Dollars)
azFamilyCreditCap2025 = byStatus 120 240 120 240 240
