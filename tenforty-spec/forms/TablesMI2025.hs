module TablesMI2025
  ( miTaxRate2025,
    miExemption2025,
  )
where

import TenForty.Types

-- | 2025 Michigan State flat income tax rate: 4.25% (0.0425)
-- Source: Michigan Department of Treasury, Calculation of State Individual Income Tax Rate Adjustment for 2025 Tax Year
-- https://www.michigan.gov/treasury/news/2025/05/01/calculation-of-state-individual-income-tax-rate-adjustment-for-2025-tax-year
miTaxRate2025 :: Rational
miTaxRate2025 = 0.0425

-- | Per-exemption amount, MI-1040 line 9a: filer, spouse on a joint return and
-- each dependent (book page 10, https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2025/MI-1040-Book.pdf).
miExemption2025 :: Amount Dollars
miExemption2025 = 5800
