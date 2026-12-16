module TablesMI2024
  ( miTaxRate2024,
    miExemption2024,
  )
where

import TenForty.Types

-- | 2024 Michigan State flat income tax rate: 4.25% (0.0425)
-- Source: Michigan Department of Treasury, 2024 Tax Year Income Tax Rate Notice
-- https://www.michigan.gov/treasury/reference/taxpayer-notices/2024-tax-year-income-tax-rate-for-individuals-and-fiduciaries
miTaxRate2024 :: Rational
miTaxRate2024 = 0.0425

-- | Per-exemption amount, MI-1040 line 9a: filer, spouse on a joint return and
-- each dependent (book page 10, https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040-Instructions.pdf).
miExemption2024 :: Amount Dollars
miExemption2024 = 5600
