module TablesIN2025
  ( inTaxRate2025,
    inPersonalExemption2025,
    inAgeExemption2025,
    inSeniorExemption2025,
    inAdditionalChildExemption2025,
    inSeniorAgiLimit2025,
    inSeniorAgiLimitSeparate2025,
  )
where

import TenForty.Types

-- | 2025 Indiana State flat tax rate
-- Source: Indiana Department of Revenue - Rates Fees & Penalties
-- https://www.in.gov/dor/resources/tax-rates-and-reports/rates-fees-and-penalties/
-- Indiana uses a flat 3.00% tax rate on adjusted gross income for tax year 2025.
-- Rate decreased from 3.05% in 2024 to 3.00% in 2025.
inTaxRate2025 :: Rational
inTaxRate2025 = 0.03

-- | 2025 Indiana personal exemption amount
-- Source: Indiana Form IT-40 Instructions (2025)
-- https://forms.in.gov/Download.aspx?id=16915
-- Personal exemption remains at $1,000 per exemption (personal, spouse, and each dependent).
-- Additional exemptions of $1,500 are available for qualifying dependent children.
-- Value unchanged from 2024.
-- Schedule 3 line 1: this amount for each filer; $2,000 on a joint return.
inPersonalExemption2025 :: Amount Dollars
inPersonalExemption2025 = 1000

-- | Schedule 3 lines 4 and 5: each of filer and spouse (joint return) aged 65+
-- adds the age amount, plus the senior amount when IT-40 line 1 is under the
-- limit (https://forms.in.gov/Download.aspx?id=16936).
inAgeExemption2025, inSeniorExemption2025, inSeniorAgiLimit2025, inSeniorAgiLimitSeparate2025 :: Amount Dollars
inAgeExemption2025 = 1000
inSeniorExemption2025 = 500
inSeniorAgiLimit2025 = 40000
inSeniorAgiLimitSeparate2025 = 20000

-- | Schedule 3 line 3, per qualifying child; Box F doubles it the first year.
inAdditionalChildExemption2025 :: Amount Dollars
inAdditionalChildExemption2025 = 1500
