module TablesIN2024
  ( inTaxRate2024,
    inPersonalExemption2024,
    inAgeExemption2024,
    inSeniorExemption2024,
    inAdditionalChildExemption2024,
    inSeniorAgiLimit2024,
    inSeniorAgiLimitSeparate2024,
  )
where

import TenForty.Types

-- | 2024 Indiana State flat tax rate
-- Source: Indiana Department of Revenue - Rates Fees & Penalties
-- https://www.in.gov/dor/resources/tax-rates-and-reports/rates-fees-and-penalties/
-- Indiana uses a flat 3.05% tax rate on adjusted gross income for tax year 2024.
inTaxRate2024 :: Rational
inTaxRate2024 = 0.0305

-- | 2024 Indiana personal exemption amount
-- Source: Indiana Form IT-40 Instructions (2024)
-- Indiana allows $1,000 per exemption (personal, spouse, and each dependent).
-- Additional exemptions of $1,500 are available for qualifying dependent children.
-- Schedule 3 line 1: this amount for each filer; $2,000 on a joint return.
inPersonalExemption2024 :: Amount Dollars
inPersonalExemption2024 = 1000

-- | Schedule 3 lines 4 and 5: each of filer and spouse (joint return) aged 65+
-- adds the age amount, plus the senior amount when IT-40 line 1 is under the
-- limit (https://forms.in.gov/Download.aspx?id=16354).
inAgeExemption2024, inSeniorExemption2024, inSeniorAgiLimit2024, inSeniorAgiLimitSeparate2024 :: Amount Dollars
inAgeExemption2024 = 1000
inSeniorExemption2024 = 500
inSeniorAgiLimit2024 = 40000
inSeniorAgiLimitSeparate2024 = 20000

-- | Schedule 3 line 3, per qualifying child; Box F doubles it the first year.
inAdditionalChildExemption2024 :: Amount Dollars
inAdditionalChildExemption2024 = 1500
