module TablesGA2025
  ( gaTaxRate2025,
    gaStandardDeduction2025,
    gaDependentExemption2025,
  )
where

import TenForty.Types

-- | 2025 IT-511, Form 500 line 16.
gaTaxRate2025 :: Rational
gaTaxRate2025 = 0.0519

-- | Form 500 line 11. Only a joint return receives the joint amount.
gaStandardDeduction2025 :: ByStatus (Amount Dollars)
gaStandardDeduction2025 = byStatus 12000 24000 12000 12000 12000

-- | Form 500 line 14.
gaDependentExemption2025 :: Amount Dollars
gaDependentExemption2025 = 4000
