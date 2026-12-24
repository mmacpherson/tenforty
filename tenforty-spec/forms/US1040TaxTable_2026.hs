-- | Isolated TY2026 ordinary federal Tax Table and Tax Computation Worksheet
-- lookup (tenforty-aqx.2.2).
--
-- Reuses 'FederalTaxTable.form1040TaxOnAmount' with 'federalBracketsTable2026'
-- without activating tax year 2026 or modifying 2024/2025 graphs.
module US1040TaxTable_2026
  ( us1040TaxTable2026,
  )
where

import FederalTaxTable (form1040TaxOnAmount)
import Tables2026
import TenForty

us1040TaxTable2026 :: Either FormError Form
us1040TaxTable2026 = form "us_1040_tax_table" 2026 $ do
  defineTable federalBracketsTable2026
  l15 <- keyInput "L15" "taxable_income" "Form 1040 line 15 taxable income"
  _ <-
    keyOutput "L16" "tax" "Form 1040 line 16 ordinary tax (Tax Table / Worksheet)" $
      form1040TaxOnAmount "federal_brackets_2026" l15
  outputs ["L16"]
