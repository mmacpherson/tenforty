{-# LANGUAGE OverloadedStrings #-}

module VAForm760_2024
  ( vaForm760_2024,
  )
where

import TablesVA2024
import TenForty
import VirginiaForm760

vaForm760_2024 :: Either FormError Form
vaForm760_2024 =
  virginiaForm760
    VirginiaYear
      { vyYear = 2024,
        vyBrackets = virginiaBracketsTable2024,
        vyStandardDeduction = vaStandardDeduction2024,
        vyPersonalExemption = vaPersonalExemption2024,
        vyAgeOrBlindExemption = vaAge65OrBlindExemption2024,
        vyInstructions = "Virginia 2024 Form 760 instructions, https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf, pp. 8-13 and 35; docs/validation/derivations/va-760-2024-2025.md"
      }
