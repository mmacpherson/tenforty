{-# LANGUAGE OverloadedStrings #-}

module VAForm760_2025
  ( vaForm760_2025,
  )
where

import TablesVA2025
import TenForty
import VirginiaForm760

vaForm760_2025 :: Either FormError Form
vaForm760_2025 =
  virginiaForm760
    VirginiaYear
      { vyYear = 2025,
        vyPovertyGuideline = 15650,
        vyPovertyStep = 5500,
        vyNonrefundableEitcRate = 0,
        vyRefundableEitcRate = 1 / 5,
        vyEitcLimitSingle = 61555,
        vyEitcLimitJoint = 68675,
        vyBrackets = virginiaBracketsTable2025,
        vyStandardDeduction = vaStandardDeduction2025,
        vyPersonalExemption = vaPersonalExemption2025,
        vyAgeOrBlindExemption = vaAge65OrBlindExemption2025,
        vyInstructions = "Virginia 2025 Form 760 instructions, https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-760-instructions.pdf, pp. 8-13, 24 and 35; docs/validation/derivations/va-760-2024-2025.md"
      }
