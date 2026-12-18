{-# LANGUAGE OverloadedStrings #-}

module IL1040_2024
  ( il1040_2024,
  )
where

import IllinoisIL1040
import TablesIL2024
import TenForty

il1040_2024 :: Either FormError Form
il1040_2024 =
  illinoisIL1040
    IllinoisYear
      { ilYear = 2024,
        ilRate = ilTaxRate2024,
        ilExemption = ilPersonalExemption2024,
        ilInstructions = "Illinois 2024 IL-1040 Instructions, https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/2024/individual/il-1040-instr.pdf, pp. 7-9; 2024 Schedule M and Schedule ICR Instructions; docs/validation/derivations/il-no-surprises-2024-2025.md"
      }
