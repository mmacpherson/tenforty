{-# LANGUAGE OverloadedStrings #-}

module IL1040_2025
  ( il1040_2025,
  )
where

import IllinoisIL1040
import TablesIL2025
import TenForty

il1040_2025 :: Either FormError Form
il1040_2025 =
  illinoisIL1040
    IllinoisYear
      { ilYear = 2025,
        ilRate = ilTaxRate2025,
        ilExemption = ilPersonalExemption2025,
        ilInstructions = "Illinois 2025 IL-1040 Instructions, https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-instr.pdf, pp. 7-9; 2025 Schedule M and Schedule ICR Instructions; docs/validation/derivations/il-no-surprises-2024-2025.md"
      }
