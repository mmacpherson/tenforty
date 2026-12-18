module NJ1040_2024
  ( nj1040_2024,
  )
where

import NewJerseyTax
import TablesNJ2024
import TenForty

nj1040_2024 :: Either FormError Form
nj1040_2024 =
  newJersey1040
    NewJerseyYear
      { njYear = 2024,
        njSingleTable = njBracketsSingleTable2024,
        njJointTable = njBracketsMfjTable2024,
        njRegularExemption = njPersonalExemption2024,
        njSeniorExemption = njSeniorExemption2024,
        njDependentExemption = njDependentExemption2024,
        njSource = "https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2024/1040i.pdf"
      }
