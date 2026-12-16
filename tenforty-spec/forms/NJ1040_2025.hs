module NJ1040_2025
  ( nj1040_2025,
  )
where

import NewJerseyTax
import TablesNJ2025
import TenForty

nj1040_2025 :: Either FormError Form
nj1040_2025 =
  newJersey1040
    NewJerseyYear
      { njYear = 2025,
        njSingleTable = njBracketsSingleTable2025,
        njJointTable = njBracketsMfjTable2025,
        njRegularExemption = njPersonalExemption2025,
        njSeniorExemption = njSeniorExemption2025,
        njDependentExemption = njDependentExemption2025,
        njSource = "https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2025/1040i.pdf"
      }
