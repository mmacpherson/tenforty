{-# LANGUAGE OverloadedStrings #-}

module INFormIT40_2025
  ( inFormIT40_2025,
  )
where

import IndianaFormIT40
import TablesIN2025
import TenForty

inFormIT40_2025 :: Either FormError Form
inFormIT40_2025 =
  indianaFormIT40
    IndianaYear
      { iyYear = 2025,
        iyTaxRate = inTaxRate2025,
        iyPersonalExemption = inPersonalExemption2025,
        iyAgeExemption = inAgeExemption2025,
        iySeniorExemption = inSeniorExemption2025,
        iyAdditionalChildExemption = inAdditionalChildExemption2025,
        iySeniorAgiLimit = inSeniorAgiLimit2025,
        iySeniorAgiLimitSeparate = inSeniorAgiLimitSeparate2025,
        iyCountyRateMillionths = inCountyRateMillionths2025,
        iyBooklet = "https://forms.in.gov/Download.aspx?id=16915",
        iySchedule1 = "https://forms.in.gov/Download.aspx?id=16932",
        iySchedule2 = "https://forms.in.gov/Download.aspx?id=16933",
        iyScheduleCT40 = "https://forms.in.gov/Download.aspx?id=16902"
      }
