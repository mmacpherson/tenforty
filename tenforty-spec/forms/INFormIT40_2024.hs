{-# LANGUAGE OverloadedStrings #-}

module INFormIT40_2024
  ( inFormIT40_2024,
  )
where

import IndianaFormIT40
import TablesIN2024
import TenForty

inFormIT40_2024 :: Either FormError Form
inFormIT40_2024 =
  indianaFormIT40
    IndianaYear
      { iyYear = 2024,
        iyTaxRate = inTaxRate2024,
        iyPersonalExemption = inPersonalExemption2024,
        iyAgeExemption = inAgeExemption2024,
        iySeniorExemption = inSeniorExemption2024,
        iyAdditionalChildExemption = inAdditionalChildExemption2024,
        iySeniorAgiLimit = inSeniorAgiLimit2024,
        iySeniorAgiLimitSeparate = inSeniorAgiLimitSeparate2024,
        iyCountyRateMillionths = inCountyRateMillionths2024,
        iyBooklet = "https://forms.in.gov/Download.aspx?id=16379",
        iySchedule1 = "https://forms.in.gov/Download.aspx?id=16352",
        iySchedule2 = "https://forms.in.gov/Download.aspx?id=16353",
        iyScheduleCT40 = "https://forms.in.gov/Download.aspx?id=16337"
      }
