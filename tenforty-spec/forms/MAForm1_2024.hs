{-# LANGUAGE OverloadedStrings #-}

module MAForm1_2024
  ( maForm1_2024,
  )
where

import MAForm1
import TablesMA2024
import TenForty

maForm1_2024 :: Either FormError Form
maForm1_2024 =
  maForm1
    MAYear
      { maYear = 2024,
        maBaseRate = maBaseRate2024,
        maShortTermRate = maShortTermCapitalGainsRate2024,
        maCollectiblesRate = maLongTermCollectiblesRate2024,
        maSurtaxRate = maSurtaxRate2024,
        maSurtaxThreshold = maSurtaxThreshold2024,
        maPersonalExemption = maPersonalExemption2024,
        maDependentExemption = maDependentExemption2024,
        maAge65Exemption = maAge65Exemption2024,
        maContributionCap = maContributionDeductionCap2024,
        maSocialSecurityWageBase = maSocialSecurityWageBase2024,
        maSocialSecurityTaxRate = maSocialSecurityRate,
        maMedicareTaxRate = maMedicareRate,
        maCapitalLossInterestDividendCap = maCapitalLossInterestDividendCap2024
      }
