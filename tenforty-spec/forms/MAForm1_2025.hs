{-# LANGUAGE OverloadedStrings #-}

module MAForm1_2025
  ( maForm1_2025,
  )
where

import MAForm1
import TablesMA2025
import TenForty

maForm1_2025 :: Either FormError Form
maForm1_2025 =
  maForm1
    MAYear
      { maYear = 2025,
        maBaseRate = maBaseRate2025,
        maShortTermRate = maShortTermCapitalGainsRate2025,
        maCollectiblesRate = maLongTermCollectiblesRate2025,
        maSurtaxRate = maSurtaxRate2025,
        maSurtaxThreshold = maSurtaxThreshold2025,
        maPersonalExemption = maPersonalExemption2025,
        maDependentExemption = maDependentExemption2025,
        maAge65Exemption = maAge65Exemption2025,
        maContributionCap = maContributionDeductionCap2025,
        maSocialSecurityWageBase = maSocialSecurityWageBase2025,
        maSocialSecurityTaxRate = maSocialSecurityRate,
        maMedicareTaxRate = maMedicareRate,
        maCapitalLossInterestDividendCap = maCapitalLossInterestDividendCap2025
      }
