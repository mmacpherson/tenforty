{-# LANGUAGE OverloadedStrings #-}

module NCFormD400_2025
  ( ncFormD400_2025,
  )
where

import NorthCarolinaD400
import TablesNC2025
import TenForty

ncFormD400_2025 :: Either FormError Form
ncFormD400_2025 =
  northCarolinaD400
    2025
    ncTaxRate2025
    ncStandardDeduction2025
    "https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open"
