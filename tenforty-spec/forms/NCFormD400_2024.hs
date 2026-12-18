{-# LANGUAGE OverloadedStrings #-}

module NCFormD400_2024
  ( ncFormD400_2024,
  )
where

import NorthCarolinaD400
import TablesNC2024
import TenForty

ncFormD400_2024 :: Either FormError Form
ncFormD400_2024 =
  northCarolinaD400
    2024
    ncTaxRate2024
    ncStandardDeduction2024
    "https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open"
