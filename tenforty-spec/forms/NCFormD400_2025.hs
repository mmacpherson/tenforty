{-# LANGUAGE OverloadedStrings #-}

module NCFormD400_2025
  ( ncFormD400_2025,
  )
where

import FormRefs
import NCChildDeduction
import TablesNC2025
import TenForty

ncFormD400_2025 :: Either FormError Form
ncFormD400_2025 = form "nc_d400" 2025 $ do
  -- Line 6: Federal Adjusted Gross Income (from US 1040 Line 11)
  let federalAgi = importForm us1040L11
  l6 <-
    keyOutput "L6" "federal_agi" "Federal adjusted gross income" $
      roundE federalAgi

  -- Line 7: Additions to federal adjusted gross income
  l7 <- rawFact DollarsUnit "L7" "additions" "Additions to federal adjusted gross income"

  -- Line 8: Deductions from federal adjusted gross income
  l8 <- rawFact DollarsUnit "L8" "deductions" "Deductions from federal adjusted gross income"

  qualifyingChildren <- factFor CountUnit "QualifyingChildren" "qualifying_children" "ctc-qualifying-children" allFilingStatuses [Python, Raw] "CTC qualifying-child count (D-400 line 10a)"
  l9 <-
    keyOutput "L9" "child_deduction" "Child deduction (D-400 line 10b)" $
      asDollars qualifyingChildren .*. (ncChildDeductionPerChild l6 ./. dollars 1)

  -- Line 10: NC Standard Deduction or NC Itemized Deductions
  -- Compare itemized (input) vs standard (table)
  l10_itemized <- stateFact DollarsUnit "L10_itemized" "itemized_deductions" "Prepared D-400 line 11 itemized deductions" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open"
  l10_std <-
    interior "L10_std" "standard_deduction" $
      byStatusE (fmap lit ncStandardDeduction2025)
  l10 <- interior "L10" "deduction_amount" $ roundE (greaterOf l10_itemized l10_std)

  -- Line 11: NC Taxable Income
  -- (L6 + L7) - (L8 + L9 + L10)
  let adjustedIncome = l6 .+. roundE l7
  let totalDeductions = sumOf [roundE l8, l9, l10]

  l11 <-
    keyOutput "L11" "nc_taxable_income" "North Carolina Taxable Income" $
      adjustedIncome `subtractNotBelowZero` totalDeductions

  -- Line 12: NC Tax
  l12 <-
    keyOutput "L12" "nc_tax" "North Carolina Income Tax" $
      roundE (l11 .*. rate ncTaxRate2025)

  -- Payments and Credits
  -- Line 13: NC Income Tax Withheld
  l13 <- rawFact DollarsUnit "L13" "nc_tax_withheld" "North Carolina income tax withheld"

  -- Line 14: Other Tax Payments (Estimated, Extension, etc.)
  l14 <- rawFact DollarsUnit "L14" "other_payments" "Other tax payments"

  -- Line 15: Tax Credits
  l15 <- rawFact DollarsUnit "L15" "tax_credits" "Tax credits"

  -- Line 16: Total Payments and Credits
  l16 <-
    keyOutput "L16" "total_payments" "Total payments and credits" $
      sumOf [l13, l14, l15]

  -- Line 17: Tax Due
  _ <-
    keyOutput "L17" "tax_due" "Tax Due" $
      l12 `subtractNotBelowZero` l16

  -- Line 18: Overpayment
  _ <-
    keyOutput "L18" "overpayment" "Overpayment" $
      l16 `excessOf` l12

  declare (UnavailableStatus MarriedSeparate "tenforty-nbkr" "NC married filing separately requires the spouse’s NC deduction election and federal standard deduction eligibility.")
  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "Nonzero federal itemized expenses require the separately prepared state amount.")
  publicOutput "state_adjusted_gross_income" "L6"
  publicOutput "state_taxable_income" "L11"
  publicOutput "state_total_tax" "L12"

  outputs
    [ "L6",
      "L9",
      "L11",
      "L12",
      "L16",
      "L17",
      "L18"
    ]
