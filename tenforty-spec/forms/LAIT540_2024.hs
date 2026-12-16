{-# LANGUAGE OverloadedStrings #-}

module LAIT540_2024
  ( laIT540_2024,
  )
where

import FormRefs
import StateTaxTable
import TablesLA2024
import TenForty

laIT540_2024 :: Either FormError Form
laIT540_2024 = form "la_it540" 2024 $ do
  defineTable louisianaBracketsTable2024

  -- Every entry is rounded to the nearest dollar (instructions, "About This
  -- Form" item 4, https://dam.ldr.la.gov/taxforms/IT540i-WEB-2024.pdf).

  -- Line 7: Federal Adjusted Gross Income (from US 1040 Line 11)
  let federalAgi = importForm us1040L11
  l7 <-
    keyOutput "L7" "federal_agi" "Federal adjusted gross income" $
      roundE federalAgi

  -- Lines 8B-8D: medical and dental expenses above a fixed amount by status
  l8b <- rawFact DollarsUnit "L8B" "medical_dental" "Federal medical and dental expenses"
  l8c <-
    interior "L8C" "medical_threshold" $
      byStatusE (fmap lit (byStatus 14600 29200 14600 21900 29200))
  l8d <-
    interior "L8D" "itemized_adjustment" $
      roundE l8b `subtractNotBelowZero` l8c

  -- Line 9: Louisiana Tax Table Income (federal AGI minus adjustment)
  l9 <-
    keyOutput "L9" "la_tax_table_income" "Louisiana tax table income" $
      l7 `subtractNotBelowZero` l8d

  -- Lines 6A-6F: exemptions. The tax table folds the combined personal
  -- exemption-standard deduction ($4,500 Single/MFS; $9,000 MFJ/QSS/HoH) for
  -- the first column into its figures, and $1,000 for each further exemption:
  -- dependents (6C) and, on 6A and 6B, age 65 or older. The qualifying
  -- surviving spouse box on 6A is the second exemption in the $9,000 base
  -- (Form IT-540, https://dam.ldr.la.gov/taxforms/IT-540-WEB-BC-2024-F.pdf).
  -- Blindness and the line 6E adoption deduction have no input. The
  -- "exemption_amount" input is instead the TOTAL dollars, base included,
  -- which replaces the computed amount when larger.
  exemptionTotal <- factFor DollarsUnit "L6F_amount" "exemption_amount" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total personal exemption and dependent deduction dollars, instead of num_dependents"
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Dependents claimed on line 6C"
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Line 6A 65 or older box"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Line 6B 65 or older box (joint return)"
  let perExemption = lit laDependentExemption2024
  mandatoryExemptions <-
    interior "MandatoryExemptions" "mandatory_exemptions" $
      sumOf
        [ byStatusE (fmap lit laStandardDeduction2024),
          asDollars dependents .*. (perExemption ./. dollars 1),
          ifTrue filer65 perExemption (dollars 0),
          byStatusE (byStatus (dollars 0) (ifTrue spouse65 perExemption (dollars 0)) (dollars 0) (dollars 0) (dollars 0))
        ]
  totalExemptions <-
    interior "L6F_total" "total_exemptions" $
      greaterOf mandatoryExemptions (roundE exemptionTotal)

  -- Taxable income: the form prints no taxable-income line; this is the
  -- income left once the exemptions are deducted.
  _ <-
    keyOutput "L10_taxable" "la_taxable_income" "Louisiana taxable income" $
      l9 `subtractNotBelowZero` totalExemptions

  -- Line 10: the tax table (IT540(2024)D13 TT, see TablesLA2024). Each row
  -- prices the brackets at its midpoint and subtracts the tax on the exemption
  -- dollars from the lowest bracket up (La. R.S. 47:32, 294, 295; Revenue
  -- Information Bulletin 25-012, PDF page 1, note 1). Past column eight the
  -- excess reduces tax table income.
  columnExemptions <-
    interior "ColumnExemptions" "tax_table_column_exemptions" $
      smallerOf totalExemptions (byStatusE (fmap lit laExemptionCap2024))
  tableIncome <-
    interior "TableIncome" "tax_table_lookup_income" $
      l9 `subtractNotBelowZero` (totalExemptions `subtractNotBelowZero` columnExemptions)
  let afterExemptions income =
        bracketTax "la_brackets_2024" income `subtractNotBelowZero` bracketTax "la_brackets_2024" columnExemptions
      tableFor ceiling' =
        stateTaxTableBy
          [GridRows ceiling' 250 125]
          "la_brackets_2024"
          afterExemptions
          ( roundE
              ( roundE (afterExemptions (dollars (ceiling' - 125)))
                  .+. ((tableIncome `subtractNotBelowZero` dollars ceiling') .*. rate laAboveTableRate2024)
              )
          )
          tableIncome
  l10 <-
    keyOutput "L10" "la_tax" "Louisiana income tax" $
      byStatusE (fmap (tableFor . unAmount) laTableCeiling2024)

  -- Line 11: Nonrefundable Priority 1 Credits
  l11 <- rawFact DollarsUnit "L11" "priority1_credits" "Nonrefundable Priority 1 Credits"

  -- Line 12: Tax after credits
  l12 <-
    keyOutput "L12" "tax_after_credits" "Tax after nonrefundable credits" $
      l10 `subtractNotBelowZero` roundE l11

  -- Line 13: Louisiana Income Tax Withheld
  l13 <- rawFact DollarsUnit "L13" "la_tax_withheld" "Louisiana income tax withheld"

  -- Line 14: Other Tax Payments
  l14 <- rawFact DollarsUnit "L14" "other_payments" "Other tax payments"

  -- Line 15: Refundable Credits
  l15 <- rawFact DollarsUnit "L15" "refundable_credits" "Refundable credits"

  -- Line 16: Total Payments and Credits
  l16 <-
    keyOutput "L16" "total_payments" "Total payments and credits" $
      sumOf (map roundE [l13, l14, l15])

  -- Line 17: Amount Due
  _ <-
    keyOutput "L17" "tax_due" "Tax Due" $
      l12 `subtractNotBelowZero` l16

  -- Line 18: Overpayment
  _ <-
    keyOutput "L18" "overpayment" "Overpayment" $
      l16 `excessOf` l12

  _ <-
    interior "DependentTotalConflict" "dependent_total_conflict" $
      ifPos (asDollars dependents) (roundE exemptionTotal) (dollars 0)
  requireThat (Require "la_one_dependent_source" allFilingStatuses [] [] [LessEqual (IntegerLine "DependentTotalConflict") (IntegerLiteral 0)] "LA takes dependents either from num_dependents or as the dependent_exemptions total, not both")
  publicOutput "state_adjusted_gross_income" "L7"
  publicOutput "state_taxable_income" "L10_taxable"
  publicOutput "state_total_tax" "L10"

  outputs
    [ "L7",
      "L9",
      "L10_taxable",
      "L10",
      "L12",
      "L16",
      "L17",
      "L18"
    ]
