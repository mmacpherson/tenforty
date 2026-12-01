{-# LANGUAGE OverloadedStrings #-}

module MDForm502_2025
  ( mdForm502_2025,
  )
where

import FormRefs
import StateTaxTable
import TablesMD2025
import TenForty

mdForm502_2025 :: Either FormError Form
mdForm502_2025 = form "md_502" 2025 $ do
  defineTable marylandBracketsSingleTable2025
  defineTable marylandBracketsJointTable2025

  -- Line 1: Federal adjusted gross income (from US 1040)
  -- Note: 2025 federal return has AGI on L11b, but importForm handles year-specific mapping
  let federalAgi = importForm us1040L11
  l1 <- keyOutput "L1" "federal_agi" "Federal adjusted gross income" federalAgi

  -- Chart 10A step: the amount for the highest threshold federal AGI is over.
  let chartStep =
        foldl'
          (\below (over, amount) -> ifPos (l1 .-. lit over) (lit amount) below)
          (lit mdPersonalExemption2025)

  -- Lines 2-12: Maryland additions to income
  l2 <- rawFact DollarsUnit "L2" "md_addition_state_tax_refund" "State income tax refund"
  l3 <- rawFact DollarsUnit "L3" "md_addition_interest" "Interest from non-MD state/local bonds"
  l4 <- rawFact DollarsUnit "L4" "md_addition_other_state_tax" "Other state income tax deduction"
  l5 <- rawFact DollarsUnit "L5" "md_addition_529_earnings" "529 earnings not rolled over"
  l6 <- rawFact DollarsUnit "L6" "md_addition_college_savings" "College investment plan earnings"
  l7 <- rawFact DollarsUnit "L7" "md_addition_pension" "Pension exclusion subtracted in prior year"
  l8 <- rawFact DollarsUnit "L8" "md_addition_depreciation" "Depreciation adjustment"
  l9 <- rawFact DollarsUnit "L9" "md_addition_business_income" "S corporation/partnership income"
  l10 <- rawFact DollarsUnit "L10" "md_addition_student_loan" "Student loan interest deduction"
  l11 <- rawFact DollarsUnit "L11" "md_addition_tuition" "Tuition and fees deduction"
  l12 <- rawFact DollarsUnit "L12" "md_addition_other" "Other additions"

  l13 <-
    interior "L13" "total_additions" $
      sumOf [l2, l3, l4, l5, l6, l7, l8, l9, l10, l11, l12]

  -- Line 14: Federal AGI plus Maryland additions
  l14 <-
    interior "L14" "agi_plus_additions" $
      l1 .+. l13

  -- Lines 15a-15ee: Maryland subtractions from income
  l15a <- rawFact DollarsUnit "L15a" "md_sub_military_pay" "Military pay for nonresidents"
  l15b <- rawFact DollarsUnit "L15b" "md_sub_military_subtraction" "Active duty military pay"
  l15c <- rawFact DollarsUnit "L15c" "md_sub_social_security" "Social Security benefits"
  l15d <- rawFact DollarsUnit "L15d" "md_sub_railroad_benefits" "Railroad retirement benefits"
  l15e <- rawFact DollarsUnit "L15e" "md_sub_child_support" "Child support payments"
  l15f <- rawFact DollarsUnit "L15f" "md_sub_foster_care" "Foster care payments"
  l15g <- rawFact DollarsUnit "L15g" "md_sub_contract_proceeds" "Qualified contract proceeds"
  l15h <- rawFact DollarsUnit "L15h" "md_sub_529_contribution" "529 plan contribution"
  l15i <- rawFact DollarsUnit "L15i" "md_sub_long_term_care" "Long-term care insurance premiums"
  l15j <- rawFact DollarsUnit "L15j" "md_sub_pension_exclusion" "Pension exclusion"
  l15k <- rawFact DollarsUnit "L15k" "md_sub_two_income" "Two-income subtraction"
  l15z <- rawFact DollarsUnit "L15z" "md_sub_other" "Other subtractions"

  l15 <-
    interior "L15" "total_subtractions" $
      sumOf
        [ l15a,
          l15b,
          l15c,
          l15d,
          l15e,
          l15f,
          l15g,
          l15h,
          l15i,
          l15j,
          l15k,
          l15z
        ]

  -- Line 16: Maryland adjusted gross income
  l16 <-
    keyOutput "L16" "md_agi" "Maryland adjusted gross income" $
      l14 `subtractNotBelowZero` l15

  -- Line 17: Deductions (itemized or standard)
  -- 2025: Standard deduction is flat $3,350 (single/MFS/dependent) or $6,700 (MFJ/HoH/QSS)
  itemized <- stateFact DollarsUnit "L17_itemized" "itemized_deductions" "Prepared Form 502 line 17a less 17b before any AGI reduction" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.marylandcomptroller.gov/individuals/tax-compliance/tax-forms.html"

  stdDed <-
    interior "StdDed" "std_deduction" $
      byStatusE $
        ByStatus
          (lit mdStandardDeductionSingle2025)
          (lit mdStandardDeductionJoint2025)
          (lit mdStandardDeductionSingle2025)
          (lit mdStandardDeductionJoint2025)
          (lit mdStandardDeductionJoint2025)

  let phaseoutThreshold = byStatusE (ByStatus (dollars 200000) (dollars 200000) (dollars 100000) (dollars 200000) (dollars 200000))
      reduction = (federalAgi `excessOf` phaseoutThreshold) .*. rate 0.075
      netItemized = itemized `subtractNotBelowZero` reduction
  l17 <- interior "L17" "deduction" $ ifPos (importForm us1040UsesItemized) (greaterOf netItemized stdDed) stdDed

  -- Line 18: Maryland AGI minus deductions
  l18 <-
    interior "L18" "md_agi_minus_deductions" $
      l16 `subtractNotBelowZero` l17

  -- Line 19: Exemptions
  -- 2025 MD resident booklet, Instruction 10 and Chart 10A, PDF p. 12: each
  -- exemption is $3,200, stepped down by FEDERAL AGI (Line 1) past $100,000
  -- (Single/MFS) or $150,000 (Joint/HoH/QSS). Each spouse claims their own
  -- exemption on separate returns (Instruction 8), and QSS has no spouse
  -- exemption, so only a joint return carries two. The explicit input is
  -- TOTAL Line 19 dollars (dependents and age/blind included, after the
  -- chart), so it substitutes for the derived base rather than adding to it.
  -- Dependent taxpayers (status 6, $0) are not modelled.
  exemptionTotal <- factFor DollarsUnit "L19" "personal_exemptions" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total exemption dollars including taxpayer/spouse"
  perExemption <-
    interior "ExemptionPerPerson" "exemption_per_person" $
      byStatusE $
        byStatus
          (chartStep mdExemptionChartSingle2025)
          (chartStep mdExemptionChartJoint2025)
          (chartStep mdExemptionChartSingle2025)
          (chartStep mdExemptionChartJoint2025)
          (chartStep mdExemptionChartJoint2025)
  mandatoryExemptions <-
    interior "MandatoryExemptions" "mandatory_exemptions" $
      byStatusE (byStatus perExemption (perExemption .+. perExemption) perExemption perExemption perExemption)
  l19 <-
    interior "L19_total" "total_exemptions" $
      greaterOf mandatoryExemptions exemptionTotal

  -- Line 20: Maryland taxable net income
  l20 <-
    keyOutput "L20" "md_taxable_income" "Maryland taxable net income" $
      l18 `subtractNotBelowZero` l19

  -- Line 21: Maryland state tax
  -- Maryland uses two different bracket schedules based on filing status:
  -- Instruction 17 (2024 and 2025 resident booklets): "You must use the tax
  -- tables if your taxable income is less than $100,000"; at $100,000 or more,
  -- Worksheet 17A applies the rate schedule to the cent. The table (PDF
  -- pp.34-40) has one column for every status: its rows are the schedule at
  -- the row midpoint, rounded half up, except the opening 0-50 row, printed 0.
  -- Rows are 0-50, 50-75, 75-100, then $50 to 100,000; every row is checked in
  -- tests/md_502_tax_table_test.py (tenforty-tj2.20).
  -- Schedule I: Single, MFS, Dependent
  -- Schedule II: MFJ, HoH, QSS
  taxSingle <-
    interior "TaxSingle" "tax_schedule_i" $
      mdTaxOnAmount "md_brackets_single_2025" l20

  taxJoint <-
    interior "TaxJoint" "tax_schedule_ii" $
      mdTaxOnAmount "md_brackets_joint_2025" l20

  l21 <-
    keyOutput "L21" "md_state_tax" "Maryland State tax" $
      byStatusE $
        ByStatus taxSingle taxJoint taxSingle taxJoint taxJoint

  -- Line 21a: Local income tax (calculated separately, accept as input)
  l21a <- rawFact DollarsUnit "L21a" "local_tax" "Maryland local income tax"

  -- Line 22: State earned income credit (EIC)
  l22 <- rawFact DollarsUnit "L22" "state_eic" "State earned income credit"

  -- Line 23: Poverty level credit
  l23 <- rawFact DollarsUnit "L23" "poverty_credit" "Poverty level credit"

  -- Lines 24-32: Other credits and adjustments
  l24 <- rawFact DollarsUnit "L24" "child_care_credit" "Child and dependent care expenses credit"
  l25 <- rawFact DollarsUnit "L25" "solar_credit" "Solar energy grant program credit"
  l26 <- rawFact DollarsUnit "L26" "business_credits" "Business income tax credits"
  l27 <- rawFact DollarsUnit "L27" "other_credits" "Other credits"

  l28 <-
    interior "L28" "total_credits" $
      sumOf [l22, l23, l24, l25, l26, l27]

  -- Line 29: Total Maryland tax (state + local)
  l29 <-
    interior "L29" "total_state_local_tax" $
      l21 .+. l21a

  -- Line 30: Tax after credits
  l30 <-
    interior "L30" "tax_after_credits" $
      l29 `subtractNotBelowZero` l28

  -- Line 31: Contributions to state programs
  l31 <- rawFact DollarsUnit "L31" "contributions" "Contributions to state programs"

  -- Line 32: Total Maryland tax
  _l32 <-
    keyOutput "L32" "md_total_tax" "Total Maryland tax and contributions" $
      l30 .+. l31

  -- Payments section
  l33 <- rawFact DollarsUnit "L33" "md_withholding" "Maryland income tax withheld"
  l34 <- rawFact DollarsUnit "L34" "estimated_payments" "Estimated tax payments"

  l35 <-
    keyOutput "L35" "total_payments" "Total payments" $
      sumOf [l33, l34]

  -- Refund or amount owed
  _overpayment <-
    keyOutput "L36" "overpayment" "Overpayment" $
      l35 `excessOf` line "L32"

  _amountOwed <-
    keyOutput "L37" "amount_owed" "Amount you owe" $
      line "L32" `subtractNotBelowZero` l35

  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] True "Nonzero federal itemized expenses require the separately prepared state amount.")
  publicOutput "state_adjusted_gross_income" "L16"
  publicOutput "state_taxable_income" "L20"
  publicOutput "state_total_tax" "L32"

  outputs
    [ "L1",
      "L16",
      "L20",
      "L21",
      "L32",
      "L35",
      "L36",
      "L37"
    ]

mdTaxOnAmount :: TableId -> Expr Dollars -> Expr Dollars
mdTaxOnAmount rateSchedule amount =
  stateTaxTable
    [ FixedRow 50 0,
      GridRows 100 25 12.5,
      GridRows 100000 50 25
    ]
    rateSchedule
    (bracketTax rateSchedule amount)
    amount
