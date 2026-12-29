{-# LANGUAGE OverloadedStrings #-}

module NYIT201_2024
  ( nyIT201_2024,
  )
where

import FormRefs
import NYHouseholdCredit
import NewYorkAdditions
import NewYorkTax
import ReportedAssumptions
import SeparateSpouseDeduction
import TablesNY2024
import TenForty
import TenForty.Expr (Expr (TruthValue))

nyIT201_2024 :: Either FormError Form
nyIT201_2024 = form "ny_it201" 2024 $ do
  newYorkReportedAssumptions
  defineTable newYorkBracketsTable2024
  defineTable nycBracketsTable2024

  -- Money lines are whole dollars, half up (IT-201-I p. 2).
  -- Line 19: Federal AGI (imported from US 1040)
  let federalAgi = importForm us1040L11
  l19 <- keyOutput "L19" "federal_agi" "Federal adjusted gross income" $ roundE federalAgi

  -- Lines 20-23: New York additions to income. Line 20 (other states' bond
  -- interest) and line 21 (public employee 414(h) contributions) come from
  -- state facts.
  (l20, l21) <- newYorkAdditionsFromFacts "https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf"
  l22 <- roundE <$> rawFact DollarsUnit "L22" "ny_addition_college_savings" "College choice tuition savings distributions"
  l23 <- roundE <$> rawFact DollarsUnit "L23" "ny_addition_other" "Other New York additions"

  -- Line 24: Total New York income
  l24 <-
    interior "L24" "ny_total_income" $
      sumOf [l19, l20, l21, l22, l23]

  -- Lines 25-31: New York subtractions from income
  l25 <- interior "L25" "ny_sub_refunds" $ roundE (importForm usSchedule1L1)
  l26 <- roundE <$> rawFact DollarsUnit "L26" "ny_sub_gov_pensions" "Pensions of NYS/local/federal governments"
  l27 <- interior "L27" "ny_sub_socsec" $ roundE (importForm us1040L6b)
  l28 <- roundE <$> rawFact DollarsUnit "L28" "ny_sub_us_bond_interest" "Interest income on U.S. government bonds"
  l29 <- roundE <$> rawFact DollarsUnit "L29" "ny_sub_pension_exclusion" "Pension and annuity income exclusion"
  l30 <- roundE <$> rawFact DollarsUnit "L30" "ny_sub_college_tuition" "College choice tuition savings deduction"
  otherSubtractions <- roundE <$> rawFact DollarsUnit "L31" "ny_sub_other" "Other New York subtractions"
  exemptOtherIncome <- newYorkOtherIncomeSubtraction "https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf"
  l31 <- interior "L31Total" "ny_sub_other_total" $ otherSubtractions .+. exemptOtherIncome

  l32 <-
    interior "L32" "ny_total_subtractions" $
      sumOf [l25, l26, l27, l28, l29, l30, l31]

  -- Line 33: New York adjusted gross income
  l33 <-
    keyOutput "L33" "ny_agi" "New York adjusted gross income" $
      l24 .-. l32

  -- Line 34: Deduction (larger of NY itemized or NY standard)
  -- Line 34: the larger of the New York itemized deduction (Form IT-196 line
  -- 49) and the standard deduction, whatever the federal election.
  itemized <- roundE <$> stateFact DollarsUnit "L34_itemized" "itemized_deductions" "Form IT-196 line 49: the New York itemized deduction, compared on IT-201 line 34 with the New York standard deduction." [(status, ZeroIfAbsent) | status <- allFilingStatuses] False "https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf"
  stdDed <-
    interior "StdDed" "ny_std_deduction" $
      byStatusE (fmap lit nyStandardDeduction2024)
  l34Choice <- separateSpouseDeduction "NY" "New York" "Form IT-201 line 34" "New York IT-201 instructions, line 34 (2024 and 2025): if you are married and filing separate returns, \"both of you must take the standard deduction unless both of you choose to itemize deductions on your New York returns.\"" "https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf" itemized stdDed
  l34 <- interior "L34" "deduction" l34Choice

  -- Line 35: NY AGI minus deductions (not below zero)
  l35 <-
    interior "L35" "ny_agi_minus_deductions" $
      l33 `subtractNotBelowZero` l34

  -- Line 36: $1,000 for each dependent listed in item H (IT-201-I p. 11).
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Dependents listed in item H (total dependents on the federal return)"
  l36 <-
    interior "L36" "dependent_exemptions" $
      lit nyDependentExemption2024 .*. (asDollars dependents ./. dollars 1)

  -- Line 37: New York taxable income
  _l37 <-
    keyOutput "L37" "ny_taxable_income" "New York State taxable income" $
      l35 `subtractNotBelowZero` l36

  -- Line 38: Same as L37 (for tax computation)
  l38 <- interior "L38" "ny_taxable_for_computation" $ line "L37"

  -- Line 39: NY State tax from brackets
  l39 <-
    keyOutput "L39" "ny_bracket_tax" "New York State tax: tax table, rate schedule or tax computation worksheet" $
      newYorkIncomeTax "ny_brackets_2024" newYorkSchedules l33 l38

  -- IT-201-I p.12 tables1-3; p.13 notes1-5; p.2 whole-dollar entries.
  -- Married filing separately: Table 3 uses both spouses' federal AGI and
  -- dependents (IT-201-I p. 13, notes 2, 4 and 5). Without them the credit is
  -- not claimed, and the return says so.
  spouseAgi <- roundE <$> stateFact DollarsUnit "HouseholdSpouseAgi" "spouse_federal_agi" "Married filing separately: the spouse's federal adjusted gross income for the household credit (IT-201 line 40, Table 3; IT-201-I note 2 allows zero or a loss). Signed. Supply it with spouse_dependents, or neither: without them no household credit is claimed." [(MarriedSeparate, ZeroIfAbsent)] False "https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf"
  spouseDependents <- asDollars <$> stateFact CountUnit "HouseholdSpouseDependents" "spouse_dependents" "Married filing separately: the number of dependents on the spouse's return, for the household credit (IT-201 line 40, Table 3). Supply it with spouse_federal_agi, or neither." [(MarriedSeparate, ZeroIfAbsent)] False "https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf"
  _ <-
    interior "HouseholdSpouseFactsUnpaired" "household_spouse_facts_unpaired" $
      TruthValue (present "HouseholdSpouseAgi") .-. TruthValue (present "HouseholdSpouseDependents")
  claimable <- roundE <$> rawFact DollarsUnit "HouseholdClaimable" "household_claimable" "Item C: taxpayer can be claimed as a dependent (1=yes)"
  buildAmericaBondInterest <- roundE <$> rawFact DollarsUnit "HouseholdBuildAmericaBondInterest" "household_build_america_bond_interest" "Included Build America Bond interest, special condition A6"
  spouseBuildAmericaBondInterest <- roundE <$> rawFact DollarsUnit "HouseholdSpouseBuildAmericaBondInterest" "household_spouse_build_america_bond_interest" "MFS spouse included Build America Bond interest, condition A6"
  ownHouseholdAgi <-
    interior "HouseholdOwnAgi" "household_own_agi" $
      roundE l19 .-. roundE buildAmericaBondInterest
  householdAgi <-
    interior "HouseholdAgi" "household_agi" $
      byStatusE $
        byStatus
          ownHouseholdAgi
          ownHouseholdAgi
          (ownHouseholdAgi .+. roundE spouseAgi .-. roundE spouseBuildAmericaBondInterest)
          ownHouseholdAgi
          ownHouseholdAgi
  householdCount <-
    interior "HouseholdCount" "household_count" $
      asDollars dependents
        .+. byStatusE (byStatus (dollars 1) (dollars 2) (dollars 2 .+. spouseDependents) (dollars 1) (dollars 1))
  singleCredit <- interior "HouseholdSingleCredit" "household_single_credit" $ singleHouseholdCredit householdAgi
  jointCredit <- interior "HouseholdJointCredit" "household_joint_credit" $ jointHouseholdCredit householdAgi householdCount
  separateCredit <- interior "HouseholdSeparateCredit" "household_separate_credit" $ separateHouseholdCredit householdAgi householdCount
  let separateClaimed = ifTrue (present "HouseholdSpouseAgi") separateCredit (dollars 0)
      householdCredit = byStatusE $ byStatus singleCredit jointCredit separateClaimed jointCredit jointCredit
  l40 <-
    keyOutput "L40" "household_credit" "New York State household credit (Tables 1-3)" $
      ifPos claimable (dollars 0) householdCredit

  -- Line 41: Resident credit
  l41 <- roundE <$> rawFact DollarsUnit "L41" "resident_credit" "Resident credit (Form IT-112-R or IT-112-C)"

  -- Line 42: Other NY State nonrefundable credits
  l42 <- roundE <$> rawFact DollarsUnit "L42" "other_nonrefundable_credits" "Other New York State nonrefundable credits"

  -- Line 43: Total credits
  l43 <-
    interior "L43" "total_credits" $
      sumOf [l40, l41, l42]

  -- Line 44: Tax after credits
  l44 <-
    interior "L44" "tax_after_credits" $
      l39 `subtractNotBelowZero` l43

  -- Line 45: Net other NY State taxes
  l45 <- roundE <$> rawFact DollarsUnit "L45" "other_ny_taxes" "Net other New York State taxes (IT-201-ATT)"

  -- Line 46: Total New York State tax
  l46 <-
    keyOutput "L46" "ny_total_state_tax" "Total New York State taxes" $
      l44 .+. l45

  -- NYC resident tax (lines 47-58)
  l47 <- roundE <$> rawFact DollarsUnit "L47" "nyc_taxable_income" "NYC taxable income"

  l47a <-
    keyOutput "L47a" "nyc_tax" "NYC resident income tax" $
      bracketTax "nyc_brackets_2024" l47

  l48 <- roundE <$> rawFact DollarsUnit "L48" "nyc_household_credit" "NYC household credit"

  l49 <-
    interior "L49" "nyc_tax_after_credit" $
      l47a `subtractNotBelowZero` l48

  l50 <- roundE <$> rawFact DollarsUnit "L50" "nyc_part_year_tax" "Part-year NYC resident tax"
  l51 <- roundE <$> rawFact DollarsUnit "L51" "nyc_other_taxes" "Other NYC taxes"

  l52 <-
    interior "L52" "nyc_subtotal" $
      sumOf [l49, l50, l51]

  l53 <- roundE <$> rawFact DollarsUnit "L53" "nyc_nonrefundable_credits" "NYC nonrefundable credits"

  _l54 <-
    interior "L54" "nyc_tax_after_all_credits" $
      l52 `subtractNotBelowZero` l53

  l58 <-
    keyOutput "L58" "nyc_total_taxes" "Total NYC and Yonkers taxes" $
      line "L54"

  -- Line 59-60: Sales/use tax, voluntary gifts
  l59 <- roundE <$> rawFact DollarsUnit "L59" "sales_use_tax" "Sales or use tax"
  l60 <- roundE <$> rawFact DollarsUnit "L60" "voluntary_gifts" "Voluntary gift contributions"

  -- Line 61: Total (state + NYC + sales + gifts)
  _l61 <-
    interior "L61" "total_all_taxes" $
      sumOf [l46, l58, l59, l60]

  -- Line 62: Total NY State, NYC, and sales tax
  l62 <-
    keyOutput "L62" "total_tax" "Total New York State, City, and sales taxes" $
      line "L61"

  -- Refundable credits (lines 63-68)
  l63 <- roundE <$> rawFact DollarsUnit "L63" "empire_state_child_credit" "Empire State child credit (IT-213)"
  l64 <- roundE <$> rawFact DollarsUnit "L64" "child_dependent_care_credit" "NYS/NYC child and dependent care credit (IT-216)"
  l65 <- roundE <$> rawFact DollarsUnit "L65" "ny_eic" "NYS earned income credit (IT-215)"
  l66 <- roundE <$> rawFact DollarsUnit "L66" "noncustodial_parent_eic" "Noncustodial parent EIC (IT-209)"
  l67 <- roundE <$> rawFact DollarsUnit "L67" "real_property_credit" "Real property tax credit (IT-214)"
  l68 <- roundE <$> rawFact DollarsUnit "L68" "college_tuition_credit" "College tuition credit (IT-272)"

  l69 <- roundE <$> rawFact DollarsUnit "L69" "nyc_school_credit" "NYC school tax credit"

  l70 <-
    keyOutput "L70" "total_refundable_credits" "Total refundable credits" $
      sumOf [l63, l64, l65, l66, l67, l68, l69]

  -- Payments (lines 71-73)
  l71 <- roundE <$> rawFact DollarsUnit "L71" "ny_withholding" "New York State tax withheld"
  l72 <- roundE <$> rawFact DollarsUnit "L72" "nyc_withholding" "NYC tax withheld"
  l73 <- roundE <$> rawFact DollarsUnit "L73" "yonkers_withholding" "Yonkers tax withheld"

  l74 <-
    interior "L74" "total_withholding" $
      sumOf [l71, l72, l73]

  l75 <- roundE <$> rawFact DollarsUnit "L75" "estimated_payments" "Estimated tax payments"
  l76 <- roundE <$> rawFact DollarsUnit "L76" "extension_payment" "Amount paid with extension request"

  l77 <-
    keyOutput "L77" "total_payments" "Total New York State, City, and Yonkers taxes withheld and payments" $
      sumOf [l74, l75, l76]

  -- Total payments + refundable credits
  l78 <-
    keyOutput "L78" "total_payments_and_credits" "Total payments and refundable credits" $
      l77 .+. l70

  -- Refund or amount owed
  _overpayment <-
    keyOutput "L80" "overpayment" "Amount overpaid" $
      l78 `excessOf` l62

  _amountOwed <-
    keyOutput "L81" "amount_owed" "Amount you owe" $
      l62 `subtractNotBelowZero` l78

  -- The rate-schedule bracket that holds l38, as tax per dollar: the
  -- same table as the tax, with a threshold amount in the lower bracket.
  _ <-
    keyOutput "L38BracketRate" "ny_bracket_rate" "Rate-schedule bracket at taxable income" $
      dollars 1 .*. bracketRateAt newYorkBracketsTable2024 l38

  requireThat (Require "ny_separate_spouse_facts_paired" [MarriedSeparate] [] [] [Equal (IntegerLine "HouseholdSpouseFactsUnpaired") (IntegerLiteral 0)] "NY married filing separately: supply state_facts.NY spouse_federal_agi and spouse_dependents together, or neither.")
  reportedConventionUnlessSupplied "ny.household_credit.separate_spouse_not_supplied" "filing_status" "Married/Sep" ["spouse_federal_agi", "spouse_dependents"] "No New York household credit is claimed: on a separate return it needs the spouse's federal AGI and dependents (state_facts.NY spouse_federal_agi and spouse_dependents). The credit is allowed only when the spouses' combined federal AGI is $32,000 or less."
  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "Nonzero federal itemized expenses require New York's own itemized deduction: pass state_facts.NY(itemized_deductions=...) with Form IT-196 line 49. New York chooses its deduction independently of the federal return, so the amount is needed under the federal Standard election too.")
  _ <- interior "ReportUsObligationIncome" "report_us_obligation_income" (ifPos (max0 (importForm us1040L2b) .+. max0 (importForm us1040L3b)) (ifPos (line "L46") (dollars 1) (dollars 0)) (dollars 0))
  reportedWhenLine "ny.it201.line_28.us_obligation_interest_taxed" "" "ReportUsObligationIncome" False "IT-201 line 28 subtracts interest on U.S. government bonds and other obligations of the U.S. government, and the qualifying part of dividends from a mutual fund that invests in them and meets the 50% asset requirement each quarter (IT-201 instructions, Line 28). No input says how much of taxable_interest or ordinary_dividends came from them, so none was subtracted: if any did, New York tax is overstated by up to 10.9% of that amount (tenforty-s48h.91)."
  publicOutput "state_adjusted_gross_income" "L33"
  publicOutput "state_taxable_income" "L37"
  publicOutput "state_tax_bracket" "L38BracketRate"
  publicOutput "state_total_tax" "L46"

  outputs
    [ "L38BracketRate",
      "L19",
      "L33",
      "L37",
      "L39",
      "L40",
      "L46",
      "L47a",
      "L58",
      "L62",
      "L70",
      "L77",
      "L78",
      "L80",
      "L81"
    ]
