{-# LANGUAGE OverloadedStrings #-}

module US1040_2025
  ( us1040_2025,
  )
where

import FederalReportedAssumptions
import FederalTaxTable
import FormRefs
import SocialSecurityWorksheet
import Tables2025
import TenForty

us1040_2025 :: Either FormError Form
us1040_2025 = form "us_1040" 2025 $ do
  retirementDistributionsAssumption
  defineTable federalBracketsTable2025

  -- Section: Income (Lines 1-8)
  l1a <- keyInput "L1a" "wages" "Total wages, salaries, tips from W-2 box 1"
  bindsConcept browserInput "L1a" "wages"
  l1b <- keyInput "L1b" "household_employee_wages" "Household employee wages not reported on W-2"
  l1c <- keyInput "L1c" "tip_income" "Tip income not reported on line 1a"
  l1d <- keyInput "L1d" "medicaid_waiver" "Medicaid waiver payments excluded from income"
  l1e <- keyInput "L1e" "dependent_care_benefits" "Taxable dependent care benefits from Form 2441"
  l1f <- keyInput "L1f" "employer_adoption_benefits" "Employer-provided adoption benefits from Form 8839"
  l1g <- keyInput "L1g" "form_8919_wages" "Wages from Form 8919 (uncollected SS/Medicare)"
  l1h <- keyInput "L1h" "other_earned_income" "Other earned income"
  l1i <- keyInput "L1i" "nontaxable_combat_pay" "Nontaxable combat pay election"

  -- Line 1z: add lines 1a through 1h (Form 1040 line 1z). Line 1i, the
  -- nontaxable combat pay election, is not income: it only feeds the earned
  -- income credit and Schedule 8812.
  l1z <-
    interior "L1z" "total_wages" $
      sumOf [l1a, l1b, l1c, l1d, l1e, l1f, l1g, l1h]

  l2a <- keyInput "L2a" "tax_exempt_interest" "Tax-exempt interest (EIC investment income; not taxed)"
  bindsConcept pythonInput "L2a" "tax-exempt-interest"
  l2b <- keyInput "L2b" "taxable_interest" "Taxable interest from 1099-INT"
  bindsConcept browserInput "L2b" "taxable-interest"

  l3a <- keyInput "L3a" "qualified_dividends" "Qualified dividends (for preferential rates)"
  bindsConcept browserInput "L3a" "qualified-dividends"
  l3b <- keyInput "L3b" "ordinary_dividends" "Ordinary dividends from 1099-DIV"
  bindsConcept browserInput "L3b" "ordinary-dividends"

  -- Lines 4a-5b: the caller gives the gross distribution (Form 1099-R box 1)
  -- and the taxable amount; tenforty never assumes a distribution is fully
  -- taxable. Only lines 4b and 5b reach income.
  l4a <- keyInput "L4a" "ira_distributions_gross" "Total IRA distributions received (Form 1099-R box 1)"
  bindsConcept pythonInput "L4a" "ira-distributions"
  l4b <- keyInput "L4b" "ira_distributions_taxable" "Taxable IRA distributions"
  bindsConcept pythonInput "L4b" "taxable-ira-distributions"

  l5a <- keyInput "L5a" "pensions_gross" "Total pensions and annuities received (Form 1099-R box 1)"
  bindsConcept pythonInput "L5a" "pensions"
  l5b <- keyInput "L5b" "pensions_taxable" "Taxable pensions and annuities"
  bindsConcept pythonInput "L5b" "taxable-pensions"

  -- Line 6a: net benefits, box 5 of every Form SSA-1099 and RRB-1099 (both
  -- spouses on a joint return).
  l6a <- keyInput "L6a" "social_security_gross" "Social Security benefits (box 5 of Forms SSA-1099 and RRB-1099)"
  bindsConcept pythonInput "L6a" "social-security-benefits"
  -- Married filing separately: whether the filer lived with the spouse at
  -- any time in the year (the lived-apart marker beside line 6a).
  livedWithSpouse <- keyInput "LivedWithSpouse" "lived_with_spouse" "Married filing separately: lived with the spouse at any time in the year"
  bindsConcept pythonInput "LivedWithSpouse" "lived-with-spouse"

  l7 <- interior "L7" "capital_gain_loss" $ importForm usScheduleDL21

  l8 <- interior "L8" "schedule_1_income" $ importForm usSchedule1L10

  -- Line 6b: the Social Security Benefits Worksheet.
  taxableBenefits <-
    socialSecurityWorksheet
      SocialSecurityLines
        { ssBenefits = l6a,
          ssOtherIncome = sumOf [l1z, l2b, l3b, l4b, l5b, l7, l8],
          ssTaxExemptInterest = l2a,
          ssAdjustments = importForm usSchedule1SocialSecurityAdjustments,
          ssLivedWithSpouse = livedWithSpouse
        }
  l6b <- interior "L6b" "social_security_taxable" taxableBenefits

  -- Line 9: Add lines 1z through 8.
  l9 <-
    keyOutput "L9" "total_income" "Total income before adjustments" $
      sumOf [l1z, l2b, l3b, l4b, l5b, l6b, l7, l8]

  -- Line 10-11: Adjustments and AGI
  l10 <- interior "L10" "schedule_1_adjustments" $ importForm usSchedule1L26

  l11 <-
    keyOutput "L11" "agi" "Adjusted gross income (AGI)" $
      l9 .-. l10

  -- Lines 12-14: Deductions
  l12 <- interior "L12" "itemized_deductions" $ importForm usScheduleAL17

  -- Age/Blindness checkboxes: born before January 2, 1961, and
  -- blind at the end of 2025. One when checked. The spouse boxes count toward
  -- the standard deduction only for married filing jointly or separately (the
  -- chart's MFS footnote: a spouse with no income who is not filing and cannot
  -- be claimed as a dependent). The dependent-filer limit is the
  -- Standard Deduction Worksheet for Dependents, below.
  filer65 <- keyInput "Filer65" "filer_65_or_older" "Filer was born before January 2, 1961"
  bindsConcept pythonInput "Filer65" "filer-age-65"
  spouse65 <- keyInput "Spouse65" "spouse_65_or_older" "Spouse was born before January 2, 1961"
  bindsConcept pythonInput "Spouse65" "spouse-age-65"
  filerBlind <- keyInput "FilerBlind" "filer_blind" "Filer was blind at the end of 2025"
  bindsConcept pythonInput "FilerBlind" "filer-blind"
  spouseBlind <- keyInput "SpouseBlind" "spouse_blind" "Spouse was blind at the end of 2025"
  bindsConcept pythonInput "SpouseBlind" "spouse-blind"
  filerClaimable <- keyInput "FilerClaimable" "filer_claimable_as_dependent" "Someone can claim the filer as a dependent for 2025"
  bindsConcept pythonInput "FilerClaimable" "filer-claimable-as-dependent"
  spouseClaimable <- keyInput "SpouseClaimable" "spouse_claimable_as_dependent" "Someone can claim the spouse, on a joint return, as a dependent for 2025"
  bindsConcept pythonInput "SpouseClaimable" "spouse-claimable-as-dependent"

  -- Additional standard deduction: the age-65/blind chart less the basic
  -- amount, a fixed amount per box checked.
  additionalStdDedPerBox <-
    interior "AddStdDedPerBox" "additional_std_ded_per_box" $
      byStatusE (fmap lit additionalStdDedPerBox2025)
  spouseBox <-
    interior "SpouseBox65" "spouse_age_box_counts" $
      byStatusE (byStatus (dollars 0) spouse65 spouse65 (dollars 0) (dollars 0))
  spouseBlindBox <-
    interior "SpouseBoxBlind" "spouse_blind_box_counts" $
      byStatusE (byStatus (dollars 0) spouseBlind spouseBlind (dollars 0) (dollars 0))
  additionalStdDed <-
    interior "AddStdDed" "additional_std_ded" $
      sumOf
        [ ifPos filer65 additionalStdDedPerBox (dollars 0),
          ifPos spouseBox additionalStdDedPerBox (dollars 0),
          ifPos filerBlind additionalStdDedPerBox (dollars 0),
          ifPos spouseBlindBox additionalStdDedPerBox (dollars 0)
        ]

  baseStdDed <-
    interior "BaseStdDed" "base_standard_deduction" $
      byStatusE (fmap lit standardDeduction2025)

  -- Standard Deduction Worksheet for Dependents (2025 Instructions for Form
  -- 1040, PDF p.35): "Use this worksheet only if someone can claim you, or
  -- your spouse if filing jointly, as a dependent." A spouse who can be
  -- claimed counts only on a joint return. Line 1 is earned income: per the
  -- worksheet's footnote, Form 1040 line 1z and Schedule 1 lines 3, 6, 8r,
  -- 8t and 8u, minus Schedule 1 line 15 (lines 8t and 8u are not modeled).
  -- Line 2 is the larger of line 1 plus the add-on and the minimum, line 3
  -- the basic standard deduction, line 4a the smaller of lines 2 and 3, and
  -- line 4b the same age/blind boxes as the chart (line 4c = 4a + 4b).
  spouseClaimableCounts <-
    interior "SpouseClaimableCounts" "spouse_claimable_counts" $
      byStatusE (byStatus (dollars 0) spouseClaimable (dollars 0) (dollars 0) (dollars 0))
  dependentWorksheetApplies <-
    interior "DependentWorksheetApplies" "dependent_worksheet_applies" $
      ifPos (filerClaimable .+. spouseClaimableCounts) (dollars 1) (dollars 0)
  depWsBusinessIncome <- interior "DepWs_Sch1L3" "business_income" $ importForm usSchedule1L3
  depWsFarmIncome <- interior "DepWs_Sch1L6" "farm_income" $ importForm usSchedule1L6
  depWsScholarship <- interior "DepWs_Sch1L8r" "taxable_scholarship" $ importForm usSchedule1L8r
  depWsSeDeduction <- interior "DepWs_Sch1L15" "self_employment_tax_deduction" $ importForm usSchedule1L15
  depWsL1 <-
    interior "DepWs_L1" "dependent_worksheet_earned_income" $
      sumOf [l1z, depWsBusinessIncome, depWsFarmIncome, depWsScholarship] .-. depWsSeDeduction
  depWsL2 <-
    interior "DepWs_L2" "dependent_worksheet_line_2" $
      greaterOf (depWsL1 .+. lit dependentStdDedAddOn2025) (lit dependentStdDedMinimum2025)
  depWsL4a <-
    interior "DepWs_L4a" "dependent_worksheet_line_4a" $
      minE depWsL2 baseStdDed
  basicStdDed <-
    interior "BasicStdDedAllowed" "basic_standard_deduction_allowed" $
      ifPos dependentWorksheetApplies depWsL4a baseStdDed

  stdDed <-
    interior "StdDed" "standard_deduction" $
      basicStdDed .+. additionalStdDed

  -- The itemize election (IRC 63(e)): negative elects the standard deduction
  -- even when Schedule A is larger; positive elects Schedule A even when it
  -- is smaller (Schedule A line 18); zero takes the larger.
  deductionChoice <-
    keyInput "DeductionChoice" "deduction_choice" "Deduction election: -1 standard, 0 the larger, 1 Schedule A"
  bindsDerivation browserInput DollarsUnit "DeductionChoice" "federal.deduction-choice"

  automaticUsesItemized <-
    interior "AutomaticUsesItemized" "Automatic choice selected Schedule A" $
      ifPos (l12 .-. stdDed) (dollars 1) (dollars 0)

  usesItemized <-
    keyOutput "UsesItemized" "uses_itemized" "Whether Form 1040 uses Schedule A" $
      ifPos deductionChoice (dollars 1) $
        ifNeg deductionChoice (dollars 0) automaticUsesItemized

  l12Final <-
    keyOutput "L12Final" "deduction_amount" "Standard or itemized deduction" $
      ifPos usesItemized l12 stdDed

  -- Line 13b: additional deductions from Schedule 1-A line 38 (OBBBA). Below
  -- AGI, and taken whether the return itemizes or not.
  l13b <- interior "L13b" "schedule_1a_deductions" $ importForm usSchedule1AL38

  -- Taxable income before the QBI deduction (used by Form 8995): 2025 Form
  -- 8995 line 11 is 1040 line 11a less lines 12e and 13b (Instructions for
  -- Form 8995, p.4). This avoids a cross-form cycle where 1040 imports the
  -- QBI deduction from 8995 while 8995 tries to compute its limit using 1040
  -- taxable income.
  _l15PreQbi <-
    interior "L15_pre_qbi" "taxable_income_before_qbi" $
      l11 `subtractNotBelowZero` (l12Final .+. l13b)

  l13 <- interior "L13" "qbi_deduction" $ importForm usForm8995L16

  -- Line 14: add lines 12e, 13a and 13b.
  l14 <-
    interior "L14" "total_deductions" $
      l12Final .+. l13 .+. l13b

  -- Line 15: Subtract line 14 from line 11. If zero or less, enter -0-.
  l15 <-
    keyOutput "L15" "taxable_income" "Taxable income (AGI minus deductions)" $
      l11 `subtractNotBelowZero` l14

  -- The rate-schedule bracket that holds line 15, as tax per dollar. Rate
  -- schedules say "over X but not over Y", so an exact threshold stays in the
  -- lower bracket. Preferential capital-gain rates are not this bracket.
  _ <-
    keyOutput "L15BracketRate" "ordinary_bracket_rate" "Rate-schedule bracket at taxable income" $
      dollars 1 .*. bracketRateAt federalBracketsTable2025 l15

  -- Lines 16-18: Tax Computation

  -- Qualified Dividends and Capital Gain Tax Worksheet
  -- See 2025 Instructions for Form 1040, Line 16.
  l15SchedD <- interior "L15_sched_d_net_long_term" "Net long-term capital gain" $ importForm usScheduleDL15

  let qcgws1 = l15
  let qcgws2 = l3a

  -- Line 3: If Sched D used, smaller of D15 or D16. If not, L7.
  -- NB: l7 is now Schedule D L21 (the section 1211(b)-capped net), not the
  -- uncapped L16 the instruction names. The proxy is exact here: capped and
  -- uncapped differ only when the net loss exceeds the cap, and there both
  -- legs of the min are negative, so max0 floors this term to 0 either way.
  -- Guarded by test_graph_capital_loss_cap_does_not_leak_into_the_qcgws.
  qcgws3 <- interior "qcgws_3" "work_l3" $ max0 (minE l15SchedD l7)

  qcgws4 <- interior "qcgws_4" "work_l4" $ qcgws2 .+. qcgws3
  qcgws5 <- interior "qcgws_5" "work_l5" $ qcgws1 `subtractNotBelowZero` qcgws4

  -- Line 6 Thresholds (0% bracket)
  qcgws6 <-
    interior "qcgws_6" "work_l6" $
      byStatusE (fmap lit qualifiedDividend0PctMax2025)

  -- Lines 7-20 are computed in an algebraically equal form that never
  -- subtracts two nearly equal amounts. As printed, line 9 is line 7 minus
  -- line 8, and when line 8 is line 1 minus line 4 the difference only
  -- approximates line 4 in floating point. The residue reaches lines 12, 20
  -- and 21, so line 23 lands a few ulps above line 24 where the two are equal
  -- (tenforty-0hg). Writing G for line 10 (the smaller of lines 1 and 4), so
  -- that line 5 is line 1 minus G, and E0 and E15 for the excess of line 1
  -- over lines 6 and 13:
  --   line 9  = line 7 - line 8 = max(0, G - E0)
  --   line 12 = G - line 9      = min(G, E0)
  --   line 16 = max(0, line 14 - line 5 - line 9) = max(0, line 12 - E15)
  --   line 17 = min(line 12, line 16) = line 16
  --   line 20 = G - line 9 - line 17  = min(line 12, E15)
  -- using line 7 = line 1 - E0 and line 14 = line 1 - E15. Below the 0% band
  -- top E0 is exactly zero, so line 12, line 17 and line 20 are exactly zero
  -- and line 23 is line 22 alone.
  qcgws10 <- interior "qcgws_10" "work_l10" $ minE qcgws1 qcgws4
  excessOver0Pct <-
    interior "qcgws_excess_over_l6" "work_excess_over_l6" $
      qcgws1 `subtractNotBelowZero` qcgws6
  qcgws9 <- interior "qcgws_9" "work_l9" $ qcgws10 `subtractNotBelowZero` excessOver0Pct -- Taxed at 0%
  qcgws12 <- interior "qcgws_12" "work_l12" $ minE qcgws10 excessOver0Pct

  -- Line 13 Thresholds (15% bracket)
  qcgws13 <-
    interior "qcgws_13" "work_l13" $
      byStatusE (fmap lit qualifiedDividend15PctMax2025)

  excessOver15Pct <-
    interior "qcgws_excess_over_l13" "work_excess_over_l13" $
      qcgws1 `subtractNotBelowZero` qcgws13
  qcgws16 <- interior "qcgws_16" "work_l16" $ qcgws12 `subtractNotBelowZero` excessOver15Pct
  qcgws17 <- interior "qcgws_17" "work_l17" $ minE qcgws12 qcgws16

  qcgws18 <- interior "qcgws_18" "work_l18" $ qcgws17 .*. lit 0.15

  qcgws20 <- interior "qcgws_20" "work_l20" $ minE qcgws12 excessOver15Pct
  qcgws21 <- interior "qcgws_21" "work_l21" $ qcgws20 .*. lit 0.20

  qcgws22 <- interior "qcgws_22" "work_l22" $ form1040TaxOnAmount "federal_brackets_2025" qcgws5
  qcgws23 <- interior "qcgws_23" "work_l23" $ qcgws18 .+. qcgws21 .+. qcgws22
  qcgws24 <- interior "qcgws_24" "work_l24" $ form1040TaxOnAmount "federal_brackets_2025" qcgws1
  qcgws25 <- interior "qcgws_25" "work_l25" $ minE qcgws23 qcgws24

  hasPreferential <- interior "has_preferential_income" "Has preferential income" qcgws4

  -- Schedule D Tax Worksheet (2025 Instructions for Schedule D). "Complete this
  -- worksheet only if line 18 or line 19 of Schedule D is more than zero and
  -- lines 15 and 16 of Schedule D are gains"; otherwise the Qualified
  -- Dividends and Capital Gain Tax Worksheet above applies, unchanged. Form
  -- 4952 has no input, so lines 3, 4, 5 and 8 are zero and line 6 is line 2.
  -- Form 2555 has no input, so line 1 is Form 1040 line 15.
  schD15 <- interior "sdtw_sched_d_15" "Schedule D line 15" $ importForm usScheduleDL15
  schD16 <- interior "sdtw_sched_d_16" "Schedule D line 16" $ importForm usScheduleDL16
  schD18 <- interior "sdtw_sched_d_18" "Schedule D line 18" $ importForm usScheduleDL18
  schD19 <- interior "sdtw_sched_d_19" "Schedule D line 19" $ importForm usScheduleDL19
  usesSdtw <-
    keyOutput "UsesScheduleDTaxWorksheet" "uses_schedule_d_tax_worksheet" "Whether line 16 comes from the Schedule D Tax Worksheet" $
      ifPos (schD18 .+. schD19) (ifPos (smallerOf schD15 schD16) (dollars 1) (dollars 0)) (dollars 0)
  let sdtw1 = l15
  let sdtw6 = l3a
  sdtw7 <- interior "sdtw_7" "sdtw_l7" $ smallerOf schD15 schD16
  sdtw9 <- interior "sdtw_9" "sdtw_l9" $ max0 sdtw7
  sdtw10 <- interior "sdtw_10" "sdtw_l10" $ sdtw6 .+. sdtw9
  sdtw11 <- interior "sdtw_11" "sdtw_l11" $ schD18 .+. schD19
  sdtw12 <- interior "sdtw_12" "sdtw_l12" $ smallerOf sdtw9 sdtw11
  sdtw13 <- interior "sdtw_13" "sdtw_l13" $ sdtw10 .-. sdtw12
  sdtw14 <- interior "sdtw_14" "sdtw_l14" $ sdtw1 `subtractNotBelowZero` sdtw13
  sdtw15 <- interior "sdtw_15" "sdtw_l15" $ byStatusE (fmap lit qualifiedDividend0PctMax2025)
  sdtw16 <- interior "sdtw_16" "sdtw_l16" $ smallerOf sdtw1 sdtw15
  sdtw17 <- interior "sdtw_17" "sdtw_l17" $ smallerOf sdtw14 sdtw16
  sdtw18 <- interior "sdtw_18" "sdtw_l18" $ sdtw1 `subtractNotBelowZero` sdtw10
  sdtw19 <-
    interior "sdtw_19" "sdtw_l19" $
      smallerOf sdtw1 (byStatusE (fmap lit scheduleDTaxWorksheetOrdinaryCap2025))
  sdtw20 <- interior "sdtw_20" "sdtw_l20" $ smallerOf sdtw14 sdtw19
  sdtw21 <- interior "sdtw_21" "sdtw_l21" $ greaterOf sdtw18 sdtw20
  sdtw22 <- interior "sdtw_22" "sdtw_l22" $ sdtw16 .-. sdtw17
  -- "If lines 1 and 16 are the same, skip lines 23 through 43": a skipped
  -- line is zero. Line 16 is the smaller of line 1 and line 15, so the two
  -- differ exactly when line 1 exceeds line 15.
  let past0Band = sdtw1 .-. sdtw15
      unlessSkipped gate amount = ifPos gate amount (dollars 0)
  sdtw23 <- interior "sdtw_23" "sdtw_l23" $ unlessSkipped past0Band (smallerOf sdtw1 sdtw13)
  sdtw24 <- interior "sdtw_24" "sdtw_l24" $ unlessSkipped past0Band sdtw22
  sdtw25 <- interior "sdtw_25" "sdtw_l25" $ sdtw23 `subtractNotBelowZero` sdtw24
  sdtw26 <- interior "sdtw_26" "sdtw_l26" $ byStatusE (fmap lit qualifiedDividend15PctMax2025)
  sdtw27 <- interior "sdtw_27" "sdtw_l27" $ unlessSkipped past0Band (smallerOf sdtw1 sdtw26)
  sdtw28 <- interior "sdtw_28" "sdtw_l28" $ unlessSkipped past0Band (sdtw21 .+. sdtw22)
  sdtw29 <- interior "sdtw_29" "sdtw_l29" $ sdtw27 `subtractNotBelowZero` sdtw28
  sdtw30 <- interior "sdtw_30" "sdtw_l30" $ smallerOf sdtw25 sdtw29
  sdtw31 <- interior "sdtw_31" "sdtw_l31" $ sdtw30 .*. lit 0.15
  sdtw32 <- interior "sdtw_32" "sdtw_l32" $ sdtw24 .+. sdtw30
  -- "If lines 1 and 32 are the same, skip lines 33 through 43."
  let past15Band = ifPos past0Band (sdtw1 .-. sdtw32) (dollars 0)
  sdtw33 <- interior "sdtw_33" "sdtw_l33" $ unlessSkipped past15Band (sdtw23 .-. sdtw32)
  sdtw34 <- interior "sdtw_34" "sdtw_l34" $ sdtw33 .*. lit 0.20
  -- "If Schedule D, line 19, is zero or blank, skip lines 35 through 40."
  let with1250 = ifPos schD19 past15Band (dollars 0)
  sdtw35 <- interior "sdtw_35" "sdtw_l35" $ unlessSkipped with1250 (smallerOf sdtw9 schD19)
  sdtw36 <- interior "sdtw_36" "sdtw_l36" $ unlessSkipped with1250 (sdtw10 .+. sdtw21)
  sdtw37 <- interior "sdtw_37" "sdtw_l37" $ unlessSkipped with1250 sdtw1
  sdtw38 <- interior "sdtw_38" "sdtw_l38" $ sdtw36 `subtractNotBelowZero` sdtw37
  sdtw39 <- interior "sdtw_39" "sdtw_l39" $ sdtw35 `subtractNotBelowZero` sdtw38
  sdtw40 <- interior "sdtw_40" "sdtw_l40" $ sdtw39 .*. lit 0.25
  -- "If Schedule D, line 18, is zero or blank, skip lines 41 through 43."
  let with28 = ifPos schD18 past15Band (dollars 0)
  sdtw41 <-
    interior "sdtw_41" "sdtw_l41" $
      unlessSkipped with28 (sumOf [sdtw21, sdtw22, sdtw30, sdtw33, sdtw39])
  sdtw42 <- interior "sdtw_42" "sdtw_l42" $ unlessSkipped with28 (sdtw1 .-. sdtw41)
  sdtw43 <- interior "sdtw_43" "sdtw_l43" $ sdtw42 .*. lit 0.28
  sdtw44 <- interior "sdtw_44" "sdtw_l44" $ form1040TaxOnAmount "federal_brackets_2025" sdtw21
  sdtw45 <- interior "sdtw_45" "sdtw_l45" $ sumOf [sdtw31, sdtw34, sdtw40, sdtw43, sdtw44]
  let sdtw46 = qcgws24
  sdtw47 <- interior "sdtw_47" "sdtw_l47" $ smallerOf sdtw45 sdtw46

  l16 <-
    keyOutput "L16" "tax" "Tax from tax tables or Schedule D" $
      ifPos usesSdtw sdtw47 (ifPos hasPreferential qcgws25 qcgws24)

  l17 <- interior "L17" "schedule_2_tax" $ importForm usSchedule2L3

  l18 <-
    interior "L18" "total_tax_before_credits" $
      l16 .+. l17

  -- Lines 19-21: Credits
  l19 <- interior "L19" "child_tax_credit" $ importForm usForm8812L14

  l20 <- interior "L20" "schedule_3_credits" $ importForm usSchedule3L8

  l21 <-
    interior "L21" "total_credits" $
      l19 .+. l20

  -- Line 22: Subtract line 21 from line 18. If zero or less, enter -0-.
  l22 <-
    interior "L22" "tax_after_credits" $
      l18 `subtractNotBelowZero` l21

  -- Line 23-24: Other Taxes
  l23 <- interior "L23" "other_taxes" $ importForm usSchedule2L21

  l24 <-
    keyOutput "L24" "total_tax" "Total tax liability" $
      l22 .+. l23

  -- Lines 25-32: Payments
  l25a <- keyInput "L25a" "w2_withholding" "Federal income tax withheld from W-2"
  l25b <- keyInput "L25b" "1099_withholding" "Federal income tax withheld from 1099"
  l25c <- keyInput "L25c" "other_withholding" "Other federal income tax withheld"

  l25d <-
    interior "L25d" "total_withholding" $
      l25a .+. l25b .+. l25c

  l26 <- keyInput "L26" "estimated_payments" "Estimated tax payments for the year"
  l27 <- interior "L27" "eic" $ importForm usScheduleEicEitc
  l28 <- interior "L28" "additional_ctc" $ importForm usForm8812L27
  l29 <- interior "L29" "aotc" $ importForm usForm8863L9
  l30 <- keyInput "L30" "recovery_rebate" "Recovery rebate credit"
  l31 <- interior "L31" "schedule_3_payments" $ importForm usSchedule3L15
  l32 <- keyInput "L32" "extension_payment" "Amount paid with extension request"

  l33 <-
    keyOutput "L33" "total_payments" "Total payments and refundable credits" $
      l25d .+. l26 .+. l27 .+. l28 .+. l29 .+. l30 .+. l31 .+. l32

  -- Line 34: If line 33 is more than line 24, subtract line 24 from line 33.
  l34 <-
    keyOutput "L34" "overpayment" "Amount overpaid (if payments exceed tax)" $
      l33 `excessOf` l24

  _l35 <- interior "L35" "refund" l34

  _l36 <- keyInput "L36" "applied_to_next_year" "Amount to apply to next year's estimated tax"

  -- Line 37: Subtract line 33 from line 24. If zero or less, enter -0-.
  _l37 <-
    keyOutput "L37" "amount_owed" "Amount you owe (if tax exceeds payments)" $
      l24 `subtractNotBelowZero` l33

  _l38 <- keyInput "L38" "estimated_penalty" "Estimated tax penalty"

  -- Form 1040 non-W-2 facts: lines 1b-1i, 2a/b, 3a/b, 4a/b, 5a/b, 6a/b,
  -- with line 7 covered by individual Schedule D facts and line 8 / adjustments
  -- covered by individual Schedule 1 facts (not their signed net totals).
  -- Line 1z is a derived total including supported 1a wages, not another fact.
  -- Sum absolute individual facts, never absolute net income or adjustments.
  -- https://www.irs.gov/pub/irs-pdf/f1040.pdf
  _nonWageIncomeMagnitude <-
    keyOutput "NonWageIncomeMagnitude" "non_wage_income_magnitude" "Magnitude of non-W-2 income and adjustment facts" $
      sumOf
        ( fmap
            (\amount -> greaterOf amount (dollars 0 .-. amount))
            [l1b, l1c, l1d, l1e, l1f, l1g, l1h, l1i, l2a, l2b, l3a, l3b, l4a, l4b, l5a, l5b, l6a]
        )
        .+. importForm usSchedule1IncomeAdjustmentMagnitude
        .+. importForm usScheduleDCapitalFactsMagnitude

  outputs
    [ "L1z",
      "L1i",
      "L2a",
      "L7",
      "Filer65",
      "Spouse65",
      "NonWageIncomeMagnitude",
      "L2b",
      "L3a",
      "L3b",
      "L4a",
      "L4b",
      "L5a",
      "L5b",
      "L6a",
      "L6b",
      "LivedWithSpouse",
      "L9",
      "L11",
      "DeductionChoice",
      "UsesItemized",
      "L12Final",
      "L14",
      "L15_pre_qbi",
      "L15",
      "L15BracketRate",
      "L16",
      "L18",
      "L21",
      "L22",
      "L24",
      "L27",
      "L25d",
      "L33",
      "L34",
      "L37",
      "qcgws_4",
      "qcgws_5",
      "UsesScheduleDTaxWorksheet",
      "sdtw_10",
      "sdtw_13",
      "sdtw_14",
      "sdtw_21"
    ]
