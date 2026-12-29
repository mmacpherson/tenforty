{-# LANGUAGE OverloadedStrings #-}

module USForm6251_2025
  ( usForm6251_2025,
  )
where

import FormRefs
import Tables2025
import TenForty

usForm6251_2025 :: Either FormError Form
usForm6251_2025 = form "us_form_6251" 2025 $ do
  -- Part I: Alternative Minimum Taxable Income (AMTI)

  -- Line 1a: Form 1040 line 14 less Schedule 1-A line 37. The senior
  -- deduction is treated as a personal exemption and added back (2025
  -- Instructions for Form 6251, p.1); the tips, overtime and car loan
  -- interest deductions stay deducted.
  l1a <-
    interior "L1a" "deductions_less_senior" $
      importForm us1040L14 .-. importForm usSchedule1AL37

  -- Line 1b: Form 1040 line 11b less line 1a; if less than zero, entered as a
  -- negative amount.
  l1 <-
    interior "L1" "taxable_income" $
      importForm us1040L11 .-. l1a

  -- Line 2a: taxes added back. Form 6251 line 2a is the Schedule A line 7
  -- taxes (the capped line 5e plus line 6) when itemizing, OR the standard
  -- deduction when not (IRC 56(b)(1)(E)). Import the 1040's actual choice
  -- because a forced itemized deduction can be less than the standard
  -- deduction. When the 1040 did not itemize, L12Final is also the exact
  -- standard deduction it used, including any additions.
  l2aSalt <-
    interior "L2a_schedule_a_taxes" "Taxes from Schedule A, line 7" $
      importForm usScheduleAL7
  deductionTaken <-
    interior "deduction_taken" "Deduction the 1040 used" $
      importForm us1040L12final
  usesItemized <-
    interior "uses_itemized" "Whether the 1040 used Schedule A" $
      importForm us1040UsesItemized
  l2a <-
    interior "L2a_taxes_addback" "Taxes added back to AMTI" $
      ifPos usesItemized l2aSalt deductionTaken

  -- Line 2b: Medical expenses adjustment (difference between 7.5% and AMT floor)
  l2b <- keyInput "L2b" "medical_adjustment" "Medical expense adjustment"

  -- Line 2c: Miscellaneous deductions (no longer applicable for most filers)
  l2c <- keyInput "L2c" "misc_adjustment" "Miscellaneous deductions not allowed for AMT"

  -- Line 2d: Refund of taxes (subtract)
  l2d <- keyInput "L2d" "tax_refund" "Tax refund from Schedule 1, line 1"

  -- Line 2e: Investment interest expense adjustment
  l2e <- keyInput "L2e" "investment_interest" "Investment interest expense adjustment"

  -- Line 2f: Depletion adjustment
  l2f <- keyInput "L2f" "depletion" "Depletion adjustment"

  -- Line 2g: Net operating loss deduction adjustment
  l2g <- keyInput "L2g" "nol_adjustment" "Net operating loss deduction adjustment"

  -- Line 2h: Alternative tax NOL deduction
  l2h <- keyInput "L2h" "alt_nol" "Alternative tax net operating loss deduction"

  -- Line 2i: Interest from private activity bonds
  l2i <- keyInput "L2i" "private_activity_bond" "Interest from specified private activity bonds"

  -- Line 2j: Qualified small business stock exclusion
  l2j <- keyInput "L2j" "qsbs_adjustment" "Qualified small business stock exclusion"

  -- Line 2k: Incentive stock options (ISO) exercise
  l2k <- keyInput "L2k" "iso_adjustment" "Exercise of incentive stock options"
  bindsConcept browserInput "L2k" "incentive-stock-option-gain"

  -- Line 2l: Estates and trusts (amount from Schedule K-1)
  l2l <- keyInput "L2l" "estates_trusts" "Estates and trusts adjustment"

  -- Line 2m: Disposition of property adjustment
  l2m <- keyInput "L2m" "property_disposition" "Disposition of property adjustment"

  -- Line 2n: Depreciation on assets placed in service after 1986
  l2n <- keyInput "L2n" "depreciation" "Depreciation adjustment"

  -- Line 2o: Passive activities adjustment
  l2o <- keyInput "L2o" "passive_activities" "Passive activities adjustment"

  -- Line 2p: Loss limitations adjustment
  l2p <- keyInput "L2p" "loss_limitations" "Loss limitations adjustment"

  -- Line 2q: Circulation costs adjustment
  l2q <- keyInput "L2q" "circulation" "Circulation costs adjustment"

  -- Line 2r: Long-term contracts adjustment
  l2r <- keyInput "L2r" "long_term_contracts" "Long-term contracts adjustment"

  -- Line 2s: Mining costs adjustment
  l2s <- keyInput "L2s" "mining_costs" "Mining costs adjustment"

  -- Line 2t: Research and experimental costs adjustment
  l2t <- keyInput "L2t" "research_costs" "Research and experimental costs adjustment"

  -- Line 3: Other adjustments
  l3 <- keyInput "L3" "other_adjustments" "Other adjustments including income-based related items"

  -- Itemized deductions other than taxes that the AMT allows differently:
  -- the caller's regular-tax amount less its AMT amount (federal_itemized).
  -- Form 6251 has no single line for them; each refigured deduction has its
  -- own (investment interest on line 2c, which may be negative when the AMT
  -- amount is larger; mortgage interest on a dwelling that is not a qualified
  -- dwelling on line 3). They adjust AMTI only when Schedule A was used: a
  -- return that took the standard deduction never deducted them.
  itemizedAmtDifference <-
    keyInput "ItemizedAmtDifference" "itemized_amt_difference" "Other itemized deductions allowed for the regular tax less those allowed for the AMT"
  bindsDerivation pythonInput DollarsUnit "ItemizedAmtDifference" "federal.itemized-amt-difference"
  itemizedAmtAdjustment <-
    interior "ItemizedAmtAdjustment" "itemized_amt_adjustment" $
      ifPos usesItemized itemizedAmtDifference (dollars 0)

  -- Line 4: Alternative minimum taxable income (AMTI). Married filing
  -- separately adds 25% of the amount above the MFS threshold, capped at the
  -- MFS exemption amount.
  l4BeforeMfsIncrease <-
    interior "L4_before_mfs_increase" "AMTI before the MFS special increase" $
      l1
        .+. l2a
        .+. l2b
        .+. l2c
        .-. l2d
        .+. l2e
        .+. l2f
        .+. l2g
        .-. l2h
        .+. l2i
        .+. l2j
        .+. l2k
        .+. l2l
        .+. l2m
        .+. l2n
        .+. l2o
        .+. l2p
        .+. l2q
        .+. l2r
        .+. l2s
        .+. l2t
        .+. l3
        .+. itemizedAmtAdjustment
  mfsIncreaseThreshold <-
    interior "L4_mfs_threshold" "MFS special-increase threshold" $
      byStatusE $
        byStatus
          (dollars 0)
          (dollars 0)
          (lit amtMfsIncreaseThreshold2025)
          (dollars 0)
          (dollars 0)
  mfsIncreaseCap <-
    interior "L4_mfs_cap" "MFS special-increase cap" $
      byStatusE $
        byStatus
          (dollars 0)
          (dollars 0)
          (lit amtMfsIncreaseCap2025)
          (dollars 0)
          (dollars 0)
  mfsIncrease <-
    interior "L4_mfs_increase" "MFS special increase" $
      smallerOf
        ((l4BeforeMfsIncrease `subtractNotBelowZero` mfsIncreaseThreshold) .*. lit 0.25)
        mfsIncreaseCap
  l4 <-
    keyOutput "L4" "amti" "Alternative minimum taxable income" $
      l4BeforeMfsIncrease .+. mfsIncrease

  -- Part II: Alternative Minimum Tax (AMT)

  -- Line 5: AMT exemption
  l5Exemption <-
    interior "L5_exemption" "amt_exemption_base" $
      byStatusE (fmap lit amtExemption2025)

  l5Threshold <-
    interior "L5_threshold" "amt_phaseout_threshold" $
      byStatusE (fmap lit amtPhaseOutThreshold2025)

  -- Exemption phase-out: reduce exemption by 25% of AMTI over threshold
  l5Excess <-
    interior "L5_excess" "amt_phaseout_excess" $
      l4 `subtractNotBelowZero` l5Threshold

  l5Reduction <-
    interior "L5_reduction" "amt_exemption_reduction" $
      l5Excess .*. lit 0.25

  l5 <-
    interior "L5" "amt_exemption" $
      l5Exemption `subtractNotBelowZero` l5Reduction

  -- Line 6: Subtract line 5 from line 4. If zero or less, enter -0-
  l6 <-
    interior "L6" "amt_taxable" $
      l4 `subtractNotBelowZero` l5

  -- Line 7: AMT rate threshold (26% up to this amount, 28% above)
  l7Threshold <-
    interior "L7_threshold" "amt_rate_threshold" $
      byStatusE (fmap lit amtRate1Threshold2025)

  -- Calculate AMT tax:
  -- - 26% on first portion up to threshold
  -- - 28% on amount over threshold

  -- Amount taxed at 26%
  l7a <-
    interior "L7a" "amt_26_taxable" $
      smallerOf l6 l7Threshold

  l7b <-
    interior "L7b" "amt_26_tax" $
      l7a .*. lit 0.26

  -- Amount taxed at 28%
  l7c <-
    interior "L7c" "amt_28_taxable" $
      l6 `subtractNotBelowZero` l7Threshold

  l7d <-
    interior "L7d" "amt_28_tax" $
      l7c .*. lit 0.28

  -- Simple 26%/28% tax (before capital gains adjustment)
  simpleTax <-
    interior "L7_simple" "tentative_min_tax_flat" $
      l7b .+. l7d

  -- Part III: Tax Computation Using Maximum Capital Gains Rates
  preferentialIncome <-
    interior "P3_pref_income" "preferential_income" $
      importForm us1040Qcgws4
  ordinaryTaxableIncome <-
    interior "P3_ord_taxable" "ordinary_taxable_income" $
      importForm us1040Qcgws5

  -- Split AMT taxable income into ordinary and preferential portions
  prefInAmt <-
    interior "P3_pref_in_amt" "amt_preferential" $
      smallerOf l6 preferentialIncome
  ordinaryAmt <-
    interior "P3_ord_amt" "amt_ordinary" $
      l6 `subtractNotBelowZero` prefInAmt

  -- 26%/28% tax on ordinary portion
  ordTaxAt26 <-
    interior "P3_ord_26" "amt_ord_26_taxable" $
      smallerOf ordinaryAmt l7Threshold
  ordTaxAt28 <-
    interior "P3_ord_28" "amt_ord_28_taxable" $
      ordinaryAmt `subtractNotBelowZero` l7Threshold
  ordTax <-
    interior "P3_ord_tax" "amt_ord_tax" $
      (ordTaxAt26 .*. lit 0.26) .+. (ordTaxAt28 .*. lit 0.28)

  -- 0% bracket for preferential income
  zeroBracket <-
    interior "P3_zero_bracket" "amt_cg_zero_bracket" $
      byStatusE (fmap lit qualifiedDividend0PctMax2025)
  zeroRoom <-
    interior "P3_zero_room" "amt_cg_zero_room" $
      zeroBracket `subtractNotBelowZero` ordinaryTaxableIncome
  zeroAmt <-
    interior "P3_zero_amt" "amt_cg_zero_amt" $
      smallerOf zeroRoom prefInAmt

  -- 15% bracket for preferential income
  fifteenBracket <-
    interior "P3_15_bracket" "amt_cg_15_bracket" $
      byStatusE (fmap lit qualifiedDividend15PctMax2025)
  afterZero <-
    interior "P3_after_zero" "amt_cg_after_zero" $
      prefInAmt `subtractNotBelowZero` zeroAmt
  fifteenUsed <-
    interior "P3_15_used" "amt_cg_15_used" $
      zeroRoom .+. ordinaryTaxableIncome
  fifteenRoom <-
    interior "P3_15_room" "amt_cg_15_room" $
      fifteenBracket `subtractNotBelowZero` fifteenUsed
  fifteenAmt <-
    interior "P3_15_amt" "amt_cg_15_amt" $
      smallerOf afterZero fifteenRoom
  fifteenTax <-
    interior "P3_15_tax" "amt_cg_15_tax" $
      fifteenAmt .*. lit 0.15

  -- 20% on remainder
  twentyAmt <-
    interior "P3_20_amt" "amt_cg_20_amt" $
      prefInAmt `subtractNotBelowZero` (zeroAmt .+. fifteenAmt)
  twentyTax <-
    interior "P3_20_tax" "amt_cg_20_tax" $
      twentyAmt .*. lit 0.20

  -- Use preferential-rate computation if applicable, else flat 26/28
  prefRateTax <-
    interior "P3_pref_tax" "amt_pref_rate_tax" $
      ordTax .+. fifteenTax .+. twentyTax

  -- Part III as printed, lines 12-40, for a return whose regular tax used
  -- the Schedule D Tax Worksheet (28% rate or unrecaptured section 1250
  -- gain). No transaction is refigured for the AMT (no input carries an AMT
  -- basis difference), so the worksheet and Schedule D amounts are the
  -- regular tax ones (2025 Instructions for Form 6251, "Lines 13, 14, and 15").
  -- Part III has no 28% line: collectibles gain is not in line 13 (worksheet
  -- line 13 leaves out line 12), so it stays in line 17 at 26%/28%.
  -- Unrecaptured section 1250 gain is taxed at 25% on lines 35-37. The
  -- computation above, which serves every other return, is left unchanged.
  usesSdtw <-
    interior "P3_uses_sdtw" "uses_schedule_d_tax_worksheet" $
      importForm us1040UsesScheduleDTaxWorksheet
  let amtTier amount =
        (smallerOf amount l7Threshold .*. lit 0.26)
          .+. ((amount `subtractNotBelowZero` l7Threshold) .*. lit 0.28)
      unlessSkipped gate amount = ifPos gate amount (dollars 0)
      p3l12 = l6
  p3l13 <- interior "P3sd_13" "sdtw_line_13" $ importForm us1040Sdtw13
  p3l14 <- interior "P3sd_14" "schedule_d_line_19" $ importForm usScheduleDL19
  p3l15 <-
    interior "P3sd_15" "sdtw_capital_gain" $
      smallerOf (p3l13 .+. p3l14) (importForm us1040Sdtw10)
  p3l16 <- interior "P3sd_16" "smaller_of_12_15" $ smallerOf p3l12 p3l15
  p3l17 <- interior "P3sd_17" "taxed_at_amt_rates" $ p3l12 .-. p3l16
  p3l18 <- interior "P3sd_18" "tax_at_amt_rates" $ amtTier p3l17
  p3l19 <- interior "P3sd_19" "zero_rate_top" $ byStatusE (fmap lit qualifiedDividend0PctMax2025)
  p3l20 <- interior "P3sd_20" "sdtw_line_14" $ importForm us1040Sdtw14
  p3l21 <- interior "P3sd_21" "zero_rate_room" $ p3l19 `subtractNotBelowZero` p3l20
  p3l22 <- interior "P3sd_22" "smaller_of_12_13" $ smallerOf p3l12 p3l13
  p3l23 <- interior "P3sd_23" "taxed_at_0" $ smallerOf p3l21 p3l22
  p3l24 <- interior "P3sd_24" "after_0" $ p3l22 .-. p3l23
  p3l25 <- interior "P3sd_25" "fifteen_rate_top" $ byStatusE (fmap lit qualifiedDividend15PctMax2025)
  p3l27 <- interior "P3sd_27" "sdtw_line_21" $ importForm us1040Sdtw21
  p3l28 <- interior "P3sd_28" "lines_26_27" $ p3l21 .+. p3l27
  p3l29 <- interior "P3sd_29" "fifteen_rate_room" $ p3l25 `subtractNotBelowZero` p3l28
  p3l30 <- interior "P3sd_30" "taxed_at_15" $ smallerOf p3l24 p3l29
  p3l31 <- interior "P3sd_31" "tax_at_15" $ p3l30 .*. lit 0.15
  p3l32 <- interior "P3sd_32" "lines_23_30" $ p3l23 .+. p3l30
  -- "If lines 32 and 12 are the same, skip lines 33 through 37."
  let past15 = p3l12 .-. p3l32
  p3l33 <- interior "P3sd_33" "taxed_at_20" $ unlessSkipped past15 (p3l22 .-. p3l32)
  p3l34 <- interior "P3sd_34" "tax_at_20" $ p3l33 .*. lit 0.20
  -- "If line 14 is zero or blank, skip lines 35 through 37."
  let with1250 = ifPos p3l14 past15 (dollars 0)
  p3l35 <- interior "P3sd_35" "lines_17_32_33" $ unlessSkipped with1250 (sumOf [p3l17, p3l32, p3l33])
  p3l36 <- interior "P3sd_36" "taxed_at_25" $ unlessSkipped with1250 (p3l12 .-. p3l35)
  p3l37 <- interior "P3sd_37" "tax_at_25" $ p3l36 .*. lit 0.25
  p3l38 <- interior "P3sd_38" "part_iii_tax" $ sumOf [p3l18, p3l31, p3l34, p3l37]
  p3l39 <- interior "P3sd_39" "tax_at_amt_rates_on_12" $ amtTier p3l12
  p3l40 <- interior "P3sd_40" "part_iii_line_40" $ smallerOf p3l38 p3l39

  l7 <-
    interior "L7" "tentative_min_tax_before_cg" $
      ifPos usesSdtw p3l40 $
        ifPos preferentialIncome (smallerOf prefRateTax simpleTax) simpleTax

  -- Line 8: Alternative minimum tax foreign tax credit
  l8 <- keyInput "L8" "amt_ftc" "Alternative minimum tax foreign tax credit"

  -- Line 9: Tentative minimum tax. Subtract line 8 from line 7.
  l9 <-
    interior "L9" "tentative_min_tax" $
      l7 `subtractNotBelowZero` l8

  -- Line 10: Regular tax liability from Form 1040
  l10 <- interior "L10" "regular_tax" $ importForm us1040L16

  -- Line 11: AMT. Subtract line 10 from line 9. If zero or less, enter -0-.
  _l11 <-
    keyOutput "L11" "amt" "Alternative minimum tax" $
      l9 `subtractNotBelowZero` l10

  outputs ["L4", "L5", "L6", "L7", "L9", "L11"]
