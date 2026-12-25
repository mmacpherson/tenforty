{-# LANGUAGE OverloadedStrings #-}

-- | Massachusetts Form 1 (resident), shared by the 2024 and 2025 forms.
--
-- Sources: the Form 1 instructions (2024 and 2025), Form 1, Schedules B, D
-- and 4% Surtax, and M.G.L. c.62. Blind derivations:
-- docs/validation/derivations/ma-2024-2025.md and
-- docs/validation/derivations/ma-2024-2025-worksheets.md.
module MAForm1
  ( MAYear (..),
    maForm1,
  )
where

import Data.Text (Text)
import FormRefs
import TenForty

data MAYear = MAYear
  { maYear :: Int,
    maBaseRate :: Rational,
    maShortTermRate :: Rational,
    maCollectiblesRate :: Rational,
    maSurtaxRate :: Rational,
    maSurtaxThreshold :: Amount Dollars,
    maPersonalExemption :: ByStatus (Amount Dollars),
    maDependentExemption :: Amount Dollars,
    maAge65Exemption :: Amount Dollars,
    maContributionCap :: Amount Dollars,
    maSocialSecurityWageBase :: Amount Dollars,
    maSocialSecurityTaxRate :: Rational,
    maMedicareTaxRate :: Rational,
    maCapitalLossInterestDividendCap :: Amount Dollars
  }

-- | @x@ times @numerator / denominator@, rounded half up to whole dollars
-- ("Whole Dollar Method Required", instructions p.8 (2024) / p.9 (2025)).
-- The product of whole numbers is exact and the quotient is one correctly
-- rounded division, so an exact half cent ties upward rather than falling
-- on either side of it in binary.
wholeDollarsAt :: Rational -> Rational -> Expr Dollars -> Expr Dollars
wholeDollarsAt numerator denominator x =
  roundE (dollars 1 .*. ((x .*. rate numerator) ./. dollars denominator))

maSource :: Text
maSource = "Massachusetts Form 1, Schedule B and Form 1 instructions 2024/2025; docs/validation/derivations/ma-2024-2025-worksheets.md"

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Massachusetts taxes: interest and exempt-interest dividends from obligations of other states and their subdivisions. Interest on U.S. and Massachusetts (Commonwealth) debt obligations is excluded on Schedule B line 6a. Schedule B line 1 includes Form 1040 line 2a, so the Massachusetts-taxable part is 5.0% interest income on Schedule B and enters the line 27 Massachusetts AGI worksheet through Schedule B line 35. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it. At most tax_exempt_interest."

stateWagesDescription :: Text
stateWagesDescription =
  "Total Massachusetts state wages from W-2 box 16, all W-2s added; nonnegative; 0 is allowed. When given it replaces w2_income (box 1) on Form 1 line 3, which the instructions take from state wages (Line 3): a Massachusetts state, city, town or county employee's contributions to the pension plan are excluded from box 1 but are Massachusetts wages, so box 16 is higher. Line 11 is still estimated from w2_income. Absent, line 3 is w2_income and a return with wages reports ma.form_1.line_3.federal_wages."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 line 8z other income) that Massachusetts taxes as 5.0% income, nonnegative, at most a positive schedule_1_income; 0 is allowed. It goes on Form 1 line 9 (Schedule X: alimony, taxable IRA distributions, gambling winnings, fees, prizes and other 5.0% income; instructions, Schedule X). Massachusetts lottery winnings (line 8b) and unemployment (line 8a) are also 5.0% income and may be included here; the tax is the same. Social Security is not Massachusetts income, and a net operating loss or other negative amount is never entered on Schedule X. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say how Massachusetts treats it."

charitableDeductionDescription :: Text
charitableDeductionDescription =
  "Massachusetts charitable contribution deduction, Schedule Y line 9c; nonnegative; 0 is allowed. It is the amount on U.S. Schedule A line 14, or the amount that would be there if the filer itemized, excluding household goods and used clothing (instructions, Schedule Y line 9c); filers who take the federal standard deduction may claim it. It reduces 5.0% income (lines 15-17) but not Massachusetts AGI for No Tax Status and the Limited Income Credit. Absent, no charitable deduction is taken, which a return with federal itemized amounts reports as ma.form_1.schedule_y_line_9c.not_claimed."

rentPaidDescription :: Text
rentPaidDescription =
  "Rent paid during the year to a landlord for the filer's principal residence in Massachusetts (Form 1 line 14a), without separately stated charges such as utilities or parking; nonnegative; 0 is allowed. Line 14 deducts half of it, not more than $4,000, or $2,000 married filing separately (instructions, Line 14). A separate filer who claims more than $2,000 under a signed allocation with the spouse is not supported. Absent, no rental deduction is taken, which the return reports as ma.form_1.line_14.rental_deduction_not_claimed."

-- | Rate expressed as a whole-number numerator over 1000 (5% = 50/1000).
perMille :: Rational -> Rational
perMille r = r * 1000

-- | Form 1 line 22. Line 21 of not more than \$24,000 uses the Massachusetts
-- Income Tax Table at the 5.0% Rate (2024 instructions PDF p.36, 2025 PDF
-- p.38): rows "more than X but not more than X+50", tax 5% of the row
-- midpoint rounded half up, after the printed rules "less than \$10, your
-- tax is 0" and the opening row "more than 9, not more than 50: \$1". Above
-- \$24,000, line 21 x 0.05 in whole dollars. Line 21 is a whole-dollar
-- entry, so the row holding it starts at the multiple of 50 below line 21
-- less one dollar.
tax5 :: Rational -> Expr Dollars -> Expr Dollars
tax5 baseRate line21 =
  ifGte (dollars 9) line21 (dollars 0) $
    ifGte (dollars 50) line21 (dollars 1) $
      ifGte
        (dollars 24000)
        line21
        (tableRoundToDollar (tableBandMidpoint 50 (line21 .-. dollars 1) .*. rate baseRate))
        (wholeDollarsAt (perMille baseRate) 1000 line21)

maForm1 :: MAYear -> Either FormError Form
maForm1 y = form "ma_1" (maYear y) $ do
  let wholeAt r = wholeDollarsAt (perMille r) 1000
  -- Lines 3-10: Massachusetts 5% income, built from the federal income lines
  -- rather than federal AGI (tenforty-b72.39), so federal Schedule 1 Part II
  -- adjustments do not reach Massachusetts: M.G.L. c.62 2(d)(1)(K) disallows
  -- the one-half self-employment tax deduction, and the instructions disallow
  -- IRA/Keogh/SEP/SIMPLE deductions. Massachusetts allows its own deductions on
  -- lines 11-15 and Schedule Y. Interest, dividends and capital gains are not 5%
  -- income here: they go through Schedules B and D below. Taxable Social
  -- Security is exempt, and state income tax refunds (Schedule 1 line 1) are
  -- not Massachusetts income. Interest is treated as non-Massachusetts-bank
  -- (Schedule B); long-term gains as non-collectible (no public input).
  -- Each line is a whole-dollar entry ("Whole Dollar Method Required"), so
  -- the No Tax Status and Limited Income Credit tests see whole dollars.
  --
  -- Line 3 is W-2 box 16, state wages (instructions, Line 3): it includes the
  -- pension contributions of Massachusetts public employees, which box 1
  -- leaves out. Without state_wages, line 3 is federal wages.
  stateWages <- stateFact DollarsUnit "L3StateWages" "state_wages" stateWagesDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False maSource
  declare (NonnegativePublicAmount "state_wages")
  wages <-
    interior "L3" "wages" $
      roundE (ifTrue (present "L3StateWages") stateWages (importForm us1040L1z))
  -- Line 4: pensions and annuities (instructions, Line 4, 2024 p.9, 2025
  -- p.10). IRA distributions go to Schedule X line 2 instead (below). The
  -- Massachusetts taxable amount is taken as the federal one (taxable_pensions),
  -- a disclosed approximation (state.retirement_income.not_applied).
  pensions <-
    interior "L4" "pensions" $
      roundE (importForm us1040L5b)
  businessIncome <-
    interior "L6a" "business_income" $
      roundE (importForm usSchedule1L3)
  rentalIncome <-
    interior "L7" "rental_income" $
      roundE (importForm usSchedule1L5)
  -- The other federal Schedule 1 income lines: unemployment compensation
  -- (public input, Schedule 1 line 7, Form 1 line 8a), and alimony, Form
  -- 4797, farm and lines 8a-8s, which reach graph MA only through raw inputs.
  -- They are entered as reported; the raw-only lines disable No Tax Status
  -- below.
  otherScheduleOneLines <-
    interior "L5to8_other" "other_schedule_1_lines" $
      roundE (importForm usSchedule1L10 .-. importForm usSchedule1L1 .-. importForm usSchedule1L3 .-. importForm usSchedule1L5 .-. importForm usSchedule1L8z)
  -- Line 9: Schedule X, not less than 0. Federal Schedule 1 line 8z is an
  -- aggregate that can hold amounts Massachusetts does not tax (a net
  -- operating loss is never entered on Schedule X), so the Massachusetts-
  -- taxable part is a required state fact when line 8z is nonzero.
  taxableOther <- stateFact DollarsUnit "L9TaxableOther" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False maSource
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income (federal Schedule 1 line 8z) requires the part Massachusetts taxes as 5.0% income on Form 1 line 9 (Schedule X lines 1-4), which the federal aggregate does not identify: Massachusetts does not tax Social Security, and a net operating loss or other negative amount is never entered on Schedule X. 0 is valid when none of it is Massachusetts-taxable; it cannot exceed a positive schedule_1_income.")
  otherIncomeRounded <-
    interior "Schedule1IncomeRounded" "schedule_1_income_rounded" $
      roundE (importForm usSchedule1L8z)
  _ <-
    interior "Schedule1IncomePositive" "schedule_1_income_positive" $
      ifPos otherIncomeRounded otherIncomeRounded (dollars 0)
  -- Schedule X line 2: IRA/Keogh distributions (instructions, Schedule X,
  -- 2024 p.19, 2025 p.20), taken at the federal taxable amount
  -- (taxable_ira_distributions), a disclosed approximation. The other
  -- Schedule X lines come from taxable_other_income, whose bound against
  -- schedule_1_income does not count the IRA amount.
  scheduleXOther <-
    interior "SchX_Other" "schedule_x_other" $
      roundE taxableOther
  scheduleXIra <-
    interior "SchX_L2" "schedule_x_ira_distributions" $
      roundE (importForm us1040L4b)
  l9 <-
    interior "L9" "other_income" $
      scheduleXOther .+. scheduleXIra
  requireThat (Require "ma_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "SchX_Other") (IntegerLine "Schedule1IncomePositive")] "state_facts.MA.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  l10 <-
    keyOutput "L10" "ma_total_income" "Total Massachusetts 5% income" $
      sumOf [wages, pensions, businessIncome, rentalIncome, otherScheduleOneLines, l9]

  -- Line 11: Social Security, Medicare and self-employment tax paid, not more
  -- than \$2,000 per person (instructions line 11; c.62 3.B(a)(3)-(4)), in
  -- whole dollars. The statute names FICA and RRTA; the DOR instruction
  -- includes self-employment tax "as reported on your U.S. Form 1040", which
  -- this follows. w2_income is a household aggregate, so a joint return
  -- without the per-spouse split takes the one-earner reading (11a =
  -- min(\$2,000, paid), 11b = 0), a reported convention
  -- (ma.form_1.line_11.one_earner): where both spouses paid, the deduction
  -- can be understated.
  -- Line 11 is estimated from federal wages (box 1), as before state_wages.
  let positiveWages = greaterOf (importForm us1040L1z) (dollars 0)
      socialSecurityWages = smallerOf positiveWages (lit (maSocialSecurityWageBase y))
  ficaPaid <-
    interior "L11_fica" "fica_paid" $
      dollars 1 .*. ((socialSecurityWages .*. rate (maSocialSecurityTaxRate y * 10000) .+. positiveWages .*. rate (maMedicareTaxRate y * 10000)) ./. dollars 10000)
  let capped amount = smallerOf (roundE amount) (lit (maContributionCap y))
  oneEarner <-
    interior "L11_one_earner" "contribution_deduction_one_earner" $
      capped (ficaPaid .+. importForm usScheduleSeL10)
  -- With self-employment income and covered wages given per spouse (Form 1
  -- lines 11a and 11b), each spouse's line is their own Social Security
  -- (6.2% of their covered wages, W-2 box 3 plus box 7, up to the wage
  -- base), their own Medicare and their own self-employment tax, each capped
  -- at \$2,000. No input carries W-2 box 5, so Medicare is taken as 1.45% of
  -- the same covered wages: exact when box 5 equals box 3 plus box 7, and a
  -- spouse over the wage base is capped by Social Security alone. Reported
  -- (ma.form_1.line_11.covered_wages_as_medicare_wages) where more Medicare
  -- could still raise a line: wages on the return (w2_income, or either
  -- spouse's covered wages) and a line under the cap.
  let ownContributions covered seTax =
        let positiveCovered = greaterOf covered (dollars 0)
            socialSecurityCovered = smallerOf positiveCovered (lit (maSocialSecurityWageBase y))
         in dollars 1 .*. ((socialSecurityCovered .*. rate (maSocialSecurityTaxRate y * 10000) .+. positiveCovered .*. rate (maMedicareTaxRate y * 10000)) ./. dollars 10000) .+. seTax
  filerLine <-
    interior "L11a" "contribution_deduction_filer" $
      capped (ownContributions (importForm usScheduleSeL5) (importForm usScheduleSeL10))
  spouseLine <-
    interior "L11b" "contribution_deduction_spouse" $
      capped (ownContributions (importForm usScheduleSeBL5) (importForm usScheduleSeBL10))
  split <- factFor BoolUnit "SelfEmploymentSplit" "self_employment_split" "se-split" [MarriedJoint] [Python, Raw] "1 when self-employment income and covered wages are given per spouse"
  l11 <-
    interior "L11" "contribution_deduction" $
      ifTrue split (filerLine .+. spouseLine) oneEarner
  let underCap amount = ifPos (lit (maContributionCap y) .-. amount) (dollars 1) (dollars 0)
  _ <-
    interior "ReportCoveredWagesAsMedicare" "report_covered_wages_as_medicare_wages" $
      ifTrue split (ifPos (positiveWages .+. max0 (importForm usScheduleSeL5) .+. max0 (importForm usScheduleSeBL5)) (ifPos (underCap filerLine .+. underCap spouseLine) (dollars 1) (dollars 0)) (dollars 0)) (dollars 0)
  reportedWhenLine "ma.form_1.line_11.covered_wages_as_medicare_wages" "" "ReportCoveredWagesAsMedicare" False "Massachusetts Form 1 lines 11a and 11b are figured for each spouse from their own covered wages (filer_social_security_wages and spouse_social_security_wages, W-2 box 3 plus box 7) and their own self-employment tax, each line capped at $2,000. No input carries W-2 box 5 (Medicare wages), so Medicare withholding is taken as 1.45% of the same covered wages. Where a spouse's box 5 is larger, for example in employment not covered by Social Security, that spouse's line, and so the deduction, can be understated and Massachusetts tax overstated."

  -- Line 14: rental deduction, half the rent paid for a Massachusetts
  -- principal residence (line 14a), not more than \$4,000, or \$2,000
  -- married filing separately (instructions, Line 14, 2024 and 2025).
  rentPaid <- stateFact DollarsUnit "L14a" "rent_paid" rentPaidDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False maSource
  declare (NonnegativePublicAmount "rent_paid")
  l14 <-
    interior "L14" "rental_deduction" $
      smallerOf
        (wholeDollarsAt 1 2 (roundE rentPaid))
        (byStatusE (byStatus (dollars 4000) (dollars 4000) (dollars 2000) (dollars 4000) (dollars 4000)))

  -- Schedule Y line 9c: charitable contributions, allowed without itemizing
  -- (instructions, Schedule Y line 9c). It is in line 15 (Schedule Y line
  -- 19) but not in line 2 of the line 27 worksheet (Schedule Y lines 2-9b
  -- and 10), so it lowers the tax but not Massachusetts AGI.
  charity <- stateFact DollarsUnit "SchY_L9c" "charitable_deduction" charitableDeductionDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False maSource
  declare (NonnegativePublicAmount "charitable_deduction")
  schY9c <-
    interior "SchY_L9c_Rounded" "charitable_deduction_rounded" $
      roundE charity

  -- Other deductions on lines 12-15, accepted as a raw total.
  otherDeductions <- rawFact DollarsUnit "L16" "ma_deductions" "Massachusetts deductions on lines 12-15 other than the line 14 rental deduction and the Schedule Y line 9c charitable deduction"
  deductions <-
    interior "L16_total" "total_deductions" $
      sumOf [l11, l14, schY9c, otherDeductions]

  -- Line 17: 5.0% Income After Deductions
  l17 <-
    keyOutput "L17" "ma_income_after_deductions" "5.0% income after deductions" $
      l10 `subtractNotBelowZero` deductions

  -- Line 2: exemptions (instructions lines 2a-2f).
  l2a <-
    interior "L2a" "personal_exemption" $
      byStatusE (fmap lit (maPersonalExemption y))

  -- Line 2b: \$1,000 for each dependent claimed on the U.S. return.
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Number of dependents claimed on the U.S. return (line 2b box)"
  let dependentCount = max0 (roundE (asDollars dependents))
  l2b <-
    interior "L2b" "dependent_exemptions" $
      lit (maDependentExemption y) .*. (dependentCount ./. dollars 1)

  -- Line 2c: \$700 for the filer age 65 or over before the year's end, and
  -- \$700 for a spouse who was, on a joint return only.
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer age 65 or over before the end of the year"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Spouse age 65 or over before the end of the year (counted on a joint return only)"
  let age65Amount = lit (maAge65Exemption y)
      filerAge = ifTrue filer65 age65Amount (dollars 0)
      spouseAge = byStatusE (byStatus (dollars 0) (ifTrue spouse65 age65Amount (dollars 0)) (dollars 0) (dollars 0) (dollars 0))
  l2c <-
    interior "L2c" "age_65_exemption" $
      filerAge .+. spouseAge

  -- Line 2d: Blindness exemption (no public input; raw only)
  l2d <- rawFact DollarsUnit "L2d" "blindness_exemption" "Blindness exemption"

  -- Line 2e: medical/dental expenses, "only if you itemized these expenses on
  -- your U.S. Form 1040, Schedule A": U.S. Schedule A line 4.
  l2e <-
    interior "L2e" "medical_exemption" $
      ifPos (importForm us1040UsesItemized) (importForm usScheduleAL4) (dollars 0)

  -- Line 2f: Adoption agency fee exemption (raw only)
  l2f <- rawFact DollarsUnit "L2f" "adoption_exemption" "Adoption agency fee exemption"

  -- Line 18: Total exemptions
  l18 <-
    interior "L18" "total_exemptions" $
      sumOf [l2a, l2b, l2c, l2d, l2e, l2f]

  -- Line 19: 5.0% Income After Exemptions (taxable income for base rate)
  l19 <-
    keyOutput "L19" "ma_taxable_income" "Massachusetts taxable income (5.0% income after exemptions)" $
      l17 `subtractNotBelowZero` l18

  -- Schedules B and D (tenforty-b72.6). Part 1 is interest and dividends; short-
  -- term gains are 8.5% income. A net short-term loss offsets interest and
  -- dividends first, then long-term gains; a net long-term loss offsets short-
  -- term gains first, then interest and dividends. Together the two offset at
  -- most \$2,000 of interest and dividends (Schedule B lines 20-32; c.62 2(c)).
  -- Capital losses never offset 5% income; unused losses carry forward, which
  -- this does not model (no carryover input).
  -- Schedule B line 1 is Form 1040 lines 2a and 2b; line 6a excludes
  -- interest on U.S. and Massachusetts obligations. What remains of line 2a
  -- is the part from other states' obligations, a required state fact when
  -- line 2a is nonzero (the federal amount does not identify it).
  exemptInterest <-
    interior "SchB_TaxExemptInterestRounded" "tax_exempt_interest_rounded" $
      roundE (importForm us1040L2a)
  taxableExempt <- stateFact DollarsUnit "SchB_TaxableExempt" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False maSource
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Massachusetts taxes (other states' obligations), which the federal amount does not identify.")
  taxableExemptRounded <-
    interior "SchB_TaxableExemptRounded" "taxable_exempt_interest_rounded" $
      roundE taxableExempt
  requireThat (Require "ma_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "SchB_TaxableExemptRounded") (IntegerLine "SchB_TaxExemptInterestRounded")] "state_facts.MA.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  interestDividends <-
    interior "SchB_L9" "interest_dividends" $
      greaterOf
        (roundE (importForm us1040L2b) .+. roundE (importForm us1040L3b) .+. smallerOf taxableExemptRounded exemptInterest)
        (dollars 0)
  netShortTerm <- interior "SchB_ShortTerm" "net_short_term" $ roundE (importForm usScheduleDL7)
  netLongTerm <- interior "SchD_LongTerm" "net_long_term" $ roundE (importForm usScheduleDL15)
  let shortTermGain = greaterOf netShortTerm (dollars 0)
      shortTermLoss = greaterOf (dollars 0 .-. netShortTerm) (dollars 0)
      longTermGain = greaterOf netLongTerm (dollars 0)
      longTermLoss = greaterOf (dollars 0 .-. netLongTerm) (dollars 0)
      lossOffsetCap = smallerOf interestDividends (lit (maCapitalLossInterestDividendCap y))
  shortTermLossAgainstInterest <-
    interior "SchB_L20" "short_term_loss_against_interest_dividends" $
      smallerOf shortTermLoss lossOffsetCap
  shortTermLossAgainstLongTerm <-
    interior "SchB_L22" "short_term_loss_against_long_term" $
      smallerOf (shortTermLoss .-. shortTermLossAgainstInterest) longTermGain
  longTermLossAgainstShortTerm <-
    interior "SchB_L25" "long_term_loss_against_short_term" $
      smallerOf longTermLoss shortTermGain
  longTermLossAgainstInterest <-
    interior "SchB_L32" "long_term_loss_against_interest_dividends" $
      smallerOf
        (longTermLoss .-. longTermLossAgainstShortTerm)
        (lossOffsetCap .-. shortTermLossAgainstInterest)
  interestDividendsAfterLosses <-
    interior "SchB_InterestDividendsAfterLosses" "interest_dividends_after_losses" $
      interestDividends .-. shortTermLossAgainstInterest .-. longTermLossAgainstInterest
  schB35 <-
    interior "SchB_L35" "schedule_b_income" $
      interestDividendsAfterLosses .+. (shortTermGain .-. longTermLossAgainstShortTerm)
  -- Schedule D line 19: long-term gain after short-term losses, before
  -- excess exemptions; a net loss is not less than zero.
  schD19 <-
    interior "SchD_L19" "schedule_d_before_exemptions" $
      longTermGain .-. shortTermLossAgainstLongTerm

  -- Excess exemptions (Form 1 line 18 over line 17) reduce Schedule B line 36
  -- first, then Schedule D line 20. Married filing separately gets none.
  excessExemptions <-
    interior "ExcessExemptions" "excess_exemptions" $
      let excess = l18 `subtractNotBelowZero` l17
       in byStatusE (byStatus excess excess (dollars 0) excess excess)
  schB36 <-
    interior "SchB_L36" "schedule_b_excess_exemptions" $
      smallerOf excessExemptions schB35
  schB37 <-
    interior "SchB_L37" "schedule_b_taxable" $
      schB35 .-. schB36

  -- Line 20: Schedule B line 38, interest and dividends taxed at 5.0%
  l20 <-
    interior "L20" "interest_dividend_income" $
      smallerOf schB37 interestDividendsAfterLosses

  -- Line 21: Total taxable 5.0% income, a whole-dollar entry
  l21 <-
    interior "L21" "combined_income" $
      roundE (l19 .+. l20)

  -- Line 22: tax on 5.0% income, from the tax table up to \$24,000
  l22 <-
    keyOutput "L22" "ma_base_tax" "5.0% tax" $
      tax5 (maBaseRate y) l21

  -- Line 23a: Schedule B line 39, short-term gains taxed at 8.5%
  l23a <-
    interior "L23a" "short_term_gains" $
      schB37 .-. l20

  l23a_tax <-
    interior "L23a_tax" "short_term_gains_tax" $
      wholeAt (maShortTermRate y) l23a

  -- Line 23b: Long-term collectibles gains (taxed at 12%)
  l23b <- rawFact DollarsUnit "L23b" "collectibles_gains" "12% income from long-term collectibles"

  l23b_tax <-
    interior "L23b_tax" "collectibles_tax" $
      wholeAt (maCollectiblesRate y) l23b

  -- Line 24: Schedule D line 22 = line 21 (after line 20 excess exemptions)
  -- x 5.0%, in whole dollars.
  schD20 <-
    interior "SchD_L20" "schedule_d_excess_exemptions" $
      smallerOf (excessExemptions .-. schB36) schD19
  l24 <-
    interior "L24" "long_term_gains" $
      schD19 .-. schD20

  l24_tax <-
    interior "L24_tax" "long_term_gains_tax" $
      wholeAt (maBaseRate y) l24

  -- Line 25-26: Other taxes and recaptures
  l25 <- rawFact DollarsUnit "L25" "credit_recapture" "Credit recapture amount"
  l26 <- rawFact DollarsUnit "L26" "installment_sale_tax" "Additional tax on installment sales"

  -- Line 27 Massachusetts AGI worksheet (2024 instructions PDF pp.12-13, 2025
  -- PDF pp.13-14): line 1 is line 10 plus any abandoned-building renovation
  -- addback, not less than 0; line 2 is Schedule Y lines 2-9b and 10 (not the
  -- ordinary line 16 total); line 3 = line 1 - line 2, not less than 0; line 5
  -- is Schedule B line 35; line 6 is Schedule D line 19, not less than 0;
  -- line 7 adds lines 3-6.
  abandonedBuildingAddback <- rawFact DollarsUnit "NTS_Addback" "abandoned_building_addback" "Abandoned building renovation deduction addback"
  ntsScheduleY <- rawFact DollarsUnit "NTS_ScheduleY" "eligible_schedule_y" "MA-only Schedule Y lines 2 through 9b and 10"
  ntsFivePercentIncome <-
    interior "NTS_FivePercentIncome" "nts_five_percent_income" $
      greaterOf (l10 .+. roundE abandonedBuildingAddback) (dollars 0) `subtractNotBelowZero` roundE ntsScheduleY
  ntsMassachusettsAgi <-
    keyOutput "L27_ws7" "massachusetts_agi" "Massachusetts AGI (line 27 worksheet line 7)" $
      ntsFivePercentIncome .+. schB35 .+. schD19
  -- Facts the worksheet cannot place exactly disable No Tax Status, so a
  -- return outside the modelled domain is never granted it. Modelled: the
  -- public natural income lines (wages, interest, tax-exempt interest with
  -- its taxable part, ordinary and qualified
  -- dividends, Schedule C business income with its computed SE deduction,
  -- Schedule E rental income, Schedule 1 line 8z other income, Schedule D
  -- lines 1a and 8a, and the retirement lines: pensions, gross and taxable,
  -- which reach line 4 at the taxable amount, and IRA distributions, which
  -- reach line 9 through Schedule X line 2 the same way; Social Security,
  -- which Massachusetts excludes; and Schedule 1 line 7 unemployment, which
  -- reaches line 8a through the other Schedule 1 lines). Everything else
  -- counted in the federal non-wage magnitude (other Schedule D lines and
  -- carryovers, which differ from the Massachusetts carryover, Form 4797,
  -- federal adjustments) and the raw 12% collectibles bucket disable it. Each
  -- fact enters by absolute value, so signed amounts cannot
  -- cancel; business profit on the Schedules SE that differs from Schedule 1 line
  -- 3 also disables it. Amounts under half a dollar enter a whole-dollar form
  -- as zero, which also absorbs floating residue in the subtraction.
  let magnitude amount = greaterOf amount (dollars 0 .-. amount)
      modelledMagnitude =
        sumOf $
          fmap
            (magnitude . importForm)
            [ us1040L2a,
              us1040L2b,
              us1040L3a,
              us1040L3b,
              usSchedule1L3,
              usSchedule1L5,
              usSchedule1L8z,
              usScheduleSeL11,
              usScheduleSeBL11,
              usScheduleDL1a,
              usScheduleDL8a,
              us1040L4a,
              us1040L4b,
              us1040L5a,
              us1040L5b,
              us1040L6a,
              usSchedule1L7
            ]
  ntsUnmodelledFacts <-
    interior "NTS_UnmodelledFacts" "nts_unmodelled_facts" $
      (importForm us1040NonWageIncomeMagnitude .-. modelledMagnitude)
        .+. magnitude (importForm usScheduleSeL3 .+. importForm usScheduleSeBL3 .-. importForm usSchedule1L3)
        .+. magnitude l23b
  -- Thresholds (instructions line 27): Single \$8,000; joint \$16,400 and
  -- head of household \$14,400, each plus \$1,000 per dependent. Married
  -- filing separately does not qualify. Massachusetts has no qualifying
  -- surviving spouse status; the natural API refuses it, and raw graphs get
  -- no qualification.
  let dependentIncrement = dollars 1000 .*. (dependentCount ./. dollars 1)
  ntsThreshold <-
    interior "NTS_Threshold" "nts_threshold" $
      byStatusE (byStatus (dollars 8000) (dollars 16400 .+. dependentIncrement) (dollars 0) (dollars 14400 .+. dependentIncrement) (dollars 0))
  ntsEligibleStatus <-
    interior "NTS_EligibleStatus" "nts_eligible_status" $
      byStatusE (byStatus (dollars 1) (dollars 1) (dollars 0) (dollars 1) (dollars 0))
  noTaxStatus <-
    keyOutput "L27" "no_tax_status" "No Tax Status qualification (1 qualifies, 0 does not)" $
      ifPos (ntsUnmodelledFacts .-. dollars 0.5) (dollars 0) $
        ifPos ntsEligibleStatus (ifGte ntsThreshold ntsMassachusettsAgi (dollars 1) (dollars 0)) (dollars 0)

  -- Line 28a: Total income tax (before surtax)
  l28a <-
    interior "L28a" "income_tax_before_surtax" $
      ifPos noTaxStatus (l25 .+. l26) (sumOf [l22, l23a_tax, l23b_tax, l24_tax, l25, l26])

  -- Line 28b: Schedule 4% Surtax. Lines 1-4: Form 1 line 19 + Schedule B
  -- line 37 + Schedule D line 21 (line 21 already holds line 20, the rest of
  -- line 37 is line 23a and 23b). The threshold does not vary by filing
  -- status (c.62 4(d)).
  totalTaxableForSurtax <-
    interior "total_taxable_for_surtax" "total_taxable_for_surtax" $
      sumOf [l21, l23a, l23b, l24]

  surtaxableIncome <-
    interior "surtaxable_income" "surtaxable_income" $
      totalTaxableForSurtax `subtractNotBelowZero` lit (maSurtaxThreshold y)

  l28b <-
    keyOutput "L28b" "ma_surtax" "4% surtax" $
      ifPos noTaxStatus (dollars 0) (wholeAt (maSurtaxRate y) surtaxableIncome)

  -- Line 28: Total tax (income tax + surtax)
  l28 <-
    keyOutput "L28" "ma_total_tax" "Total Massachusetts tax" $
      l28a .+. l28b

  -- Line 29: Limited Income Credit worksheet (instructions line 29, 2024
  -- and 2025). Single, joint and head of household only. Eligible when line 7
  -- of the line 27 worksheet is not more than \$14,000 (Single), \$25,200
  -- (HoH) or \$28,700 (joint), the last two plus \$1,750 per dependent.
  -- Worksheet: line 2 is the No Tax Status threshold; line 3 is line 1 less
  -- line 2; line 4 is line 28 less lines 25 and 26; line 5 is 10% of line 3;
  -- the credit is line 4 less line 5, or 0 if line 4 is smaller. A return
  -- whose worksheet line 7 is not computed exactly (unmodelled facts) gets no
  -- credit, as it gets no No Tax Status.
  let licIncrement = dollars 1750 .*. (dependentCount ./. dollars 1)
  licLimit <-
    interior "L29_Limit" "limited_income_credit_limit" $
      byStatusE (byStatus (dollars 14000) (dollars 28700 .+. licIncrement) (dollars 0) (dollars 25200 .+. licIncrement) (dollars 0))
  licLine3 <-
    interior "L29_ws3" "limited_income_credit_ws3" $
      ntsMassachusettsAgi .-. ntsThreshold
  licLine4 <-
    interior "L29_ws4" "limited_income_credit_ws4" $
      l28 .-. l25 .-. l26
  licLine5 <-
    interior "L29_ws5" "limited_income_credit_ws5" $
      wholeDollarsAt 1 10 licLine3
  l29 <-
    keyOutput "L29" "limited_income_credit" "Limited Income Credit" $
      ifPos noTaxStatus (dollars 0) $
        ifPos (ntsUnmodelledFacts .-. dollars 0.5) (dollars 0) $
          ifPos ntsEligibleStatus (ifGte licLimit ntsMassachusettsAgi (greaterOf (licLine4 .-. licLine5) (dollars 0)) (dollars 0)) (dollars 0)
  _ <-
    keyOutput "TaxAfterLimitedIncomeCredit" "tax_after_limited_income_credit" "Form 1 line 28 less line 29" $
      l28 .-. l29

  -- Credits (lines 29-32)
  l30 <- rawFact DollarsUnit "L30" "other_state_tax_credit" "Taxes due any other state"
  l31 <- rawFact DollarsUnit "L31" "other_credits" "Other credits"

  l32 <-
    interior "L32" "total_credits" $
      -- NTS skips 29-31, except recapture/installment tax requires line 31.
      ifPos noTaxStatus (ifPos (l25 .+. l26) l31 (dollars 0)) (sumOf [l29, l30, l31])

  -- Tax after credits
  taxAfterCredits <-
    interior "tax_after_credits" "tax_after_credits" $
      l28 `subtractNotBelowZero` l32

  -- Line 33-35: Additional amounts
  l33 <- rawFact DollarsUnit "L33" "voluntary_contributions" "Voluntary contributions"
  l34 <- rawFact DollarsUnit "L34" "use_tax" "Massachusetts use tax"
  l35 <- rawFact DollarsUnit "L35" "health_care_penalty" "Health care penalty"

  -- Line 36: Total amount due
  _ <-
    interior "L36" "total_amount_due" $
      sumOf [taxAfterCredits, l33, l34, l35]

  -- Payments (lines 37-39)
  l37 <- rawFact DollarsUnit "L37" "ma_withholding" "Massachusetts tax withheld"
  l38 <- rawFact DollarsUnit "L38" "estimated_payments" "Estimated tax payments"
  l39 <- rawFact DollarsUnit "L39" "refundable_credits" "Refundable credits"

  _l40 <-
    interior "L40" "total_payments" $
      sumOf [l37, l38, l39]

  declare (UnavailableStatus QualifyingWidow "ma_no_qualifying_surviving_spouse" "Massachusetts Form 1 has no qualifying surviving spouse status; file as Single or Head of Household by the Massachusetts rules.")

  publicOutput "state_adjusted_gross_income" "L27_ws7"
  publicOutput "state_taxable_income" "L19"
  publicOutput "state_total_tax" "TaxAfterLimitedIncomeCredit"
  outputs ["L4", "SchX_L2", "L9", "L10", "L17", "L22", "L27", "L28", "L28b", "L29"]
