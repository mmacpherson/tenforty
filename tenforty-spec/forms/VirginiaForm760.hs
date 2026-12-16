{-# LANGUAGE OverloadedStrings #-}

-- | Virginia Form 760, resident return, lines 1-18 (2024 and 2025).
--
-- Sources, by year: Form 760 Resident Individual Income Tax Instructions,
-- https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf
-- and .../2025-760-instructions.pdf (printed pages; same positions both
-- years), and Form 760 itself.
--
-- * Filing status (p. 8; tax.virginia.gov/filing-status): federal Single, Head
--   of Household and Qualifying Widow(er) file Virginia Filing Status 1.
-- * Rounding (p. 8): every amount entered is rounded to the nearest dollar,
--   50 cents up. Line 16 is "round to whole dollars" on the form.
-- * Exemptions (p. 8): Section A is $930 for you, your spouse on Filing Status
--   2 only (form label "Spouse if Filing Status 2"), and each dependent;
--   Section B is $800 per 65-or-over or blind box. 65 or over means 65 on or
--   before January 1 of the following year, the same people as the federal
--   65-or-older test.
-- * Age deduction (pp. 9-10, worksheet p. 10): born on or before January 1,
--   1939, $12,000 each; born January 2, 1939 through January 1, 1960 (2024)
--   or 1961 (2025), $12,000 per income-based claimant, reduced $1 per $1 of
--   AFAGI over $50,000 (Single) or the married couple's joint AFAGI over
--   $75,000. AFAGI is FAGI with conformity adjustments, less taxable Social
--   Security and Tier 1 benefits; tenforty's inputs carry neither.
-- * Deductions (p. 11): itemize on Virginia exactly when the federal return
--   itemized (Virginia Schedule A line 19); otherwise the standard deduction.
-- * Line 9 threshold (pp. 3, 11): below $11,950 (Filing Status 1 and 3) or
--   $23,900 (Filing Status 2) the tax on lines 16 and 18 is $0.
-- * Line 16 (p. 13): the tax table or the rate schedule (p. 35), at the
--   filer's option; this computes the rate schedule.
-- * Line 17, Spouse Tax Adjustment (pp. 12-13): Filing Status 2 only, from the
--   STA Worksheet using the spouse's VAGI, at most $259.
module VirginiaForm760
  ( VirginiaYear (..),
    virginiaForm760,
  )
where

import Data.Text (Text)
import FormRefs
import TenForty

data VirginiaYear = VirginiaYear
  { vyYear :: Int,
    vyBrackets :: Table,
    vyStandardDeduction :: ByStatus (Amount Dollars),
    vyPersonalExemption :: Amount Dollars,
    vyAgeOrBlindExemption :: Amount Dollars,
    vyInstructions :: Text
  }

virginiaForm760 :: VirginiaYear -> Either FormError Form
virginiaForm760 year = form "va_760" (vyYear year) $ do
  let table = vyBrackets year
      tableName = tableId table
      scheduleTax income = roundE (bracketTax tableName income)
      source = vyInstructions year
      jointOnly value = byStatusE (byStatus (dollars 0) value (dollars 0) (dollars 0) (dollars 0))
      count flag = ifTrue flag (dollars 1) (dollars 0)
  defineTable table
  reportedConvention "va.itemized_deductions.federal_optimum" "standard_or_itemized" "Auto" "Auto chooses the federal deduction using federal amounts, then applies that election to Virginia, which must follow it. It does not optimize combined federal and Virginia tax. Compare explicit Standard and Itemized elections with the prepared Virginia Schedule A amount when choosing a joint federal/state election."

  l1 <- keyOutput "L1" "federal_agi" "Federal adjusted gross income" (roundE (importForm us1040L11))
  l2 <- roundE <$> rawFact DollarsUnit "L2" "additions" "Additions from Schedule ADJ line 3"
  l3 <- interior "L3" "fagi_plus_additions" (l1 .+. l2)

  -- Line 4: age deduction. Married filing separately is refused below, because
  -- its income test uses both spouses' AFAGI.
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "You 65 or over box: age 65 on or before January 1 of the following year"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Spouse 65 or over box (Filing Status 2)"
  filerBorn1939 <- stateFact BoolUnit "FilerBornBefore1939" "filer_born_on_or_before_january_1_1939" filerBornDescription [(status, SilentBaseline False source uncommonBorn1939) | status <- [Single, MarriedJoint, HeadOfHousehold, QualifyingWidow]] False source
  spouseBorn1939 <- stateFact BoolUnit "SpouseBornBefore1939" "spouse_born_on_or_before_january_1_1939" spouseBornDescription [(MarriedJoint, SilentBaseline False source uncommonBorn1939)] False source
  let spouseAge = jointOnly (count spouse65)
      spouseFlat = jointOnly (count spouseBorn1939)
      flatClaimants = count filerBorn1939 .+. spouseFlat
      incomeClaimants = (count filer65 .-. count filerBorn1939) .+. (spouseAge .-. spouseFlat)
      incomeLimit = byStatusE (byStatus (dollars 50000) (dollars 75000) (dollars 75000) (dollars 50000) (dollars 50000))
      incomeBased = max0 ((incomeClaimants .*. rate 12000) .-. (l1 `excessOf` incomeLimit))
  l4 <- interior "L4" "age_deduction" ((flatClaimants .*. rate 12000) .+. incomeBased)
  l5 <- roundE <$> rawFact DollarsUnit "L5" "social_security" "Taxable Social Security and Tier 1 Railroad Retirement benefits"
  l6 <- roundE <$> rawFact DollarsUnit "L6" "state_tax_refund" "State income tax refund or overpayment credit"
  l7 <- roundE <$> rawFact DollarsUnit "L7" "subtractions" "Subtractions from Schedule ADJ line 7"
  l8 <- interior "L8" "total_subtractions" (sumOf [l4, l5, l6, l7])
  l9 <- keyOutput "L9" "va_agi" "Virginia adjusted gross income" (l3 .-. l8)

  -- Lines 10-11: Virginia follows the federal election, even where the
  -- other deduction would be larger.
  itemized <- roundE <$> stateFact DollarsUnit "L10_prepared" "itemized_deductions" "Prepared Virginia Schedule A line 19" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False source
  let federalItemized = importForm us1040UsesItemized
  l10 <- interior "L10" "itemized_deductions" (ifPos federalItemized itemized (dollars 0))
  l11 <- interior "L11" "standard_deduction" (ifPos federalItemized (dollars 0) (byStatusE (fmap lit (vyStandardDeduction year))))

  -- Line 12: Section A plus Section B. dependent_exemptions is the legacy
  -- Section A total including the personal base; the greater is taken.
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Dependents claimed on the federal return (Section A Dependents box)"
  sectionATotal <- roundE <$> factFor DollarsUnit "L12A_total" "section_a_total" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total Section A dollars including you and, on Filing Status 2, your spouse"
  let sectionABoxes = sumOf [dollars 1, jointOnly (dollars 1), max0 (asDollars dependents)]
      personal = lit (vyPersonalExemption year)
      ageOrBlind = lit (vyAgeOrBlindExemption year)
  mandatory <- interior "MandatoryExemptions" "mandatory_exemptions" (sectionABoxes .*. (personal ./. dollars 1))
  sectionA <- interior "L12A" "section_a" (greaterOf mandatory sectionATotal)
  sectionB <- interior "L12B" "section_b" ((count filer65 .+. spouseAge) .*. (ageOrBlind ./. dollars 1))
  l12 <- interior "L12" "exemptions" (sectionA .+. sectionB)
  l13 <- roundE <$> rawFact DollarsUnit "L13" "adj_deductions" "Deductions from Schedule ADJ line 9"
  l14 <- interior "L14" "total_deductions" (sumOf [l10, l11, l12, l13])
  l15 <- keyOutput "L15" "va_taxable_income" "Virginia taxable income (not below zero)" (l9 `subtractNotBelowZero` l14)

  filingThreshold <- interior "FilingThreshold" "filing_threshold" (byStatusE (byStatus (dollars 11950) (dollars 23900) (dollars 11950) (dollars 11950) (dollars 11950)))
  l16 <- keyOutput "L16" "va_tax" "Tax from the rate schedule, whole dollars" (ifGte l9 filingThreshold (scheduleTax l15) (dollars 0))

  -- Line 17: Spouse Tax Adjustment Worksheet, Filing Status 2.
  spouseVagi <- stateFact DollarsUnit "SpouseVAGI" "spouse_virginia_adjusted_gross_income" spouseVagiDescription [(MarriedJoint, Required)] True source
  let filerVagi = l9 .-. spouseVagi
      filerSeparate = filerVagi .-. (personal .+. count filer65 .*. (ageOrBlind ./. dollars 1))
      spouseSeparate = spouseVagi .-. (personal .+. count spouse65 .*. (ageOrBlind ./. dollars 1))
      smaller = minE filerSeparate spouseSeparate
      half = l15 .*. rate (1 / 2)
      remainder = l15 `subtractNotBelowZero` smaller
      separateTax = scheduleTax (minE smaller half) .+. scheduleTax (maxE remainder half)
      computedAdjustment = minE (dollars 259) (l16 `subtractNotBelowZero` separateTax)
      maximumAdjustment = ifPos (smaller .-. dollars 17000) (ifPos (l15 .-. dollars 34000) (dollars 259) computedAdjustment) computedAdjustment
      adjustment = ifPos filerSeparate (ifPos spouseSeparate (ifPos (l15 .-. dollars 3000) maximumAdjustment (dollars 0)) (dollars 0)) (dollars 0)
  l17 <- interior "L17" "spouse_tax_adjustment" (jointOnly adjustment)
  l18 <- keyOutput "L18" "net_tax" "Net amount of tax" (l16 .-. l17)

  _ <- keyOutput "L15BracketRate" "va_bracket_rate" "Rate-schedule bracket at taxable income" (dollars 1 .*. bracketRateAt table l15)

  requireThat (Require "va_mfs_age_deduction" [MarriedSeparate] [] [] [Equal (IntegerLine "Filer65") (IntegerLiteral 0), Equal (IntegerLine "Spouse65") (IntegerLiteral 0)] "Virginia married filing separately with a 65-or-older box is unsupported: the age deduction tests the joint AFAGI of both spouses, and the spouse's income is not an input.")
  requireThat (Require "va_filer_born_1939_is_65" [Single, MarriedJoint, HeadOfHousehold, QualifyingWidow] [] ["FilerBornBefore1939"] [Equal (IntegerLine "Filer65") (IntegerLiteral 1)] "state_facts.VA.filer_born_on_or_before_january_1_1939=True requires filer_65_or_older=True.")
  requireThat (Require "va_spouse_born_1939_is_65" [MarriedJoint] [] ["SpouseBornBefore1939"] [Equal (IntegerLine "Spouse65") (IntegerLiteral 1)] "state_facts.VA.spouse_born_on_or_before_january_1_1939=True requires spouse_65_or_older=True.")
  declare (NonnegativePublicAmount "itemized_deductions")
  declare (RequiredWhen "itemized_deductions" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] True "Nonzero federal itemized expenses require the prepared Virginia Schedule A line 19 amount.")
  planningNeedsOwner "va_perturbation_ownership" [MarriedJoint] ["wages", "taxable-interest", "ordinary-dividends", "qualified-dividends", "short-term-gain", "long-term-gain", "business-income", "rental-income", "other-schedule-1-income"] "VA MFJ state/total-tax income derivatives and solves need to know which spouse owns the hypothetical change, because the Spouse Tax Adjustment depends on the spouse's VAGI, which is a fixed fact. Explicit federal-only outputs are supported."
  publicOutput "state_adjusted_gross_income" "L9"
  publicOutput "state_taxable_income" "L15"
  publicOutput "state_total_tax" "L18"
  publicOutput "state_tax_bracket" "L15BracketRate"
  outputs ["L1", "L4", "L9", "L12", "L15", "L16", "L17", "L18"]
  where
    filerBornDescription = "True when the filer was born on or before January 1, 1939: the Virginia age deduction is then $12,000 with no income test (Form 760 instructions, Line 4). Requires filer_65_or_older=True. Absent means born later: the income-based age deduction applies to a filer 65 or older."
    spouseBornDescription = "True when the spouse on a Filing Status 2 return was born on or before January 1, 1939: the spouse's age deduction is then $12,000 with no income test. Requires spouse_65_or_older=True. Absent means born later."
    uncommonBorn1939 = "Filers 86 or older are an uncommon special circumstance the caller knows; the difference arises only above the income-based phase-out start."
    spouseVagiDescription = "The spouse's Virginia adjusted gross income on a Filing Status 2 (joint) return: the amount entered in the Line 17 box, column 2 of the Spouse Tax Adjustment Worksheet line 1 (separate VAGI worksheet line 19). It includes the spouse's share of income, additions and subtractions, including the spouse's age deduction. The filer's VAGI is line 9 less this amount. Finite signed whole dollars; explicit 0 (a one-earner couple) is supplied, None is missing and refused. The Spouse Tax Adjustment is computed from it, at most $259."
