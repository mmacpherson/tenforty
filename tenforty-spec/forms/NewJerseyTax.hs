{-# LANGUAGE OverloadedStrings #-}

-- | Form NJ-1040 (resident return), the same lines in 2024 and 2025.
--
-- Sources: the NJ-1040 form and instruction booklet for each year,
-- https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/<year>/1040.pdf
-- and 1040i.pdf (citations below give the 2025 booklet's printed page; the
-- 2024 booklet prints the same text on the same or the previous page).
--
-- * Lines 15-27 (p. 7, "Reporting Losses"): income is reported by category.
--   Losses net only within a category, and a category with a net loss is no
--   entry, offsetting no other income. Line 19 is Schedule NJ-DOP line 4,
--   which nets every disposition with no short/long-term split (p. 12).
--   Federal above-the-line adjustments do not apply: line 29 is built from
--   the categories, not from federal AGI.
-- * Line 15 is W-2 box 16 (state_wages), else federal wages; line 16a adds
--   the other-state part of tax-exempt interest, the rest is line 16b; line
--   26 adds the NJ-taxable part of federal Schedule 1 other income.
-- * Lines 6-13 (pp. 6-7): $1,000 each for the filer and, on a joint return,
--   the spouse; $1,000 each for the filer and, on a joint return only, the
--   spouse 65 or older; $1,500 for each federal dependent (lines 10 and 11).
-- * Lines 28a-28c (pp. 20-21, Worksheet D p. 22; the same text in 2024 and
--   2025): a filer 62 or older on December 31 (the age-65 flag, else
--   state_facts.NJ.filer_62_or_older / spouse_62_or_older) with line 27 at most
--   $150,000 excludes pensions (line 28a, the lesser of line A and the chart's
--   line B) and, when lines 15, 18, 21 and 22 total $3,000 or less, the unused
--   rest of the maximum exclusion (line 28b, Worksheet D lines 1-9). On a joint
--   return with one spouse 62 or older only that spouse's income can be
--   excluded (state_facts.NJ.eligible_spouse_income), and a raw line 20a is
--   refused there (line A is that spouse's pension, which no input carries).
--   Line 27 above $100,000.00 is in the second band, above $125,000.00 the
--   third. The Special Exclusion and the blind/disabled route to line 28a
--   are not modeled.
-- * Line 29 (p. 20) and N.J.S.A. 54A:2-4: no tax at gross income of $10,000
--   or less (Single, MFS) or $20,000 or less (MFJ, HoH, QW).
-- * Line 43 (p. 31): below $100,000 of line 42 taxable income, the Tax Table
--   ($50 rows priced at the row midpoint, whole dollars); otherwise the Tax
--   Rate Schedules (p. 63): line 42 times the bracket rate, less the printed
--   subtraction. Entries are dollars and cents, and rounding to whole dollars
--   is optional (p. 4, "Rounding": "Instead of making dollars-and-cents
--   entries on your return, you can round and use whole dollar amounts"), so
--   lines keep cents. A rate-schedule product can run to seven decimal places;
--   line 43 is entered to the cent, half a cent up, the direction p. 4 gives
--   for whole dollars (tenforty-s48h.110).
module NewJerseyTax
  ( NewJerseyYear (..),
    newJersey1040,
  )
where

import Data.Text (Text)
import StateTaxTable
import TenForty

-- | A Tax Rate Schedule (p. 63) in exact integer arithmetic: line 42 in cents
-- times the bracket rate in hundred-thousandths (every NJ rate has at most five
-- decimals) is an integer, so dividing by 100,000 lands exactly on a
-- half-cent tie when there is one, and rounds half up to the cent; the printed
-- subtraction is whole cents. The result is in dollars.
exactScheduleTax :: Table -> Expr Dollars -> Expr Dollars
exactScheduleTax table income = dollars 1 .*. (taxCents ./. dollars 100)
  where
    incomeCents = roundE (income .*. rate 100)
    brackets = case table of
      TableBracket _ bracketTable -> bracketTableList bracketTable
      _ -> error "exactScheduleTax: a New Jersey rate schedule is a bracket table"
    -- (upper threshold, rate, subtraction): the subtraction is the rate times
    -- the bracket's lower bound less the tax at that bound.
    steps = go 0 0 brackets
    go _ _ [] = []
    go lower base (bracket : rest) =
      let bracketRateValue = unAmount (bracketRate bracket)
          subtraction = bracketRateValue * lower - base
          upper = bsSingle . fmap unAmount <$> bracketThreshold bracket
          nextBase = maybe base (\top -> base + bracketRateValue * (top - lower)) upper
       in (upper, bracketRateValue, subtraction) : maybe [] (\top -> go top nextBase rest) upper
    priced (_, bracketRateValue, subtraction) =
      roundE (dollars 1 .*. ((incomeCents .*. rate (bracketRateValue * 100000)) ./. dollars 100000)) .-. dollars (subtraction * 100)
    taxCents = foldr select (dollars 0) steps
    select step@(Just top, _, _) rest = ifPos (dollars top .-. income) (priced step) rest
    select step@(Nothing, _, _) _ = priced step

stateWagesDescription :: Text
stateWagesDescription =
  "Total New Jersey state wages from W-2 box 16, all W-2s added; nonnegative. When given it replaces w2_income (box 1) on NJ-1040 line 15, which the instructions take from box 16 (Line 15, NJ-1040 instructions p. 8 for 2024, p. 9 for 2025): New Jersey taxes employee contributions to retirement plans other than 401(k) plans, such as 403(b) and 457(b) plans, which box 1 leaves out, so box 16 can be higher than box 1. If your employer left a New Jersey-taxable Section 125 cafeteria plan amount out of box 16, add it here, as the instructions say. Absent, line 15 is w2_income and a return with wages reports nj.nj_1040.line_15.federal_wages."

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that New Jersey taxes: interest from obligations of other states and their political subdivisions (NJ-1040 instructions, Line 16a). It is added to NJ-1040 line 16a. The rest, interest from New Jersey and its subdivisions and from direct federal obligations, is New Jersey tax-exempt interest on line 16b, which is not income on line 27. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it; 0 is allowed. At most tax_exempt_interest."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that New Jersey taxes, nonnegative; 0 is allowed. Unemployment compensation from the state is not New Jersey income (NJ-1040 instructions, Exempt Income). Prizes and awards and other income go on NJ-1040 line 26; gambling winnings belong on line 24 and alimony on line 25. This graph adds the whole part to line 26: lines 15 to 26 enter line 27 alike, so every placement gives the same lines 27, 29 and 42 and the same tax. At most a positive schedule_1_income, and 0 when it is not positive. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say how New Jersey treats it."

propertyTaxDeductionDescription :: Text
propertyTaxDeductionDescription =
  "Prepared NJ-1040 line 41: the property tax deduction from Worksheet H, when it gives the greater benefit than the $50 property tax credit (instructions, lines 40a-41). Zero when the credit is taken or nothing is claimed. At most $15,000; at most $7,500 for spouses filing separate returns who maintained the same main home (Worksheet H line 2), a limit this graph does not check. Amounts above $15,000 are refused."

filer62Description :: Text
filer62Description =
  "True when the filer was 62 or older on the last day of the tax year (NJ-1040 instructions, Lines 28a and 28b; Worksheet D, Age Requirement: 62 or older). filer_65_or_older already establishes it; False contradicting that flag is refused. Required when filer_65_or_older is not set and the answer can change tax: the New Jersey tax (line 43) with the largest exclusion the missing facts could give (an absent 62 fact as 62 or older, an absent eligible_spouse_income as no cap) is below the tax as supplied (an absent 62 fact as under 62, an absent eligible_spouse_income as 0). Absent where not required, the filer is taken as under 62, which leaves tax unchanged; where lines 28a to 28c would differ, the result reports nj.nj_1040.line_29.retirement_facts_assumed, and a derivative or solve of a New Jersey figure other than tax requires the fact."

spouse62Description :: Text
spouse62Description =
  "Married/Joint: True when the spouse was 62 or older on the last day of the tax year (NJ-1040 instructions, Lines 28a and 28b). spouse_65_or_older already establishes it; False contradicting that flag is refused. Required when spouse_65_or_older is not set and the answer can change tax, on the same test as filer_62_or_older. Absent where not required, the spouse is taken as under 62, reported and required for planning as for filer_62_or_older."

eligibleSpouseIncomeDescription :: Text
eligibleSpouseIncomeDescription =
  "Married/Joint with exactly one spouse 62 or older: that spouse's own income included in NJ-1040 line 27, nonnegative. \"If you are filing jointly and only one spouse is 62 or older, only the income of that spouse can be excluded\" (instructions, Lines 28a and 28b; Worksheet D line 9), so line 28b cannot exceed it. How income from jointly held property splits between spouses is not stated in the booklet. Required on such a return when the cap can change tax: the New Jersey tax (line 43) with the largest exclusion the missing facts could give (an absent 62 fact as 62 or older, an absent eligible_spouse_income as no cap) is below the tax as supplied (an absent 62 fact as under 62, an absent eligible_spouse_income as 0). Absent where not required, it is taken as 0, reported and required for planning as for filer_62_or_older. Not read otherwise."

filer62NeededDescription :: Text
filer62NeededDescription =
  "The filer is not flagged 65 or older, and whether the filer is 62 or older can change New Jersey tax through the retirement exclusions (NJ-1040 lines 28a and 28b, Worksheet D): the New Jersey tax (line 43) with the largest exclusion the missing facts could give (an absent 62 fact as 62 or older, an absent eligible_spouse_income as no cap) is below the tax as supplied (an absent 62 fact as under 62, an absent eligible_spouse_income as 0)."

spouse62NeededDescription :: Text
spouse62NeededDescription =
  "On a joint return the spouse is not flagged 65 or older, and whether the spouse is 62 or older can change New Jersey tax through the retirement exclusions (NJ-1040 lines 28a and 28b, Worksheet D): the New Jersey tax (line 43) with the largest exclusion the missing facts could give (an absent 62 fact as 62 or older, an absent eligible_spouse_income as no cap) is below the tax as supplied (an absent 62 fact as under 62, an absent eligible_spouse_income as 0)."

eligibleSpouseIncomeNeededDescription :: Text
eligibleSpouseIncomeNeededDescription =
  "On a joint return exactly one spouse is 62 or older, and only that spouse's income can be excluded (NJ-1040 instructions, Lines 28a and 28b); the cap can change New Jersey tax: the New Jersey tax (line 43) with the largest exclusion the missing facts could give (an absent 62 fact as 62 or older, an absent eligible_spouse_income as no cap) is below the tax as supplied (an absent 62 fact as under 62, an absent eligible_spouse_income as 0)."

planningFactsDescription :: Text
planningFactsDescription =
  "A derivative or solve of a New Jersey figure other than tax (line 29 gross income, taxable income, the bracket) reads lines 28a to 28c, and whether a filer or spouse is 62 or older, or the eligible spouse's income on a joint return, changes them here, though not the tax (NJ-1040 lines 28a and 28b, Worksheet D)."

data NewJerseyYear = NewJerseyYear
  { njYear :: Int,
    njSingleTable :: Table,
    njJointTable :: Table,
    njRegularExemption :: Amount Dollars,
    njSeniorExemption :: Amount Dollars,
    njDependentExemption :: Amount Dollars,
    njSource :: Text
  }

newJersey1040 :: NewJerseyYear -> Either FormError Form
newJersey1040 year = form "nj_1040" (njYear year) $ do
  defineTable (njSingleTable year)
  defineTable (njJointTable year)

  federalWages <- fact DollarsUnit "L15" "wages" "wages" "Federal wages (W-2 box 1), NJ-1040 line 15 when state_wages is absent"
  stateWages <- stateFact DollarsUnit "L15StateWages" "state_wages" stateWagesDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (njSource year)
  declare (NonnegativePublicAmount "state_wages")
  stateWagesGiven <- rawFactWithPolicies BoolUnit "L15StateWagesGiven" "state_wages_given" [(status, ZeroIfAbsent) | status <- allFilingStatuses] "Set when state_facts.NJ.state_wages is supplied"
  declare (FactPresence "state_wages" "L15StateWagesGiven")
  wages <- interior "L15Wages" "line_15_wages" (ifTrue stateWagesGiven stateWages federalWages)
  federalInterest <- fact DollarsUnit "L16a" "taxable_interest" "taxable-interest" "Federally taxable interest, NJ-1040 line 16a"
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "L16aTaxableExempt" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (njSource year)
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part New Jersey taxes (other states' obligations), which the federal amount does not identify.")
  _ <- interior "TaxExemptInterestCents" "tax_exempt_interest_cents" (roundE (exemptInterest .*. rate 100))
  _ <- interior "L16aTaxableExemptCents" "taxable_exempt_interest_cents" (roundE (taxableExempt .*. rate 100))
  let otherStatesInterest = minE taxableExempt exemptInterest
  interest <- interior "L16aTotal" "taxable_interest_total" (federalInterest .+. otherStatesInterest)
  _ <- interior "L16b" "nj_exempt_interest" (exemptInterest `subtractNotBelowZero` otherStatesInterest)
  dividends <- fact DollarsUnit "L17" "dividends" "ordinary-dividends" "NJ-1040 line 17: dividends"
  business <- fact DollarsUnit "BusinessNet" "business_net" "business-income" "Schedule NJ-BUS-1 Part I line 4: net profit or loss from business (federal Schedule C)"
  shortTerm <- fact DollarsUnit "ShortTermGain" "short_term_gain" "short-term-gain" "Federal net short-term gain or loss, listed on Schedule NJ-DOP line 1"
  longTerm <- fact DollarsUnit "LongTermGain" "long_term_gain" "long-term-gain" "Federal net long-term gain or loss, listed on Schedule NJ-DOP line 1"
  rents <- fact DollarsUnit "RentsNet" "rents_net" "rental-income" "Schedule NJ-BUS-1 Part IV line 4: net rents, royalties, patents and copyrights"
  pensions <- rawFact DollarsUnit "L20a" "taxable_pensions" "Prepared NJ-1040 line 20a taxable pensions, annuities and IRA withdrawals"
  partnership <- rawFact DollarsUnit "L21" "partnership_income" "Prepared NJ-1040 line 21 distributive share of partnership income (no entry for a loss)"
  sCorporation <- rawFact DollarsUnit "L22" "s_corporation_income" "Prepared NJ-1040 line 22 net pro rata share of S corporation income (no entry for a loss)"
  gambling <- rawFact DollarsUnit "L24" "gambling_winnings" "Prepared NJ-1040 line 24 net gambling winnings"
  alimony <- rawFact DollarsUnit "L25" "alimony_received" "Prepared NJ-1040 line 25 alimony and separate maintenance received"
  preparedOther <- rawFact DollarsUnit "L26" "other_income" "Prepared NJ-1040 line 26 other income"
  taxableOther <- stateFact DollarsUnit "L26TaxableOther" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (njSource year)
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part New Jersey taxes, which the federal aggregate does not identify.")
  federalOther <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  federalOtherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (max0 federalOther)
  _ <- interior "Schedule1IncomePositiveCents" "schedule_1_income_positive_cents" (roundE (federalOtherPositive .*. rate 100))
  _ <- interior "L26TaxableOtherCents" "taxable_other_income_cents" (roundE (taxableOther .*. rate 100))
  otherIncome <- interior "L26Total" "other_income_total" (preparedOther .+. minE taxableOther federalOtherPositive)

  -- "If the amount on line 4 is a loss, make no entry" (lines 18, 19, 23).
  l18 <- interior "L18" "business_profits" (max0 business)
  l19 <- interior "L19" "disposition_gains" (max0 (shortTerm .+. longTerm))
  l23 <- interior "L23" "rents_royalties" (max0 rents)
  l27 <-
    interior "L27" "total_income" $
      sumOf [wages, interest, dividends, l18, l19, pensions, partnership, sCorporation, l23, gambling, alimony, otherIncome]

  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer 65 or older on December 31 (line 7)"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Spouse 65 or older on December 31 (line 7, joint returns only)"

  -- Lines 28a-28c (pp. 20-21; Worksheet D, p. 22). The age test is 62 or
  -- older on the last day of the tax year; the federal age-65 flag settles
  -- it, else the 62 facts do.
  filer62 <- stateFact BoolUnit "Filer62" "filer_62_or_older" filer62Description [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (njSource year)
  filer62Given <- rawFactWithPolicies BoolUnit "Filer62Given" "filer_62_or_older_given" [(status, ZeroIfAbsent) | status <- allFilingStatuses] "Set when state_facts.NJ.filer_62_or_older is supplied"
  declare (FactPresence "filer_62_or_older" "Filer62Given")
  spouse62 <- stateFact BoolUnit "Spouse62" "spouse_62_or_older" spouse62Description [(MarriedJoint, ZeroIfAbsent)] False (njSource year)
  spouse62Given <- rawFactWithPolicies BoolUnit "Spouse62Given" "spouse_62_or_older_given" [(MarriedJoint, ZeroIfAbsent)] "Set when state_facts.NJ.spouse_62_or_older is supplied"
  declare (FactPresence "spouse_62_or_older" "Spouse62Given")
  eligibleSpouseIncome <- stateFact DollarsUnit "EligibleSpouseIncome" "eligible_spouse_income" eligibleSpouseIncomeDescription [(MarriedJoint, ZeroIfAbsent)] False (njSource year)
  declare (NonnegativePublicAmount "eligible_spouse_income")
  let flag condition = ifTrue condition (dollars 1) (dollars 0)
      onJointReturn value = byStatusE (byStatus (dollars 0) value (dollars 0) (dollars 0) (dollars 0))
      filingThreshold = byStatusE (fmap lit (byStatus 10000 20000 10000 20000 20000))
      -- A percentage of an amount, entered to the cent, half a cent up.
      percentOf pct amount = dollars 1 .*. (roundE (roundE (amount .*. rate 100) .*. rate pct) ./. dollars 100)
      -- The chart, by filing status and line 27: the joint, single and
      -- separate amounts up to $100,000, then two percentages of the base.
      chart base =
        ifGte (dollars 100000) l27 (byStatusE (byStatus (dollars 75000) (dollars 100000) (dollars 50000) (dollars 75000) (dollars 75000))) $
          ifGte (dollars 125000) l27 (byStatusE (byStatus (percentOf (3 / 8) base) (percentOf (1 / 2) base) (percentOf (1 / 4) base) (percentOf (3 / 8) base) (percentOf (3 / 8) base))) $
            ifGte (dollars 150000) l27 (byStatusE (byStatus (percentOf (3 / 16) base) (percentOf (1 / 4) base) (percentOf (1 / 8) base) (percentOf (3 / 16) base) (percentOf (3 / 16) base))) (dollars 0)
  eligibleSpouseIncomeGiven <- rawFactWithPolicies BoolUnit "EligibleSpouseIncomeGiven" "eligible_spouse_income_given" [(MarriedJoint, ZeroIfAbsent)] "Set when state_facts.NJ.eligible_spouse_income is supplied"
  declare (FactPresence "eligible_spouse_income" "EligibleSpouseIncomeGiven")
  -- Eligibility as supplied (an absent 62 fact counts as under 62), and as it
  -- could be (an absent 62 fact counts as 62 or older).
  filerEligible <- interior "Filer62Eligible" "filer_62_or_older_eligible" (ifTrue filer65 (dollars 1) (flag filer62))
  spouseEligible <- interior "Spouse62Eligible" "spouse_62_or_older_eligible" (onJointReturn (ifTrue spouse65 (dollars 1) (flag spouse62)))
  filerPossiblyEligible <- interior "Filer62Possible" "filer_62_or_older_possible" (ifTrue filer65 (dollars 1) (ifTrue filer62Given (flag filer62) (dollars 1)))
  spousePossiblyEligible <- interior "Spouse62Possible" "spouse_62_or_older_possible" (onJointReturn (ifTrue spouse65 (dollars 1) (ifTrue spouse62Given (flag spouse62) (dollars 1))))
  anyEligible <- interior "RetirementExclusionEligible" "retirement_exclusion_eligible" (greaterOf filerEligible spouseEligible)
  oneSpouseEligible <- interior "OneSpouseEligible" "one_spouse_eligible" (onJointReturn (anyEligible .-. minE filerEligible spouseEligible))
  -- Worksheet D line 8: lines 15, 18, 21 and 22.
  earnedIncome <- interior "WorksheetDL8" "worksheet_d_earned_income" (sumOf [wages, l18, partnership, sCorporation])
  -- Line 28a is the lesser of line A and line B (the chart, whose phase-out
  -- bands are percentages of line 20a). On a joint return with one spouse
  -- eligible, line A is that spouse's pension, which no input carries, so a
  -- raw line 20a there is refused below. Worksheet D: line 1 the maximum
  -- exclusion (percentages of line 27), line 3 the unused part after line
  -- 28a; no entry when line 27 is over $150,000 or line 8 over $3,000. With
  -- one spouse eligible, only that spouse's income can be excluded: capped at
  -- eligible_spouse_income, or, for the upper bound, uncapped while absent.
  let pensionExclusion anyE = ifPos anyE (max0 (minE pensions (chart pensions))) (dollars 0)
      otherExclusion anyE oneE capped pensionPart =
        ifPos anyE (ifGte (dollars 3000) earnedIncome (ifPos oneE (capped (chart l27 `subtractNotBelowZero` pensionPart)) (chart l27 `subtractNotBelowZero` pensionPart)) (dollars 0)) (dollars 0)
      capByIncome pensionPart amount = minE amount (eligibleSpouseIncome `subtractNotBelowZero` pensionPart)
  l28a <- interior "L28a" "pension_exclusion" (pensionExclusion anyEligible)
  _ <- interior "WorksheetDL1" "worksheet_d_maximum_exclusion" (chart l27)
  l28b <- interior "L28b" "other_retirement_income_exclusion" (otherExclusion anyEligible oneSpouseEligible (capByIncome l28a) l28a)
  l28c <- interior "L28c" "retirement_exclusions" (l28a .+. l28b)
  -- The largest line 28c the missing facts could give: absent 62 facts as
  -- 62 or older, an absent eligible_spouse_income as no cap.
  anyPossiblyEligible <- interior "RetirementExclusionPossible" "retirement_exclusion_possible" (greaterOf filerPossiblyEligible spousePossiblyEligible)
  let onePossiblyEligible = onJointReturn (anyPossiblyEligible .-. minE filerPossiblyEligible spousePossiblyEligible)
      possiblePension = pensionExclusion anyPossiblyEligible
      possibleCap amount = ifTrue eligibleSpouseIncomeGiven (capByIncome possiblePension amount) amount
  possibleExclusions <-
    interior "L28cPossible" "retirement_exclusions_possible" $
      possiblePension .+. otherExclusion anyPossiblyEligible onePossiblyEligible possibleCap possiblePension
  _ <- interior "JointPensionOwnerUnknown" "joint_pension_owner_unknown" (ifPos oneSpouseEligible (ifPos pensions (dollars 1) (dollars 0)) (dollars 0))
  requireThat (Require "nj_joint_pension_owner" [MarriedJoint] [] [] [LessEqual (IntegerLine "JointPensionOwnerUnknown") (IntegerLiteral 0)] "Raw NJ-1040 line 20a on a joint return with exactly one spouse 62 or older is refused: line 28a's line A is that spouse's pension alone, and no input says which spouse's pension line 20a is.")
  l29 <-
    keyOutput "L29" "nj_gross_income" "New Jersey gross income" $
      l27 `subtractNotBelowZero` l28c
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Federal dependents (lines 10 and 11)"
  explicitTotal <- factFor DollarsUnit "L30" "personal_exemptions" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total exemption dollars (line 13), at least the lines 6, 7, 10 and 11 the inputs establish"
  let perPerson amount present = ifTrue present (lit amount) (dollars 0)
  mandatory <-
    interior "MandatoryExemptions" "regular_exemptions" $
      byStatusE (fmap lit (byStatus (njRegularExemption year) (2 * njRegularExemption year) (njRegularExemption year) (njRegularExemption year) (njRegularExemption year)))
  l7 <-
    interior "L7" "senior_exemptions" $
      perPerson (njSeniorExemption year) filer65 .+. onJointReturn (perPerson (njSeniorExemption year) spouse65)
  l10and11 <-
    interior "L10_11" "dependent_exemptions" $
      lit (njDependentExemption year) .*. (max0 (asDollars dependents) ./. dollars 1)
  l13 <- interior "L13" "computed_exemptions" (sumOf [mandatory, l7, l10and11])
  l30 <- interior "L30_total" "total_exemptions" (greaterOf l13 explicitTotal)

  l31 <- stateFact DollarsUnit "L31" "medical_expense_deduction" "Prepared NJ-1040 line 31: medical expenses over 2% of NJ gross income (Worksheet F), with qualified Archer MSA contributions and self-employed health insurance" [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (njSource year)
  otherDeductions <- rawFact DollarsUnit "L32_37" "other_deductions" "Prepared NJ-1040 lines 32 through 37c"
  l38 <- interior "L38" "total_exemptions_deductions" (sumOf [l30, l31, otherDeductions])
  l39 <-
    keyOutput "L39" "nj_taxable_income" "Taxable income before the property tax deduction" $
      l29 `subtractNotBelowZero` l38

  l41 <- stateFact DollarsUnit "L41" "property_tax_deduction" propertyTaxDeductionDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (njSource year)
  _ <- interior "L41Cents" "property_tax_deduction_cents" (roundE (l41 .*. rate 100))
  l42 <-
    keyOutput "L42" "nj_taxable_income_after_property_tax" "New Jersey taxable income" $
      l39 `subtractNotBelowZero` l41

  let scheduleFor single joint = byStatusE (byStatus single joint single joint joint)
      taxOnLine42 line42 rateTable = stateTaxTable [GridRows 100000 50 25] (tableId rateTable) (exactScheduleTax rateTable line42) line42
      -- Line 43 from a line 29: lines 39 and 42 below it, the filing
      -- threshold on it.
      taxOnGross gross line42 = ifPos (gross .-. filingThreshold) (scheduleFor (taxOnLine42 line42 (njSingleTable year)) (taxOnLine42 line42 (njJointTable year))) (dollars 0)
  l43 <-
    keyOutput "L43" "nj_tax" "Tax on line 42 (Tax Table below $100,000, else Tax Rate Schedules)" $
      taxOnGross l29 l42

  -- The 62 facts and eligible_spouse_income are required exactly where they
  -- can change line 43: the tax with the largest exclusion the missing facts
  -- could give is below the tax as supplied (absent 62 facts as under 62, an
  -- absent eligible_spouse_income as 0).
  possibleGross <- interior "L29Possible" "nj_gross_income_possible" (l27 `subtractNotBelowZero` possibleExclusions)
  possibleTax <-
    interior "L43Possible" "nj_tax_possible" $
      taxOnGross possibleGross ((possibleGross `subtractNotBelowZero` l38) `subtractNotBelowZero` l41)
  retirementFactsMatter <- interior "RetirementFactsMatter" "retirement_facts_matter" (ifPos (l43 .-. possibleTax) (dollars 1) (dollars 0))
  _ <- interior "Filer62Needed" "filer_62_or_older_needed" (ifTrue filer65 (dollars 0) retirementFactsMatter)
  _ <- interior "Spouse62Needed" "spouse_62_or_older_needed" (onJointReturn (ifTrue spouse65 (dollars 0) retirementFactsMatter))
  _ <- interior "EligibleSpouseIncomeNeeded" "eligible_spouse_income_needed" (minE oneSpouseEligible retirementFactsMatter)
  declare (RequiredWhenLine "filer_62_or_older" "nj.retirement_exclusion.filer_age_62" allFilingStatuses "Filer62Needed" filer62NeededDescription)
  declare (RequiredWhenLine "spouse_62_or_older" "nj.retirement_exclusion.spouse_age_62" [MarriedJoint] "Spouse62Needed" spouse62NeededDescription)
  declare (RequiredWhenLine "eligible_spouse_income" "nj.retirement_exclusion.eligible_spouse_income" [MarriedJoint] "EligibleSpouseIncomeNeeded" eligibleSpouseIncomeNeededDescription)
  -- Where the missing facts cannot change tax they are not required, but
  -- lines 28a-29 and those after them still take absent 62 facts as under
  -- 62 and an absent eligible_spouse_income as 0. Reported, and required
  -- for derivatives and solves of any output but tax.
  retirementFactsAssumed <- interior "RetirementFactsAssumed" "retirement_facts_assumed" (ifPos (possibleExclusions .-. l28c) (dollars 1) (dollars 0))
  _ <- interior "Filer62NeededForIncome" "filer_62_or_older_needed_for_income" (ifTrue filer65 (dollars 0) retirementFactsAssumed)
  _ <- interior "Spouse62NeededForIncome" "spouse_62_or_older_needed_for_income" (onJointReturn (ifTrue spouse65 (dollars 0) retirementFactsAssumed))
  _ <- interior "EligibleSpouseIncomeNeededForIncome" "eligible_spouse_income_needed_for_income" (minE oneSpouseEligible retirementFactsAssumed)
  let taxOnlyOutputs = ["L43", "L54", "L66", "L67", "L68"]
  declare (PlanningRequiredWhenLine "filer_62_or_older" "nj.retirement_exclusion.filer_age_62.planning" allFilingStatuses "Filer62NeededForIncome" taxOnlyOutputs planningFactsDescription)
  declare (PlanningRequiredWhenLine "spouse_62_or_older" "nj.retirement_exclusion.spouse_age_62.planning" [MarriedJoint] "Spouse62NeededForIncome" taxOnlyOutputs planningFactsDescription)
  declare (PlanningRequiredWhenLine "eligible_spouse_income" "nj.retirement_exclusion.eligible_spouse_income.planning" [MarriedJoint] "EligibleSpouseIncomeNeededForIncome" taxOnlyOutputs planningFactsDescription)
  reportedWhenLine "nj.nj_1040.line_29.retirement_facts_assumed" "state_facts.NJ.filer_62_or_older" "RetirementFactsAssumed" False "The retirement exclusions (NJ-1040 lines 28a to 28c) took the filer, and on a joint return the spouse, as under 62 where state_facts.NJ.filer_62_or_older or spouse_62_or_older was not given (and, with one spouse 62 or older, took state_facts.NJ.eligible_spouse_income as 0 where it was not given). New Jersey tax is the same either way here, so those facts were not required. But New Jersey gross income (line 29, state_adjusted_gross_income), taxable income (lines 39 and 42) and the bracket can be overstated by up to the exclusion they could give, up to $100,000 joint, $75,000 single, head of household or widow(er), $50,000 separate. Give those facts to settle it."
  _ <- interior "Filer62Conflict" "filer_62_or_older_conflict" (ifTrue filer65 (ifTrue filer62Given (ifTrue filer62 (dollars 0) (dollars 1)) (dollars 0)) (dollars 0))
  _ <- interior "Spouse62Conflict" "spouse_62_or_older_conflict" (ifTrue spouse65 (ifTrue spouse62Given (ifTrue spouse62 (dollars 0) (dollars 1)) (dollars 0)) (dollars 0))
  requireThat (Require "nj_filer_62_consistent" allFilingStatuses [] [] [LessEqual (IntegerLine "Filer62Conflict") (IntegerLiteral 0)] "state_facts.NJ.filer_62_or_older cannot be False when filer_65_or_older is set.")
  requireThat (Require "nj_spouse_62_consistent" [MarriedJoint] [] [] [LessEqual (IntegerLine "Spouse62Conflict") (IntegerLiteral 0)] "state_facts.NJ.spouse_62_or_older cannot be False when spouse_65_or_older is set.")

  l44 <- rawFact DollarsUnit "L44" "other_jurisdiction_credit" "Prepared NJ-1040 line 44 credit for taxes paid to other jurisdictions"
  l45 <- interior "L45" "balance_of_tax" (l43 `subtractNotBelowZero` l44)
  l49 <- rawFact DollarsUnit "L49" "total_credits" "Prepared NJ-1040 line 49 total credits (lines 46-48)"
  l50 <- interior "L50" "tax_after_credits" (l45 `subtractNotBelowZero` l49)
  l51 <- rawFact DollarsUnit "L51" "use_tax" "Prepared NJ-1040 line 51 use tax"
  l52 <- rawFact DollarsUnit "L52" "estimated_tax_interest" "Prepared NJ-1040 line 52 interest on underpayment of estimated tax"
  l53c <- rawFact DollarsUnit "L53c" "shared_responsibility" "Prepared NJ-1040 line 53c shared responsibility payment"
  l54 <-
    keyOutput "L54" "nj_total_tax" "Total tax due" $
      sumOf [l50, l51, l52, l53c]

  l55 <- rawFact DollarsUnit "L55" "nj_tax_withheld" "Prepared NJ-1040 line 55 New Jersey income tax withheld"
  l56 <- rawFact DollarsUnit "L56" "property_tax_credit" "Prepared NJ-1040 line 56 property tax credit"
  l57 <- rawFact DollarsUnit "L57" "estimated_payments" "Prepared NJ-1040 line 57 estimated payments and prior-year credit"
  l58 <- rawFact DollarsUnit "L58" "nj_eitc" "Prepared NJ-1040 line 58 New Jersey earned income tax credit"
  otherPayments <- rawFact DollarsUnit "L59_65" "other_payments" "Prepared NJ-1040 lines 59 through 65"
  l66 <- keyOutput "L66" "total_payments_credits" "Total withholdings, credits and payments" (sumOf [l55, l56, l57, l58, otherPayments])
  _ <- keyOutput "L67" "amount_owed" "Tax due" (l54 `subtractNotBelowZero` l66)
  _ <- keyOutput "L68" "overpayment" "Overpayment" (l66 `excessOf` l54)

  -- The rate-schedule bracket that holds line 42, as tax per dollar.
  _ <-
    keyOutput "L42BracketRate" "nj_bracket_rate" "Rate-schedule bracket at taxable income" $
      dollars 1 .*. scheduleFor (bracketRateAt (njSingleTable year) l42) (bracketRateAt (njJointTable year) l42)

  requireThat (Require "nj_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "L16aTaxableExemptCents") (IntegerLine "TaxExemptInterestCents")] "state_facts.NJ.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "nj_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "L26TaxableOtherCents") (IntegerLine "Schedule1IncomePositiveCents")] "state_facts.NJ.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  requireThat (Require "nj_property_tax_deduction_limit" allFilingStatuses [] [] [LessEqual (IntegerLine "L41Cents") (IntegerLiteral 1500000)] "state_facts.NJ.property_tax_deduction cannot exceed $15,000, the Worksheet H line 2 limit ($7,500 for spouses filing separate returns who maintained the same main home).")
  rejects "nj_state_adjustment" ["state-adjustment"] "Graph New Jersey does not read the deprecated state_adjustment."
  declare (NonnegativePublicAmount "medical_expense_deduction")
  declare (NonnegativePublicAmount "property_tax_deduction")
  declare (RequiredWhen "medical_expense_deduction" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "New Jersey has no itemized deduction, and the federal itemized inputs cannot identify its own deductions: pass state_facts.NJ(medical_expense_deduction=...) with NJ-1040 line 31 (Worksheet F: medical expenses over 2% of NJ gross income) and state_facts.NJ(property_tax_deduction=...) with line 41 (Worksheet H), each 0 if not claimed. Needed under the federal Standard election too.")
  declare (RequiredWhen "property_tax_deduction" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "New Jersey has no itemized deduction, and the federal itemized inputs cannot identify its own deductions: state_and_local_taxes mixes income tax, which New Jersey does not allow, with property tax, whose deduction (line 41, Worksheet H) also depends on rent and the choice of the $50 credit. Pass state_facts.NJ(property_tax_deduction=...) with NJ-1040 line 41 and state_facts.NJ(medical_expense_deduction=...) with line 31, each 0 if not claimed. Needed under the federal Standard election too.")
  -- No public input carries line 20a. Where an eligible filer's wages or
  -- business income rule out line 28b, a pension folded into
  -- taxable_other_income (line 26) could still earn the line 28a exclusion.
  _ <-
    interior "ReportPensionExclusionNotApplied" "report_pension_exclusion_not_applied" $
      ifPos anyPossiblyEligible (ifPos (earnedIncome .-. dollars 3000) (ifGte (dollars 150000) l27 (ifPos pensions (dollars 0) (ifPos (minE taxableOther federalOtherPositive) (ifPos l43 (dollars 1) (dollars 0)) (dollars 0))) (dollars 0)) (dollars 0)) (dollars 0)
  reportedWhenLine "nj.nj_1040.line_28a.pension_exclusion_not_applied" "" "ReportPensionExclusionNotApplied" False "NJ-1040 line 20a (taxable pensions, annuities and IRA withdrawals) and the line 28a pension exclusion are 0: no input carries pension income. Line 27 is at most $150,000, and lines 15, 18, 21 and 22 total more than $3,000, which rules out the Other Retirement Income Exclusion (line 28b) but not line 28a. If the filer or, on a joint return, the spouse was 62 or older on December 31 (or blind or disabled), and part of state_facts.NJ.taxable_other_income is their pension, annuity or IRA income, New Jersey lets that part be excluded on line 28a, up to $100,000 joint, $75,000 single, head of household or widow(er), $50,000 separate (less above $100,000 of line 27), and New Jersey tax here is overstated by up to 10.75% of it. Not reported once state_facts.NJ says no one on the return is 62 or older."
  _ <- interior "ReportUsObligationIncome" "report_us_obligation_income" (ifPos (max0 federalInterest .+. max0 dividends) (ifPos l43 (dollars 1) (dollars 0)) (dollars 0))
  reportedWhenLine "nj.nj_1040.line_16a.us_obligation_interest_taxed" "" "ReportUsObligationIncome" False "Interest on direct federal obligations (U.S. Savings Bonds and Treasury bills, notes and bonds), and mutual fund distributions to the extent they are attributable to interest earned on federal obligations, are New Jersey exempt income (NJ-1040 instructions, Exempt Income). No input says how much of taxable_interest or ordinary_dividends came from them, so lines 16a and 17 take them whole: if any did, New Jersey tax is overstated by up to 10.75% of that amount (tenforty-s48h.91)."
  publicOutput "state_adjusted_gross_income" "L29"
  publicOutput "state_taxable_income" "L42"
  publicOutput "state_tax_bracket" "L42BracketRate"
  publicOutput "state_total_tax" "L54"

  outputs ["L29", "L39", "L42", "L43", "L54", "L66", "L67", "L68", "L42BracketRate"]
