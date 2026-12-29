{-# LANGUAGE OverloadedStrings #-}

-- | Pennsylvania PA-40 with Schedule SP Tax Forgiveness, 2024 and 2025.
--
-- The rate, the line 9 rule, the whole-dollar rule and both Schedule SP
-- Eligibility Income Tables are the same in the 2024 and 2025 booklets
-- (PA-40 IN pp. 4, 15, 17-21, 39; PA-40 SP IN pp. 1-6).
module PA40Common
  ( pa40,
  )
where

import Data.Text (Text)
import FormRefs
import ReportedAssumptions
import TenForty

paSource :: Text
paSource = "PA-40 IN 2024/2025 pp. 4, 14-21 and 39; PA-40 SP IN 2024/2025 pp. 1-6; docs/validation/derivations/pa-2024-2025.md"

paSpSource :: Text
paSpSource = "PA-40 SP 2024/2025, Section I ovals 1-3 and Section III Columns A-C; PA-40 SP IN pp. 1-4, Eligibility Income Tables 1 and 2"

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Pennsylvania taxes: interest, and exempt-interest dividends, from obligations of other states and their subdivisions. Interest and dividends from direct obligations of Pennsylvania, its political subdivisions and the U.S. government are PA-exempt (PA-40 IN, PA Schedules A and B). PA puts the interest on PA-40 line 2 (Schedule A) and the exempt-interest dividends on line 3 (Schedule B line 7); this graph adds the whole PA-taxable part to line 2 and does not separate the two. Lines 2 and 3 are taxed alike, so the tax and line 9 are unchanged; only the line 2 and line 3 amounts differ from the form when the part includes dividends. The rest is nontaxable income counted in Schedule SP eligibility income (line 2). Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it. At most tax_exempt_interest."

stateWagesDescription :: Text
stateWagesDescription =
  "Total Pennsylvania compensation from W-2 box 16 (state wages), all W-2s added; nonnegative. When given it replaces w2_income (box 1) on PA-40 line 1a: box 16 usually shows PA compensation, which includes employee elective deferrals to 401(k), 403(b) and similar plans that box 1 leaves out (PA-40 IN, Line 1a: such contributions \"are PA-taxable compensation\"). It also includes the spread on incentive stock options exercised in the year, which the employer must report as PA compensation (PA Personal Income Tax Guide, Gross Compensation: stock options \"are subject to withholding and reporting in the year that they are exercised\"), so incentive_stock_option_gains is not added again; if an employer left the spread out of box 16, include it here. Absent, line 1a is w2_income plus incentive_stock_option_gains and a return with wages reports pa.pa_40.line_1a.federal_wages."

taxableOtherIncomeDescription :: Text
taxableOtherIncomeDescription =
  "The part of schedule_1_income (federal Schedule 1 other income) that Pennsylvania taxes, nonnegative, at most schedule_1_income; 0 is allowed. PA classifies such income by source: compensation goes on PA-40 line 1a, gambling and lottery winnings on line 8, and some (alimony, for one) is not PA-taxable but counts in Schedule SP eligibility income (PA-40 IN, lines 1a and 8; PA-40 SP IN). This graph adds the PA-taxable part to line 8: with the public inputs (no line 1b expenses, no other line 8 amount) every placement gives the same line 9 and tax, and line 8 is never reduced by a loss in another class. The nontaxable rest of a positive schedule_1_income is added to Schedule SP eligibility income. Required whenever schedule_1_income is nonzero, because the federal aggregate does not say how PA classifies it."

dependentsAreChildrenText :: Text
dependentsAreChildrenText =
  "Schedule SP line 19b counts dependent children only (your children, grandchildren or foster children claimed as federal dependents), but num_dependents counts every federal dependent, so a dependent parent or other relative raises the Tax Forgiveness credit too far. Reported where the eligibility income allows more forgiveness with these dependents than with none. If the federal figures allow it, pass num_dependents as the number of dependent children only. That also changes the federal return: a dependent parent or other relative is dropped from the $500 credit for other dependents, so federal_child_tax_credit falls by $500 each, and a lower num_dependents must still be at least num_ctc_dependents."

spouseEligibilityDescription :: Text
spouseEligibilityDescription =
  "Married filing separately: the spouse's Schedule SP eligibility income (Section III Column C, line 11), in whole dollars. A married claimant filing separately uses both spouses' eligibility income with Eligibility Income Table 2 (PA-40 SP IN). Required on a Married/Sep return only when the filer's own eligibility income is low enough for Tax Forgiveness under Table 2 and separated_from_spouse is not True; otherwise it cannot change the tax and is ignored. Nonnegative."

separatedDescription :: Text
separatedDescription =
  "Married filing separately: True when the filer is separated from the spouse under a written separation agreement, or lived apart from the spouse for all of the last six months of the year (Schedule SP Section I oval 2). Such a filer uses Column A and Eligibility Income Table 1, without the spouse's income. Absent, the married Table 2 with both spouses' income is used; where that choice can matter (spouse_eligibility_income supplied), the return reports pa.schedule_sp.married_table."

spouseIncomeNeededDescription :: Text
spouseIncomeNeededDescription =
  "On a Married/Sep return that is not separated, the filer's own Schedule SP eligibility income does not exceed the Table 2 limit for any forgiveness ($15,250 plus $9,500 per dependent child), so the spouse's eligibility income decides the Tax Forgiveness Credit."

pa40 :: Int -> Either FormError Form
pa40 year = form "pa_40" year $ do
  pennsylvaniaReportedAssumptions
  -- PA-40 IN p. 4: show money amounts in whole dollars, $0.50 and over up.
  -- Each entry is rounded before the line sums.
  w2 <- fact DollarsUnit "L1a" "gross_compensation" "wages" "Gross compensation from W-2"
  -- PA Personal Income Tax Guide, Gross Compensation: incentive stock options
  -- are PA compensation at exercise; federal Form W-2 box 1 excludes them.
  stateWages <- stateFact DollarsUnit "L1aStateWages" "state_wages" stateWagesDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False paSource
  declare (NonnegativePublicAmount "state_wages")
  stateWagesGiven <- rawFactWithPolicies BoolUnit "L1aStateWagesGiven" "state_wages_given" [(status, ZeroIfAbsent) | status <- allFilingStatuses] "Set when state_facts.PA.state_wages is supplied"
  declare (FactPresence "state_wages" "L1aStateWagesGiven")
  options <- fact DollarsUnit "L1aStockOptions" "incentive_stock_options" "incentive-stock-option-gain" "Incentive stock option spread at exercise, PA compensation"
  _ <- interior "L1aStockOptionsRounded" "incentive_stock_options_rounded" (roundE options)
  l1b <- rawFact DollarsUnit "L1b" "unreimbursed_expenses" "Unreimbursed employee business expenses"
  l1c <-
    keyOutput "L1c" "net_compensation" "Net compensation" $
      roundE (ifTrue stateWagesGiven stateWages (w2 .+. options)) `subtractNotBelowZero` roundE l1b

  interest <- fact DollarsUnit "L2Federal" "federal_taxable_interest" "taxable-interest" "Federally taxable interest"
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "L2TaxableExempt" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False paSource
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Pennsylvania taxes (other states' obligations), which the federal amount does not identify.")
  exemptRounded <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  taxableExemptRounded <- interior "L2TaxableExemptRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  l2 <- keyOutput "L2" "interest_income" "Interest income" (roundE interest .+. minE taxableExemptRounded exemptRounded)

  l3 <- fact DollarsUnit "L3" "dividend_income" "ordinary-dividends" "Dividend income"
  l4 <- fact DollarsUnit "L4" "business_income" "business-income" "Net income or loss from business operations"
  -- On a joint return whose self-employment income is split by spouse, each
  -- spouse's business is that spouse's own, and one spouse's loss may not
  -- offset the other spouse's income within a class (PA DFO-02, p.15, joint
  -- returns and loss offsets). Line 4 then adds each spouse's positive
  -- result, or carries the combined loss when neither has income. Without a
  -- spouse's Schedule SE amount, line 4 is the household figure as before.
  spouseProfit <- interior "L4SpouseProfit" "spouse_business_profit" $ importForm usScheduleSeBL2
  filerBusiness <- interior "L4FilerBusiness" "filer_business_income" $ roundE (importForm usScheduleSeL2)
  spouseBusiness <- interior "L4SpouseBusiness" "spouse_business_income" $ roundE spouseProfit
  let perSpousePositive = max0 filerBusiness .+. max0 spouseBusiness
  businessLine <-
    interior "L4Net" "business_income_line" $
      ifPos
        (greaterOf spouseProfit (dollars 0 .-. spouseProfit))
        (ifPos perSpousePositive perSpousePositive (filerBusiness .+. spouseBusiness))
        (roundE l4)
  -- PA-40 IN p. 17: PA does not distinguish long- and short-term gains.
  shortTerm <- fact DollarsUnit "L5ShortTerm" "short_term_gain" "short-term-gain" "Net short-term gain or loss"
  longTerm <- fact DollarsUnit "L5LongTerm" "long_term_gain" "long-term-gain" "Net long-term gain or loss"
  l5 <- keyOutput "L5" "property_gain" "Net gain or loss from disposition of property" (roundE (shortTerm .+. longTerm))
  l6 <- fact DollarsUnit "L6" "rental_income" "rental-income" "Net income or loss from rents, royalties, patents, copyrights"
  l7 <- rawFact DollarsUnit "L7" "estate_trust_income" "Estate or trust income"
  l8Winnings <- rawFact DollarsUnit "L8" "gambling_winnings" "Gambling and lottery winnings"
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "L8TaxableOther" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False paSource
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part Pennsylvania taxes, which the federal aggregate does not identify.")
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "L8TaxableOtherRounded" "taxable_other_income_rounded" (roundE taxableOther)
  let l8 = roundE l8Winnings .+. taxableOtherRounded

  -- PA-40 line 9: add only the positive class amounts; a loss in one class
  -- never reduces another (PA-40 IN pp. 15 and 20).
  l9 <-
    keyOutput "L9" "total_pa_taxable_income" "Total PA taxable income" $
      sumOf [max0 l1c, max0 l2, max0 (roundE l3), max0 businessLine, max0 l5, max0 (roundE l6), max0 (roundE l7), max0 l8]
  l10 <- rawFact DollarsUnit "L10" "other_deductions" "Other deductions from Schedule O"
  l11 <-
    keyOutput "L11" "adjusted_pa_taxable_income" "Adjusted PA taxable income" $
      l9 `subtractNotBelowZero` roundE l10
  -- Line 11 x 3.07%, rounded half up. Written as line 11 x 307 / 10,000 so the
  -- binary product cannot fall just under an exact half-dollar tie.
  l12 <-
    keyOutput "L12" "pa_tax_liability" "PA tax liability" $
      roundE (dollars 1 .*. ((l11 .*. rate 307) ./. dollars 10000))

  -- Schedule SP. Dependent children are the claimant's children, grandchildren
  -- or foster children claimed as federal dependents (SP IN p. 3).
  -- num_dependents is taken as that count (review decision, 2026-12-16).
  dependents <- factFor CountUnit "L19b" "dependent_children" "dependent-count" allFilingStatuses [Python, Raw] "Schedule SP dependent children (PA-40 line 19b)"
  otherEligibility <- rawFact DollarsUnit "SPOtherEligibilityIncome" "other_eligibility_income" "Prepared Schedule SP lines 3-10 and any other line 2 amounts"
  -- Married filing separately uses both spouses' eligibility income with
  -- Table 2 (Columns B and C), unless the filer is separated under a written
  -- agreement or lived apart for the last six months: then Column A and
  -- Table 1, the filer's income only (Schedule SP Section I ovals 2 and 3b).
  spouseEligibility <- stateFact DollarsUnit "SPSpouseEligibilityIncome" "spouse_eligibility_income" spouseEligibilityDescription [(MarriedSeparate, ZeroIfAbsent)] False paSpSource
  declare (NonnegativePublicAmount "spouse_eligibility_income")
  separated <- stateFact BoolUnit "SPSeparated" "separated_from_spouse" separatedDescription [(MarriedSeparate, ZeroIfAbsent)] False paSpSource
  let exemptNontaxable = max0 (exemptRounded .-. taxableExemptRounded)
      otherNontaxable = max0 (otherPositive .-. taxableOtherRounded)
      ownEligibility = sumOf [l9, exemptNontaxable, otherNontaxable, roundE otherEligibility]
      separateSpouse = ifTrue separated (dollars 0) (roundE spouseEligibility)
  l20 <-
    keyOutput "L20" "eligibility_income" "Schedule SP line 11 total eligibility income" $
      ownEligibility .+. byStatusE (byStatus (dollars 0) (dollars 0) separateSpouse (dollars 0) (dollars 0))
  -- Eligibility Income Tables 1 and 2: $6,500 for one person, $13,000 for a
  -- married couple, plus $9,500 per dependent child (PA PIT Guide, Tax
  -- Forgiveness, "Add $9,500 for each additional dependent"); each further
  -- \$250 lowers the forgiveness by ten points.
  let children = max0 (roundE (asDollars dependents))
      claimantBase = byStatusE (byStatus (dollars 6500) (dollars 13000) (ifTrue separated (dollars 6500) (dollars 13000)) (dollars 6500) (dollars 6500))
  base <- interior "SPTableBase" "eligibility_table_base" (claimantBase .+. children .*. rate 9500)
  -- Whether the spouse's income can decide the credit: the filer's own
  -- income alone does not exceed the last Table 2 row ($2,250 above the
  -- 100% row), and the filer is not separated.
  _ <-
    interior "SPSpouseIncomeNeeded" "spouse_income_needed" $
      ifTrue separated (dollars 0) (ifGte (dollars 15250 .+. children .*. rate 9500) ownEligibility (dollars 1) (dollars 0))
  declare (RequiredWhenLine "spouse_eligibility_income" "state.spouse_eligibility_income" [MarriedSeparate] "SPSpouseIncomeNeeded" spouseIncomeNeededDescription)
  let notExceeding step = ifGte (base .+. dollars (250 * step)) l20 (dollars 1) (dollars 0)
  tenths <- interior "SPForgivenessTenths" "forgiveness_tenths" (sumOf [notExceeding step | step <- [0 .. 9]])
  -- The forgiveness with no dependent children, the least any reading of
  -- num_dependents can give. Where it equals the forgiveness with every
  -- dependent a child, whether the dependents are children cannot change it.
  let notExceedingWithoutChildren step = ifGte (claimantBase .+. dollars (250 * step)) l20 (dollars 1) (dollars 0)
  tenthsWithoutChildren <- interior "SPForgivenessTenthsNoChildren" "forgiveness_tenths_without_children" (sumOf [notExceedingWithoutChildren step | step <- [0 .. 9]])
  l22 <- rawFact DollarsUnit "L22" "resident_credit" "Resident credit"
  netLiability <- interior "SP14" "net_pa_tax_liability" (l12 `subtractNotBelowZero` roundE l22)
  l21 <-
    keyOutput "L21" "tax_forgiveness_credit" "Tax forgiveness credit from Schedule SP" $
      roundE (dollars 1 .*. ((netLiability .*. (tenths ./. dollars 1)) ./. dollars 10))
  _ <- keyOutput "PATax" "pa_tax_after_forgiveness" "PA tax liability less the Tax Forgiveness Credit" (l12 `subtractNotBelowZero` l21)
  _ <-
    interior "ReportDependentsAreChildren" "report_dependents_are_children" $
      ifPos children (ifPos netLiability (ifPos (tenths .-. tenthsWithoutChildren) (dollars 1) (dollars 0)) (dollars 0)) (dollars 0)
  reportedWhenLine "pa.schedule_sp.dependents_are_children" "" "ReportDependentsAreChildren" False dependentsAreChildrenText

  -- Payments section
  l13 <- rawFact DollarsUnit "L13" "pa_tax_withheld" "Total PA income tax withheld"
  l14 <- rawFact DollarsUnit "L14" "prior_year_credit" "Credit from prior year PA income tax return"
  l15 <- rawFact DollarsUnit "L15" "estimated_payments" "Estimated installment payments"
  l16 <- rawFact DollarsUnit "L16" "extension_payment" "Extension payment"
  l17 <- rawFact DollarsUnit "L17" "nonresident_withheld" "Nonresident tax withheld (from NRK-1)"
  l18 <- interior "L18" "total_estimated_payments" (sumOf (fmap roundE [l14, l15, l16, l17]))
  l23 <- rawFact DollarsUnit "L23" "other_credits" "Other credits from Schedule OC"
  l24 <-
    keyOutput "L24" "total_payments_credits" "Total payments and credits" $
      sumOf [roundE l13, l18, l21, roundE l22, roundE l23]
  l25 <- rawFact DollarsUnit "L25" "use_tax" "Use tax"
  l26 <-
    keyOutput "L26" "tax_due" "Tax due" $
      (l12 .+. roundE l25) `subtractNotBelowZero` l24
  l27 <- rawFact DollarsUnit "L27" "penalties_interest" "Penalties and interest"
  _ <- keyOutput "L28" "total_payment_due" "Total payment due" (l26 .+. roundE l27)
  -- Line 29: line 24 more than the total of lines 12, 25 and 27.
  _ <- keyOutput "L29" "overpayment" "Overpayment" (l24 `excessOf` sumOf [l12, roundE l25, roundE l27])

  outputs ["L1c", "L2", "L5", "L9", "L11", "L12", "L20", "L21", "PATax", "L24", "L26", "L28", "L29"]
  _ <- interior "ReportUsObligationIncome" "report_us_obligation_income" (ifPos (max0 interest .+. max0 l3) (ifPos (line "PATax") (dollars 1) (dollars 0)) (dollars 0))
  reportedWhenLine "pa.pa_40.line_2.us_obligation_interest_taxed" "" "ReportUsObligationIncome" False "Interest from direct obligations of the U.S. government is PA tax-exempt (PA-40 instructions, Line 2. Interest Income), and so is the part of a fund's dividends from exempt federal obligations (PA Schedule B instructions). No input says how much of taxable_interest or ordinary_dividends came from them, so lines 2 and 3 take them whole: if any did, PA tax is overstated by up to 3.07% of that amount (tenforty-s48h.91). Schedule SP eligibility income counts such interest either way."
  publicOutput "state_adjusted_gross_income" "L9"
  publicOutput "state_taxable_income" "L11"
  -- Tax after the Schedule SP Tax Forgiveness Credit (approved by Mike,
  -- 2026-12-16): line 12 less line 21, never below zero.
  publicOutput "state_total_tax" "PATax"
  requireThat (Require "pa_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "L8TaxableOtherRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.PA.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  requireThat (Require "pa_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "L2TaxableExemptRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.PA.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "pa_incentive_stock_options_nonnegative" allFilingStatuses [] [] [LessEqual (IntegerLiteral 0) (IntegerLine "L1aStockOptionsRounded")] "PA compensation from incentive stock options is the nonnegative spread at exercise; a negative incentive_stock_option_gains has no PA-40 meaning.")
