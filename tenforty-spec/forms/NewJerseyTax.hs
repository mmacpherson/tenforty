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
-- * Lines 6-13 (pp. 6-7): $1,000 each for the filer and, on a joint return,
--   the spouse; $1,000 each for the filer and, on a joint return only, the
--   spouse 65 or older; $1,500 for each federal dependent (lines 10 and 11).
-- * Line 29 (p. 20) and N.J.S.A. 54A:2-4: no tax at gross income of $10,000
--   or less (Single, MFS) or $20,000 or less (MFJ, HoH, QW).
-- * Line 43 (p. 31): below $100,000 of line 42 taxable income, the Tax Table
--   ($50 rows priced at the row midpoint, whole dollars); otherwise the Tax
--   Rate Schedules. Whole-dollar rounding of the other lines is optional
--   (p. 4, "Rounding"), so they keep cents.
module NewJerseyTax
  ( NewJerseyYear (..),
    newJersey1040,
  )
where

import Data.Text (Text)
import StateTaxTable
import TenForty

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

  wages <- fact DollarsUnit "L15" "wages" "wages" "NJ-1040 line 15: wages (W-2 box 16 State wages, taken as federal wages)"
  interest <- fact DollarsUnit "L16a" "taxable_interest" "taxable-interest" "NJ-1040 line 16a: taxable interest"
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
  otherIncome <- rawFact DollarsUnit "L26" "other_income" "Prepared NJ-1040 line 26 other income"
  exclusions <- rawFact DollarsUnit "L28c" "retirement_exclusions" "Prepared NJ-1040 line 28c pension and other retirement income exclusions"

  -- "If the amount on line 4 is a loss, make no entry" (lines 18, 19, 23).
  l18 <- interior "L18" "business_profits" (max0 business)
  l19 <- interior "L19" "disposition_gains" (max0 (shortTerm .+. longTerm))
  l23 <- interior "L23" "rents_royalties" (max0 rents)
  l27 <-
    interior "L27" "total_income" $
      sumOf [wages, interest, dividends, l18, l19, pensions, partnership, sCorporation, l23, gambling, alimony, otherIncome]
  l29 <-
    keyOutput "L29" "nj_gross_income" "New Jersey gross income" $
      l27 `subtractNotBelowZero` exclusions

  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer 65 or older on December 31 (line 7)"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Spouse 65 or older on December 31 (line 7, joint returns only)"
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Federal dependents (lines 10 and 11)"
  explicitTotal <- factFor DollarsUnit "L30" "personal_exemptions" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total exemption dollars (line 13), at least the lines 6, 7, 10 and 11 the inputs establish"
  let onJointReturn value = byStatusE (byStatus (dollars 0) value (dollars 0) (dollars 0) (dollars 0))
      perPerson amount flag = ifTrue flag (lit amount) (dollars 0)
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

  l41 <- stateFact DollarsUnit "L41" "property_tax_deduction" "Prepared NJ-1040 line 41: the property tax deduction from Worksheet H, when it gives the greater benefit than the $50 property tax credit (instructions, lines 40a-41). Zero when the credit is taken or nothing is claimed." [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (njSource year)
  l42 <-
    keyOutput "L42" "nj_taxable_income_after_property_tax" "New Jersey taxable income" $
      l39 `subtractNotBelowZero` l41

  let scheduleFor single joint = byStatusE (byStatus single joint single joint joint)
      singleId = tableId (njSingleTable year)
      jointId = tableId (njJointTable year)
      taxOn rateSchedule = stateTaxTable [GridRows 100000 50 25] rateSchedule (bracketTax rateSchedule l42) l42
      filingThreshold = byStatusE (fmap lit (byStatus 10000 20000 10000 20000 20000))
  l43 <-
    keyOutput "L43" "nj_tax" "Tax on line 42 (Tax Table below $100,000, else Tax Rate Schedules)" $
      ifPos (l29 .-. filingThreshold) (scheduleFor (taxOn singleId) (taxOn jointId)) (dollars 0)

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

  rejects "nj_other_income" ["other-schedule-1-income"] "NJ-1040 has no line for the federal Schedule 1 other-income aggregate: it may be NJ-exempt (unemployment compensation) or belong on lines 20a-26. Pass 0, and enter the prepared NJ line (20a-26) on the raw graph."
  rejects "nj_tax_exempt_interest" ["tax-exempt-interest"] "NJ-1040 line 16a taxes interest on other states' obligations, which is federally tax-exempt, and line 16b excludes New Jersey's own. tax_exempt_interest cannot say which it is. Pass 0 and add the taxable part to taxable_interest."
  rejects "nj_state_adjustment" ["state-adjustment"] "Graph New Jersey does not read the deprecated state_adjustment."
  declare (NonnegativePublicAmount "medical_expense_deduction")
  declare (NonnegativePublicAmount "property_tax_deduction")
  declare (RequiredWhen "medical_expense_deduction" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "New Jersey has no itemized deduction, and the federal itemized inputs cannot identify its own deductions: pass state_facts.NJ(medical_expense_deduction=...) with NJ-1040 line 31 (Worksheet F: medical expenses over 2% of NJ gross income) and state_facts.NJ(property_tax_deduction=...) with line 41 (Worksheet H), each 0 if not claimed. Needed under the federal Standard election too.")
  declare (RequiredWhen "property_tax_deduction" "state.itemized_deductions.federal_expenses" ["itemized-deductions", "federal-itemized", "state-and-local-taxes"] False "New Jersey has no itemized deduction, and the federal itemized inputs cannot identify its own deductions: state_and_local_taxes mixes income tax, which New Jersey does not allow, with property tax, whose deduction (line 41, Worksheet H) also depends on rent and the choice of the $50 credit. Pass state_facts.NJ(property_tax_deduction=...) with NJ-1040 line 41 and state_facts.NJ(medical_expense_deduction=...) with line 31, each 0 if not claimed. Needed under the federal Standard election too.")
  publicOutput "state_adjusted_gross_income" "L29"
  publicOutput "state_taxable_income" "L42"
  publicOutput "state_tax_bracket" "L42BracketRate"
  publicOutput "state_total_tax" "L54"

  outputs ["L29", "L39", "L42", "L43", "L54", "L66", "L67", "L68", "L42BracketRate"]
