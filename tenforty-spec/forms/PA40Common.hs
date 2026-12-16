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
import TenForty

paSource :: Text
paSource = "PA-40 IN 2024/2025 pp. 4, 14-21 and 39; PA-40 SP IN 2024/2025 pp. 1-6; docs/validation/derivations/pa-2024-2025.md"

taxableExemptInterestDescription :: Text
taxableExemptInterestDescription =
  "The part of tax_exempt_interest (federal Form 1040 line 2a) that Pennsylvania taxes: interest and exempt-interest dividends from obligations of other states and their subdivisions. Interest from direct obligations of Pennsylvania, its political subdivisions and the U.S. government is PA-exempt (PA-40 IN, Line 2). The PA-taxable part is added to PA-40 line 2; the rest is nontaxable interest counted in Schedule SP eligibility income (line 2). Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it. At most tax_exempt_interest."

pa40 :: Int -> Either FormError Form
pa40 year = form "pa_40" year $ do
  -- PA-40 IN p. 4: show money amounts in whole dollars, $0.50 and over up.
  -- Each entry is rounded before the line sums.
  w2 <- fact DollarsUnit "L1a" "gross_compensation" "wages" "Gross compensation from W-2"
  -- PA Personal Income Tax Guide, Gross Compensation: incentive stock options
  -- are PA compensation at exercise; federal Form W-2 box 1 excludes them.
  options <- fact DollarsUnit "L1aStockOptions" "incentive_stock_options" "incentive-stock-option-gain" "Incentive stock option spread at exercise, PA compensation"
  _ <- interior "L1aStockOptionsRounded" "incentive_stock_options_rounded" (roundE options)
  l1b <- rawFact DollarsUnit "L1b" "unreimbursed_expenses" "Unreimbursed employee business expenses"
  l1c <-
    keyOutput "L1c" "net_compensation" "Net compensation" $
      roundE (w2 .+. options) `subtractNotBelowZero` roundE l1b

  interest <- fact DollarsUnit "L2Federal" "federal_taxable_interest" "taxable-interest" "Federally taxable interest"
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "L2TaxableExempt" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False paSource
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (RequiredWhen "taxable_exempt_interest" "state.pa.tax_exempt_interest" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Pennsylvania taxes (other states' obligations), which the federal amount does not identify.")
  exemptRounded <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  taxableExemptRounded <- interior "L2TaxableExemptRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  l2 <- keyOutput "L2" "interest_income" "Interest income" (roundE interest .+. minE taxableExemptRounded exemptRounded)

  l3 <- fact DollarsUnit "L3" "dividend_income" "ordinary-dividends" "Dividend income"
  l4 <- fact DollarsUnit "L4" "business_income" "business-income" "Net income or loss from business operations"
  -- PA-40 IN p. 17: PA does not distinguish long- and short-term gains.
  shortTerm <- fact DollarsUnit "L5ShortTerm" "short_term_gain" "short-term-gain" "Net short-term gain or loss"
  longTerm <- fact DollarsUnit "L5LongTerm" "long_term_gain" "long-term-gain" "Net long-term gain or loss"
  l5 <- keyOutput "L5" "property_gain" "Net gain or loss from disposition of property" (roundE (shortTerm .+. longTerm))
  l6 <- fact DollarsUnit "L6" "rental_income" "rental-income" "Net income or loss from rents, royalties, patents, copyrights"
  l7 <- rawFact DollarsUnit "L7" "estate_trust_income" "Estate or trust income"
  l8 <- rawFact DollarsUnit "L8" "gambling_winnings" "Gambling and lottery winnings"

  -- PA-40 line 9: add only the positive class amounts; a loss in one class
  -- never reduces another (PA-40 IN pp. 15 and 20).
  l9 <-
    keyOutput "L9" "total_pa_taxable_income" "Total PA taxable income" $
      sumOf [max0 l1c, max0 l2, max0 (roundE l3), max0 (roundE l4), max0 l5, max0 (roundE l6), max0 (roundE l7), max0 (roundE l8)]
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
  dependents <- rawFactWithPolicies CountUnit "L19b" "dependent_children" [(status, ZeroIfAbsent) | status <- allFilingStatuses] "Schedule SP dependent children (PA-40 line 19b)"
  otherEligibility <- rawFact DollarsUnit "SPOtherEligibilityIncome" "other_eligibility_income" "Prepared Schedule SP lines 3-10 and any other line 2 amounts"
  -- Married filing separately uses both spouses' eligibility income
  -- (Table 2, SP IN p. 1); only a raw graph caller can supply the spouse's.
  spouseEligibility <- rawFact DollarsUnit "SPSpouseEligibilityIncome" "spouse_eligibility_income" "Prepared Schedule SP column C spouse eligibility income, married filing separately"
  let exemptNontaxable = max0 (exemptRounded .-. taxableExemptRounded)
  l20 <-
    keyOutput "L20" "eligibility_income" "Schedule SP line 11 total eligibility income" $
      sumOf [l9, exemptNontaxable, roundE otherEligibility, byStatusE (byStatus (dollars 0) (dollars 0) (roundE spouseEligibility) (dollars 0) (dollars 0))]
  -- Eligibility Income Tables 1 and 2: $6,500 for one person, $13,000 for a
  -- married couple, plus $9,500 per dependent child (PA PIT Guide, Tax
  -- Forgiveness, "Add $9,500 for each additional dependent"); each further
  -- \$250 lowers the forgiveness by ten points.
  let children = max0 (roundE (asDollars dependents))
      claimantBase = byStatusE (fmap dollars (byStatus 6500 13000 13000 6500 6500))
  base <- interior "SPTableBase" "eligibility_table_base" (claimantBase .+. children .*. rate 9500)
  let notExceeding step = ifGte (base .+. dollars (250 * step)) l20 (dollars 1) (dollars 0)
  tenths <- interior "SPForgivenessTenths" "forgiveness_tenths" (sumOf [notExceeding step | step <- [0 .. 9]])
  l22 <- rawFact DollarsUnit "L22" "resident_credit" "Resident credit"
  netLiability <- interior "SP14" "net_pa_tax_liability" (l12 `subtractNotBelowZero` roundE l22)
  l21 <-
    keyOutput "L21" "tax_forgiveness_credit" "Tax forgiveness credit from Schedule SP" $
      roundE (dollars 1 .*. ((netLiability .*. (tenths ./. dollars 1)) ./. dollars 10))
  _ <- keyOutput "PATax" "pa_tax_after_forgiveness" "PA tax liability less the Tax Forgiveness Credit" (l12 `subtractNotBelowZero` l21)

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
  _ <- keyOutput "L29" "overpayment" "Overpayment" (l24 `excessOf` (l12 .+. roundE l25))

  outputs ["L1c", "L2", "L5", "L9", "L11", "L12", "L20", "L21", "PATax", "L24", "L26", "L28", "L29"]
  publicOutput "state_adjusted_gross_income" "L9"
  publicOutput "state_taxable_income" "L11"
  publicOutput "state_total_tax" "L12"
  rejects "pa_other_income" ["other-schedule-1-income"] "PA classifies Schedule 1 other income by its source: some is compensation (PA-40 line 1a) or gambling and lottery winnings (line 8), some is not PA-taxable, and alimony is Schedule SP eligibility income. The aggregate does not identify the PA amount. Use the raw PA-40 lines for it."
  requireThat (Require "pa_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "L2TaxableExemptRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.PA.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "pa_incentive_stock_options_nonnegative" allFilingStatuses [] [] [LessEqual (IntegerLiteral 0) (IntegerLine "L1aStockOptionsRounded")] "PA compensation from incentive stock options is the nonnegative spread at exercise; a negative incentive_stock_option_gains has no PA-40 meaning.")
