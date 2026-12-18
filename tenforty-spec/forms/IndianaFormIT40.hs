{-# LANGUAGE OverloadedStrings #-}

-- | Indiana Form IT-40, full-year resident return, with Schedules 1, 2, 3 and
-- CT-40 (2024 and 2025).
--
-- Sources, by year (printed booklet pages are the same both years unless
-- noted): Form IT-40 (2024 https://forms.in.gov/Download.aspx?id=16344, 2025
-- id=16914); the IT-40 booklet (2024 id=16379, 2025 id=16915); Schedule 1
-- (2024 id=16352, 2025 id=16932); Schedule 2 (2024 id=16353, 2025 id=16933);
-- Schedule 3 (2024 id=16354, 2025 id=16936); Schedule CT-40 (2024 id=16337,
-- 2025 id=16902).
--
-- * Line 2, Schedule 1 line 3 (booklet p. 13): interest on direct obligations
--   of other states and their subdivisions acquired after December 31, 2011
--   is added back.
-- * Line 4, Schedule 2 (booklet pp. 16-19): line 1, the lesser of rent paid
--   on an Indiana principal residence subject to Indiana property tax and
--   $3,000 ($1,500 married filing separately); line 2, the lesser of Indiana
--   property tax paid on the principal residence and $2,500 ($1,250); line 3,
--   the state tax refund on federal Schedule 1; lines 5 and 6, taxable Social
--   Security and railroad retirement benefits; line 10, the nontaxable part of
--   unemployment compensation.
-- * Line 6, Schedule 3 (booklet pp. 24-26).
-- * Line 8: line 7 times the state rate, whole dollars, 50 cents up (booklet
--   "Rounding Required").
-- * Line 9, Schedule CT-40 (booklet pp. 52-53): line 7 times the rate on the
--   chart on the back of Schedule CT-40 for the county where the filer lived
--   on January 1. A joint couple who lived in different counties splits line 7
--   between columns A and B; that split is not an input.
module IndianaFormIT40
  ( IndianaYear (..),
    indianaFormIT40,
  )
where

import Data.Text (Text)
import FormRefs
import TenForty

data IndianaYear = IndianaYear
  { iyYear :: Int,
    iyTaxRate :: Rational,
    iyPersonalExemption :: Amount Dollars,
    iyAgeExemption :: Amount Dollars,
    iySeniorExemption :: Amount Dollars,
    iyAdditionalChildExemption :: Amount Dollars,
    iySeniorAgiLimit :: Amount Dollars,
    iySeniorAgiLimitSeparate :: Amount Dollars,
    -- | Schedule CT-40 chart: (county code, rate in millionths), codes 1-92.
    iyCountyRateMillionths :: [(Integer, Integer)],
    iyBooklet :: Text,
    iySchedule1 :: Text,
    iySchedule2 :: Text,
    iyScheduleCT40 :: Text
  }

indianaFormIT40 :: IndianaYear -> Either FormError Form
indianaFormIT40 iy = form "in_it40" (iyYear iy) $ do
  -- Line 1: Federal Adjusted Gross Income (from US 1040 Line 11)
  let federalAgi = importForm us1040L11
  l1 <-
    keyOutput "L1" "federal_agi" "Federal adjusted gross income" $
      roundE federalAgi

  -- Line 2: Indiana add-backs (Schedule 1 line 7). Line 3 of Schedule 1 takes
  -- the taxable_exempt_interest part of federal tax-exempt interest; the raw
  -- input carries the other add-backs.
  otherAddBacks <- rawFact DollarsUnit "L2" "in_add_backs" "Indiana add-backs to income other than Schedule 1 line 3"
  exemptInterest <- factFor DollarsUnit "TaxExemptInterest" "tax_exempt_interest" "tax-exempt-interest" allFilingStatuses [Python, Raw] "Federal tax-exempt interest, Form 1040 line 2a"
  taxableExempt <- stateFact DollarsUnit "TaxableExemptInterest" "taxable_exempt_interest" taxableExemptInterestDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (iySchedule1 iy)
  exemptRounded <- interior "TaxExemptInterestRounded" "tax_exempt_interest_rounded" (roundE exemptInterest)
  taxableExemptRounded <- interior "TaxableExemptInterestRounded" "taxable_exempt_interest_rounded" (roundE taxableExempt)
  sch1L3 <- interior "Sch1L3" "oos_municipal_interest_add_back" (smallerOf taxableExemptRounded exemptRounded)
  l2 <- interior "L2_total" "total_add_backs" (roundE otherAddBacks .+. sch1L3)

  -- Line 3: Subtotal
  l3 <-
    interior "L3" "subtotal_with_addbacks" $
      l1 .+. l2

  -- Line 4: Indiana deductions (Schedule 2 line 12).
  let separateOnly whenSeparate others = byStatusE (byStatus others others whenSeparate others others)
  rent <- stateFact DollarsUnit "RentPaid" "rent_paid" rentPaidDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (iySchedule2 iy)
  propertyTax <- stateFact DollarsUnit "PropertyTaxPaid" "property_tax_paid" propertyTaxPaidDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (iySchedule2 iy)
  sch2L1 <- interior "Sch2L1" "renters_deduction" (smallerOf (roundE rent) (separateOnly (dollars 1500) (dollars 3000)))
  sch2L2 <- interior "Sch2L2" "homeowners_property_tax_deduction" (smallerOf (roundE propertyTax) (separateOnly (dollars 1250) (dollars 2500)))
  -- Schedule 2 lines 3, 5, 6 and 10: the part of a positive schedule_1_income
  -- that is not taxable_other_income.
  otherIncome <- factFor DollarsUnit "Schedule1Income" "schedule_1_income" "other-schedule-1-income" allFilingStatuses [Python, Raw] "Federal Schedule 1 other income"
  taxableOther <- stateFact DollarsUnit "TaxableOtherIncome" "taxable_other_income" taxableOtherIncomeDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (iySchedule2 iy)
  otherRounded <- interior "Schedule1IncomeRounded" "schedule_1_income_rounded" (roundE otherIncome)
  otherPositive <- interior "Schedule1IncomePositive" "schedule_1_income_positive" (ifPos otherRounded otherRounded (dollars 0))
  taxableOtherRounded <- interior "TaxableOtherIncomeRounded" "taxable_other_income_rounded" (roundE taxableOther)
  otherExempt <- interior "Schedule1IncomeExempt" "schedule_1_income_exempt" (otherPositive `subtractNotBelowZero` taxableOtherRounded)
  otherDeductions <- rawFact DollarsUnit "L4" "in_deductions" "Indiana deductions from income other than Schedule 2 lines 1, 2, 3, 5, 6 and 10"
  l4 <- interior "L4_total" "total_deductions" (sumOf [sch2L1, sch2L2, otherExempt, roundE otherDeductions])

  -- Line 5: Income after deductions
  l5 <-
    interior "L5" "income_after_deductions" $
      l3 `subtractNotBelowZero` l4

  -- Line 6: Schedule 3 line 7. Computed here: line 1 ($2,000 MFJ, otherwise
  -- \$1,000), line 2 per dependent, line 3 per qualifying child (doubled the
  -- first year), lines 4 and 5 for age 65+. The blind (line 4) and
  -- adopted-child (line 6) amounts have no input. The "exemption_amount" input
  -- is instead the TOTAL of lines 1-6, which replaces the computed amounts when
  -- larger.
  exemptionTotal <- factFor DollarsUnit "L6" "exemption_amount" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Total Schedule 3 line 7 exemption dollars, instead of num_dependents"
  filer65 <- factFor BoolUnit "Filer65" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer age-65 exemption box"
  spouse65 <- factFor BoolUnit "Spouse65" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Spouse age-65 exemption box (MFJ only)"
  dependents <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Schedule IN-DEP dependents (Box 5)"
  let countFact lid field description =
        stateFact CountUnit lid field description [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (iyBooklet iy)
  additionalChildren <-
    countFact "AdditionalChildren" "additional_exemption_children" "Dependent children who qualify for the Schedule 3 line 3 additional exemption: your child, stepchild, foster child or child under your legal guardianship, under 19 at year end or a full-time student under 24 (Schedule IN-DEP Box E)"
  firstTimeChildren <-
    countFact "FirstTimeChildren" "first_time_additional_exemption_children" "Of those children, how many are claimed for the additional exemption for the first time (Schedule IN-DEP Box F), which doubles it for that year"
  let personal = iyPersonalExemption iy
      seniorLimit = byStatusE (fmap lit (byStatus (iySeniorAgiLimit iy) (iySeniorAgiLimit iy) (iySeniorAgiLimitSeparate iy) (iySeniorAgiLimit iy) (iySeniorAgiLimit iy)))
      perAgedPerson =
        lit (iyAgeExemption iy)
          .+. ifPos (seniorLimit .-. l1) (lit (iySeniorExemption iy)) (dollars 0)
      filerAge = ifTrue filer65 perAgedPerson (dollars 0)
      spouseAge =
        byStatusE $
          byStatus (dollars 0) (ifTrue spouse65 perAgedPerson (dollars 0)) (dollars 0) (dollars 0) (dollars 0)
  mandatoryExemptions <-
    interior "MandatoryExemptions" "mandatory_exemptions" $
      sumOf
        [ byStatusE (fmap lit (byStatus personal (2 * personal) personal personal personal)),
          filerAge,
          spouseAge,
          asDollars dependents .*. (lit personal ./. dollars 1),
          asDollars additionalChildren .*. (lit (iyAdditionalChildExemption iy) ./. dollars 1),
          asDollars firstTimeChildren .*. (lit (iyAdditionalChildExemption iy) ./. dollars 1)
        ]
  l6 <-
    interior "L6_total" "total_exemptions" $
      greaterOf mandatoryExemptions (roundE exemptionTotal)

  -- Line 7: Indiana Adjusted Gross Income
  l7 <-
    keyOutput "L7" "in_agi" "Indiana adjusted gross income" $
      l5 `subtractNotBelowZero` l6

  -- Line 8: State adjusted gross income tax, line 7 times the state rate.
  l8 <-
    keyOutput "L8" "in_state_tax" "Indiana state adjusted gross income tax" $
      roundE (l7 .*. rate (iyTaxRate iy))

  -- Line 9: Schedule CT-40 line 7, for one county of residence. Line 3 is
  -- line 7 times the chart rate, rounded half up. The rate is held in
  -- millionths: line 7 x millionths is an exact integer, and dividing it by
  -- 1,000,000 lands exactly on a half-dollar tie when there is one, so the
  -- rounding is exact (a binary product with the decimal rate is not:
  -- tenforty-s48h.77).
  county <- stateFact CountUnit "County" "county_code" countyDescription [(status, ZeroIfAbsent) | status <- allFilingStatuses] False (iyScheduleCT40 iy)
  let countyMillionths =
        foldr
          (\(code, millionths) lower -> ifGte (asDollars county) (dollars (fromIntegral code)) (rate (fromIntegral millionths)) lower)
          (rate 0)
          (reverse (iyCountyRateMillionths iy))
  l9 <-
    keyOutput "L9" "county_tax" "Indiana county tax, Schedule CT-40 line 7" $
      roundE (dollars 1 .*. ((l7 .*. countyMillionths) ./. dollars 1000000))

  -- State and county tax (lines 8 and 9; line 11 less line 10, other taxes,
  -- which are not inputs).
  l10 <-
    keyOutput "L10" "in_total_tax" "Indiana state and county tax (IT-40 lines 8 plus 9)" $
      l8 .+. l9

  -- Line 11: Nonrefundable credits
  l11 <- rawFact DollarsUnit "L11" "nonrefundable_credits" "Nonrefundable credits"

  -- Line 12: Balance of tax after nonrefundable credits
  l12 <-
    interior "L12" "tax_after_credits" $
      l10 `subtractNotBelowZero` roundE l11

  -- Line 13: Use tax
  l13 <- rawFact DollarsUnit "L13" "use_tax" "Use tax"

  -- Line 14: Total tax due
  l14 <-
    keyOutput "L14" "total_tax_due" "Total tax due" $
      l12 .+. roundE l13

  -- Line 15: Indiana tax withheld
  l15 <- rawFact DollarsUnit "L15" "in_tax_withheld" "Indiana income tax withheld"

  -- Line 16: Estimated tax payments
  l16 <- rawFact DollarsUnit "L16" "estimated_payments" "Estimated tax payments"

  -- Line 17: Extension payment
  l17 <- rawFact DollarsUnit "L17" "extension_payment" "Extension payment"

  -- Line 18: Other payments and refundable credits
  l18 <- rawFact DollarsUnit "L18" "other_payments_credits" "Other payments and refundable credits"

  -- Line 19: Total payments and credits
  l19 <-
    keyOutput "L19" "total_payments" "Total payments and credits" $
      sumOf (map roundE [l15, l16, l17, l18])

  -- Line 20: Refund
  _ <-
    keyOutput "L20" "refund" "Refund" $
      l19 `excessOf` l14

  -- Line 21: Amount owed
  _ <-
    keyOutput "L21" "amount_owed" "Amount you owe" $
      l14 `subtractNotBelowZero` l19

  -- Indicator lines for the reported assumptions.
  incomeTaxed <- interior "IncomeTaxed" "income_taxed_indicator" (ifPos l7 (dollars 1) (dollars 0))
  _ <- interior "ReportCountyMissing" "report_county_missing" (ifTrue (present "County") (dollars 0) incomeTaxed)
  _ <- interior "ReportHousingMissing" "report_housing_missing" (ifTrue (present "RentPaid") (dollars 0) (ifTrue (present "PropertyTaxPaid") (dollars 0) incomeTaxed))
  _ <- interior "ReportUsObligationInterest" "report_us_obligation_interest" (ifPos (importForm us1040L2b) incomeTaxed (dollars 0))

  _ <-
    interior "DependentTotalConflict" "dependent_total_conflict" $
      ifPos (asDollars dependents) (roundE exemptionTotal) (dollars 0)
  requireThat (Require "in_additional_children_are_dependents" allFilingStatuses [] [] [LessEqual (IntegerLine "AdditionalChildren") (IntegerLine "Dependents")] "IN additional_exemption_children cannot exceed num_dependents")
  requireThat (Require "in_first_time_children_qualify" allFilingStatuses [] [] [LessEqual (IntegerLine "FirstTimeChildren") (IntegerLine "AdditionalChildren")] "IN first_time_additional_exemption_children cannot exceed additional_exemption_children")
  requireThat (Require "in_one_dependent_source" allFilingStatuses [] [] [LessEqual (IntegerLine "DependentTotalConflict") (IntegerLiteral 0)] "IN takes dependents either from num_dependents with the two child counts, or as the dependent_exemptions total, not both")
  requireThat (Require "in_county_code_on_chart" allFilingStatuses [] [] [LessEqual (IntegerLine "County") (IntegerLiteral 92)] "state_facts.IN.county_code is the two-digit code, 1 to 92, of the Indiana county where the filer lived on January 1, from the chart on the back of Schedule CT-40 (Marion is 49), or 0 when that was outside Indiana (code 00). Codes 94-99 are for the county where you worked and do not set the county tax.")
  requireThat (Require "in_taxable_exempt_interest_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableExemptInterestRounded") (IntegerLine "TaxExemptInterestRounded")] "state_facts.IN.taxable_exempt_interest cannot exceed tax_exempt_interest.")
  requireThat (Require "in_taxable_other_income_bound" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxableOtherIncomeRounded") (IntegerLine "Schedule1IncomePositive")] "state_facts.IN.taxable_other_income cannot exceed a positive schedule_1_income, and must be 0 when schedule_1_income is not positive.")
  declare (RequiredWhen "additional_exemption_children" "state.dependents.count" ["dependent-count"] False "IN returns with dependents need the number of children who qualify for the additional exemption.")
  declare (RequiredWhen "first_time_additional_exemption_children" "state.dependents.count" ["dependent-count"] False "IN returns with dependents need the number of children claimed for the additional exemption for the first time.")
  declare (NonnegativePublicAmount "taxable_exempt_interest")
  declare (NonnegativePublicAmount "taxable_other_income")
  declare (NonnegativePublicAmount "rent_paid")
  declare (NonnegativePublicAmount "property_tax_paid")
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Nonzero tax_exempt_interest requires the part Indiana taxes: interest on other states' and their localities' obligations acquired after 2011 is added back (Schedule 1 line 3), which the federal amount does not identify.")
  declare (RequiredWhen "taxable_other_income" "state.schedule_1_income.federal_amount" ["other-schedule-1-income"] False "Nonzero schedule_1_income requires the part Indiana taxes: state tax refunds, taxable Social Security and railroad retirement benefits, and part of unemployment compensation are deducted (Schedule 2 lines 3, 5, 6 and 10), which the federal aggregate does not identify.")
  publicOutput "state_adjusted_gross_income" "L7"
  publicOutput "state_taxable_income" "L7"
  publicOutput "state_total_tax" "L10"

  outputs
    [ "L1",
      "L7",
      "L8",
      "L9",
      "L10",
      "L14",
      "L19",
      "L20",
      "L21"
    ]
  reportedWhenLine "in.ct40.county_tax_not_included" "state_facts.IN.county_code" "ReportCountyMissing" False "Indiana county tax (Form IT-40 line 9, Schedule CT-40) is not included: state_facts.IN.county_code is not given, so line 9 is taken as 0 and state_total_tax is the state tax (line 8) alone. Nearly every Indiana resident owes county tax, at 0.5% to 3% of Indiana AGI (line 7) depending on the county where the filer lived on January 1. Pass state_facts.IN(county_code=...) with that county's code from the chart on the back of Schedule CT-40 (for example Marion is 49), or 0 if the filer lived outside Indiana on January 1."
  reportedWhenLine "in.schedule_2.lines_1_2.housing_deductions_not_claimed" "state_facts.IN.rent_paid" "ReportHousingMissing" False "No renter's deduction (Schedule 2 line 1, up to $3,000, or $1,500 married filing separately) or homeowner's residential property tax deduction (line 2, up to $2,500, or $1,250) is taken: neither state_facts.IN.rent_paid nor property_tax_paid is given. A filer who rented or owned an Indiana principal residence pays up to about $90 more state tax, plus county tax on the same amount. Pass the one that applies; 0 states there is none."
  reportedWhenLine "in.schedule_2.line_4.us_obligation_interest_taxed" "" "ReportUsObligationInterest" False "Schedule 2 line 4, the deduction for interest on direct U.S. government obligations (U.S. savings bonds, Treasury bills, notes and bonds), is taken as 0: no input says how much of taxable_interest came from them. Indiana does not tax that interest, so if any of it did, state tax is overstated by 3.05% (2024) or 3% (2025) of that amount, plus county tax at the county's rate (tenforty-s48h.91)."
  where
    taxableExemptInterestDescription = "The part of tax_exempt_interest (federal Form 1040 line 2a) that Indiana taxes: interest on direct obligations of states other than Indiana and their political subdivisions acquired after December 31, 2011, added back on Schedule 1 line 3. Interest on Indiana obligations, on obligations acquired before 2012, and on obligations of Puerto Rico, Guam, the Virgin Islands and American Samoa stays exempt. Required whenever tax_exempt_interest is nonzero, because the federal amount does not say which obligations paid it. Nonnegative, at most tax_exempt_interest; 0 is valid."
    taxableOtherIncomeDescription = "The part of schedule_1_income (federal Schedule 1 other income) that Indiana taxes, nonnegative, at most a positive schedule_1_income; 0 is valid. The rest of a positive schedule_1_income is deducted on Schedule 2: the state tax refund reported on federal Schedule 1 line 1 (line 3), taxable Social Security (line 5) and railroad retirement benefits (line 6), and the nontaxable part of unemployment compensation from the Unemployment Compensation Worksheet (line 10). Required whenever schedule_1_income is nonzero, because the federal aggregate does not say how Indiana treats it."
    rentPaidDescription = "Rent paid during the year on the filer's Indiana principal place of residence, where the rented property was subject to Indiana property tax (not government-owned, nonprofit, student or cooperative housing). Schedule 2 line 1 deducts the lesser of this and $3,000 ($1,500 married filing separately). Nonnegative; 0 is valid. Absent, no renter's deduction is taken and that is reported unless property_tax_paid is given."
    propertyTaxPaidDescription = "Indiana property tax paid during the year on the filer's principal place of residence, less any part deducted on federal Schedule C, E or F. Schedule 2 line 2 deducts the lesser of this and $2,500 ($1,250 married filing separately). Leave it out (or 0) when claiming the Lake County residential income tax credit. Nonnegative; 0 is valid. Absent, no homeowner's deduction is taken and that is reported unless rent_paid is given."
    countyDescription = "The two-digit code of the Indiana county where the filer lived on January 1 of the tax year, from the county rate chart on the back of Schedule CT-40 (1 Adams to 92 Whitley; Marion is 49), or 0 when the filer lived outside Indiana on January 1 (code 00; for example military stationed outside Indiana). Schedule CT-40 line 3 is Indiana AGI (IT-40 line 7) times that county's rate, rounded to whole dollars, and enters IT-40 line 9 and state_total_tax. On a joint return both spouses are taken to have lived in that county. Absent, county tax is taken as 0 and that is reported."
