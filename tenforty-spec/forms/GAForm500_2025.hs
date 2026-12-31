-- | Georgia resident Form 500, IT-511 pages 16–18, 21, 24 and Schedule 1.
-- https://dor.georgia.gov/document/document/2025-it-511-individual-income-tax-booklet/download
module GAForm500_2025 (gaForm500_2025) where

import FormRefs
import TablesGA2025
import TenForty

gaForm500_2025 :: Either FormError Form
gaForm500_2025 = form "ga_500" 2025 $ do
  let source = "https://dor.georgia.gov/document/document/2025-it-511-individual-income-tax-booklet/download"
      zero = dollars 0
      one = dollars 1
      yes x = ifPos x one zero
      joint x = byStatusE (byStatus zero x zero zero zero)
      separate x = byStatusE (byStatus zero zero x zero zero)
      policies statuses = [(status, ZeroIfAbsent) | status <- statuses]
      allRows = policies allFilingStatuses
      both = policies [MarriedJoint]
      flag lid name desc rows = stateFact BoolUnit lid name desc rows False source
      given lid field name rows = do
        supplied <- rawFactWithPolicies BoolUnit lid name rows "Whether the state fact was supplied"
        declare (FactPresence field lid)
        pure (ifTrue supplied one zero)
      money lid name desc rows = do
        amount <- stateFact DollarsUnit lid name desc rows False source
        declare (NonnegativePublicAmount name)
        pure (roundE amount)
      bound ident lhs rhs message = requireThat (Require ident allFilingStatuses [] [] [LessEqual (IntegerLine lhs) (IntegerLine rhs)] message)
      needed field ident statuses lid expr reason = do
        _ <- interior lid ident (yes expr)
        declare (RequiredWhenLine field ident statuses lid reason)
      cell lid = interior lid "amount"
      federal = roundE . importForm
  agi <- cell "L8" (federal us1040L11)
  treasury <- money "Treasury" "treasury_interest" "Direct federal obligation interest included in taxable interest" allRows
  muni <- money "Municipal" "taxable_exempt_interest" "Federally exempt interest taxable by Georgia" allRows
  declare (RequiredWhen "taxable_exempt_interest" "state.tax_exempt_interest.federal_amount" ["tax-exempt-interest"] False "Identify the part of the exempt interest from obligations taxable by Georgia.")
  interest <- cell "Bank" (federal us1040L2b)
  _ <- cell "Exempt" (federal us1040L2a)
  _ <- cell "TreasuryRounded" treasury
  _ <- cell "MunicipalRounded" muni
  bound "ga_treasury_bound" "TreasuryRounded" "Bank" "Treasury interest cannot exceed taxable interest."
  bound "ga_taxable_exempt_bound" "MunicipalRounded" "Exempt" "Taxable municipal interest cannot exceed federally exempt interest."
  needed "treasury_interest" "ga.treasury" allFilingStatuses "NeedTreasury" interest "Give direct federal obligation interest included in taxable interest, including zero."
  let investments = sumOf [interest .-. treasury, muni, federal us1040L3b, federal us1040L4b, federal us1040L5b, federal us1040L7, federal usSchedule1L5]
  unearned <- cell "Investment" (roundE (max0 investments))
  earned <- cell "Earned" (roundE (max0 (federal us1040L1z .+. federal usSchedule1L3)))
  olderA <- factFor BoolUnit "OlderA" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer age 65 or older"
  olderB <- factFor BoolUnit "OlderB" "spouse_65_or_older" "spouse-age-65" [MarriedJoint, MarriedSeparate] [Python, Raw] "Spouse age 65 or older"
  overA <- flag "EarlyA" "filer_62_or_older" "Filer aged 62 or older on the Georgia retirement worksheet. Include a January 1 birthday in the following year under the day-before rule. With earnings alone and no eligibility answer the estimate assumes under 62 and no permanent disability, forgoing up to $5,000 of exclusion ($259.50 at 5.19% before rounding)" allRows
  overB <- flag "EarlyB" "spouse_62_or_older" "Spouse aged 62 or older on the Georgia retirement worksheet. Include a January 1 birthday in the following year under the day-before rule. With earnings alone and no eligibility answer the estimate assumes under 62 and no permanent disability, forgoing up to $5,000 of exclusion ($259.50 at 5.19% before rounding)" both
  disabledA <- flag "DisabledA" "filer_disabled" "Filer permanently and totally disabled throughout the year, unable to do any gainful work" allRows
  disabledB <- flag "DisabledB" "spouse_disabled" "Spouse permanently and totally disabled throughout the year, unable to do any gainful work" both
  statedA <- given "EarlyAGiven" "filer_62_or_older" "filer_age_supplied" allRows
  statedB <- given "EarlyBGiven" "spouse_62_or_older" "spouse_age_supplied" both
  answerA <- given "DisabledAGiven" "filer_disabled" "filer_disability_supplied" allRows
  answerB <- given "DisabledBGiven" "spouse_disabled" "spouse_disability_supplied" both
  birthdayA <- flag "AnniversaryA" "filer_turns_65_january_1" "Filer turns 65 on January 1, 2026" allRows
  birthdayB <- flag "AnniversaryB" "spouse_turns_65_january_1" "Spouse turns 65 on January 1, 2026" both
  anniversary <- flag "BirthdayReading" "use_anniversary" "Use the birthday instead of the day before for the January 1 age test" allRows
  janA <- flag "JanuaryA" "filer_turns_62_january_1" "Filer turns 62 on January 1, 2026" allRows
  janB <- flag "JanuaryB" "spouse_turns_62_january_1" "Spouse turns 62 on January 1, 2026" both
  let early jan over = ifTrue jan (ifTrue anniversary zero one) (ifTrue over one zero)
      earlyA = early janA overA
      earlyB = early janB overB
      birthday = ifTrue janA one (ifTrue janB one (ifTrue birthdayA one (ifTrue birthdayB one zero)))
      anniversaryA = ifTrue anniversary (ifTrue birthdayA one zero) zero
      anniversaryB = ifTrue anniversary (ifTrue birthdayB one zero) zero
  hasPay <- given "PayGiven" "filer_earned_income" "filer_earned_supplied" both
  hasShare <- given "ShareGiven" "filer_investment_income" "filer_investment_supplied" both
  let tier override older eligible disabled = ifTrue older (ifPos override (dollars 35000) (dollars 65000)) (ifPos eligible (dollars 35000) (ifTrue disabled (dollars 35000) zero))
      first = tier anniversaryA olderA earlyA disabledA
      second = joint (tier anniversaryB olderB earlyB disabledB)
      possible = first .+. second
  share <- money "Share" "filer_investment_income" "Filer's share of Schedule 1 retirement worksheet unearned income, including half of jointly held amounts" both
  pay <- money "Pay" "filer_earned_income" "Filer's share of earned income before the $5,000 retirement limit" both
  _ <- cell "ShareRounded" share
  _ <- cell "PayRounded" pay
  bound "ga_share_bound" "ShareRounded" "Investment" "Filer investment income cannot exceed the eligible household total."
  bound "ga_pay_bound" "PayRounded" "Earned" "Filer earned income cannot exceed household earned income."
  let ownerA = ifPos hasShare share unearned
      ownerB = ifPos hasShare (unearned .-. share) unearned
      needAge older = ifTrue older zero
      needDisability older eligible amount = ifPos eligible zero (needAge older amount)
  needed "filer_62_or_older" "ga.filer_age" allFilingStatuses "NeedAgeA" (ifTrue janA zero (needAge olderA ownerA)) "The retirement exclusion on investment or retirement income depends on the filer's age."
  needed "spouse_62_or_older" "ga.spouse_age" [MarriedJoint] "NeedAgeB" (ifTrue janB zero (needAge olderB ownerB)) "The retirement exclusion depends on the spouse's age."
  needed "filer_disabled" "ga.filer_disability" allFilingStatuses "NeedDisabilityA" (needDisability olderA earlyA ownerA) "A filer under 62 can qualify through permanent disability."
  needed "spouse_disabled" "ga.spouse_disability" [MarriedJoint] "NeedDisabilityB" (needDisability olderB earlyB ownerB) "A spouse under 62 can qualify through permanent disability."
  deny <- flag "Gainful" "disabled_wages_gainful" "Treat earnings before age 62 as evidence of gainful work despite a disability answer" allRows
  let affected older eligible disabled wages = ifTrue older zero (ifPos eligible zero (ifTrue disabled (yes wages) zero))
      restrict cap applies = ifTrue deny (ifPos applies zero cap) cap
      disputed = affected olderA earlyA disabledA earned .+. affected olderB earlyB disabledB earned
      needSplit = ifTrue deny disputed zero
      splitLimit cap = ifPos (smallerOf first second) (cap `subtractNotBelowZero` smallerOf first second) cap
  needed "filer_investment_income" "ga.investment_owner" [MarriedJoint] "NeedShare" (ifPos possible (smallerOf unearned (greaterOf needSplit (splitLimit (unearned .+. smallerOf earned (dollars 5000))))) zero) "Allocate investment and retirement income to the spouse who received it."
  needed "filer_earned_income" "ga.earned_owner" [MarriedJoint] "NeedPay" (ifPos needSplit earned (ifPos possible (ifPos (smallerOf first second) (ifPos (splitLimit (unearned .+. earned)) earned (earned `subtractNotBelowZero` dollars 5000)) earned) zero)) "The earned-income exclusion is limited separately for each spouse."
  let exclude cap wages income = smallerOf cap (income .+. smallerOf wages (dollars 5000))
      earnedB = joint (earned .-. pay)
      incomeB = joint (unearned .-. share)
      affectedA = affected olderA earlyA disabledA (earned .-. earnedB)
      affectedB = affected olderB earlyB disabledB earnedB
  _ <- cell "DisExcluded" (ifTrue deny zero (yes (affectedA .+. affectedB)))
  _ <- cell "DisGainful" (ifTrue deny (yes (affectedA .+. affectedB)) zero)
  reportedWhenLine "ga.retirement.disabled_excluded" "" "DisExcluded" False "DIS_WAGES_EXCLUDED applies the disability exclusion despite earnings. Set disabled_wages_gainful=True to treat earnings as gainful work."
  reportedWhenLine "ga.retirement.disabled_gainful" "" "DisGainful" False "DIS_WAGES_NOT_EXCLUDED treats earnings as gainful work and denies the disability exclusion to that earner."
  rieA <- cell "RieA" (exclude (restrict first affectedA) (earned .-. earnedB) (unearned .-. incomeB))
  rieB <- cell "RieB" (exclude (restrict second affectedB) earnedB incomeB)
  change <- cell "L9" (muni .-. sumOf [treasury, federal us1040L6b, rieA, rieB])
  adjusted <- cell "L10" (agi .+. change)
  let item = importForm us1040UsesItemized
  spouseItem <- flag "SpouseItem" "spouse_itemizes" "Spouse itemizes on a separate Georgia return" (policies [MarriedSeparate])
  needed "spouse_itemizes" "ga.spouse_election" [MarriedSeparate] "NeedElection" (one .-. item) "The standard deduction requires a separate spouse who does not itemize."
  _ <- cell "Conflict" (roundE (separate (ifTrue spouseItem (one .-. item) zero)))
  requireThat (Require "ga_separate_election" [MarriedSeparate] [] [] [LessEqual (IntegerLine "Conflict") (IntegerLiteral 0)] "A separate filer whose spouse itemizes must itemize too.")
  salt <- cell "Taxes" (federal usScheduleAL7)
  classified <- flag "TaxesClassified" "georgia_or_sales_only" "Schedule A taxes are Georgia income tax or sales tax and property taxes only, with no other adjustments" allRows
  needed "georgia_or_sales_only" "ga.tax_breakdown" allFilingStatuses "NeedTaxes" (ifPos item salt zero) "Georgia line 12b needs the breakdown of taxes."
  _ <- cell "TaxConflict" (roundE (ifTrue classified zero (ifPos item (yes salt) zero)))
  requireThat (Require "ga_taxes" allFilingStatuses [] [] [LessEqual (IntegerLine "TaxConflict") (IntegerLiteral 0)] "Other tax and investment expense adjustments are outside this Georgia estimate.")
  useFederal <- flag "FederalSalt" "use_federal_salt" "Use the federal amount instead of the IT-511 Georgia SALT limit" allRows
  perReturn <- flag "PerReturn" "one_itemizer_credit" "Apply one itemizer credit limit to a joint return" both
  down <- flag "HalfDown" "drop_half_dollar" "Drop exact half dollars on line 16" allRows
  standard <- cell "L11" (ifPos item zero (byStatusE (fmap lit gaStandardDeduction2025)))
  gross <- cell "L12a" (ifPos item (federal usScheduleAL17) zero)
  adjustment <- cell "L12b" (ifPos item (ifTrue useFederal zero (salt `subtractNotBelowZero` (dollars 10000 .-. separate (dollars 5000)))) zero)
  allowed <- cell "L12c" (gross .-. adjustment)
  deps <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Georgia dependents"
  explicit <- factFor DollarsUnit "Exemptions" "dependent_exemptions" "dependent-exemption-amount" allFilingStatuses [Python, Raw] "Form 500 line 14 total"
  exemptions <- cell "L14" (greaterOf (roundE explicit) (asDollars deps .*. rate 4000))
  taxable <- cell "L15c" (adjusted .-. sumOf [standard, allowed, exemptions])
  let raw = max0 taxable .*. rate gaTaxRate2025
      whole = floorE raw
      half = one .*. rate 0.5
  tax <- cell "L16" (ifTrue down (ifPos (raw .-. whole .-. half) (whole .+. one) whole) (roundE raw))
  credit <- cell "L19" (ifPos item (smallerOf tax (dollars 300 .+. joint (ifTrue perReturn zero (dollars 300)))) zero)
  -- IT-511 pp. 17 and 35. The worksheet counts natural and adopted children.
  claim <- flag "LowClaim" "low_income_credit" "Claim Georgia line 17 by December 31, 2026 as an eligible resident, neither claimable on another return nor incarcerated" allRows
  claimed <- given "ClaimGiven" "low_income_credit" "low_credit_supplied" allRows
  children <- stateFact CountUnit "Children" "low_credit_children" "Natural and legally adopted dependent children for line 17, excluding unborn children" allRows False source
  separateLimit <- money "JointLimit" "low_credit_joint_limit" "Available Georgia line 17 credit under the joint-return limit" (policies [MarriedSeparate])
  let unit lower value = ifGte agi (dollars lower) (dollars value)
      lowRate = unit 20000 0 (unit 15000 5 (unit 10000 8 (unit 8000 14 (unit 6000 20 (dollars 26)))))
      active = ifTrue claim (smallerOf lowRate (tax .-. credit)) zero
      senior older override = ifTrue older (ifPos override zero one) zero
      adults = sumOf [one, joint one, senior olderA anniversaryA, joint (senior olderB anniversaryB)]
  _ <- cell "AvailableChildren" (roundE (floorE (exemptions .*. rate 0.00025)))
  bound "ga_children_bound" "Children" "AvailableChildren" "The line 17 child count cannot exceed the number of Georgia dependents."
  needed "low_credit_children" "ga.low_children" allFilingStatuses "NeedChildren" (smallerOf active exemptions) "State the number of Georgia dependents who are natural or legally adopted children."
  needed "low_credit_joint_limit" "ga.low_limit" [MarriedSeparate] "NeedLimit" active "A separate return must apply the available joint Georgia credit limit."
  count <- cell "L17a" (ifTrue claim (adults .+. asDollars children) zero)
  each <- cell "L17b" (ifTrue claim lowRate zero)
  let low = count .*. (each ./. one)
  allowedLow <- cell "L17c" (ifPos (separate one) (smallerOf low separateLimit) low)
  liability <- cell "L23" (tax `subtractNotBelowZero` (credit .+. allowedLow))
  _ <- cell "ReportLow" (ifPos claimed zero (yes (smallerOf lowRate liability)))
  reportedWhenLine "ga.low_income_credit.not_claimed" "state_facts.GA.low_income_credit" "ReportLow" False "Georgia line 17 is left out. With federal AGI below $20,000 an eligible resident can claim the low-income credit with state_facts.GA(low_income_credit=True)."

  let assumed cap age disability = ifPos cap zero (ifPos (smallerOf age disability) zero one)
      report cap age disability payAmount = ifPos liability (ifPos payAmount (assumed cap age disability) zero) zero
  _ <- cell "ReportA" (report first statedA answerA (ifPos hasPay pay earned))
  _ <- cell "ReportB" (joint (report second statedB answerB (ifPos hasPay earnedB earned)))
  _ <- cell "ReportDayBefore" (ifTrue anniversary zero birthday)
  reportedWhenLine "ga.retirement.day_before" "" "ReportDayBefore" False "AGE_DAYBEFORE counts age on the day before a January 1 birthday under general Georgia law. No Georgia income tax ruling addresses this test."
  _ <- cell "ReportAge" (ifTrue anniversary birthday zero)
  reportedWhenLine "ga.retirement.anniversary" "" "ReportAge" False "AGE_ANNIVERSARY uses age on the birthday for a January 1 birthday, even when the federal age box is checked."
  _ <- cell "ReportItem" (yes credit)
  _ <- cell "ReportTie" (ifPos (greaterOf (raw .-. whole .-. half) (whole .+. half .-. raw)) zero one)
  reportedWhenLine "ga.tax.half_dollar" "" "ReportTie" False "Line 16 rounds exact half dollars up unless drop_half_dollar is selected."
  _ <- cell "ReportSalt" (ifPos item (yes (salt `subtractNotBelowZero` (dollars 10000 .-. separate (dollars 5000)))) zero)
  reportedWhenLine "ga.retirement.filer_earned" "state_facts.GA.filer_62_or_older" "ReportA" False "Georgia treats the filer as under 62 and not permanently disabled. Otherwise Schedule 1 excludes up to $5,000 of this person's earnings, worth up to $259.50 at 5.19%. Supply filer_62_or_older or filer_disabled."
  reportedWhenLine "ga.retirement.spouse_earned" "state_facts.GA.spouse_62_or_older" "ReportB" False "Georgia treats the spouse as under 62 and not permanently disabled. Otherwise Schedule 1 excludes up to $5,000 of this person's earnings, worth up to $259.50 at 5.19%. Supply spouse_62_or_older or spouse_disabled."
  reportedWhenLine "ga.itemizer_credit_claimed_in_full" "" "ReportItem" False "Georgia line 19 claims the full itemizer credit up to line 16. The joint limit is $600 unless one_itemizer_credit selects $300."
  reportedWhenLine "ga.schedule_a.salt" "" "ReportSalt" False "Georgia line 12b applies the IT-511 SALT limit unless use_federal_salt selects the federal amount."
  planningNeedsOwner "ga_owner" [MarriedJoint] ["wages", "business-income", "taxable-interest", "ordinary-dividends", "long-term-gain", "short-term-gain", "rental-income"] "Joint Georgia planning needs the owner of the income change."
  publicOutput "state_adjusted_gross_income" "L10"
  publicOutput "state_taxable_income" "L15c"
  publicOutput "state_total_tax" "L23"
  outputs ["L8", "L9", "L10", "L11", "L12a", "L12b", "L12c", "L14", "L15c", "L16", "L17a", "L17b", "L17c", "L19", "L23"]
