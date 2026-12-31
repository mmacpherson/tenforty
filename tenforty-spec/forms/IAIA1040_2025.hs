{-# LANGUAGE OverloadedStrings #-}

module IAIA1040_2025
  ( iaIA1040_2025,
  )
where

import FormRefs
import TablesIA2025
import TenForty

iaIA1040_2025 :: Either FormError Form
iaIA1040_2025 = form "ia_ia1040" 2025 $ do
  -- 2025 IA 1040 expanded instructions steps 3–6, 41-145, 41-146.
  let source = "https://revenue.iowa.gov/media/4435/download?inline"
      cell k = interior k "amount"
      zero = dollars 0
      one = dollars 1
      yes x = ifPos x one zero
      status s j m h q = byStatusE (fmap dollars (byStatus s j m h q))
      single = status 1 0 0 0 0
      separate = status 0 0 1 0 0
      joint x = byStatusE (byStatus zero x zero zero zero)
      box x = ifTrue x one zero
      allRows = [(st, ZeroIfAbsent) | st <- allFilingStatuses]
      mfs = [(MarriedSeparate, ZeroIfAbsent)]
      amount lid name desc rows = stateFact DollarsUnit lid name desc rows False source
      money lid name desc = do
        x <- amount lid name desc allRows
        declare (NonnegativePublicAmount name)
        pure (roundE x)
      flag lid name desc rows = box <$> stateFact BoolUnit lid name desc rows False source
      needed field ident statuses lid expr reason = do
        _ <- interior lid ident (yes expr)
        declare (RequiredWhenLine field ident statuses lid reason)
      bound ident lhs rhs message = requireThat (Require ident allFilingStatuses [] [] [LessEqual (IntegerLine lhs) rhs] message)
      regular x = roundE (max0 x .*. rate iaTaxRate2025)
  -- The combined key is unique only for four-digit district codes.
  let location k name desc = stateFact CountUnit k name desc [(st, Required) | st <- allFilingStatuses] False "https://revenue.iowa.gov/media/4382/download?inline"
  county <- location "County" "county" "Iowa residence county code on December 31"
  school <- location "District" "district" "School district number on December 31"
  bound "ia_district_digits" "District" (IntegerLiteral 9999) "Iowa district must be a four-digit code."
  bound "ia_county_digits" "County" (IntegerLiteral 99) "Iowa county must be a two-digit code."
  key <- cell "Residence" (asDollars county .*. rate 10000 .+. asDollars school)
  -- The balanced search returns a county/district code followed by the two
  -- percentage digits. Removing the requested prefix leaves a value in
  -- [0,99] exactly when the requested pair is on the chart.
  let search [] = zero .-. one
      search [(k, v)] = dollars (fromIntegral (100 * k + v))
      search rows =
        let (left, right) = splitAt (length rows `div` 2) rows
         in case right of
              (k, _) : _ -> ifGte key (dollars (fromIntegral k)) (search right) (search left)
              [] -> zero .-. one
  district <- cell "Percent" (roundE (search iaSurtax2025 .-. key .*. rate 100))
  requireThat (Require "ia_district_pair" allFilingStatuses [] [] [LessEqual (IntegerLiteral 0) (IntegerLine "Percent"), LessEqual (IntegerLine "Percent") (IntegerLiteral 99)] "Iowa county and district must be a pair on the 2025 surtax chart.")
  ageA <- factFor BoolUnit "AgeA" "filer_65_or_older" "filer-age-65" allFilingStatuses [Python, Raw] "Filer 65 or older"
  ageB <- factFor BoolUnit "AgeB" "spouse_65_or_older" "spouse-age-65" allFilingStatuses [Python, Raw] "Spouse 65 or older"
  blindA <- factFor BoolUnit "BlindA" "filer_blind" "filer-blind" allFilingStatuses [Python, Raw] "Filer blind"
  blindB <- factFor BoolUnit "BlindB" "spouse_blind" "spouse-blind" allFilingStatuses [Python, Raw] "Spouse blind"
  deps <- factFor CountUnit "Dependents" "dependents" "dependent-count" allFilingStatuses [Python, Raw] "Dependents"
  let dependents = asDollars deps
      ages = box ageA .+. joint (box ageB)
      boxes = ages .+. box blindA .+. joint (box blindB)
  december <- flag "December" "senior_dec31" "At least one filer turned 65 by December 31, excluding January 1 birthdays in the next year" allRows
  needed "senior_dec31" "ia.senior" allFilingStatuses "NeedDecember" ages "Iowa uses December 31 age for the income thresholds."
  _ <- cell "InvalidDecember" (roundE (december .-. ages))
  bound "ia_december_box" "InvalidDecember" (IntegerLiteral 0) "A filer aged 65 on December 31 must check a federal age box."
  partnerAge <- flag "PartnerAge" "partner_senior" "Separate spouse aged 65 or older on December 31" mfs
  needed "partner_senior" "ia.spouse_age" [MarriedSeparate] "NeedPartnerAge" (ifPos december zero separate) "Iowa alternate tax depends on both ages."
  let senior = greaterOf december partnerAge
  treasury <- money "Treasury" "treasury" "Direct federal obligations in taxable interest"
  muni <- money "Municipal" "municipal" "Federally exempt interest taxable by Iowa"
  pension <- money "Retirement" "eligible_pension" "Taxable IRA and pension income eligible for Iowa subtraction"
  books <- money "Books" "textbooks" "Eligible K-12 tuition and textbooks for one dependent"
  _ <- cell "Interest" (roundE (importForm us1040L2b))
  _ <- cell "ExemptInterest" (roundE (importForm us1040L2a))
  _ <- cell "Distributions" (roundE (importForm us1040L4b .+. importForm us1040L5b))
  _ <- cell "TreasuryRounded" treasury
  bound "ia_treasury" "TreasuryRounded" (IntegerLine "Interest") "Treasury interest exceeds taxable interest."
  _ <- cell "MunicipalRounded" muni
  bound "ia_municipal" "MunicipalRounded" (IntegerLine "ExemptInterest") "Taxable municipal interest exceeds exempt interest."
  _ <- cell "RetirementRounded" pension
  bound "ia_retirement" "RetirementRounded" (IntegerLine "Distributions") "The retirement subtraction exceeds taxable distributions."
  needed "treasury" "ia.treasury" allFilingStatuses "NeedTreasury" (importForm us1040L2b) "Identify Treasury interest including zero."
  needed "municipal" "ia.municipal" allFilingStatuses "NeedMunicipal" (importForm us1040L2a) "Identify Iowa-taxable municipal interest including zero."
  needed "eligible_pension" "ia.retirement" allFilingStatuses "NeedPension" (importForm us1040L4b .+. importForm us1040L5b) "Give eligible retirement income including zero."
  _ <- cell "BooksWithoutDependent" (roundE (ifPos dependents zero books))
  bound "ia_textbooks" "BooksWithoutDependent" (IntegerLiteral 0) "Iowa K-12 expenses require a dependent."
  partner <- roundE <$> amount "PartnerIncome" "partner_income" "Other spouse's worksheet line 1g" mfs
  partnerTaxable <- roundE <$> amount "PartnerTaxable" "partner_taxable" "Other spouse's Iowa line 4" mfs
  capChoice <- flag "CapDeduction" "cap_deduction" "Limit the deduction add-back to nonnegative federal AGI (default). False restores the full deduction" allRows
  supplied <- rawFactWithPolicies BoolUnit "CapGiven" "cap_deduction_supplied" allRows "Whether the add-back choice was supplied"
  declare (FactPresence "cap_deduction" "CapGiven")
  let capped = ifTrue supplied capChoice one
  columnB <- flag "ColumnB" "column_b" "Receive the remainder on worksheet 41-145 line 11" mfs
  once <- flag "Once" "round_once" "Round combined tax once instead of entering whole dollars on each line" allRows
  let agi = importForm us1040L11
  _ <- cell "PartnerBase" partnerTaxable
  _ <- cell "PartnerAdjusted" partner
  bound "ia_partner_amounts" "PartnerBase" (IntegerLine "PartnerAdjusted") "The other spouse's taxable amount cannot exceed worksheet line 1g."
  _ <- keyOutput "L1c" "federal_agi" "Federal AGI" (agi .+. zero)
  deduction <- cell "L1d" (roundE (importForm us1040L12final))
  enhanced <- cell "L1f" (roundE (importForm usSchedule1AL37 .+. importForm usForm8995L16))
  base <- cell "L2" (roundE (agi .-. importForm us1040L14))
  changes <- cell "L3" (muni .-. sumOf [treasury, pension, roundE (importForm us1040L6b)])
  taxable <- keyOutput "L4" "ia_taxable_income" "Signed Iowa taxable income" (base .+. changes)
  let addBack = ifPos capped (smallerOf deduction (max0 (roundE agi))) deduction
  income <- cell "Adjusted" (sumOf [taxable, addBack, enhanced])
  let combined = income .+. partner
      individual = ifPos single (ifPos senior (dollars 24000) (dollars 9000)) (dollars 9000)
      family = ifPos senior (dollars 32000) (dollars 13500)
      exempt = ifPos single (ifGte individual income one zero) (ifPos separate (ifGte (dollars 9000) income (ifGte (dollars 13500) combined one zero) zero) (ifGte family income one zero))
  hasIncome <- rawFactWithPolicies BoolUnit "IncomeGiven" "partner_income_supplied" mfs "Separate spouse's line 1g supplied"
  hasTaxable <- rawFactWithPolicies BoolUnit "TaxableGiven" "partner_taxable_supplied" mfs "Separate spouse's line 4 supplied"
  declare (FactPresence "partner_income" "IncomeGiven")
  declare (FactPresence "partner_taxable" "TaxableGiven")
  -- For nonnegative spouse income Y, line 4 of that spouse is at most
  -- Y. The excess of alternate over combined regular tax therefore
  -- grows by at least .005 Y from this lower bound at Y = 0.
  let margin = (income .-. family) .*. rate 43 .-. max0 taxable .*. rate 38
      invariant = ifPos income (ifGte margin zero one zero) (ifPos taxable zero one)
      needPartner = ifPos separate (one .-. invariant) zero
  needed "partner_income" "ia.spouse_income" [MarriedSeparate] "NeedPartner" (needPartner .+. box hasTaxable) "Give the other spouse's adjusted Iowa income for 41-145."
  needed "partner_taxable" "ia.spouse_taxable" [MarriedSeparate] "NeedTaxable" (needPartner .+. box hasIncome) "Give the other spouse's Iowa line 4 for 41-145."
  _ <- cell "Exempt" exempt
  ordinary <- cell "Regular" (regular taxable)
  alternate <- cell "Alternate" (roundE ((combined `subtractNotBelowZero` family) .*. rate 0.043))
  -- Worksheet 41-145 lines 9–10 use the filer's share to 0.1%.
  -- Column B always receives line 6 less line 10, even on a half-dollar tie.
  let columnA = ifPos columnB partner income
      mills = ifPos combined (roundE (dollars 1000 .*. (columnA ./. combined))) zero
      split amountToDivide enter =
        let line10 = enter (amountToDivide .*. (mills ./. dollars 1000))
         in ifPos columnB (amountToDivide .-. line10) line10
      combinedRegular = roundE ((max0 taxable .+. max0 partnerTaxable) .*. rate iaTaxRate2025)
      paired = ifPos (combinedRegular .-. alternate) (split alternate roundE) ordinary
  needed "column_b" "ia.worksheet_column" [MarriedSeparate] "NeedColumn" (ifPos separate (ifPos exempt zero (combinedRegular .-. alternate)) zero) "State whether this is the second spouse on the joint alternate worksheet."
  tax <- cell "L5" (ifPos exempt zero (ifPos single ordinary (ifPos separate paired (smallerOf ordinary alternate))))
  credits <- cell "L8" (((status 1 2 1 2 1 .+. dependents) .*. rate 40) .+. boxes .*. rate 20)
  tuition <- cell "L9" (roundE (smallerOf books (dollars 2000) .*. rate 0.25))
  total <- cell "L11" (credits .+. tuition)
  let balance = tax `subtractNotBelowZero` total
  reduced <- cell "L12" (ifPos single (smallerOf balance (income `subtractNotBelowZero` individual)) balance)
  net <- cell "L18" (reduced .+. zero)
  surtax <- cell "L19" (roundE (net .*. (district ./. dollars 100)))
  byLine <- cell "ByLine" (net .+. surtax)
  let exactOrdinary = max0 taxable .*. rate iaTaxRate2025
      exactAlternate = (combined `subtractNotBelowZero` family) .*. rate 0.043
      exactPair = ifPos ((exactOrdinary .+. max0 partnerTaxable .*. rate iaTaxRate2025) .-. exactAlternate) (split exactAlternate id) exactOrdinary
      exactTax = ifPos exempt zero (ifPos single exactOrdinary (ifPos separate exactPair (smallerOf exactOrdinary exactAlternate)))
      exactBalance = max0 (exactTax .-. credits .-. (smallerOf books (dollars 2000) .*. rate 0.25))
      exactNet = ifPos single (smallerOf exactBalance (income `subtractNotBelowZero` individual)) exactBalance
      exactLocal = exactNet .*. (district ./. dollars 100)
      exactState = exactNet .+. exactLocal
  _ <- keyOutput "L20" "total_state_and_local_tax" "Iowa state tax and local surtax" (ifPos once (roundE exactState) byLine)
  -- With a loss the partner contributes no regular tax. A winning
  -- alternate amount is below the filer's regular tax and the combined
  -- income is above the family floor whenever the split is positive.
  -- Allow half a mill of rounding on the ratio in either worksheet column.
  let maxRatio = max0 income ./. family .+. rate 0.0005
      maxSplit = roundE ((ordinary `subtractNotBelowZero` one) .*. maxRatio)
      maxExact = exactOrdinary .*. maxRatio
      exposure = ifPos once (greaterOf exactOrdinary maxExact .-. credits .-. smallerOf books (dollars 2000) .*. rate 0.25) (greaterOf ordinary maxSplit .-. total)
  _ <- cell "AssumeNoLoss" (ifPos separate (ifTrue hasIncome zero (yes exposure)) zero)
  reportedWhenLine "ia.41_145.no_partner_loss" "state_facts.IA.partner_income" "AssumeNoLoss" False "Iowa's alternate tax and low-income exemption are figured as if the other spouse did not have a loss. Supply partner_income and partner_taxable if they did."
  _ <- cell "Each" (one .-. once)
  _ <- cell "Capped" capped
  _ <- cell "Full" (one .-. capped)
  reportedWhenLine "ia.round.by_line" "" "Each" False "Iowa enters whole dollars on each line (W1). Set round_once=True to round the tax total instead."
  reportedWhenLine "ia.round.once" "" "Once" False "Iowa rounds the tax and surtax total once (W2)."
  reportedWhenLine "ia.addback.full" "" "Full" False "IA_ADDBACK_FULL restores the full federal deduction on the income worksheets."
  reportedWhenLine "ia.addback.capped" "" "Capped" False "IA_ADDBACK_CAPPED limits the restored federal deduction to federal AGI, with no add-back for negative AGI. Use cap_deduction=False to restore the full deduction."
  -- IA 1040 step 6 follows the public line 20 total.
  _ <- cell "ReportCare" (ifGte taxable (dollars 90000) zero (yes dependents))
  _ <- cell "ReportEarned" (yes (importForm us1040L27))
  reportedWhenLine "ia.ia_1040.line_24.care_credit_refundable" "num_dependents" "ReportCare" False "Iowa line 20 excludes the refundable child and dependent care or early childhood development credit on line 24. A dependent alone does not establish eligibility."
  reportedWhenLine "ia.ia_1040.line_25.earned_income_credit_refundable" "eitc_eligible" "ReportEarned" False "Iowa line 20 excludes the refundable earned income credit on line 25, worth 15% of the federal earned income credit."
  publicOutput "state_adjusted_gross_income" "L1c"
  publicOutput "state_taxable_income" "L4"
  publicOutput "state_total_tax" "L20"
  outputs ["L1c", "L2", "L4", "L5", "L8", "L12", "L19", "L20"]
