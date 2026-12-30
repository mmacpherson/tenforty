-- | The release boundary belongs to the year, not to individual forms.
module YearCatalog (Stage (..), Coverage (..), BuiltYear (..), YearSet (..), catalog, selectYear, validateYear, releasedSets) where

import AZForm140_2026 (az140)
import AllForms (allForms)
import Control.Monad (forM_, unless, when)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Pair)
import Data.Bifunctor (first)
import Data.List (isSuffixOf, nub, sort, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import GAForm500_2026 (ga500)
import IAForm1040_2026 (ia1040)
import INFormIT40_2026 (it40)
import NJ1040_2026 (nj1040_2026)
import Refundable2026 (payroll, refundableInputs)
import TenForty
import TenForty.Compile.JSON (verboseLineId)
import TenForty.Compile.Manifest (statusLabel)
import USForm6251_2026 (firstBandLimit)
import USScheduleA_2026 (itemizedInputs)
import USScheduleD_2026 (gainInputs)
import USScheduleSE_2026 (earningsFloor, wageBase)
import VAForm760_2026 (va760)
import WageForms2026
import WagePolicy2026

data Stage a = Released | Development a deriving (Eq, Show)

-- Coverage is attached only after the declared form and line bindings validate.
data Coverage = OrdinaryTaxLookup FormId LineId LineId | WageHouseholds deriving (Eq, Show)

data BuiltYear = BuiltYear Int (Stage Value) [Form] ComputationGraph deriving (Show)

data YearSet = YearSet
  { taxYear :: Int,
    stage :: Stage Coverage,
    entries :: [(FilePath, Either FormError Form)]
  }

-- Preserve registry order: resolveForms assigns node IDs in this order.
catalog :: [YearSet]
catalog =
  [ released 2024,
    released 2025,
    YearSet 2026 (Development WageHouseholds) (wageForms ++ zeroTaxForms ++ [("nj_1040_2026.json", nj1040_2026), ("in_it40_2026.json", it40), ("va_760_2026.json", va760), ("az_140_2026.json", az140), ("ga_500_2026.json", ga500), ("ia_1040_2026.json", ia1040)])
  ]
  where
    released y = YearSet y Released (filter (isSuffixOf ("_" ++ show y ++ ".json") . fst) allForms)

zeroTaxForms :: [(FilePath, Either FormError Form)]
zeroTaxForms =
  [ route "ak" "Alaska",
    route "fl" "Florida",
    route "nv" "Nevada",
    route "sd" "South Dakota",
    route "tn" "Tennessee",
    route "tx" "Texas",
    route "wa" "Washington",
    route "wy" "Wyoming"
  ]
  where
    route code name =
      let ident = code <> "_notax"
          scope = if code == "wa" then " This excludes Washington's capital gains excise tax." else ""
       in ( T.unpack ident ++ "_2026.json",
            form (FormId ident) 2026 $ do
              _ <- keyOutput "L1" (code <> "_tax") (name <> " individual income tax") $ lit 0
              noIndividualIncomeTax (name <> " imposes no individual income tax for 2026. No state individual income tax return is required." <> scope) "L1"
              outputs ["L1"]
          )

selectYear :: String -> Either String YearSet
selectYear y = case filter ((== y) . show . taxYear) catalog of
  [entry] -> Right entry
  _ -> Left ("Unknown or ambiguous tax year: " ++ y)

releasedSets :: Either String [YearSet]
releasedSets = do
  let sets = filter ((== Released) . stage) catalog
      names = concatMap (map fst . entries) sets
  unless (length names == length allForms && all ((`elem` names) . fst) allForms) $
    Left "Released year catalog does not cover allForms exactly"
  pure sets

validateYear :: YearSet -> Either String BuiltYear
validateYear entry = do
  let y = taxYear entry
      check (name, result) = do
        f <- first (\err -> name ++ ": " ++ show err) result
        let expected = T.unpack (unFormId (formId f)) ++ "_" ++ show y ++ ".json"
        unless (formYear f == y && name == expected) (Left ("Wrong year or form name: " ++ name))
        pure f
  forms <- traverse check (entries entry)
  when (null forms) (Left ("No forms for " ++ show y))
  let ids = map formId forms
  unless (nub ids == ids) (Left ("Duplicate form ID for " ++ show y))
  let errors = concatMap validateForm forms
      links = validateFormSet forms
      missing = unresolvedImports (map compileForm forms)
  unless (null errors) (Left (show errors))
  unless (null links) (Left (show links))
  unless (null missing) (Left ("Unresolved imports: " ++ show missing))
  let resolved = resolveForms (map compileForm forms)
  case stage entry of
    Released -> pure (BuiltYear y Released forms resolved)
    Development scope -> do
      (declaration, projection) <- compileCoverage forms resolved scope
      pure (BuiltYear y (Development declaration) forms projection)

compileCoverage :: [Form] -> ComputationGraph -> Coverage -> Either String (Value, ComputationGraph)
compileCoverage forms resolved WageHouseholds = do
  unless (all ((== 2026) . formYear) forms) (Left "2026 wage policy requires 2026 forms")
  let households = [OneOwner, TwoOwners, Head, Separate, Survivor]
      ordinaryKeys = boxInputs ++ ["us_schedule_r_Apart", "us_schedule_1_NetOther", "us_form_6251_A2i", "us_schedule_b_L1", "us_schedule_b_L5", "us_schedule_1_L5", "us_schedule_1_L8z", "wages_L2a", "wages_FilerBlind", "wages_SpouseBlind"] ++ ["us_schedule_1a_" <> k | k <- ["L4a", "L16a", "L28a", "Filer65", "Spouse65"]]
      ordinaryFacts = ["NotClaimable", "NoOtherIncomeOrAdjustments", "NoCreditsBeyondAgeOrOtherTaxes", "NoOtherAMTItems", "PassiveRentAndNoInvestmentExpenses", "OtherIncomeIsNoninvestment", "NoDisabilityOrNontaxableBenefits", "AmountsEligibleAndFullyAllowed", "NoQBIOrCarryovers", "NoCommunityAllocation"] :: [T.Text]
      deductionFacts = ["NoLine12fCharity", "BeforeSection68", "NonTaxAmountsNetOfComponentLimits", "NoSALTExclusions", "AcceptDraftScheduleA"] :: [T.Text]
      raw = [(unFormId (formId f) <> "_" <> unLineId (lineId ln), unFormId (formId f) <> "_" <> verboseLineId ln) | f <- forms, ln <- formInputs f]
      names keys = [name | k <- keys, Just name <- [Map.lookup k (cgNodes resolved) >>= nodeName]]
      exported owner lid = case [unFormId owner <> "_" <> verboseLineId ln | f <- forms, formId f == owner, ln <- formOutputs f, lineId ln == lid] of
        [name] | name `elem` names (cgOutputs resolved) -> Right name
        _ -> Left ("Missing wage output: " ++ show (owner, lid))
  unless (sort (map fst raw) == sort (socialSecurityBox : secondBox : boxInputs ++ investmentKeys ++ seKeys ++ refundableInputs ++ excludedInputs ++ saverKeys TwoOwners ++ hsaKeys TwoOwners ++ dependentKeys ++ careKeys TwoOwners) && sort (map snd raw) == sort (names (cgInputs resolved))) (Left "Wage inputs disagree with preparation")
  descriptors <- case filter ((== "wages") . formId) forms of
    [wages] -> boxDescriptors wages
    _ -> Left "Expected one wages form"
  let describeBox (owner, number) = object ["owner" .= owner, "box" .= number]
  forM_ ["us_schedule_se", "us_schedule_se_b"] $ \ident -> case filter ((== ident) . formId) forms of
    [se] | ("L8a", "w2_ss_wages") `elem` [(lineId ln, lineName ln) | ln <- formInputs se], reachesLine se "L8a" "L9" -> pure ()
    _ -> Left "Expected Schedule SE line 8a covered wages to reach line 9"
  allowed <- uncurry exported wageMedicare
  guards <- traverse (uncurry exported) zeroChecks
  suppliedOnly <- traverse (uncurry exported) [("se_scope", lid) | lid <- ["LowSE", "Ceiling", "Minimum", "Mismatch"]]
  eic <- exported "refunds" "L27a"
  actc <- exported "refunds" "L28"
  amt <- exported "us_form_6251" "A11"
  niit <- exported "wages" "OverNIIT"
  bandGuard <- exported "us_form_6251" "OverBand"
  floorGuard <- exported "us_schedule_1" "LowAGI"
  total <- exported "us_1040" "L24a"
  let preferential withScheduleA =
        let extraInputs = if withScheduleA then itemizedInputs else []
            statusFact = if withScheduleA then "StatusVerified" else "StatusAndStandardDeductionVerified"
            extraFacts = if withScheduleA then deductionFacts else []
         in object $
              [ "allow_nonzero" .= [allowed, floorGuard, bandGuard, amt, niit],
                "confirmations" .= (["ResidentAllYear", statusFact] ++ ordinaryFacts ++ extraFacts),
                "gain_confirmations" .= (["EligibleQualifiedDividends", "FinalScheduleDComponents", "NoForm4952OrBasisDifference", "AcceptDraftGainWorksheets"] :: [T.Text]),
                "regular" .= show OrdinaryRoute,
                "special" .= show ScheduleDWorksheet,
                "amt" .= show PreferentialAMT,
                "niit" .= show GainNIIT,
                "zero_inputs" .= (map fst raw \\ (ordinaryKeys ++ gainInputs ++ ["wages_L3a"] ++ extraInputs))
              ]
                ++ if withScheduleA then ["deduction_confirmations" .= deductionFacts, "provisional_item" .= show ItemizedWorksheet] else []
  case [k | k <- cgOutputs resolved, names [k] == [total]] of
    [key] ->
      pure
        ( object
            [ "kind" .= ("wage_households" :: T.Text),
              "confirmation_descriptions" .= object confirmationDescriptions,
              "households" .= map (describeHousehold allowed floorGuard eic actc) households,
              "provisional_items" .= map (describeProvisional households) [minBound .. maxBound],
              "input_nodes" .= Map.fromList raw,
              "box_descriptors" .= Map.map describeBox (Map.insert socialSecurityBox ("business_owner", 3) (Map.insert secondBox ("business_owner", 3) descriptors)),
              "claimable"
                .= object
                  [ "worksheet" .= show DependentDeduction,
                    "confirmation" .= ("ClaimableStatusVerified" :: T.Text)
                  ],
              "retirement"
                .= object
                  [ "inputs" .= retirementInputs,
                    "placement" .= show DistributionLines,
                    "benefits" .= show SocialSecurityWorksheet,
                    "benefit_confirmations" .= (["NetSSA1099NoRepaymentOrLumpSumElection", "NoWorksheetExclusionsOrSpecialAdjustments", "AgeRouteOnlyNoDisabilityCredit"] :: [T.Text]),
                    "child_inputs" .= (["us_form_8812_L4", "us_form_8812_AutoLimit", "refunds_Barred", "refunds_L18a"] :: [T.Text]),
                    "child_confirmations" .= (["OnlyVerifiedCTCChildren", "NoCreditsBeyondAgeAndChildOrOtherTaxes", "AcceptProvisional8812", "OtherLine9NonEarned", "NoPuertoRicoResidency", "NoDisallowanceOrForm8862", "OrdinaryWagesOnlyNoCombatClergyOrExcludedPay", "USMainHomeAllYear"] :: [T.Text]),
                    "niit" .= show InvestmentNIIT,
                    "confirmations" .= (["UntaxedIRAIsRolloverOrBasis", "UntaxedPensionIsCodeCostRecovery", "QualifiedPlansOnly", "NoEarlyDistributionTax", "NoMissedDistributionTax", "NoPreRetirementDisabilityPension", "NoOtherScheduleRExclusions"] :: [T.Text])
                  ],
              "family_credits"
                .= object
                  [ "eic_worksheet" .= show EICLookup,
                    "payroll_confirmation" .= ("Box5EqualsBox1CoveredWagesCappedAnnualFICA" :: T.Text),
                    "inputs" .= (["us_form_8812_L6", "refunds_SeparateEIC", "refunds_EICChildren"] :: [T.Text]),
                    "confirmations" .= (["VerifiedChildAndOtherDependentCounts", "CustodyAllocationsVerified", "VerifiedEICChildCount", "NoOtherEarningsOrAdjustments", "OtherLine9NonEarned", "NoPassiveQBI", "AcceptProvisionalCreditEarnings"] :: [T.Text])
                  ],
              "credit_chain"
                .= object
                  [ "earned" .= show CreditEarnings,
                    "inputs" .= (["us_form_2441_Persons", "us_form_2441_L2d", "us_form_8880_L2a", "us_form_8880_L2b"] :: [T.Text]),
                    "confirmations" .= (["AllCTCChildrenAlsoEIC", "CarePaidForWorkNoBenefits", "EligibleSaversNoDistributions", "DeferralsExcludedFromBox1Only", "NoOtherCreditsOrTaxes", "AcceptProvisionalCreditEarnings"] :: [T.Text])
                  ],
              "investment_eic"
                .= object
                  [ "eic_worksheet" .= show EICLookup,
                    "limit" .= show ChildCreditLimit,
                    "earned" .= show EarnedIncome8812,
                    "credit_outputs" .= object ["L27a" .= eic, "L28" .= actc],
                    "confirmations" .= (["EmploymentSSNsAndUSHomeAllYear", "NotAnEICChild", "NoPuertoRicoResidency", "ClaimApplicableRefundableCredits", "NoAdditionalMedicareOrRailroadWithholding", "NoDisallowanceOrForm8862", "OrdinaryWagesOnlyNoCombatClergyOrExcludedPay", "NoOtherCreditsOrTaxes", "OnlySameEligibleChildrenForCTCAndEIC", "ChildrenInUSHomeAllYear", "EachW2Boxes1And3And5Equal", "AcceptProvisional8812"] :: [T.Text]),
                    "inputs" .= (["us_form_8812_AutoLimit", "us_form_8812_L4", "refunds_Barred"] ++ refundableInputs)
                  ],
              "business_extension"
                .= object
                  [ "investment_niit" .= show InvestmentNIIT,
                    "base_amt" .= show BaseAMT,
                    "inputs" .= [firstProfit, secondProfit, socialSecurityBox, secondBox, "us_form_8995_Active", "us_form_8995_One", "us_form_8995_SSTB", "us_form_8995_Paid", "us_form_8995_UBIA"],
                    "property_confirmations" .= (["VerifiedBusinessWagesAlreadyExpensed", "VerifiedQualifiedPropertyBasis"] :: [T.Text]),
                    "allow_nonzero" .= suppliedOnly,
                    "confirmations" .= (["MaterialParticipation", "DomesticNonfarm", "RegularSEMethod", "LossesFullyAllowed", "NoOtherQBIOrCarryovers", "NoBusinessWagesOrUBIA", "AcceptDraft8995", "AcceptDraft8995A"] :: [T.Text]),
                    "provisional_item" .= show BusinessDeduction,
                    "phase_in" .= show BusinessPhaseIn
                  ],
              "active_business"
                .= object
                  [ "base_amt" .= show BaseAMT,
                    "allow_nonzero" .= ([allowed, floorGuard, bandGuard] ++ suppliedOnly),
                    "confirmations" .= (["ResidentAllYear", "StatusAndStandardDeductionVerified", "Under65NotBlindNotClaimable", "NoOtherIncomeOrAdjustments", "NoCreditsOrOtherTaxes", "NoOtherAMTItems", "NoCommunityAllocation", "ActiveNonfarmNonSSTB", "RegularSEMethod", "LossesFullyAllowed", "NoCarryovers", "AcceptDraft8995"] :: [T.Text]),
                    "provisional_item" .= show BusinessDeduction,
                    "zero_inputs" .= (map fst raw \\ (boxInputs ++ [firstProfit, secondProfit, socialSecurityBox, secondBox, "us_form_8995_Active"]))
                  ],
              "itemized"
                .= object
                  [ "base_amt" .= show BaseAMT,
                    "allow_nonzero" .= [allowed, floorGuard, bandGuard, amt],
                    "confirmations" .= (["ResidentAllYear", "StatusVerified", "NotClaimable", "NoOtherIncomeOrAdjustments", "NoCreditsOrOtherTaxes", "NoOtherAMTItems", "NoCommunityAllocation", "NonTaxAmountsNetOfComponentLimits", "NoDisabilityOrNontaxableBenefits", "NoQBIOrCarryovers", "NoOtherAgeOrBlindBoxes", "NoSALTExclusions", "AcceptDraftScheduleA"] :: [T.Text]),
                    "provisional_item" .= show ItemizedWorksheet,
                    "zero_inputs" .= (map fst raw \\ (boxInputs ++ itemizedInputs ++ ["us_form_6251_A2i", "us_schedule_1a_Filer65", "wages_FilerBlind"]))
                  ],
              "ordinary_itemized"
                .= object
                  [ "investment_niit" .= show InvestmentNIIT,
                    "base_amt" .= show BaseAMT,
                    "allow_nonzero" .= [allowed, floorGuard, bandGuard, amt, niit],
                    "confirmations" .= (["ResidentAllYear", "StatusVerified"] ++ ordinaryFacts ++ deductionFacts),
                    "deduction_confirmations" .= deductionFacts,
                    "provisional_item" .= show ItemizedWorksheet,
                    "zero_inputs" .= (map fst raw \\ (ordinaryKeys ++ itemizedInputs))
                  ],
              "preferential_income" .= preferential False,
              "preferential_itemized" .= preferential True,
              "ordinary_income"
                .= object
                  [ "investment_niit" .= show InvestmentNIIT,
                    "base_amt" .= show BaseAMT,
                    "allow_nonzero" .= [allowed, floorGuard, bandGuard, amt, niit],
                    "confirmations" .= (["ResidentAllYear", "StatusAndStandardDeductionVerified"] ++ ordinaryFacts),
                    "zero_inputs" .= (map fst raw \\ ordinaryKeys)
                  ],
              "excluded_inputs_zero" .= excludedInputs,
              "require_zero" .= guards,
              "wage_medicare_guard" .= allowed,
              "eic_floor_guard" .= floorGuard,
              "output" .= object ["form" .= ("us_1040" :: T.Text), "line" .= ("L24a" :: T.Text), "node" .= total]
            ],
          resolved {cgOutputs = [key]}
        )
    _ -> Left "Expected one wage total"
compileCoverage forms resolved (OrdinaryTaxLookup owner supplied result) = do
  f <- case filter ((== owner) . formId) forms of
    [found] -> Right found
    _ -> Left ("Unknown lookup form: " ++ show owner)
  source <- case formInputs f of
    [ln] | lineId ln == supplied -> Right ln
    _ -> Left ("Expected sole lookup input: " ++ show supplied)
  target <- case formOutputs f of
    [ln] | lineId ln == result -> Right ln
    _ -> Left ("Expected sole lookup output: " ++ show result)
  unless (reachesLine f supplied result) (Left "Lookup result does not depend on supplied income")
  let node ln = object ["line" .= unLineId (lineId ln), "node" .= (unFormId owner <> "_" <> verboseLineId ln)]
  pure
    ( object
        [ "kind" .= ("ordinary_tax_lookup" :: T.Text),
          "form" .= unFormId owner,
          "filing_statuses" .= map statusLabel allFilingStatuses,
          "required_input" .= node source,
          "output" .= node target
        ],
      resolved
    )

data Provisional = CreditEarnings | OrdinaryRoute | ChildCreditLimit | EarnedIncome8812 | BusinessDeduction | BusinessPhaseIn | ItemizedWorksheet | ScheduleDWorksheet | PreferentialAMT | BaseAMT | InvestmentNIIT | EICLookup | DistributionLines | DependentDeduction | SocialSecurityWorksheet | GainNIIT deriving (Bounded, Enum, Show)

-- JSON pointers into the manifest distinguish a condition shared by all
-- households from a supplied amount specific to a variant.
describeProvisional :: [Household] -> Provisional -> Value
describeProvisional households item =
  object
    [ "id" .= show item,
      "source" .= ("https://www.irs.gov/pub/irs-pdf/" <> source :: T.Text),
      "replace_when" .= (condition :: T.Text),
      "paths" .= (extraPaths ++ ["/coverage/households/" <> T.pack (show index) <> "/" <> path | (index, h) <- zip [0 :: Int ..] households, path <- paths h])
    ]
  where
    extraPaths = case item of
      OrdinaryRoute -> ["/coverage/preferential_income/regular", "/coverage/preferential_itemized/regular"]
      ScheduleDWorksheet -> ["/coverage/preferential_income/special", "/coverage/preferential_itemized/special"]
      PreferentialAMT -> ["/coverage/preferential_income/amt", "/coverage/preferential_itemized/amt"]
      BaseAMT -> ["/coverage/ordinary_income/base_amt", "/coverage/ordinary_itemized/base_amt", "/coverage/active_business/base_amt", "/coverage/business_extension/base_amt", "/coverage/itemized/base_amt"]
      DependentDeduction -> ["/coverage/claimable/worksheet"]
      SocialSecurityWorksheet -> ["/coverage/retirement/benefits"]
      DistributionLines -> ["/coverage/retirement/placement"]
      InvestmentNIIT -> ["/coverage/retirement/niit", "/coverage/ordinary_income/investment_niit", "/coverage/ordinary_itemized/investment_niit", "/coverage/business_extension/investment_niit"]
      EICLookup -> ["/coverage/investment_eic/eic_worksheet", "/coverage/family_credits/eic_worksheet"]
      GainNIIT -> ["/coverage/preferential_income/niit", "/coverage/preferential_itemized/niit"]
      ItemizedWorksheet -> ["/coverage/itemized/provisional_item", "/coverage/ordinary_itemized/provisional_item", "/coverage/preferential_itemized/provisional_item"]
      BusinessDeduction -> ["/coverage/active_business/provisional_item", "/coverage/business_extension/provisional_item"]
      BusinessPhaseIn -> ["/coverage/business_extension/phase_in"]
      CreditEarnings -> ["/coverage/credit_chain/earned"]
      ChildCreditLimit -> ["/coverage/investment_eic/limit"]
      EarnedIncome8812 -> ["/coverage/investment_eic/earned"]
    (source, condition) = case item of
      OrdinaryRoute -> ("i1040gi.pdf", "Verify line 16 method selection and the Qualified Dividends and Capital Gain Tax Worksheet against final 2026 instructions.")
      ScheduleDWorksheet -> ("i1040sd.pdf", "Verify the Schedule D Tax Worksheet including lines 21, 28 and 47.")
      PreferentialAMT -> ("i6251.pdf", "Check the Part III transfers and exemption worksheet against final instructions. When worksheet line 4 exceeds regular taxable income, reconcile Form 6251 line 13 and the 15% band with 26 USC 55(b)(3)(C)(ii) and 1(h)(1)(C)(ii).")
      BaseAMT -> ("i6251.pdf", "Check the exemption worksheet against the final thresholds and reconcile the separate-filer line 4 add-back percentage. Confirm line 1a excludes Schedule 1-A line 43 and verify line 3 itemized adjustments.")
      DependentDeduction -> ("i1040gi.pdf", "Verify pp. 36-38, the dependent worksheet and the zero standard deduction when a separate spouse itemizes. Refuse either claimable joint filer pending refund-only and earned income rules, a claimable surviving spouse pending line 3, and claimable filers above $2,700 unearned income pending Form 8615 support.")
      SocialSecurityWorksheet -> ("i1040gi.pdf", "Verify the line 6d checkbox and Social Security Benefits Worksheet lines 1 through 18 against final instructions and Pub 915 Worksheet 1.")
      DistributionLines -> ("i1040gi.pdf", "Verify fully taxable and partial distributions on lines 4a/b and 5a/b, disability pension routing and Schedule 1 line 7 against final instructions.")
      InvestmentNIIT -> ("i8960.pdf", "Check plan and unemployment exclusions. Verify MAGI and passive rental losses against final instructions. Check that active Schedule C income enters line 4a and is excluded on line 4b.")
      EICLookup -> ("i1040gi.pdf", "Check Step 5 and the second lookup on AGI, plus Worksheet B treatment of each business above and below the Schedule SE stop. Use the EIC Table in Publication 1040 (2026), pp. 16–27.")
      GainNIIT -> ("i8960.pdf", "Check the allowed capital loss transferred from Form 1040 line 7a to Form 8960 line 5a.")
      CreditEarnings -> ("p503.pdf", "Check final Pub 503 against Form 2441 instructions p. 4 for a Schedule C profit below the Schedule SE filing floor. Include it per draft Pub 503 p. 12. Verify earned income against final 1040 Worksheet B and Schedule 8812 instructions.")
      ChildCreditLimit -> ("i1040s8.pdf", "Compute line 13 from the applicable credit limit worksheets in final 2026 Schedule 8812 instructions.")
      EarnedIncome8812 -> ("i1040s8.pdf", "Verify Schedule 8812 line 18a from the final instructions before relying on line 28.")
      ItemizedWorksheet -> ("i1040sca.pdf", "Recheck final Schedule A lines 5e and 18, the SALT worksheet and overall deduction limitation.")
      BusinessPhaseIn -> ("i8995a.pdf", "Verify Schedule A scaling of QBI, wages and UBIA before the Part II limits and Part III phase-in. Confirm the surviving-spouse threshold of $201,750 versus the joint $403,500. Resolve whether 199A(i) tests SSTB income after the 199A(d)(3) reduction or full QBI for the $400 minimum on lines 40 and 41. Currently use reduced QBI.")
      BusinessDeduction -> ("i8995.pdf", "Verify the surviving-spouse threshold of $201,750 versus the joint $403,500. Compute line 13b using final 2026 Form 8995 and instructions. Verify the draft line 11 calculation, aggregation before applying 20% and a single return-level minimum. Reconcile Rev. Proc. 2025-32 section 2.12 with 26 USC 199A(i). Verify that $1,000 of aggregate active QBI gates only the $400 minimum and that the minimum can exceed pre-QBI taxable income. Confirm each spouse uses only their own covered wages, both half-tax deductions sum on Schedule 1 line 15 and each reduces its own business basis.")
    paths h = case item of
      OrdinaryRoute -> ["required_route"]
      ChildCreditLimit | h == Separate -> []
      ChildCreditLimit -> [variant <> "/required_amounts/us_form_8812_L13" | variant <- dependentVariants h ++ refundChildren h]
      EarnedIncome8812 -> [variant <> "/required_amounts/refunds_L18a" | variant <- refundChildren h]
      CreditEarnings -> []
      ScheduleDWorksheet -> []
      PreferentialAMT -> []
      BaseAMT -> []
      DependentDeduction -> []
      SocialSecurityWorksheet -> []
      DistributionLines -> []
      InvestmentNIIT -> []
      EICLookup -> []
      GainNIIT -> []
      ItemizedWorksheet -> []
      BusinessPhaseIn -> []
      BusinessDeduction -> [variant <> "/required_amounts/se_scope_Supplied" | variant <- seVariants h]

dependentVariants :: Household -> [T.Text]
dependentVariants Separate = []
dependentVariants Survivor = ["dependents"]
dependentVariants h = ["dependents", "care"] ++ ["care_saver" | h == TwoOwners]

describeHousehold :: T.Text -> T.Text -> T.Text -> T.Text -> Household -> Value
describeHousehold allowed floorGuard eic actc h =
  object $
    ( case h of
        Separate -> []
        _ | h `elem` [Head, Survivor] -> ["required_variant" .= (dependentVariants h ++ refundChildren h)]
        _ -> ["hsa" .= describeHsa h, "saver_credit" .= describeSaver h, "interest_dividends" .= describeInvestment h]
    )
      ++ [Key.fromText variant .= describeRefund h floorGuard eic actc variant | variant <- refundChildren h ++ ["eic_childless" | h `elem` [OneOwner, TwoOwners]]]
      ++ ["dependents" .= describeDependents h DependentsOnly | "dependents" `elem` dependentVariants h]
      ++ ["care" .= describeDependents h WithCare | "care" `elem` dependentVariants h]
      ++ ["self_employment" .= describeSE Nothing Nothing | h == OneOwner]
      ++ ["self_employment_w2" .= describeSE (Just allowed) Nothing | h == OneOwner]
      ++ [Key.fromText name .= describeSE (Just allowed) (Just (owner, workers)) | h == TwoOwners, (name, owner, workers) <- jointBusinesses]
      ++ ["care_saver" .= describeDependents h WithCareSaver | "care_saver" `elem` dependentVariants h]
      ++ [ "filing_status" .= statusLabel (statusFor h),
           "required_route" .= show requiredRoute,
           "confirm_true" .= (case h of _ | h `elem` [Head, Survivor] -> dependentFlags h; Separate -> map show confirmations ++ map show separateFacts; _ -> map show confirmations),
           "exclude_true" .= map show (if h `elem` [Head, Survivor] then dependentExclusions else requiredExclusions),
           "spouse_confirm_true" .= map show (spouseFacts h),
           "required_boxes" .= requiredBoxes h,
           "inactive_social_security_zero" .= [socialSecurityBox, secondBox],
           "inactive_investment_zero" .= investmentKeys,
           "inactive_se_zero" .= seKeys,
           "inactive_refund_zero" .= refundableInputs,
           "inactive_saver_zero" .= saverKeys TwoOwners,
           "inactive_hsa_zero" .= hsaKeys TwoOwners,
           "inactive_dependents_zero" .= dependentKeys,
           "inactive_care_zero" .= careKeys TwoOwners,
           "inactive_boxes_zero" .= (boxInputs \\ requiredBoxes h),
           "whole_cents" .= (h /= OneOwner),
           "box1" .= box1Bounds h (h `elem` [Head, Survivor]),
           "box5"
             .= object
               [ "nonnegative_per_owner" .= True,
                 "total_min_inclusive" .= box5Floor h,
                 "total_max_inclusive" .= box5Ceiling h,
                 "source" .= ("https://www.irs.gov/pub/irs-pdf/f8959.pdf lines 1–7, nonnegative wages through the filing status threshold" :: T.Text)
               ]
         ]

describeInvestment :: Household -> Value
describeInvestment h =
  object
    [ "confirm_true" .= (map show (filter (/= WagesOnly) confirmations) ++ ["WagesAndOrdinaryInvestmentIncomeOnly", "OneDomesticPayerPerTypeAtMost", "NoExemptInterestOrAdjustments", "NoForeignAccountOrTrust", "NoNomineeAmounts", "NoCapitalGainDistributions", "MAGIEqualsAGI"]),
      "whole_cents" .= True,
      "inactive_investment_zero" .= ([] :: [T.Text]),
      "amounts_nonnegative" .= True,
      "amounts_whole_cents" .= True,
      "required_amounts"
        .= object
          [ "us_schedule_b_L1" .= amount "taxable_interest" False,
            "us_schedule_b_L5" .= amount "ordinary_dividends" False,
            "wages_L3a" .= amount "qualified_dividends" True
          ],
      "max_agi" .= investmentLimit h,
      "source" .= ("https://www.irs.gov/pub/irs-pdf/f1040sb.pdf lines 4 and 6, https://www.irs.gov/individuals/net-investment-income-tax" :: T.Text)
    ]
  where
    amount field zero = object (["owner" .= ("return" :: T.Text), "field" .= (field :: T.Text)] ++ ["require_zero" .= True | zero])

-- Alternative to the no-credit policy. The route, exclusions, box and
-- post-evaluation rules of the containing household apply to both.
describeSaver :: Household -> Value
describeSaver h =
  object
    [ "confirm_true" .= (map show saverConfirmations ++ map show saverFacts),
      "spouse_confirm_true" .= (map show (spouseFacts h) ++ map show (saverSpouseFacts h)),
      "required_amounts" .= Map.fromList [(key, object ["owner" .= owner, "field" .= field]) | (key, owner, field) <- saverAmounts h],
      "inactive_hsa_zero" .= hsaKeys TwoOwners,
      "inactive_saver_zero" .= (saverKeys TwoOwners \\ saverKeys h),
      "amounts_nonnegative" .= True,
      "amounts_whole_cents" .= True,
      "source" .= ("https://www.irs.gov/pub/irs-pdf/f8880.pdf pp. 1–2" :: T.Text)
    ]

describeHsa :: Household -> Value
describeHsa h =
  object
    [ "confirm_true" .= (map show hsaConfirmations ++ map show hsaFacts),
      "spouse_confirm_true" .= map show (spouseFacts h),
      "required_amounts" .= Map.fromList [(key, object ["owner" .= owner, "field" .= field]) | (key, owner, field) <- hsaAmounts h],
      "inactive_saver_zero" .= saverKeys TwoOwners,
      "inactive_hsa_zero" .= (hsaKeys TwoOwners \\ hsaKeys h),
      "amounts_nonnegative" .= True,
      "amounts_whole_cents" .= True,
      "encoding" .= ("Use 0/1 for family_coverage, age_55_or_older and two_hsas. Supply zeros for an absent spouse HSA. Supply the primary allocation only for two HSAs with any family coverage, zero otherwise." :: T.Text),
      "source" .= ("https://www.irs.gov/pub/irs-pdf/i8889.pdf pp. 4–8" :: T.Text)
    ]

box1Bounds :: Household -> Bool -> Value
box1Bounds h withDependents =
  object
    [ "positive_per_owner" .= True,
      "total_min_inclusive" .= (if withDependents then dependentFloor h else box1Floor h),
      "total_max_inclusive" .= box1Ceiling h,
      "min_source" .= (if h == Separate then "Development floor. https://www.irs.gov/pub/irs-pdf/p596.pdf Rule 3, no qualifying child" else if withDependents then "https://www.irs.gov/pub/irs-pdf/p1040.pdf pp. 26–27, three-child EIC cutoffs" else "https://www.irs.gov/pub/irs-drop/rp-25-32.pdf §4.06(1), no qualifying children" :: T.Text),
      "max_source" .= ("Development scope ceiling. https://www.irs.gov/pub/irs-pdf/f6251.pdf lines 1–11, first band only" :: T.Text)
    ]

dependentFlags :: Household -> [String]
dependentFlags h = map show dependentConfirmations ++ map show (dependentFactsFor h)

data DependentPath = DependentsOnly | WithCare | WithCareSaver deriving (Eq)

describeDependents :: Household -> DependentPath -> Value
describeDependents h path =
  object $
    [ "confirm_true" .= flags,
      "exclude_true" .= map show dependentExclusions,
      "box1" .= box1Bounds h True,
      "whole_cents" .= True,
      "required_amounts" .= Map.fromList [(key, object (["owner" .= owner, "field" .= field] ++ ["provisional_item" .= show ChildCreditLimit | key == "us_form_8812_L13"] ++ constraints key)) | (key, owner, field) <- amounts],
      "count_total" .= object ["keys" .= dependentCountKeys, "min" .= (1 :: Int), "max" .= maxDependents],
      "inactive_dependents_zero" .= ([] :: [T.Text]),
      "amounts_nonnegative" .= True,
      "amounts_whole_cents" .= withSaver,
      "source" .= ("https://www.irs.gov/pub/irs-pdf/f1040s8.pdf Part I" :: T.Text),
      "provisional" .= ("Supply line 13 equal to Form 1040 line 18" <> offset <> ". Worksheet A pending final instructions. No ACTC." :: T.Text)
    ]
      ++ ( if withCare
             then
               [ "inactive_care_zero" .= (careKeys TwoOwners \\ careKeys h),
                 "care_source" .= ("https://www.irs.gov/pub/irs-pdf/i2441.pdf Part II and Credit Limit Worksheet" :: T.Text)
               ]
             else []
         )
      ++ ( if withSaver
             then
               [ "inactive_saver_zero" .= ([] :: [T.Text]),
                 "spouse_confirm_true" .= (map show (spouseFacts h) ++ map show (saverSpouseFacts h)),
                 "saver_source" .= ("https://www.irs.gov/pub/irs-pdf/f8880.pdf pp. 1–2" :: T.Text)
               ]
             else []
         )
  where
    withCare = path /= DependentsOnly
    withSaver = path == WithCareSaver
    (flags, offset) = case path of
      DependentsOnly -> (dependentFlags h, " with no other credits")
      WithCare -> (map show dependentConfirmations ++ map show careFacts, " less Schedule 3 line 2, floored at zero. No other credits")
      WithCareSaver -> (map show dependentConfirmations ++ map show combinedCareFacts ++ map show combinedSaverFacts, " less Schedule 3 lines 2 and 4, floored at zero. No other credits")
    amounts = [(key, "return", field) | (key, field) <- dependentAmounts] ++ [x | withCare, x <- careAmounts h] ++ [x | withSaver, x <- saverAmounts h]
    constraints key
      | h == Survivor && key == "us_form_8812_L6" = ["require_zero" .= True]
      | not withCare = []
      | withSaver && key == "us_form_8812_L13" = ["whole_cents" .= False]
      | withSaver && key `elem` saverKeys h = ["whole_cents" .= True]
      | key == "us_form_2441_Persons" = ["positive_integer_up_to" .= ("us_form_8812_L4" :: T.Text)]
      | key == "us_form_2441_L2d" = ["positive_whole_cents" .= True]
      | key == "us_form_8812_L13" = []
      | key == "us_form_8812_L4" = []
      | otherwise = ["require_zero" .= True]

-- A mixed return can owe both Form 8959 components. The only waived
-- zero check is the wage/RRTA subtotal. All other guards still apply.
-- Variant selection explicitly identifies each business owner and each W-2.
-- Absence of a W-2 also requires an affirmative confirmation.
jointBusinesses :: [(T.Text, T.Text, [T.Text])]
jointBusinesses =
  [ ("se_" <> owner <> "_" <> jobs <> "_w2", owner, workers)
  | owner <- ["primary", "spouse", "both"],
    (jobs, workers) <- [("both", ["primary", "spouse"]), ("primary", ["primary"]), ("spouse", ["spouse"])]
  ]

seVariants :: Household -> [T.Text]
seVariants OneOwner = ["self_employment", "self_employment_w2"]
seVariants TwoOwners = [name | (name, _, _) <- jointBusinesses]
seVariants Survivor = []
seVariants Separate = []
seVariants Head = []

describeSE :: Maybe T.Text -> Maybe (T.Text, [T.Text]) -> Value
describeSE allowed joint =
  object $
    [ "confirm_true"
        .= ( map show (personalFacts ++ [NoDependents, StandardDeduction, NoCredits, NoForm1062])
               ++ [if dual then "OneActiveDomesticQualifiedNonSSTBEach" else "OneActiveDomesticQualifiedNonSSTB", "RegularNonfarmSEOnly", "NoChurchIncome", "NoOptionalMethodsOrExemptions", "NoOtherAdjustments", "NoOtherTaxesBeyondSEAndMedicare", "NoSchedule1AOrCharity", "NoQBICarryoversOrOtherQBIItems", "NoCooperativeREITOrPTP", "ProvisionalLine13bConfirmed"]
               ++ [flag | h == TwoOwners, flag <- [if dual then "SeparateSoleOwners" else "SoleOwnerOnly", "NoJointVenture", "NoCommunityAllocation", "NoOtherBusiness", "NoReclassifiedWages"]]
               ++ case allowed of
                 Nothing -> ["NoW2", "ScheduleCLine31Only"]
                 Just _ -> [employment "primary", "W2AndScheduleCLine31Only", "NoTips", "OrdinaryCoveredWagesOnly", "DeferralsAlreadyExcludedFromBox1"]
           ),
      "inactive_se_zero" .= [secondProfit | not dual],
      "required_amounts"
        .= object
          ( [Key.fromText key .= object ["owner" .= who, "field" .= ("schedule_c_profit" :: T.Text), "positive_whole_cents" .= True] | (key, _, who) <- businesses]
              ++ [ "se_scope_Supplied" .= object ["owner" .= ("return" :: T.Text), "field" .= ("provisional_line_13b" :: T.Text), "provisional_item" .= show BusinessDeduction, "whole_cents" .= False]
                 ]
          ),
      "scope"
        .= object
          ( ["max_pre_qbi_taxable" .= seCeiling h, "minimum_deduction_excluded" .= seMinimum, "source" .= ("https://www.irs.gov/pub/irs-drop/rp-25-32.pdf sections 4.06, 4.26, 2.12" :: T.Text)]
              ++ case allowed of
                Nothing -> ["min_se_earnings_and_agi" .= box1Floor h]
                Just _ -> ["max_amt_line6" .= firstBandLimit, "min_se_earnings" .= earningsFloor, "min_agi" .= box1Floor h]
          )
    ]
      ++ ["spouse_confirm_true" .= (map show personalFacts ++ [employment "spouse"]) | h == TwoOwners]
      ++ case allowed of
        Nothing -> ["no_w2" .= True]
        Just wageTax ->
          [ "allow_nonzero" .= [wageTax],
            "whole_cents" .= True,
            "inactive_social_security_zero" .= [key | key <- [socialSecurityBox, secondBox], key `notElem` [ss | (_, ss, who) <- businesses, who `elem` workers]],
            "box3" .= object ["owner_from" .= Map.fromList [(ss, key) | (key, ss, _) <- businesses], "w2_owners" .= workers, "box5_cap" .= wageBase, "source" .= ("https://www.irs.gov/pub/irs-pdf/iw2w3.pdf pp. 18-19, zero tips" :: T.Text)],
            "box1" .= object ["positive_per_owner" .= True, "total_min_inclusive" .= box1Floor h, "total_max_inclusive" .= (if h == TwoOwners then 300000 else mixedBox1Max)],
            "box5" .= object ["nonnegative_per_owner" .= True, "total_min_inclusive" .= box1Floor h, "total_max_inclusive" .= (if h == TwoOwners then 325000 else mixedBox5Max), "at_least_box1" .= True],
            "bounds_source" .= ("Box 1 and 5 maxima limit development scope. The minimum excludes the no-child EIC range." :: T.Text)
          ]
  where
    h = maybe OneOwner (const TwoOwners) joint
    (owner, workers) = fromMaybe ("primary", ["primary"]) joint
    dual = owner == "both"
    businesses = (firstProfit, socialSecurityBox, if dual then "primary" else owner) : [(secondProfit, secondBox, "spouse") | dual]
    employment person
      | person `elem` workers = "OneW2"
      | dual || person == owner = "NoW2"
      | otherwise = "NoIncome"

-- The runner asks the same personal questions separately for each joint filer.
confirmationDescriptions :: [Pair]
confirmationDescriptions =
  [ describeFlag ResidentAllYear "For the entire tax year, was this filer a US citizen or US tax resident without relying on a spouse election under section 6013(g) or (h)? Check residency start and end dates. Exclude dual-status and Form 1040-NR returns.",
    describeFlag SpouseDiedIn2024Or2025 "The spouse died in 2024 or 2025.",
    describeFlag JointEligibleInDeathYear "The filer could have filed jointly in the year of death, whether or not they did.",
    describeFlag NotRemarriedByYearEnd "The filer did not remarry through December 31, 2026.",
    describeFlag PaidOverHalfHomeCosts "The filer paid more than half the cost of keeping up the home in 2026.",
    describeFlag ClaimedChildOrStepchild "The filer claims their child (including an adopted child) or stepchild among the qualifying children on Schedule 8812 line 4. A foster child alone does not qualify.",
    describeFlag SameChildHomeAllYear "That same child lived with the filer in their home all year. Count temporary absences for school, vacation, business or medical care. Exclude cases relying on the exceptions for birth, death, adoption, placement or kidnapping.",
    describeFlag NoAdditionalDeductions "No additional deductions, including non-itemizer charity on Form 1040 line 12f or Schedule 1-A deductions for tips, overtime, car loan interest or seniors.",
    describeFlag NoOtherCreditsClaimed "No other credits claimed, including the Form 2441 care credit on Schedule 3 line 2.",
    describeFlag NoCommunityDomicile "Neither spouse was domiciled in AZ, CA, ID, LA, NV, NM, TX, WA or WI at any time during the year.",
    describeFlag NoElectiveCommunityRegime "Neither spouse elected community property treatment, including in Alaska, Tennessee or South Dakota.",
    describeFlag NoRegisteredDomesticPartnership "Neither spouse was in a registered domestic partnership during the year.",
    describeFlag NoForm8958Allocation "No community income or deduction allocation applies to either spouse.",
    describeFlag EligibleForBasicDeductionOnly "The filer qualifies for the basic standard deduction with no additional amount for either spouse's age or blindness.",
    describeFlag SpouseDoesNotItemize "The spouse does not itemize. Form 1040 box 12b is clear.",
    "BeforeSection68" .= ("Both supplied non-tax amounts are after component-specific limits but before any overall section 68 reduction." :: T.Text),
    describeFlag NoLine12fCharity "No non-itemizer charitable deduction on Form 1040 line 12f.",
    describeFlag NoCarLoanInterest "No vehicle loan interest deduction on Schedule 1-A Part IV.",
    describeFlag Under65 "This filer is under age 65 at year end.",
    describeFlag NotBlind "This filer does not qualify for the additional standard deduction for blindness.",
    describeFlag NotClaimable "Nobody else can claim this filer as a dependent.",
    describeFlag OneW2 "This filer has exactly one W-2.",
    describeFlag WagesOnly "All income on the return consists of W-2 wages.",
    describeFlag StandardDeduction "The return uses the standard deduction.",
    describeFlag NoAdjustments "There are no adjustments to income on Schedule 1.",
    describeFlag NoOtherTaxes "No additional taxes apply beyond those computed for this household.",
    describeFlag NoForm1062 "Form 1062 does not apply.",
    describeFlag FilingStatusConfirmed "The filer qualifies for the selected filing status.",
    describeFlag EligibleDependentsOnly "Every dependent claimed on the return meets the applicable dependent tests.",
    describeFlag NoDoubleCounting "Each dependent is counted once, in only one Schedule 8812 category.",
    describeFlag RequiredIDsValid "The filers and claimed dependents have the identification numbers required for the credits claimed.",
    describeFlag NoOtherEICChildren "There are no other qualifying children for the earned income credit.",
    describeFlag NoExcludedPuertoRicoIncome "No income from Puerto Rico is excluded.",
    describeFlag NoForm4563 "No income is excluded under Form 4563.",
    describeFlag ProvisionalLimitConfirmed "The supplied Schedule 8812 line 13 limit equals Form 1040 line 18 less all applicable prior Schedule 3 credits, including care on line 2 and savings on line 4, floored at zero.",
    "EmploymentSSNByDueDate" .= ("This filer has an SSN valid for employment issued by the return due date, including extensions." :: T.Text),
    "USMainHomeAllYear" .= ("This filer's main home was in the United States all year." :: T.Text),
    "NotAnEICChild" .= ("This filer is not another taxpayer's qualifying child for the earned income credit." :: T.Text),
    "NoDisallowanceOrForm8862" .= ("This filer has no applicable credit disallowance, claim ban or Form 8862 requirement." :: T.Text),
    "OrdinaryWagesOnlyNoCombatClergyOrExcludedPay" .= ("Form 1040 line 1a includes all wages used for EIC, including any separately supplied qualified tips. No unreported tips, combat pay, clergy pay, household employee pay, Medicaid waiver payments or excluded pay change EIC earnings." :: T.Text),
    "NoPuertoRicoResidency" .= ("No filer was a Puerto Rico resident during the year." :: T.Text),
    "NoInvestmentIncome" .= ("The household has no investment income." :: T.Text),
    "ClaimApplicableRefundableCredits" .= ("The return claims the earned income credit and the additional child tax credit whenever each applies." :: T.Text),
    "NoAdditionalMedicareOrRailroadWithholding" .= ("No W-2 includes Additional Medicare Tax or railroad retirement withholding." :: T.Text),
    "EligibleHeadOfHousehold" .= ("The filer meets all head of household tests, including the home cost and qualifying person tests." :: T.Text),
    "EachW2Boxes1And3And5Equal" .= ("On each W-2, boxes 1, 3 and 5 are equal. Boxes 4 and 6 must equal 6.2% and 1.45% of that earner's wages respectively, each rounded half up once to cents for the year." :: T.Text),
    "OnlyClaimedOwnChildrenUnder17" .= ("The only dependents are the filer's own children, all claimed on this return and under age 17 at year end." :: T.Text),
    "SameChildrenForCTCAndEIC" .= ("The same children qualify for the child tax credit and the earned income credit." :: T.Text),
    "ChildrenYoungerUnmarriedUSCitizens" .= ("Each child is an unmarried US citizen younger than the filer or a joint spouse." :: T.Text),
    "ChildrenEmploymentSSNsByDueDate" .= ("Each child has an SSN valid for employment issued by the return due date, including extensions." :: T.Text),
    "ChildrenInUSHomeAllYear" .= ("Each child lived with the filer in the United States all year, counting qualifying temporary absences." :: T.Text),
    "ChildrenDidNotProvideHalfSupport" .= ("No child provided half or more of their own support." :: T.Text),
    "NoChildJointReturnOrCompetingClaim" .= ("No child filed a joint return and nobody else has a competing claim to a child." :: T.Text),
    "ProvisionalEarnedIncomeConfirmed" .= ("The supplied Schedule 8812 line 18a earned income equals the sum of all W-2 box 1 wages." :: T.Text),
    describeFlag NoDependents "The return has no dependents.",
    "AtLeastOneFilerAge25Through64" .= ("The filer or, on a joint return, at least one spouse is age 25 through 64 at year end." :: T.Text),
    describeFlag NoQualifyingChildForEIC "There is no qualifying child for the earned income credit.",
    describeFlag NoOtherAMTItems "No other alternative minimum tax adjustments or preferences apply.",
    describeFlag NoForm2555 "No filer files Form 2555.",
    describeFlag NoForm4972 "No tax from Form 4972 is included.",
    describeFlag NoForm8978 "There is no adjustment from Form 8978.",
    describeFlag NoScheduleJ "The return does not use Schedule J income averaging.",
    describeFlag NoSchedule2Line1z "Schedule 2 line 1z is zero.",
    describeFlag NoForeignTaxCredit "No foreign tax credit is claimed.",
    describeFlag NoForm4137Tips "There are no tips reportable on Form 4137.",
    describeFlag NoForm8919Wages "There are no wages reportable on Form 8919.",
    describeFlag NoRailroadCompensation "No filer received railroad retirement compensation.",
    describeText "AcceptDraft8995" "The filer accepts provisional Form 8995 lines 11–18, including the income limit and active QBI minimum.",
    describeText "AcceptDraft8995A" "The filer accepts provisional Form 8995-A lines 2–41 and Schedule A, including service business scaling and the minimum.",
    describeText "AcceptDraftGainWorksheets" "The filer accepts the provisional Form 1040 line 16 gain worksheets and their transfers to Form 6251 Part III.",
    describeText "AcceptDraftScheduleA" "The filer accepts provisional Schedule A lines 5e and 18 pending final instructions on the tax cap and overall limit.",
    describeText "AcceptProvisional8812" "The filer accepts the draft Schedule 8812 line 13 credit limit and line 18a earnings instructions.",
    describeText "AcceptProvisionalCreditEarnings" "The filer accepts provisional earnings rules for Schedule 8812 line 18a, EIC Worksheet B and, when applicable, Form 2441 lines 4–5.",
    describeText "ActiveNonfarmNonSSTB" "The active Schedule C business is nonfarm and is not a specified service trade or business for Form 8995.",
    describeText "ActualWagesOnlyNoDeemedIncome" "Form 2441 lines 4 and 5 use actual wages with no deemed income for a student or disabled spouse.",
    describeText "AgeRouteOnlyNoDisabilityCredit" "Schedule R eligibility rests only on age. No disability claim or disability income enters line 11.",
    describeText "AllCTCChildrenAlsoEIC" "Every child on Schedule 8812 line 4 is also a qualifying child for Form 1040 line 27a, before the three-child table cap.",
    describeText "CustodyAllocationsVerified" "Schedule 8812 lines 4 and 6 reflect any valid Form 8332 release. Schedule EIC follows residence and competing claims independently of the release.",
    describeText "AllCarePersonsIncluded" "All qualifying persons on Form 2441 line 2 are included in the supplied Schedule 8812 line 4 count.",
    describeText "AllOwnersEligibleEveryMonth" "Every reported HSA owner was eligible to contribute in each month used for Form 8889 line 3, with full-year eligibility.",
    describeText "AmountsEligibleAndFullyAllowed" "Schedule 1 lines 5 and 9 reflect allowable amounts after applicable limits. Schedule 1-A amounts meet the eligibility tests before the form's caps and phase-outs.",
    describeText "AtLeast18" "For Form 8880 eligibility this person was born on or before January 1, 2009.",
    describeText "Box5EqualsBox1CoveredWagesCappedAnnualFICA" "For each earner W-2 boxes 1 and 5 agree, Social Security wages equal box 1 capped at $184,500 and annual boxes 4 and 6 use 6.2% of capped wages and 1.45% of Medicare wages, each rounded half up to cents.",
    describeText "CareAndDependentCreditsOnly" "Form 1040 lines 19–21 include only Schedule 8812 and Form 2441 credits. No refundable credits are claimed.",
    describeText "CarePaidForWorkNoBenefits" "Form 2441 line 2 covers qualified care for work or job search, without reimbursements, prior-year expenses or Part III benefits.",
    describeText "CareSaverAndDependentCreditsOnly" "Form 1040 lines 19–21 include only Schedule 8812, Form 2441 and Form 8880 credits. No refundable credits are claimed.",
    describeText "ClaimableStatusVerified" "Another taxpayer can claim this filer under Form 1040 box 12a. The filer verified that status independently of whether anyone files a claim.",
    describeText "CodeWForCurrentYearOnly" "Form 8889 line 9 uses only 2026 employer contributions reported under W-2 box 12 code W.",
    describeText "EICDisallowedOnly" "A current EIC disallowance under Pub 596 chapter 5 bars line 27a. Schedule 8812 credits remain available and no Form 8862 is required.",
    describeText "CountedPriorDistributionsOnly" "Form 8880 line 4 includes all and only countable distributions after 2023 through the filing deadline including extensions, shared across columns when the joint-year rule applies.",
    describeText "CoveredWagesEqualCappedBox1" "Schedule SE line 8a equals this owner's W-2 box 1 capped at the $184,500 Social Security wage base.",
    describeText "DeferralsAlreadyExcludedFromBox1" "W-2 box 1 already excludes eligible pretax deferrals. The supplied payroll boxes include their applicable payroll tax amounts.",
    describeText "DeferralsExcludedFromBox1Only" "Form 8880 line 2 deferrals reduce W-2 box 1 but remain in Medicare wages and in Social Security wages up to the wage base.",
    describeText "DomesticNonfarm" "The reported Schedule C activity is a domestic nonfarm business for Schedule SE line 2 and the section 199A deduction.",
    describeText "EligibleQualifiedDividends" "Form 1040 line 3a includes only dividends eligible for preferential rates after holding-period and other qualification tests.",
    describeText "EligibleSaversNoDistributions" "Each Form 8880 line 2 contributor was born by January 1, 2009, meets the form's nonstudent test and is not claimed on another return. Neither spouse has a countable line 4 distribution.",
    describeText "EligibleUnrelatedLicensedCenter" "Form 2441 line 1 identifies an eligible unrelated care center that meets applicable licensing rules.",
    describeText "EmploymentSSNsAndUSHomeAllYear" "For Form 1040 line 27a, each filer has an employment-valid SSN by the due date including extensions and a US main home throughout the year.",
    describeText "FamilyAllocationConfirmed" "Both spouses agree to the reported family HSA allocation on Form 8889 line 6.",
    describeText "FinalScheduleDComponents" "Schedule D lines 7 and 15 include applicable carryovers. Lines 18 and 19 are the final worksheet amounts included in the long-term gain.",
    describeText "FixedCoverageAllYear" "Each owner's self-only or family HDHP coverage on Form 8889 line 1 was unchanged throughout 2026.",
    describeText "LossesFullyAllowed" "Schedule C losses carried to Schedule 1 line 3 are deductible in full after any applicable loss limitations.",
    describeText "MAGIEqualsAGI" "Form 8960 line 13 modified AGI equals Form 1040 line 11b.",
    describeText "MaterialParticipation" "Each owner materially participates in the reported business for the active QBI minimum on Form 8995 line 16 or Form 8995-A line 40 and the Form 8960 line 4b exclusion.",
    describeText "NetSSA1099NoRepaymentOrLumpSumElection" "Form 1040 line 6a is the net Social Security amount from Form SSA-1099 box 5, without repayments or a lump-sum election.",
    describeText "NoArcherMSA" "No Archer MSA contributions reduce Form 8889 line 5 through line 4.",
    describeText "NoBusinessWagesOrUBIA" "No section 199A W-2 wages or qualified property basis enters Form 8995-A lines 4 and 7.",
    describeText "NoCapitalGainDistributions" "No capital gain distributions enter Schedule D line 13 or Form 1040 line 7a.",
    describeText "NoCarryovers" "No prior qualified business loss or REIT or partnership loss enters Form 8995 lines 3 and 7.",
    describeText "NoChurchIncome" "Schedule SE line 5a has no church employee income.",
    describeText "NoCommunityAllocation" "The reported Form 1040 income and deductions need no community-property allocation on Form 8958.",
    describeText "NoCooperativeREITOrPTP" "No cooperative adjustment, qualified REIT dividend or publicly traded partnership item affects Form 1040 line 13b.",
    describeText "NoCredits" "Form 1040 lines 19–21 and refundable credit lines 27a–31 include no credits.",
    describeText "NoCreditsBeyondAgeAndChildOrOtherTaxes" "Only Schedule R and Schedule 8812 credits may apply on Form 1040 lines 19–21 and 28. No other credits or unreported additional taxes apply.",
    describeText "NoCreditsBeyondAgeOrOtherTaxes" "Only the age-based Schedule R credit may apply on Form 1040 lines 19–21. There are no refundable credits or additional taxes outside the supplied facts.",
    describeText "NoCreditsOrOtherTaxes" "No credits or additional taxes apply beyond the amounts computed for this return on Form 1040 lines 17–24a and 27a–31.",
    describeText "NoDisabilityOrNontaxableBenefits" "No disability income or untaxed benefits affect Form 1040 line 1h or Schedule R lines 11 and 13, apart from separately confirmed exclusions outside line 13.",
    describeText "NoDistributions" "No HSA distribution needs reporting on Form 8889 Part II.",
    describeText "NoEarlyDistributionTax" "No additional tax on early distributions is due on Form 5329 Part I or Schedule 2 line 8.",
    describeText "NoExemptInterestOrAdjustments" "Form 1040 line 2a and Schedule B line 3 are zero. The line 1 interest needs no other adjustment.",
    describeText "NoForeignAccountOrTrust" "Schedule B Part III requires no foreign account or foreign trust disclosure.",
    describeText "NoForm4952OrBasisDifference" "No Form 4952 election reduces preferential income and no AMT basis difference changes Schedule D amounts for Form 6251 Part III.",
    describeText "NoIncome" "This spouse has no income to report on Form 1040 lines 1–8.",
    describeText "NoJointVenture" "The Schedule C activity involves no joint venture or division of a shared business between spouses.",
    describeText "NoLine8Adjustments" "No foreign or territorial income exclusion increases Form 8880 line 8 above Form 1040 line 11a.",
    describeText "NoMedicareForOwners" "No HSA owner was enrolled in Medicare during any month used for Form 8889 line 3.",
    describeText "NoMissedDistributionTax" "No missed required distribution creates excise tax on Form 5329 Part IX.",
    describeText "NoNomineeAmounts" "All interest and dividends on Schedule B lines 1 and 5 belong to the filers, with no amounts held as nominee.",
    describeText "NoOptionalMethodsOrExemptions" "Neither the optional methods in Schedule SE Part II nor a self-employment tax exemption applies.",
    describeText "NoOtherAdjustments" "Schedule 1 line 26 includes only adjustments computed from the supplied HSA or business facts.",
    describeText "NoOtherAgeOrBlindBoxes" "Only the supplied age or blindness boxes apply on Form 1040 line 12d.",
    describeText "NoOtherBusiness" "No other business contributes profit or loss to Schedule 1 line 3 or Schedule SE.",
    describeText "NoOtherCredits" "Only the Form 8880 credit on Schedule 3 line 4 is claimed on this return.",
    describeText "NoOtherCreditsOrTaxes" "All credits and additional taxes on Form 1040 lines 17–24a and 27a–31 are covered by the selected groups.",
    describeText "NoOtherEarningsOrAdjustments" "No other earnings or adjustments change Form 1040 line 27a or Schedule 8812 line 18a.",
    describeText "NoOtherIncomeOrAdjustments" "All Form 1040 lines 1–8 income and Schedule 1 Part II adjustments are accounted for by the supplied facts.",
    describeText "NoOtherQBIOrCarryovers" "Forms 8995 and 8995-A have no QBI items or carryovers outside the supplied Schedule C businesses and related adjustments.",
    describeText "NoOtherScheduleRExclusions" "There are no other nontaxable pensions, annuities or disability amounts to include on Schedule R line 13b.",
    describeText "NoOtherTaxesBeyondSEAndMedicare" "Schedule 2 includes only the computed Schedule SE tax on line 4 and Form 8959 tax on lines 11 and 17b.",
    describeText "NoPartIII" "No failure of a testing period requires income or additional tax on Form 8889 Part III.",
    describeText "NoPartIIIBenefits" "No dependent care benefits, including W-2 box 10 amounts, require Form 2441 Part III.",
    describeText "NoPassiveQBI" "The rental or passive amounts on Schedule 1 line 5 contribute no qualified business income to Form 8995 or 8995-A.",
    describeText "NoPreRetirementDisabilityPension" "No pension payment belongs on Form 1040 line 1h as disability pay before minimum retirement age.",
    describeText "NoPriorExcess" "There is no prior-year HSA excess to report on Form 5329 Part VII line 42.",
    describeText "NoQBICarryoversOrOtherQBIItems" "The only Form 1040 line 13b inputs are the reported business profits and their deductible SE tax adjustments, with no QBI loss carryover.",
    describeText "NoQBIOrCarryovers" "No current qualified business income or prior loss carryover enters Form 1040 line 13b or Form 8995.",
    describeText "NoQualifiedFunding" "No qualified HSA funding distribution enters Form 8889 line 10.",
    describeText "NoReclassifiedWages" "No wage amount on Form 1040 line 1 is reclassified as Schedule C business income.",
    describeText "NoReimbursementsOrCarryovers" "No reimbursement, prior-year expense or carryover changes Form 2441 lines 2–3 or 9b.",
    describeText "NoSALTExclusions" "No foreign or territorial exclusions increase MAGI for the Schedule A line 5e state and local tax limit.",
    describeText "NoSchedule1AOrCharity" "There is no Form 1040 line 12f charitable deduction or Schedule 1-A line 44 deduction.",
    describeText "NoTips" "No tips affect W-2 box 7 or Schedule SE line 8a.",
    describeText "NoUnreportedSpouseCoverage" "All spousal HDHP coverage affecting Form 8889 lines 3 and 6 is reported.",
    describeText "NoW2" "This person's Form 1040 line 1a includes no W-2 wages.",
    describeText "NoWorksheetExclusionsOrSpecialAdjustments" "Pub 915 Worksheet 1 has no excluded income on line 5 and requires no special adjustments or alternate worksheet.",
    describeText "NonTaxAmountsNetOfComponentLimits" "The non-tax amounts for Schedule A line 18 and Form 6251 line 3 already reflect each component's own limits.",
    describeText "NotClaimed" "No other taxpayer claims this person as a dependent for 2026 under the Form 8880 eligibility test.",
    describeText "NotStudent" "This person was not a full-time student or full-time farm trainee under the Form 8880 five-calendar-month test.",
    describeText "OneActiveDomesticQualifiedNonSSTB" "Exactly one active domestic business generates qualified income for Form 1040 line 13b and it is not a specified service business.",
    describeText "OneActiveDomesticQualifiedNonSSTBEach" "Each spouse has one active domestic qualified business for Form 1040 line 13b and neither is a specified service business.",
    describeText "OneDomesticPayerPerTypeAtMost" "Schedule B lines 1 and 5 each have at most one payer, located in the United States.",
    describeText "OnlySameEligibleChildrenForCTCAndEIC" "The only dependents are the same eligible children for Schedule 8812 line 4 and Form 1040 line 27a.",
    describeText "OnlyVerifiedCTCChildren" "All dependents qualify for Schedule 8812 line 4, with identifiers verified and no other dependents on line 6.",
    describeText "OrdinaryCoveredWagesOnly" "W-2 box 5 includes only ordinary wages subject to both Medicare and Social Security, with box 3 capped at the annual wage base.",
    describeText "OtherIncomeIsNoninvestment" "The supplied Schedule 1 line 9 other income contributes nothing to Form 8960 Part I.",
    describeText "OtherLine9NonEarned" "The supplied Schedule 1 line 9 amount contributes no earnings to Form 1040 line 27a or Schedule 8812 line 18a.",
    describeText "PassiveRentAndNoInvestmentExpenses" "Schedule 1 line 5 is fully allowed passive rental income or loss on Form 8960 line 4a. No expenses or allocable taxes remain for Part II.",
    describeText "PrimaryHasHSA" "The primary filer owns the HSA reported on Form 8889 Part I.",
    describeText "ProviderNameAddressEINAndPaymentVerified" "The provider name, address, EIN and amount paid on Form 2441 line 1 have been verified.",
    describeText "ProvisionalLine13bConfirmed" "The supplied Form 1040 line 13b is the independently verified provisional QBI deduction for this return, including the taxable income limit.",
    describeText "QualifiedPlansOnly" "The supplied IRA and pension amounts are from qualifying plans excluded from Form 8960 line 3.",
    describeText "QualifyingChildrenUnder13DuringCare" "Each person on Form 2441 line 2 was a qualifying child under 13 when care was provided.",
    describeText "QualifyingRothAndCodeDOnly" "Form 8880 lines 1–2 contain only eligible Roth IRA contributions and W-2 box 12 code D deferrals.",
    describeText "RegularNonfarmSEOnly" "Schedule SE Part I reports only regular nonfarm self-employment earnings from Schedule C.",
    describeText "RegularSEMethod" "Schedule SE Part I uses the regular method, with no optional method, exemption or church employee income.",
    describeText "RentalNotBusiness461" "None of the rental loss on Schedule 1 line 5 is attributable to a trade or business for section 461(l). Form 461 line 11 removes the loss from the business calculation.",
    describeText "ScheduleCLine31Only" "Form 1040 income consists only of Schedule C line 31 profit through Schedule 1 line 3.",
    describeText "SeparateSoleOwners" "Each spouse separately owns the business on that spouse's Schedule C and reports its profit on their own Schedule SE line 2.",
    describeText "SignedLine9Verified" "The signed Schedule 1 line 9 contribution is verified after exclusions and loss limits, with no overlap with separately supplied income.",
    describeText "SoleOwnerOnly" "The named spouse alone owns the business whose Schedule C line 31 enters Schedule SE line 2.",
    describeText "SpouseItemizes" "The separately filing spouse itemizes, so Form 1040 box 12b applies and the standard deduction is zero.",
    describeText "SpouseNoGrossIncomeNotFilingNotClaimable" "For the spouse's Form 1040 line 12d boxes, the spouse had no gross income, files no return and cannot be claimed by another taxpayer.",
    describeText "SpouseNotItemizing" "The separately filing spouse does not itemize. Form 1040 box 12b is clear.",
    describeText "StatusAndStandardDeductionVerified" "The selected Form 1040 filing status is correct and the filer qualifies for the standard deduction on line 12e under the supplied boxes.",
    describeText "StatusVerified" "Form 1040 filing status has been verified, including any qualifying person and household costs it requires.",
    describeText "Under65NotBlindNotClaimable" "For every filer, Form 1040 boxes 12a and 12d for dependency, age and blindness are clear.",
    describeText "UntaxedIRAIsRolloverOrBasis" "Any IRA amount omitted from Form 1040 line 4b is a rollover or recovery of basis under the Internal Revenue Code.",
    describeText "UntaxedPensionIsCodeCostRecovery" "The difference between gross pension income and Form 1040 line 5b is recovery of cost under the Code and adds nothing to Schedule R line 13b.",
    describeText "VerifiedBusinessWagesAlreadyExpensed" "The qualifying W-2 wages on Form 8995-A line 4 are verified business wages already deducted in figuring Schedule C profit.",
    describeText "VerifiedChildAndOtherDependentCounts" "Each dependent is eligible, identified and counted once on Schedule 8812 line 4 or line 6.",
    describeText "VerifiedEICChildCount" "The full qualifying child count for Form 1040 line 27a has been verified under Schedule EIC, including relationship, age, residency and competing claims.",
    describeText "VerifiedQualifiedPropertyBasis" "Form 8995-A line 7 uses verified unadjusted basis immediately after acquisition of qualified property allocable to the business.",
    describeText "W2AndScheduleCLine31Only" "Form 1040 income consists only of W-2 wages on line 1a and Schedule C line 31 profit through Schedule 1 line 3.",
    describeText "WagesAndOrdinaryInvestmentIncomeOnly" "Form 1040 income consists only of line 1a wages, line 2b interest and line 3b dividends with zero qualified dividends on line 3a.",
    describeText "WorkRelatedCarePaidAndIncurredThisYear" "Form 2441 line 2 column d includes only expenses paid and incurred during 2026 so the filers could work or seek work."
  ]
  where
    describeText :: T.Text -> T.Text -> Pair
    describeText key message = Key.fromText key .= message
    describeFlag :: (Show a) => a -> T.Text -> Pair
    describeFlag key message = Key.fromString (show key) .= message

refundChildren :: Household -> [T.Text]
refundChildren Separate = []
refundChildren _ = ["eic_children", "eic_three"]

describeRefund :: Household -> T.Text -> T.Text -> T.Text -> T.Text -> Value
describeRefund h floorGuard eic actc variant =
  object $
    [ "confirm_true" .= flags,
      "spouse_confirm_true" .= (map show (spouseFacts h) ++ [x | joint, x <- personal]),
      "exclude_true" .= map show (if kids then dependentExclusions else requiredExclusions),
      "box1" .= object ["positive_per_owner" .= True, "total_min_inclusive" .= (1 :: Int), "total_max_inclusive" .= (95000 :: Int), "min_source" .= ("Publication 596 (2026), p.24" :: T.Text), "max_source" .= ("Development ceiling" :: T.Text)],
      "whole_cents" .= True,
      "allow_nonzero" .= [floorGuard],
      "credit_outputs" .= object ["L27a" .= eic, "L28" .= actc],
      "source" .= ("https://www.irs.gov/pub/irs-pdf/p596.pdf chapters 1–4 and Publication 1040 EIC Table" :: T.Text),
      "required_amounts" .= Map.fromList amounts,
      "inactive_refund_zero" .= (refundableInputs \\ map fst amounts)
    ]
      ++ ( if kids
             then
               [ "inactive_dependents_zero" .= ["us_form_8812_L6" :: T.Text],
                 "count_total" .= object ["keys" .= ["us_form_8812_L4" :: T.Text], "min" .= (if three then 3 else 1 :: Int), "max" .= (if three then 3 else 2 :: Int)],
                 "provisional" .= ("Schedule 8812 line 13 must equal line 18 tax. Stipulate line 18a equal to ordinary wages pending final instructions. Line 28 is provisional." :: T.Text)
               ]
             else []
         )
  where
    kids = variant /= "eic_childless"
    three = variant == "eic_three"
    joint = h == TwoOwners
    personal = ["EmploymentSSNByDueDate", "USMainHomeAllYear", "NotAnEICChild", "NoDisallowanceOrForm8862", "OrdinaryWagesOnlyNoCombatClergyOrExcludedPay"]
    flags =
      map show dependentConfirmations
        ++ personal
        ++ ["FilingStatusConfirmed", "NoPuertoRicoResidency", "NoInvestmentIncome", "NoOtherCreditsClaimed", "ClaimApplicableRefundableCredits", "NoAdditionalMedicareOrRailroadWithholding"]
        ++ ["EligibleHeadOfHousehold" | h == Head]
        ++ ["EachW2Boxes1And3And5Equal" | three]
        ++ ( if kids
               then
                 map show (filter (`notElem` [NoOtherCreditsClaimed, FilingStatusConfirmed]) (dependentFactsFor h))
                   ++ ["OnlyClaimedOwnChildrenUnder17", "SameChildrenForCTCAndEIC", "ChildrenYoungerUnmarriedUSCitizens", "ChildrenEmploymentSSNsByDueDate", "ChildrenInUSHomeAllYear", "ChildrenDidNotProvideHalfSupport", "NoChildJointReturnOrCompetingClaim", "ProvisionalEarnedIncomeConfirmed"]
               else ["NoDependents", "AtLeastOneFilerAge25Through64"]
           )
    descriptor owner field extra = object (["owner" .= (owner :: T.Text), "field" .= (field :: T.Text)] ++ extra)
    amounts =
      if kids
        then
          [ ("us_form_8812_L4", descriptor "return" "qualifying_children" []),
            ("us_form_8812_L13", descriptor "return" "supplied_limit" ["whole_cents" .= False, "provisional_item" .= show ChildCreditLimit]),
            ("refunds_L18a", descriptor "return" "provisional_earned_income" ["equals_box1_total" .= True, "provisional_item" .= show EarnedIncome8812])
          ]
            ++ [("refunds_" <> key, descriptor owner field ["equal_wage_boxes_rate_bps" .= bps, "source" .= ("https://www.irs.gov/pub/irs-prior/p15--2026.pdf pp. 1-2, stipulated annual half-up cents" :: T.Text)]) | three, (key, owner, field, bps) <- payroll joint]
        else []
