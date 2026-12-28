-- | Admission and the development manifest consume the same policy.
module WagePolicy2026 (Confirmation (..), Exclusion (..), Household (..), SeparateFact (..), separateFacts, statusFor, requiredRoute, confirmations, requiredExclusions, personalFacts, spouseFacts, box1Floor, box1Ceiling, box5Floor, box5Ceiling, mixedBox1Max, mixedBox5Max, socialSecurityBox, secondBox, firstProfit, secondProfit, investmentKeys, investmentLimit, wageMedicare, seKeys, seCeiling, seMinimum, zeroChecks, SaverFact (..), saverFacts, saverSpouseFacts, saverConfirmations, saverAmounts, saverKeys, HsaFact (..), hsaFacts, hsaConfirmations, hsaAmounts, hsaKeys, DependentFact (..), dependentFacts, dependentFactsFor, dependentConfirmations, dependentExclusions, dependentFloor, dependentAmounts, dependentKeys, dependentCountKeys, maxDependents, careFacts, careAmounts, careKeys, combinedCareFacts, combinedSaverFacts) where

import Data.Text (Text)
import TenForty
import US1040Core_2026 (TaxRoute (Ordinary))

data Confirmation
  = Under65
  | NotBlind
  | NotClaimable
  | ResidentAllYear
  | NoDependents
  | OneW2
  | WagesOnly
  | StandardDeduction
  | NoAdjustments
  | NoAdditionalDeductions
  | NoCredits
  | NoOtherTaxes
  | NoForm1062
  deriving (Bounded, Enum, Eq, Ord, Show)

-- No dependents does not establish that the filer has no EIC child.
data Exclusion
  = NoQualifyingChildForEIC
  | NoOtherAMTItems
  | NoForm2555
  | NoForm4972
  | NoForm8978
  | NoScheduleJ
  | NoSchedule2Line1z
  | NoForeignTaxCredit
  | NoForm4137Tips
  | NoForm8919Wages
  | NoRailroadCompensation
  deriving (Bounded, Enum, Eq, Ord, Show)

data Household = OneOwner | TwoOwners | Head | Separate | Survivor deriving (Eq, Show)

-- Form 1040 box 12b and IRS Pub. 555. Exclude allocation cases
-- entirely, including elections and registered domestic partnerships.
data SeparateFact = EligibleForBasicDeductionOnly | SpouseDoesNotItemize | NoCommunityDomicile | NoElectiveCommunityRegime | NoRegisteredDomesticPartnership | NoForm8958Allocation | NoLine12fCharity | NoCarLoanInterest deriving (Bounded, Enum, Eq, Ord, Show)

separateFacts :: [SeparateFact]
separateFacts = [minBound .. maxBound]

statusFor :: Household -> FilingStatus
statusFor Survivor = QualifyingWidow
statusFor Separate = MarriedSeparate
statusFor Head = HeadOfHousehold
statusFor OneOwner = Single
statusFor TwoOwners = MarriedJoint

requiredRoute :: TaxRoute
requiredRoute = Ordinary

confirmations :: [Confirmation]
confirmations = [minBound .. maxBound]

requiredExclusions :: [Exclusion]
requiredExclusions = [minBound .. maxBound]

-- ResidentAllYear covers the full tax year independently of a spouse
-- election. Green-card and substantial-presence cases depend on effective
-- residency dates. Exclude dual-status and Form 1040-NR filers.
-- IRS Pub. 519 (2025), chapters 1, 5 and 6, and Form 1040 instructions
-- (2025), pp. 13-14, Nonresident aliens and dual-status aliens.
-- https://www.irs.gov/pub/irs-prior/p519--2025.pdf
-- https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf
personalFacts :: [Confirmation]
personalFacts = [Under65, NotBlind, NotClaimable, ResidentAllYear]

spouseFacts :: Household -> [Confirmation]
spouseFacts Survivor = []
spouseFacts Separate = []
spouseFacts Head = []
spouseFacts OneOwner = []
spouseFacts TwoOwners = personalFacts ++ [OneW2]

-- Inclusive dollar bounds on household totals. Box 1 ceilings limit the
-- tested range independently of the Medicare thresholds.
box1Floor, box1Ceiling, box5Floor, box5Ceiling :: Household -> Integer
-- Publication 596 (2026), Rule 3. A separate filer without an EIC
-- qualifying child is ineligible even when living apart all year.
box1Floor Separate = 1
box1Floor Survivor = dependentFloor Survivor
box1Floor Head = dependentFloor Head
box1Floor OneOwner = 19540
box1Floor TwoOwners = 26820
box1Ceiling Survivor = 200000
box1Ceiling Separate = 125000
box1Ceiling Head = 200000
box1Ceiling OneOwner = 200000
box1Ceiling TwoOwners = 250000
box5Floor _ = 0
box5Ceiling Survivor = 200000
box5Ceiling Separate = 125000
box5Ceiling Head = 200000
box5Ceiling OneOwner = 200000
box5Ceiling TwoOwners = 250000

seCeiling :: Household -> Integer
seCeiling TwoOwners = 403500
seCeiling _ = 201750

seMinimum :: Integer
seMinimum = 400

mixedBox1Max, mixedBox5Max :: Integer
mixedBox1Max = 220000
mixedBox5Max = 225000

socialSecurityBox, secondBox, firstProfit, secondProfit :: Text
secondBox = "us_schedule_se_b_L8a"
firstProfit = "us_schedule_1_FirstBusiness"
secondProfit = "us_schedule_1_SecondBusiness"
socialSecurityBox = "us_schedule_se_L8a"

wageMedicare :: (FormId, LineId)
wageMedicare = ("us_form_8959", "L12")

seKeys :: [Text]
seKeys = [firstProfit, secondProfit, "se_scope_Supplied"]

investmentKeys :: [Text]
investmentKeys = ["us_schedule_b_L1", "us_schedule_b_L5", "wages_L3a"]

-- MAGI equals AGI under the explicit exclusions in this variant.
-- https://www.irs.gov/individuals/net-investment-income-tax
investmentLimit :: Household -> Integer
investmentLimit Survivor = 250000
investmentLimit Separate = 125000
investmentLimit TwoOwners = 250000
investmentLimit _ = 200000

zeroChecks :: [(FormId, LineId)]
zeroChecks = [("us_form_6251", "A11"), wageMedicare, ("us_form_8889", "Invalid"), ("us_form_8889", "Excess"), ("us_schedule_1", "LowAGI"), ("us_form_8812", "Mismatch"), ("us_form_2441", "Benefits"), ("se_scope", "LowSE"), ("se_scope", "Ceiling"), ("us_form_6251", "OverBand"), ("se_scope", "Minimum"), ("se_scope", "Mismatch"), ("wages", "OverNIIT"), ("us_form_8995", "Over"), ("us_schedule_a", "Over"), ("us_form_6251", "SeparateAdjustment")]

-- The saver path replaces NoCredits with NoOtherCredits. The form can
-- allow one eligible spouse to claim alone. This narrower policy requires
-- affirmative eligibility for both, even when one contributes nothing.
data SaverFact = AtLeast18 | NotStudent | NotClaimed | NoOtherCredits | NoLine8Adjustments | QualifyingRothAndCodeDOnly | CountedPriorDistributionsOnly
  deriving (Eq, Ord, Show, Enum, Bounded)

saverFacts :: [SaverFact]
saverFacts = [minBound .. maxBound]

saverSpouseFacts :: Household -> [SaverFact]
saverSpouseFacts Survivor = []
saverSpouseFacts Separate = []
saverSpouseFacts Head = []
saverSpouseFacts OneOwner = []
saverSpouseFacts TwoOwners = [AtLeast18, NotStudent, NotClaimed]

saverConfirmations :: [Confirmation]
saverConfirmations = filter (/= NoCredits) confirmations

-- Line 2 is supplied separately. Box 1 already excludes these deferrals.
-- Only distributions from years filed jointly count in both columns.
saverAmounts :: Household -> [(Text, Text, Text)]
saverAmounts h =
  [ ("us_form_8880_L1a", "primary", "roth_ira"),
    ("us_form_8880_L2a", "primary", "w2_box12_code_d"),
    ("us_form_8880_OnlyA", "primary", "prior_distributions_owner_only")
  ]
    ++ case h of
      Survivor -> []
      Separate -> []
      Head -> []
      OneOwner -> []
      TwoOwners ->
        [ ("us_form_8880_L1b", "spouse", "roth_ira"),
          ("us_form_8880_L2b", "spouse", "w2_box12_code_d"),
          ("us_form_8880_OnlyB", "spouse", "prior_distributions_owner_only"),
          ("us_form_8880_Shared", "both", "prior_distributions_joint_years")
        ]

saverKeys :: Household -> [Text]
saverKeys h = [key | (key, _, _) <- saverAmounts h]

data HsaFact = PrimaryHasHSA | AllOwnersEligibleEveryMonth | FixedCoverageAllYear | NoMedicareForOwners | NoOtherAdjustments | NoArcherMSA | NoQualifiedFunding | NoDistributions | NoPartIII | NoPriorExcess | CodeWForCurrentYearOnly | NoUnreportedSpouseCoverage | FamilyAllocationConfirmed
  deriving (Eq, Ord, Show, Enum, Bounded)

hsaFacts :: [HsaFact]
hsaFacts = [minBound .. maxBound]

hsaConfirmations :: [Confirmation]
hsaConfirmations = filter (/= NoAdjustments) confirmations

hsaAmounts :: Household -> [(Text, Text, Text)]
hsaAmounts h =
  owner "A" "primary" ++ case h of
    Survivor -> []
    Separate -> []
    Head -> []
    OneOwner -> []
    TwoOwners -> owner "B" "spouse" ++ [("us_form_8889_Both", "both", "two_hsas"), ("us_form_8889_Share", "both", "primary_family_allocation")]
  where
    owner suffix who = [("us_form_8889_" <> k <> suffix, who, field) | (k, field) <- [("Family", "family_coverage"), ("Older", "age_55_or_older"), ("L2", "direct"), ("L9", "w2_box12_code_w")]]

hsaKeys :: Household -> [Text]
hsaKeys h = [key | (key, _, _) <- hsaAmounts h]

-- Ages alone cannot establish eligibility. The counts are already
-- classified, disjoint and exhaustive for the explicitly claimed dependents.
data DependentFact = FilingStatusConfirmed | EligibleDependentsOnly | RequiredIDsValid | NoDoubleCounting | NoOtherEICChildren | NoOtherCreditsClaimed | NoExcludedPuertoRicoIncome | NoForm4563 | ProvisionalLimitConfirmed | CareAndDependentCreditsOnly | QualifyingChildrenUnder13DuringCare | AllCarePersonsIncluded | EligibleUnrelatedLicensedCenter | ProviderNameAddressEINAndPaymentVerified | WorkRelatedCarePaidAndIncurredThisYear | NoReimbursementsOrCarryovers | NoPartIIIBenefits | ActualWagesOnlyNoDeemedIncome | NoCommunityAllocation | CareSaverAndDependentCreditsOnly | SpouseDiedIn2024Or2025 | JointEligibleInDeathYear | NotRemarriedByYearEnd | PaidOverHalfHomeCosts | ClaimedChildOrStepchild | SameChildHomeAllYear
  deriving (Eq, Ord, Show, Enum, Bounded)

dependentFacts :: [DependentFact]
dependentFacts = [minBound .. ProvisionalLimitConfirmed]

-- IRS Publication 501, Qualifying Surviving Spouse. Require an actual
-- dependent child on line 4 and full-year residence without exceptions.
dependentFactsFor :: Household -> [DependentFact]
dependentFactsFor Survivor = dependentFacts ++ [SpouseDiedIn2024Or2025 .. SameChildHomeAllYear]
dependentFactsFor _ = dependentFacts

careFacts :: [DependentFact]
careFacts = filter (/= NoOtherCreditsClaimed) dependentFacts ++ [CareAndDependentCreditsOnly .. NoCommunityAllocation]

-- Only the combined variant permits all three credits. Preserve both
-- spouses' eligibility checks, including when one contributes nothing.
combinedCareFacts :: [DependentFact]
combinedCareFacts = CareSaverAndDependentCreditsOnly : filter (/= CareAndDependentCreditsOnly) careFacts

combinedSaverFacts :: [SaverFact]
combinedSaverFacts = filter (/= NoOtherCredits) saverFacts

careAmounts :: Household -> [(Text, Text, Text)]
careAmounts h =
  [("us_form_2441_Persons", "return", "qualifying_persons"), ("us_form_2441_L2d", "return", "qualified_expenses"), ("us_form_2441_Box10A", "primary", "w2_box10")] ++ [("us_form_2441_Box10B", "spouse", "w2_box10") | h == TwoOwners]

careKeys :: Household -> [Text]
careKeys h = [k | (k, _, _) <- careAmounts h]

dependentConfirmations :: [Confirmation]
dependentConfirmations = filter (`notElem` [NoDependents, NoCredits]) confirmations

dependentExclusions :: [Exclusion]
dependentExclusions = filter (/= NoQualifyingChildForEIC) requiredExclusions

-- Publication 1040 EIC table, final footnotes on pp. 26–27. Use the
-- highest completed phaseout even when fewer children qualify.
dependentFloor :: Household -> Integer
dependentFloor TwoOwners = 70244
dependentFloor _ = 62974

maxDependents :: Int
maxDependents = 3

dependentAmounts :: [(Text, Text)]
dependentAmounts = [("us_form_8812_L4", "qualifying_children"), ("us_form_8812_L6", "other_dependents"), ("us_form_8812_L13", "supplied_limit")]

dependentKeys :: [Text]
dependentKeys = map fst dependentAmounts

dependentCountKeys :: [Text]
dependentCountKeys = ["us_form_8812_L4", "us_form_8812_L6"]
