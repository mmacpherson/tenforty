-- | Admission and the development manifest consume the same policy.
module WagePolicy2026 (Confirmation (..), Exclusion (..), Household (..), statusFor, requiredRoute, confirmations, requiredExclusions, spouseFacts, box1Floor, box1Ceiling, box5Floor, box5Ceiling, zeroChecks) where

import TenForty
import US1040Core_2026 (TaxRoute (Ordinary))

data Confirmation
  = Under65
  | NotBlind
  | NotClaimable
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

data Household = OneOwner | TwoOwners deriving (Eq, Show)

statusFor :: Household -> FilingStatus
statusFor OneOwner = Single
statusFor TwoOwners = MarriedJoint

requiredRoute :: TaxRoute
requiredRoute = Ordinary

confirmations :: [Confirmation]
confirmations = [minBound .. maxBound]

requiredExclusions :: [Exclusion]
requiredExclusions = [minBound .. maxBound]

spouseFacts :: Household -> [Confirmation]
spouseFacts OneOwner = []
spouseFacts TwoOwners = [Under65, NotBlind, NotClaimable, OneW2]

-- Inclusive dollar bounds on household totals. Box 1 ceilings limit the
-- tested range independently of the Medicare thresholds.
box1Floor, box1Ceiling, box5Floor, box5Ceiling :: Household -> Integer
box1Floor OneOwner = 19540
box1Floor TwoOwners = 26820
box1Ceiling OneOwner = 200000
box1Ceiling TwoOwners = 250000
box5Floor _ = 0
box5Ceiling OneOwner = 200000
box5Ceiling TwoOwners = 250000

zeroChecks :: [(FormId, LineId)]
zeroChecks = [("us_form_6251", "A11"), ("us_form_8959", "L12")]
