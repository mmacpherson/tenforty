module TenForty.Obligation
  ( FactUnit (..),
    unitName,
    FactKind (..),
    Absence (..),
    Surface (..),
    Fact (..),
    Stub (..),
    Rejection (..),
    Planning (..),
    IntegerQuantity (..),
    Comparison (..),
    Invariant (..),
    Ignored (..),
    ReportValue (..),
    ReportCondition (..),
    InputInvariant (..),
    InputComparison (..),
    Obligation (..),
  )
where

import Data.Text (Text)
import TenForty.Types

data FactUnit u where
  DollarsUnit :: FactUnit Dollars
  CountUnit :: FactUnit Count
  BoolUnit :: FactUnit Truth

unitName :: FactUnit u -> Text
unitName DollarsUnit = "Dollars"
unitName CountUnit = "Count"
unitName BoolUnit = "Bool"

-- | 'DerivedInput' names an internal derivation a federal binding writes.
data FactKind = Bound Text | StateFact Text | RawFact | DerivedInput Text
  deriving stock (Eq, Show)

data Absence
  = ZeroIfAbsent
  | Required
  | Baseline Bool Text
  | SilentBaseline Bool Text Text
  deriving stock (Eq, Show)

data Surface = Python | Browser | Raw
  deriving stock (Eq, Show)

data Fact = Fact
  { factLine :: LineId,
    factKind :: FactKind,
    factUnit :: Text,
    factSupply :: [Surface],
    factPolicies :: [(FilingStatus, Absence)],
    factWholeDollars :: Bool,
    factSource :: Text
  }
  deriving stock (Eq, Show)

data Stub = Stub LineId Text Text
  deriving stock (Eq, Show)

data Rejection = WhenNonzero Text [Text] Text
  deriving stock (Eq, Show)

data Planning = PlanningNeedsOwner Text [FilingStatus] [Text] Text
  deriving stock (Eq, Show)

data IntegerQuantity
  = IntegerLiteral Integer
  | IntegerLine LineId
  | IntegerSum [IntegerQuantity]
  | IntegerDifference IntegerQuantity IntegerQuantity
  deriving stock (Eq, Show)

data Comparison = LessEqual IntegerQuantity IntegerQuantity | Less IntegerQuantity IntegerQuantity | Equal IntegerQuantity IntegerQuantity
  deriving stock (Eq, Show)

data Invariant = Require
  { requireId :: Text,
    requireStatuses :: [FilingStatus],
    requirePresent :: [LineId],
    requireTrue :: [LineId],
    requirePredicates :: [Comparison],
    requireMessage :: Text
  }
  deriving stock (Eq, Show)

data Ignored = IgnoredByLaw Text Text [LineId]
  deriving stock (Eq, Show)

-- | The value a reported assumption records: text or a whole number.
data ReportValue = ReportText Text | ReportInteger Integer
  deriving stock (Eq, Show)

-- | When a reported assumption applies, read from the request alone.
-- 'ReportNonzero' and 'ReportPositive' read a concept's normalized value,
-- 'ReportPresent' whether
-- the caller supplied a concept (non-null) and 'ReportStatePresent' whether
-- the caller supplied one of this form's state facts, 0 or false included.
-- 'ReportStateTrue' requires an explicitly true Boolean state fact.
data ReportCondition
  = ReportAlways
  | ReportForcedItemized
  | ReportAll [ReportCondition]
  | ReportAny [ReportCondition]
  | ReportNot ReportCondition
  | ReportNonzero Text
  | ReportPositive Text
  | ReportPresent Text
  | ReportStatePresent Text
  | ReportStateTrue Text
  deriving stock (Eq, Show)

-- | A comparison of two count concepts' raw supplied values.
data InputComparison = InputLessEqual Text Text
  deriving stock (Eq, Show)

-- | A bound on the request's own counts, checked before any derivation. A
-- concept in 'inputRequirePresent' must be supplied for the bound to apply;
-- an omitted operand reads its default, 0.
data InputInvariant = InputRequire
  { inputRequireId :: Text,
    inputRequireStatuses :: [FilingStatus],
    inputRequirePresent :: [Text],
    inputRequirePredicates :: [InputComparison],
    inputRequireMessage :: Text
  }
  deriving stock (Eq, Show)

data Obligation
  = DeclaredFact Fact
  | -- | A federal input line lowered from a concept or derivation. It
    -- annotates an existing input and leaves the graph unchanged.
    DeclaredBinding Fact
  | DeclaredStub Stub
  | DeclaredRejection Rejection
  | DeclaredPlanning Planning
  | DeclaredInvariant Invariant
  | -- | A federal bound on the request's counts, refused as invalid input.
    DeclaredInputInvariant InputInvariant
  | DeclaredIgnored Ignored
  | ReportedConvention Text Text Text [Text] Text
  | UnavailableStatus FilingStatus Text Text
  | NonnegativePublicAmount Text
  | RequiredWhen Text Text [Text] Bool Text
  | -- | Assumption id, its input path (empty for none), a 0/1 line, whether
    -- it is reported only while the federal earned income credit is not
    -- determined, and the text: the assumption is reported when the line is 1.
    ReportedWhenLine Text Text LineId Bool Text
  | -- | Assumption id, its input path (empty for none), the value it records,
    -- the condition and the text: the assumption is reported when the
    -- condition holds. It reads the request, not the graph.
    ReportedWhen Text Text ReportValue ReportCondition Text
  | -- | Field, criterion id, statuses, a 0/1 line and the reason: the state
    -- fact is required on those statuses when it is absent and the line is 1.
    RequiredWhenLine Text Text [FilingStatus] LineId Text
  | -- | Field, criterion id, statuses, a 0/1 line, the outputs exempt from it
    -- and the reason: for a derivative or solve whose output reads this
    -- form's lines other than the exempt ones, the state fact is required on
    -- those statuses when it is absent and the line is 1 (at the point, and
    -- at a solve's answer). Plain evaluation does not read it.
    PlanningRequiredWhenLine Text Text [FilingStatus] LineId [LineId] Text
  | -- | A state fact and a raw Bool line set to 1 when the fact is supplied,
    -- so the graph can tell an absent fact from a supplied zero.
    FactPresence Text LineId
  | PublicOutput Text LineId
  | -- | A positive declaration that the jurisdiction levies no individual
    -- income tax, with the line that carries its zero tax.
    NoIndividualIncomeTax Text LineId
  deriving stock (Eq, Show)
