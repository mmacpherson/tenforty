module TenForty.DSL
  ( -- * Form Construction
    form,
    defineTable,
    outputs,
    fact,
    factFor,
    bindsConcept,
    bindsDerivation,
    browserInput,
    pythonInput,
    rawFactWithPolicies,
    stateFact,
    declare,
    stateFactFor,
    rawFact,
    stub,
    rejects,
    requireThat,
    planningNeedsOwner,
    reportedConvention,
    reportedConventionUnlessSupplied,
    reportedWhenLine,
    reportedWhen,
    requireInputs,
    ignoredByLaw,
    publicOutput,
    noIndividualIncomeTax,
    present,
    ifTrue,
    asDollars,
    truth,
    module TenForty.Obligation,

    -- * Line Definition (Full API)
    input,
    compute,
    worksheet,

    -- * Line Definition (Convenience)

    -- | Shorthand for common patterns
    keyInput,
    -- \^ Important user input
    keyOutput,
    -- \^ Important computed result
    interior,
    -- \^ Intermediate calculation (carrier node)

    -- * Expression Operators
    (.+.),
    (.-.),
    (.*.),
    (./.),
    neg,
    maxE,
    minE,
    max0,
    ifPos,
    ifNeg,
    ifGte,
    floorE,
    roundE,

    -- * Tax-Expert-Friendly Helpers
    sumOf,
    subtractNotBelowZero,
    excessOf,
    smallerOf,
    greaterOf,
    percent,

    -- * Literals
    dollars,
    rate,
    lit,

    -- * References
    line,
    importLine,
    importForm,
    lineRef,

    -- * Tax Operations
    bracketTax,
    bracketRateAt,
    tableLookup,
    byStatusE,
    taxTableBandTax,
    tableBandMidpoint,
    tableRoundToDollar,
    TaxTable,
    mkTaxTable,

    -- * Re-exports
    module TenForty.Types,
    module TenForty.Form,
    module TenForty.Table,
    module TenForty.PhaseOut,
    Expr,
  )
where

import Control.Monad.State.Strict
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import TenForty.Concepts (Concept (..), Unit (..))
import TenForty.Concepts qualified as Concepts
import TenForty.Expr
import TenForty.Expr qualified as E
import TenForty.Form hiding (compute, input, worksheet)
import TenForty.Form qualified as F
import TenForty.Obligation
import TenForty.PhaseOut
import TenForty.Table hiding (TableLookup)
import TenForty.TaxTable
import TenForty.Types

form :: FormId -> Int -> FormBuilder () -> Either FormError Form
form = buildForm

defineTable :: Table -> FormBuilder ()
defineTable tbl = modify' $ \s ->
  s
    { bsTables = Map.insert (tableId tbl) tbl (bsTables s)
    }

outputs :: [LineId] -> FormBuilder ()
outputs lids = modify' $ \s ->
  s
    { bsOutputs = Set.union (Set.fromList lids) (bsOutputs s)
    }

declare :: Obligation -> FormBuilder ()
declare obligation = modify' $ \state -> state {bsObligations = obligation : bsObligations state}

fact :: FactUnit u -> LineId -> Text -> Text -> Text -> FormBuilder (Expr u)
fact unit lid name concept = factFor unit lid name concept allFilingStatuses [Python, Browser, Raw]

factFor :: FactUnit u -> LineId -> Text -> Text -> [FilingStatus] -> [Surface] -> Text -> FormBuilder (Expr u)
factFor unit lid name concept statuses surfaces desc =
  declareFact unit lid name desc (Bound concept) surfaces (map (,ZeroIfAbsent) statuses) False ""

-- | Surfaces of a federal input the browser contract offers.
browserInput :: [Surface]
browserInput = [Python, Browser, Raw]

-- | Surfaces of a federal input the browser contract does not offer.
pythonInput :: [Surface]
pythonInput = [Python, Raw]

-- | Lower a concept onto an input line declared earlier in this form.
bindsConcept :: [Surface] -> LineId -> Text -> FormBuilder ()
bindsConcept surfaces lid concept =
  declare (DeclaredBinding (Fact lid (Bound concept) unit surfaces (map (,ZeroIfAbsent) allFilingStatuses) False ""))
  where
    unit = maybe "" (unitLabel . conceptUnit) (find ((== concept) . conceptId) Concepts.concepts)
    unitLabel Money = "Dollars"
    unitLabel NumberOfPeople = "Count"
    unitLabel Boolean = "Bool"

-- | Lower an internal derivation onto an input line declared earlier in this form.
bindsDerivation :: [Surface] -> FactUnit u -> LineId -> Text -> FormBuilder ()
bindsDerivation surfaces unit lid derivation =
  declare (DeclaredBinding (Fact lid (DerivedInput derivation) (unitName unit) surfaces (map (,ZeroIfAbsent) allFilingStatuses) False ""))

stateFact :: FactUnit u -> LineId -> Text -> Text -> [(FilingStatus, Absence)] -> Bool -> Text -> FormBuilder (Expr u)
stateFact = stateFactFor [Python, Raw]

stateFactFor :: [Surface] -> FactUnit u -> LineId -> Text -> Text -> [(FilingStatus, Absence)] -> Bool -> Text -> FormBuilder (Expr u)
stateFactFor surfaces unit lid field desc =
  declareFact unit lid field desc (StateFact field) surfaces

rawFact :: FactUnit u -> LineId -> Text -> Text -> FormBuilder (Expr u)
rawFact unit lid name =
  rawFactWithPolicies unit lid name (map (,ZeroIfAbsent) allFilingStatuses)

rawFactWithPolicies :: FactUnit u -> LineId -> Text -> [(FilingStatus, Absence)] -> Text -> FormBuilder (Expr u)
rawFactWithPolicies unit lid name policies desc =
  declareFact unit lid name desc RawFact [Raw] policies False ""

declareFact :: FactUnit u -> LineId -> Text -> Text -> FactKind -> [Surface] -> [(FilingStatus, Absence)] -> Bool -> Text -> FormBuilder (Expr u)
declareFact unit lid name desc kind surfaces policies whole source = do
  _ <- keyInput lid name desc
  declare (DeclaredFact (Fact lid kind (unitName unit) surfaces policies whole source))
  pure $ case unit of
    DollarsUnit -> E.Line lid
    CountUnit -> E.CountLine lid
    BoolUnit -> E.TruthLine lid

stub :: LineId -> Text -> Text -> Text -> FormBuilder (Expr Dollars)
stub lid name bead reason = do
  declare (DeclaredStub (Stub lid bead reason))
  compute lid name reason Interior (dollars 0)

rejects :: Text -> [Text] -> Text -> FormBuilder ()
rejects ident concepts reason = declare (DeclaredRejection (WhenNonzero ident concepts reason))

requireThat :: Invariant -> FormBuilder ()
requireThat = declare . DeclaredInvariant

planningNeedsOwner :: Text -> [FilingStatus] -> [Text] -> Text -> FormBuilder ()
planningNeedsOwner ident statuses concepts reason = declare (DeclaredPlanning (PlanningNeedsOwner ident statuses concepts reason))

reportedConvention :: Text -> Text -> Text -> Text -> FormBuilder ()
reportedConvention ident field value message = declare (ReportedConvention ident field value [] message)

-- | A convention reported only while none of the named state facts is supplied.
reportedConventionUnlessSupplied :: Text -> Text -> Text -> [Text] -> Text -> FormBuilder ()
reportedConventionUnlessSupplied ident field value facts message = declare (ReportedConvention ident field value facts message)

ignoredByLaw :: Text -> Text -> [LineId] -> FormBuilder ()
ignoredByLaw concept citation scope = declare (DeclaredIgnored (IgnoredByLaw concept citation scope))

reportedWhenLine :: Text -> Text -> LineId -> Bool -> Text -> FormBuilder ()
reportedWhenLine ident path lid eitcOnly message = declare (ReportedWhenLine ident path lid eitcOnly message)

-- | An assumption reported when a condition on the request holds; it reads
-- no line, so it adds nothing to the graph.
reportedWhen :: Text -> Text -> ReportValue -> ReportCondition -> Text -> FormBuilder ()
reportedWhen ident path value condition message = declare (ReportedWhen ident path value condition message)

-- | A federal bound on the request's own counts.
requireInputs :: InputInvariant -> FormBuilder ()
requireInputs = declare . DeclaredInputInvariant

-- | Declare that the jurisdiction levies no individual income tax; the line
-- carries its zero tax. The form may have no inputs and no other obligation.
noIndividualIncomeTax :: Text -> LineId -> FormBuilder ()
noIndividualIncomeTax statement lid = declare (NoIndividualIncomeTax statement lid)

publicOutput :: Text -> LineId -> FormBuilder ()
publicOutput field lid = declare (PublicOutput field lid) >> setOutput lid

present :: LineId -> Expr Truth
present = E.Present

ifTrue :: Expr Truth -> Expr u -> Expr u -> Expr u
ifTrue predicate = ifPos (TruthValue predicate)

truth :: Bool -> Expr Truth
truth value = lit (Amount (if value then 1 else 0))

-- Legacy v2 encodes a discrete count numerically.
asDollars :: Expr Count -> Expr Dollars
asDollars = CountValue

-- | Full API: define an input with all metadata
input :: LineId -> Text -> Text -> LineImportance -> FormBuilder (Expr Dollars)
input = F.input

-- | Full API: define a computed line with all metadata
compute :: LineId -> Text -> Text -> LineImportance -> Expr Dollars -> FormBuilder (Expr Dollars)
compute = F.compute

-- | Full API: define a worksheet with all metadata
worksheet :: LineId -> Text -> Text -> LineImportance -> [(LineId, Text, Expr Dollars)] -> FormBuilder (Expr Dollars)
worksheet = F.worksheet

-- | Define an important user-provided input
--
-- Example:
-- > wages <- keyInput "L1a" "wages" "Total wages, salaries, tips from W-2 box 1"
keyInput :: LineId -> Text -> Text -> FormBuilder (Expr Dollars)
keyInput lid name desc = F.input lid name desc KeyInput

-- | Define an important computed output (AGI, tax liability, refund, etc.)
--
-- Example:
-- > agi <- keyOutput "L11" "agi" "Adjusted gross income" $
-- >          totalIncome .-. adjustments
keyOutput :: LineId -> Text -> Text -> Expr Dollars -> FormBuilder (Expr Dollars)
keyOutput lid name desc = F.compute lid name desc KeyOutput

-- | Define an intermediate calculation (carrier node)
-- These are internal steps that don't need detailed descriptions.
--
-- Example:
-- > subtotal <- interior "L9" "total_income" $
-- >               wages .+. interest .+. dividends
interior :: LineId -> Text -> Expr Dollars -> FormBuilder (Expr Dollars)
interior lid name = F.compute lid name "" Interior

max0 :: Expr Dollars -> Expr Dollars
max0 = maxE (dollars 0)

-- | Mint a typed cross-form output handle. Handles live in a dependency-free
-- module (see @FormRefs@) so importers never depend on the exporter's form
-- module — the form graph stays acyclic even where two forms reference each
-- other's lines. The unit is fixed at the handle's declaration site.
lineRef :: FormId -> LineId -> LineRef u
lineRef = LineRef

-- | Import another form's output through its typed handle. A mistyped or
-- since-renamed reference is a compile-time \"not in scope\" error, and a unit
-- mismatch is a type error — neither can slip through to the resolver. This is
-- the only way a form definition refers across form boundaries; the raw
-- string-keyed 'importLine' is reserved for the resolver's own tests.
importForm :: LineRef u -> Expr u
importForm (LineRef fid lid) = Import fid lid

bracketTax :: TableId -> Expr Dollars -> Expr Dollars
bracketTax = BracketTax

-- | The statutory rate of the bracket that holds @income@, read from the same
-- table 'bracketTax' applies. Rate schedules say "over X but not over Y", so
-- income exactly at a threshold stays in the lower bracket. This is the rate
-- schedule's own bracket, not a derivative of the computed tax.
bracketRateAt :: Table -> Expr Dollars -> Expr Rate
bracketRateAt table income =
  case table of
    TableBracket _ brackets -> rateFrom (bracketTableList brackets)
    _ -> error ("bracketRateAt: " ++ show (tableId table) ++ " is not a bracket table")
  where
    rateFrom [] = error "bracketRateAt: empty bracket table"
    rateFrom (b : rest) = case bracketThreshold b of
      Nothing -> lit (bracketRate b)
      Just threshold ->
        ifPos
          (income .-. byStatusE (fmap lit threshold))
          (rateFrom rest)
          (lit (bracketRate b))

tableLookup :: TableId -> Expr Dollars -> Expr Dollars
tableLookup = TableLookup

byStatusE :: ByStatus (Expr u) -> Expr u
byStatusE = ByStatusE

-- | "Subtract B from A. If zero or less, enter -0-"
subtractNotBelowZero :: Expr Dollars -> Expr Dollars -> Expr Dollars
subtractNotBelowZero a b = max0 (a .-. b)

-- | "If A is more than B, subtract B from A. Otherwise, enter -0-"
excessOf :: Expr Dollars -> Expr Dollars -> Expr Dollars
excessOf a b = ifPos (a .-. b) (a .-. b) (dollars 0)

-- | "Enter the smaller of A or B"
smallerOf :: Expr u -> Expr u -> Expr u
smallerOf = minE

-- | "Enter the greater of A or B"
greaterOf :: Expr u -> Expr u -> Expr u
greaterOf = maxE

-- | "Multiply by X%" - e.g., percent 22 for 22%
percent :: Rational -> Expr Rate
percent p = rate (p / 100)
