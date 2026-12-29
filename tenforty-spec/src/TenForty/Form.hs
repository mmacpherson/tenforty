{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module TenForty.Form
  ( -- * Form Definition
    Form (..),
    Line (..),
    LineType (..),
    LineImportance (..),
    WorksheetStep (..),

    -- * Form Builder Monad
    FormBuilder,
    BuilderState (..),
    runFormBuilder,
    buildForm,
    reachesLine,

    -- * Line Operations
    input,
    compute,
    worksheet,
    setOutput,

    -- * Form Utilities
    formLines,
    formInputs,
    formOutputs,
    formTables,
    lookupLine,

    -- * Validation
    validateForm,
    validateFormSet,
    checkUnsupportedLookups,
    checkUnsupportedPhaseOuts,
    FormError (..),
    FormSetError (..),
  )
where

import Control.Monad.State.Strict
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import TenForty.Concepts (Concept (..), Unit (..), concepts, contextFields)
import TenForty.Concepts qualified as Concepts
import TenForty.Derivation (Derivation (..), DerivationKind (..), componentParts, derivations)
import TenForty.Expr hiding (Line)
import TenForty.Expr qualified as E
import TenForty.Obligation
import TenForty.Table
import TenForty.Table qualified as Table
import TenForty.Types

data Form = Form
  { formId :: FormId,
    formYear :: Int,
    formLineMap :: Map LineId Line,
    formLineOrder :: [LineId],
    formOutputIds :: Set LineId,
    formObligations :: [Obligation],
    formTableMap :: Map TableId Table
  }
  deriving stock (Show)

data Line = Line
  { lineId :: LineId,
    lineName :: Text,
    lineDescription :: Text,
    lineImportance :: LineImportance,
    lineType :: LineType
  }
  deriving stock (Show)

data LineImportance
  = -- | User-provided input, needs clear description
    KeyInput
  | -- | Important result (AGI, tax, refund), needs clear description
    KeyOutput
  | -- | Intermediate calculation, minimal description OK
    Interior
  deriving stock (Show, Eq)

data LineType
  = LineInput
  | LineComputed (Expr Dollars)
  | LineWorksheet Text [WorksheetStep]
  deriving stock (Show)

data WorksheetStep = WorksheetStep
  { wsStepId :: LineId,
    wsStepDesc :: Text,
    wsStepExpr :: Expr Dollars
  }
  deriving stock (Show)

data BuilderState = BuilderState
  { bsLines :: Map LineId Line,
    bsOutputs :: Set LineId,
    bsTables :: Map TableId Table,
    bsObligations :: [Obligation],
    bsLineOrder :: [LineId]
  }

emptyBuilderState :: BuilderState
emptyBuilderState =
  BuilderState
    { bsLines = Map.empty,
      bsOutputs = Set.empty,
      bsTables = Map.empty,
      bsObligations = [],
      bsLineOrder = []
    }

newtype FormBuilder a = FormBuilder {unFormBuilder :: State BuilderState a}
  deriving newtype (Functor, Applicative, Monad, MonadState BuilderState)

runFormBuilder :: FormBuilder a -> (a, BuilderState)
runFormBuilder fb = runState (unFormBuilder fb) emptyBuilderState

buildForm :: FormId -> Int -> FormBuilder () -> Either FormError Form
buildForm fid year builder =
  let ((), st) = runFormBuilder builder
      form =
        Form
          { formId = fid,
            formYear = year,
            formLineMap = bsLines st,
            formLineOrder = bsLineOrder st,
            formOutputIds = bsOutputs st,
            formObligations = reverse (bsObligations st),
            formTableMap = bsTables st
          }
   in case validateForm form of
        [] -> Right form
        err : _ -> Left err

input :: LineId -> Text -> Text -> LineImportance -> FormBuilder (Expr Dollars)
input lid name desc importance = do
  let ln =
        Line
          { lineId = lid,
            lineName = name,
            lineDescription = desc,
            lineImportance = importance,
            lineType = LineInput
          }
  modify' $ \s ->
    s
      { bsLines = Map.insert lid ln (bsLines s),
        bsLineOrder = bsLineOrder s ++ [lid]
      }
  pure (E.Line lid)

compute :: LineId -> Text -> Text -> LineImportance -> Expr Dollars -> FormBuilder (Expr Dollars)
compute lid name desc importance expr = do
  let ln =
        Line
          { lineId = lid,
            lineName = name,
            lineDescription = desc,
            lineImportance = importance,
            lineType = LineComputed expr
          }
  modify' $ \s ->
    s
      { bsLines = Map.insert lid ln (bsLines s),
        bsLineOrder = bsLineOrder s ++ [lid]
      }
  pure (E.Line lid)

worksheet :: LineId -> Text -> Text -> LineImportance -> [(LineId, Text, Expr Dollars)] -> FormBuilder (Expr Dollars)
worksheet lid name desc importance steps = do
  let wsSteps =
        [ WorksheetStep stepId stepDesc stepExpr
        | (stepId, stepDesc, stepExpr) <- steps
        ]
      ln =
        Line
          { lineId = lid,
            lineName = name,
            lineDescription = desc,
            lineImportance = importance,
            lineType = LineWorksheet desc wsSteps
          }
  modify' $ \s ->
    s
      { bsLines = Map.insert lid ln (bsLines s),
        bsLineOrder = bsLineOrder s ++ [lid]
      }
  pure (E.Line lid)

setOutput :: LineId -> FormBuilder ()
setOutput lid = modify' $ \s ->
  s
    { bsOutputs = Set.insert lid (bsOutputs s)
    }

formLines :: Form -> [Line]
formLines form =
  [ ln
  | lid <- formLineOrder form,
    Just ln <- [Map.lookup lid (formLineMap form)]
  ]

formInputs :: Form -> [Line]
formInputs = filter isInput . formLines
  where
    isInput ln = case lineType ln of
      LineInput -> True
      _ -> False

formOutputs :: Form -> [Line]
formOutputs form =
  [ ln
  | lid <- Set.toList (formOutputIds form),
    Just ln <- [Map.lookup lid (formLineMap form)]
  ]

formTables :: Form -> [Table]
formTables = Map.elems . formTableMap

lookupLine :: Form -> LineId -> Maybe Line
lookupLine form lid = Map.lookup lid (formLineMap form)

data FormError
  = UndefinedLine LineId LineId
  | CyclicDependency [LineId]
  | DuplicateLine LineId
  | UndefinedOutput LineId
  | UndefinedTable TableId
  | -- | A line uses 'E.TableLookup', which the graph compiler cannot lower yet
    -- (tenforty-tj2.7): it would emit a bracket-tax node over an empty table
    -- and silently evaluate to 0.
    UnsupportedTableLookup LineId TableId
  | -- | A lookup table is defined; the graph compiler has no lowering for it
    -- (tenforty-tj2.7).
    UnsupportedLookupTable TableId
  | UnsupportedPhaseOutParameter LineId PhaseOutParameter
  | InvalidObligation Text
  deriving stock (Show, Eq)

validateForm :: Form -> [FormError]
validateForm form =
  checkUndefinedLines form
    ++ checkCycles form
    ++ checkUndefinedOutputs form
    ++ checkUndefinedTables form
    ++ checkUnsupportedLookups form
    ++ checkUnsupportedPhaseOuts form
    ++ checkObligations form

checkObligations :: Form -> [FormError]
checkObligations form =
  concatMap check (formObligations form)
    ++ [InvalidObligation "Multiple declarations for a fact or stub" | duplicate (map factLine (facts ++ bindings) ++ stubLines)]
    ++ [InvalidObligation "Duplicate federal binding" | duplicate [show (factKind b) | b <- bindings]]
    ++ [InvalidObligation "Duplicate state fact field" | duplicate stateFields]
    ++ [InvalidObligation "Duplicate reported assumption id" | duplicate reportedIds]
    ++ [InvalidObligation "Duplicate public output field" | duplicate publicFields]
    ++ [InvalidObligation "Duplicate concept binding" | duplicate bound]
    ++ [InvalidObligation "Migrated form has an unclassified input" | not (null facts), any (\ln -> lineId ln `notElem` classified) (formInputs form)]
    ++ [InvalidObligation "Form both binds and rejects a concept" | any (`elem` forbidden) bound]
  where
    facts = [f | DeclaredFact f <- formObligations form]
    bindings = [b | DeclaredBinding b <- formObligations form]
    federalForm = "us_" `Text.isPrefixOf` unFormId (formId form)
    derivationTable = derivations (formYear form)
    stubLines = [lid | DeclaredStub (Stub lid _ _) <- formObligations form]
    publicIds = [lid | PublicOutput _ lid <- formObligations form]
    publicFields = [field | PublicOutput field _ <- formObligations form]
    stateFields = [field | Fact {factKind = StateFact field} <- facts]
    reportedIds =
      [ident | ReportedConvention ident _ _ _ _ <- formObligations form]
        ++ [ident | ReportedWhenLine ident _ _ _ _ <- formObligations form]
        ++ [ident | ReportedWhen ident _ _ _ _ <- formObligations form]
    classified = map factLine facts
    bound = [concept | Fact {factKind = Bound concept} <- facts]
    forbidden = concat [cs | DeclaredRejection (WhenNonzero _ cs _) <- formObligations form]
    inputs = Set.fromList (map lineId (formInputs form))
    supportedUnits = [unitName DollarsUnit, unitName CountUnit, unitName BoolUnit]
    hasContent = not . Text.null . Text.strip
    catalogue = Map.fromList [(conceptId c, c) | c <- concepts]
    duplicate xs = Set.size (Set.fromList xs) /= length xs
    complain message checks = [InvalidObligation message | not (and checks)]
    check obligation = case obligation of
      DeclaredFact f ->
        complain
          "Invalid fact declaration"
          [ Set.member (factLine f) inputs,
            factUnit f `elem` supportedUnits,
            not (null (factPolicies f)),
            not (duplicate (map fst (factPolicies f))),
            all (validPolicy f . snd) (factPolicies f),
            not (factWholeDollars f) || factUnit f == "Dollars",
            validBinding f
          ]
      DeclaredBinding b ->
        complain
          "Invalid federal binding"
          [ federalForm,
            Set.member (factLine b) inputs,
            factPolicies b == map (,ZeroIfAbsent) allFilingStatuses,
            not (factWholeDollars b),
            Python `elem` factSupply b,
            not (duplicate (map show (factSupply b))),
            validFederalTarget b
          ]
      DeclaredStub (Stub lid bead reason) ->
        complain "Invalid stub declaration" [hasContent bead, hasContent reason, Map.member lid (formLineMap form), not (Set.member lid inputs)]
      DeclaredRejection (WhenNonzero ident cs message) ->
        complain "Invalid rejection declaration" [hasContent ident, hasContent message, not (null cs), all (`Map.member` catalogue) cs]
      DeclaredPlanning (PlanningNeedsOwner ident statuses cs message) ->
        complain "Invalid planning declaration" [hasContent ident, hasContent message, not (null statuses), all (`Map.member` catalogue) cs]
      DeclaredInvariant req ->
        complain
          "Invalid invariant or non-integral predicate"
          [ hasContent (requireId req),
            hasContent (requireMessage req),
            not (null (requireStatuses req)),
            not (null (requirePredicates req)),
            all (`elem` map factLine facts) (requirePresent req),
            all (\lid -> any (\f -> factLine f == lid && factUnit f == "Bool") facts) (requireTrue req),
            all integralComparison (requirePredicates req)
          ]
      DeclaredIgnored (IgnoredByLaw concept citation scope) ->
        complain
          "Invalid ignored-by-law declaration"
          [ Map.member concept catalogue,
            hasContent citation,
            not (null scope),
            all (`Map.member` formLineMap form) scope,
            not (or [reachesLine form (factLine f) target | f <- facts, factKind f == Bound concept, target <- scope])
          ]
      UnavailableStatus _ ident message ->
        complain "Invalid status refusal" [hasContent ident, hasContent message]
      ReportedConvention ident field value facts message ->
        complain "Invalid reported convention" [hasContent ident, field `elem` contextFields, hasContent value, all (`elem` stateFields) facts, not (duplicate facts), hasContent message]
      NonnegativePublicAmount field ->
        complain "Invalid public nonnegative amount" [any (\f -> factKind f == StateFact field && factUnit f == "Dollars") facts]
      RequiredWhen field ident cs _ message ->
        complain
          "Invalid conditional fact requirement"
          [ field `elem` stateFields,
            maybe False ((== Set.fromList cs) . Set.fromList) (lookup ident conditionalFactConcepts),
            not (duplicate cs),
            hasContent message
          ]
      ReportedWhenLine ident _ lid _ message ->
        complain "Invalid line-conditional assumption" [hasContent ident, hasContent message, Map.member lid (formLineMap form)]
      ReportedWhen ident path value condition message ->
        complain
          "Invalid reported assumption"
          [ hasContent ident,
            hasContent message,
            Text.null path
              || (federalForm && path `elem` map conceptField (Map.elems catalogue))
              || (not federalForm && path `elem` [statePath field | field <- stateFields]),
            validReportValue value,
            validReportCondition condition
          ]
      DeclaredInputInvariant req ->
        complain
          "Invalid input invariant"
          [ federalForm,
            hasContent (inputRequireId req),
            hasContent (inputRequireMessage req),
            not (null (inputRequireStatuses req)),
            not (duplicate (map show (inputRequireStatuses req))),
            not (null (inputRequirePredicates req)),
            all countConcept (inputRequirePresent req),
            and [countConcept a && countConcept b | InputLessEqual a b <- inputRequirePredicates req]
          ]
      RequiredWhenLine field ident statuses lid message ->
        complain
          "Invalid line-conditional fact requirement"
          [ field `elem` stateFields,
            hasContent ident,
            ident `notElem` map fst conditionalFactConcepts,
            not (null statuses),
            Map.member lid (formLineMap form),
            any (\f -> factKind f == StateFact field && all (`elem` map fst (factPolicies f)) statuses) facts,
            hasContent message
          ]
      PlanningRequiredWhenLine field ident statuses lid exempt message ->
        complain
          "Invalid planning fact requirement"
          [ field `elem` stateFields,
            hasContent ident,
            not (null statuses),
            Map.member lid (formLineMap form),
            all (`Set.member` formOutputIds form) exempt,
            any (\f -> factKind f == StateFact field && all (`elem` map fst (factPolicies f)) statuses) facts,
            hasContent message
          ]
      FactPresence field lid ->
        complain
          "Invalid fact presence declaration"
          [ field `elem` stateFields,
            any (\f -> factLine f == lid && factKind f == RawFact && factUnit f == "Bool") facts
          ]
      PublicOutput field lid ->
        complain "Invalid public output declaration" [hasContent field, Set.member lid (formOutputIds form)]
      NoIndividualIncomeTax statement lid ->
        complain
          "Invalid no-income-tax declaration"
          [ hasContent statement,
            Set.member lid (formOutputIds form),
            null (formInputs form),
            all isNoTaxDeclaration (formObligations form)
          ]
    jurisdiction = Text.toUpper (Text.takeWhile (/= '_') (unFormId (formId form)))
    statePath field = "state_facts." <> jurisdiction <> "." <> field
    validReportValue (ReportText t) = hasContent t
    validReportValue (ReportInteger n) = abs n < 9007199254740992
    countConcept c = maybe False (\x -> conceptUnit x == NumberOfPeople && conceptMeaning x /= Concepts.Derived) (Map.lookup c catalogue)
    requestConcept c = maybe False ((/= Concepts.Derived) . conceptMeaning) (Map.lookup c catalogue)
    validReportCondition condition = case condition of
      ReportAlways -> True
      ReportForcedItemized -> True
      ReportAll cs -> not (null cs) && all validReportCondition cs
      ReportAny cs -> not (null cs) && all validReportCondition cs
      ReportNot x -> validReportCondition x
      ReportNonzero c -> requestConcept c
      ReportPositive c -> requestConcept c && maybe False ((/= Boolean) . conceptUnit) (Map.lookup c catalogue)
      ReportPresent c -> requestConcept c
      ReportStatePresent field -> not federalForm && field `elem` stateFields
      ReportStateTrue field -> not federalForm && any (\f -> factKind f == StateFact field && factUnit f == "Bool") facts
    isNoTaxDeclaration NoIndividualIncomeTax {} = True
    isNoTaxDeclaration _ = False
    conditionalFactConcepts =
      [ ("state.itemized_deductions.federal_expenses", ["itemized-deductions", "federal-itemized", "state-and-local-taxes"]),
        ("state.age_65.subtractions", ["filer-age-65", "spouse-age-65"]),
        ("state.dependents.count", ["dependent-count"]),
        ("state.oh.rental_business_income", ["rental-income"]),
        ("state.schedule_1_income.federal_amount", ["other-schedule-1-income"]),
        ("state.tax_exempt_interest.federal_amount", ["tax-exempt-interest"]),
        ("ca.alternative_minimum_tax.incentive_stock_options", ["incentive-stock-option-gain"])
      ]
    validFederalTarget b = case factKind b of
      Bound c ->
        maybe False ((== factUnit b) . unitLabel . conceptUnit) (Map.lookup c catalogue)
          && c `notElem` map fst componentParts
          && all (\d -> derivationId d /= c || derivationKind d /= Internal) derivationTable
      DerivedInput d -> any (\x -> derivationId x == d && derivationKind x == Internal && derivationUnit x == factUnit b) derivationTable
      _ -> False
    validBinding f = case factKind f of
      Bound c ->
        maybe False ((== factUnit f) . unitLabel . conceptUnit) (Map.lookup c catalogue)
          && any (reachesLine form (factLine f)) publicIds
      StateFact field -> hasContent field
      RawFact -> True
      DerivedInput _ -> False
    unitLabel Money = "Dollars"
    unitLabel NumberOfPeople = "Count"
    unitLabel Boolean = "Bool"
    validPolicy f policy = case policy of
      ZeroIfAbsent -> True
      Required -> not (null (factSupply f))
      Baseline _ citation -> factUnit f == "Bool" && hasContent citation
      SilentBaseline _ citation uncommon ->
        factUnit f == "Bool" && hasContent citation && hasContent uncommon && not (null (factSupply f))
    integralComparison comparison = case comparison of
      LessEqual a b -> integral a && integral b
      Less a b -> integral a && integral b
      Equal a b -> integral a && integral b
    integral quantity = case quantity of
      IntegerLiteral value -> abs value < 9007199254740992
      IntegerLine lid -> integralLine Set.empty lid
      IntegerSum quantities -> all integral quantities
      IntegerDifference a b -> integral a && integral b
    integralLine seen lid
      | Set.member lid seen = False
      | otherwise = case lookupLine form lid of
          Just ln -> case lineType ln of
            LineComputed expression -> integralExpression (Set.insert lid seen) expression
            LineInput -> any (\f -> factLine f == lid && (factUnit f /= "Dollars" || factWholeDollars f)) facts
            LineWorksheet _ _ -> False
          Nothing -> False
    integralExpression :: Set LineId -> Expr u -> Bool
    integralExpression seen expression = case expression of
      E.Lit (Amount value) -> denominator value == 1
      E.Line lid -> integralLine seen lid
      E.CountLine lid -> integralLine seen lid
      E.TruthLine lid -> integralLine seen lid
      E.Present _ -> True
      E.CountValue x -> integralExpression seen x
      E.TruthValue x -> integralExpression seen x
      E.Add a b -> integralExpression seen a && integralExpression seen b
      E.Sub a b -> integralExpression seen a && integralExpression seen b
      E.Round _ -> True
      E.Floor _ -> True
      E.IfPos _ a b -> integralExpression seen a && integralExpression seen b
      _ -> False

checkUndefinedLines :: Form -> [FormError]
checkUndefinedLines form =
  [ UndefinedLine lid ref
  | ln <- formLines form,
    let lid = lineId ln,
    ref <- Set.toList (lineRefs ln),
    not (Map.member ref (formLineMap form))
  ]

lineRefs :: Line -> Set LineId
lineRefs ln = case lineType ln of
  LineInput -> Set.empty
  LineComputed expr -> extractLineRefs expr
  LineWorksheet _ ws -> foldMap (extractLineRefs . wsStepExpr) ws

checkCycles :: Form -> [FormError]
checkCycles form =
  case detectCycle (Map.keysSet $ formLineMap form) (lineDepMap form) of
    Just cycle' -> [CyclicDependency cycle']
    Nothing -> []

lineDepMap :: Form -> Map LineId (Set LineId)
lineDepMap form =
  Map.fromList
    [ (lineId ln, lineRefs ln)
    | ln <- formLines form
    ]

reachesLine :: Form -> LineId -> LineId -> Bool
reachesLine form source = visit Set.empty
  where
    visit seen candidate
      | candidate == source = True
      | Set.member candidate seen = False
      | otherwise =
          maybe False (any (visit (Set.insert candidate seen)) . lineRefs) (lookupLine form candidate)

detectCycle :: Set LineId -> Map LineId (Set LineId) -> Maybe [LineId]
detectCycle nodes deps = go Set.empty Set.empty (Set.toList nodes)
  where
    go _ _ [] = Nothing
    go visited inStack (n : ns)
      | Set.member n inStack = Just [n]
      | Set.member n visited = go visited inStack ns
      | otherwise =
          let neighbors = fromMaybe Set.empty (Map.lookup n deps)
              inStack' = Set.insert n inStack
           in case go visited inStack' (Set.toList neighbors) of
                Just cycle' -> Just (n : cycle')
                Nothing -> go (Set.insert n visited) inStack ns

checkUndefinedOutputs :: Form -> [FormError]
checkUndefinedOutputs form =
  [ UndefinedOutput lid
  | lid <- Set.toList (formOutputIds form),
    not (Map.member lid (formLineMap form))
  ]

checkUndefinedTables :: Form -> [FormError]
checkUndefinedTables form =
  let usedTables = foldMap lineTableRefs (formLines form)
      definedTables = Map.keysSet (formTableMap form)
   in [ UndefinedTable tid
      | tid <- Set.toList usedTables,
        not (Set.member tid definedTables)
      ]

checkUnsupportedLookups :: Form -> [FormError]
checkUnsupportedLookups form =
  [ UnsupportedTableLookup (lineId ln) tid
  | ln <- formLines form,
    tid <- Set.toList (lineTableLookups ln)
  ]
    ++ [ UnsupportedLookupTable tid
       | Table.TableLookup tid _ <- formTables form
       ]

checkUnsupportedPhaseOuts :: Form -> [FormError]
checkUnsupportedPhaseOuts form =
  [ UnsupportedPhaseOutParameter (lineId ln) parameter
  | ln <- formLines form,
    parameter <- case lineType ln of
      LineInput -> []
      LineComputed expr -> unsupportedPhaseOutParameters expr
      LineWorksheet _ steps -> foldMap (unsupportedPhaseOutParameters . wsStepExpr) steps
  ]

lineTableLookups :: Line -> Set TableId
lineTableLookups ln = case lineType ln of
  LineInput -> Set.empty
  LineComputed expr -> E.extractTableLookups expr
  LineWorksheet _ ws -> foldMap (E.extractTableLookups . wsStepExpr) ws

lineTableRefs :: Line -> Set TableId
lineTableRefs ln = case lineType ln of
  LineInput -> Set.empty
  LineComputed expr -> extractTableRefs expr
  LineWorksheet _ ws -> foldMap (extractTableRefs . wsStepExpr) ws

data FormSetError
  = UnresolvedImport
      { fsErrorYear :: Int,
        fsErrorSourceForm :: FormId,
        fsErrorSourceLine :: LineId,
        fsErrorTargetForm :: FormId,
        fsErrorTargetLine :: LineId
      }
  | MissingTargetForm
      { fsErrorYear :: Int,
        fsErrorSourceForm :: FormId,
        fsErrorSourceLine :: LineId,
        fsErrorTargetForm :: FormId,
        fsErrorTargetLine :: LineId
      }
  deriving stock (Show, Eq)

validateFormSet :: [Form] -> [FormSetError]
validateFormSet forms =
  let formsByYear = Map.fromListWith (++) [(formYear f, [f]) | f <- forms]
   in concatMap (uncurry validateFormSetYear) (Map.toList formsByYear)

validateFormSetYear :: Int -> [Form] -> [FormSetError]
validateFormSetYear year forms =
  let formMap = Map.fromList [(formId f, f) | f <- forms]
      -- A form may import only another form's declared OUTPUTS, never its
      -- interior lines (tenforty-9yh.2). This is what makes a typed handle a
      -- promise about the exporter's public surface rather than a peek at any
      -- line that happens to exist.
      availableExports = Map.map formOutputIds formMap
   in concatMap (checkFormImports year availableExports) forms

checkFormImports :: Int -> Map FormId (Set LineId) -> Form -> [FormSetError]
checkFormImports year availableExports sourceForm =
  concat
    [ checkImport sourceForm (lineId ln) targetFid targetLid
    | ln <- formLines sourceForm,
      (targetFid, targetLid) <- Set.toList (lineImports ln)
    ]
  where
    checkImport :: Form -> LineId -> FormId -> LineId -> [FormSetError]
    checkImport srcForm srcLid targetFid targetLid =
      case Map.lookup targetFid availableExports of
        Nothing ->
          [ MissingTargetForm
              { fsErrorYear = year,
                fsErrorSourceForm = formId srcForm,
                fsErrorSourceLine = srcLid,
                fsErrorTargetForm = targetFid,
                fsErrorTargetLine = targetLid
              }
          ]
        Just exports ->
          [ UnresolvedImport
              { fsErrorYear = year,
                fsErrorSourceForm = formId srcForm,
                fsErrorSourceLine = srcLid,
                fsErrorTargetForm = targetFid,
                fsErrorTargetLine = targetLid
              }
          | not (Set.member targetLid exports)
          ]

lineImports :: Line -> Set (FormId, LineId)
lineImports ln = case lineType ln of
  LineInput -> Set.empty
  LineComputed expr -> E.extractImports expr
  LineWorksheet _ ws -> foldMap (E.extractImports . wsStepExpr) ws
