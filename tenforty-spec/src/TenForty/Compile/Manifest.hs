module TenForty.Compile.Manifest (compileManifest, statusLabel) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Pair)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as Text
import TenForty.Compile.JSON (graphSchemaVersion, verboseLineId)
import TenForty.Concepts
import TenForty.Derivation
import TenForty.Form
import TenForty.Obligation
import TenForty.Types

noTax :: Obligation -> Bool
noTax NoIndividualIncomeTax {} = True
noTax _ = False

federalForm :: Form -> Bool
federalForm f = "us_" `Text.isPrefixOf` unFormId (formId f)

compileManifest :: Int -> Text -> [Form] -> Value
compileManifest year digest forms
  | not (null problems) = error ("Invalid derivations: " <> show problems)
  | otherwise =
      object
        [ "manifest_version" .= (4 :: Int),
          "schema_version" .= graphSchemaVersion,
          "graph_sha256" .= digest,
          "year" .= year,
          "predicate_value_domain" .= ("integer_within_binary64_safe_range" :: Text),
          "concepts" .= map conceptEntry concepts,
          "derivations" .= map derivationEntry table,
          "context_fields" .= contextFields,
          "derived_fields" .= derivedFields,
          "federal"
            .= object
              [ "write" .= ("nonzero" :: Text),
                "facts" .= map snd (sortOn fst [federalEntry f b | f <- forms, federalForm f, DeclaredBinding b <- formObligations f]),
                "reported_when" .= map snd (sortOn fst [(ident, reportedWhenEntry ident path value condition message) | f <- forms, federalForm f, ReportedWhen ident path value condition message <- formObligations f]),
                "invariants" .= map snd (sortOn fst [(inputRequireId req, inputInvariantEntry req) | f <- forms, federalForm f, DeclaredInputInvariant req <- formObligations f])
              ],
          "forms" .= [formEntry f | f <- forms, not (federalForm f), not (all noTax (formObligations f))],
          "inventory" .= map inventory forms
        ]
  where
    table = derivations year
    problems = derivationErrors table

derivationEntry :: Derivation -> Value
derivationEntry d =
  object
    [ "id" .= derivationId d,
      "kind" .= kindName (derivationKind d),
      "unit" .= derivationUnit d,
      "value" .= quantityEntry (derivationValue d)
    ]
  where
    kindName :: DerivationKind -> Text
    kindName DerivedConcept = "concept"
    kindName Normalize = "normalize"
    kindName Internal = "internal"

quantityEntry :: Quantity -> Value
quantityEntry q = case q of
  QConcept c -> object ["concept" .= c]
  QComponent c part -> object ["component" .= [c, part]]
  QInteger n -> object ["integer" .= n]
  QSubtract a b -> object ["subtract" .= [quantityEntry a, quantityEntry b]]
  QMax qs -> object ["max" .= map quantityEntry qs]
  QCoalesce qs -> object ["coalesce" .= map quantityEntry qs]
  QIf c a b -> object ["if" .= object ["when" .= conditionEntry c, "then" .= quantityEntry a, "else" .= quantityEntry b]]
  QCase field cases -> object ["case" .= object ["context" .= contextFieldName field, "values" .= object [Key.fromText k .= v | (k, v) <- cases]]]

conditionEntry :: Condition -> Value
conditionEntry c = case c of
  CPresent x -> object ["present" .= x]
  CTrue x -> object ["true" .= x]
  CNonzero q -> object ["nonzero" .= quantityEntry q]
  CStatusIn statuses -> object ["status_in" .= map statusLabel statuses]
  CAll cs -> object ["all" .= map conditionEntry cs]
  CNot x -> object ["not" .= conditionEntry x]

federalEntry :: Form -> Fact -> (Text, Value)
federalEntry form b =
  ( node,
    object $
      [ "form" .= name,
        "node" .= node,
        "unit" .= factUnit b,
        "surfaces" .= map show (factSupply b),
        "policies" .= map policyEntry (factPolicies b),
        "whole_dollars" .= factWholeDollars b,
        "description" .= lineDescription line',
        "source" .= factSource b
      ]
        ++ case factKind b of
          Bound concept -> ["kind" .= ("bound" :: Text), "concept" .= concept]
          DerivedInput derivation -> ["kind" .= ("derived" :: Text), "derivation" .= derivation]
          _ -> error "A federal binding names a concept or a derivation"
  )
  where
    name = unFormId (formId form)
    line' = case lookupLine form (factLine b) of
      Just ln -> ln
      Nothing -> error "Validated binding refers to an undefined line"
    node = name <> "_" <> verboseLineId line'

conceptEntry :: Concept -> Value
conceptEntry concept
  | conceptNonnegative concept && conceptUnit concept /= Money =
      error ("Only a Money concept can be a nonnegative public amount: " <> Text.unpack (conceptId concept))
  | otherwise =
      object $
        [ "id" .= conceptId concept,
          "field" .= conceptField concept,
          "unit" .= show (conceptUnit concept),
          "ownership" .= show (conceptOwnership concept),
          "meaning" .= show (conceptMeaning concept),
          "aliases" .= conceptAliases concept
        ]
          ++ ["nonnegative_public_amount" .= True | conceptNonnegative concept]

formEntry :: Form -> Value
formEntry form =
  object $
    [ "form" .= name,
      "jurisdiction" .= Text.toUpper (Text.takeWhile (/= '_') name),
      "facts" .= [factEntry f | DeclaredFact f <- obligations],
      "stubs" .= [stubEntry s | DeclaredStub s <- obligations],
      "rejections" .= [rejectionEntry r | DeclaredRejection r <- obligations],
      "invariants" .= [invariantEntry r | DeclaredInvariant r <- obligations],
      "planning" .= [planningEntry p | DeclaredPlanning p <- obligations],
      "conventions" .= [object ["id" .= ident, "input" .= field, "equals" .= value, "unless_supplied" .= facts, "message" .= message] | ReportedConvention ident field value facts message <- obligations],
      "reported_when" .= [reportedWhenEntry ident path value condition message | ReportedWhen ident path value condition message <- obligations],
      "ignored_by_law" .= [ignoredEntry i | DeclaredIgnored i <- obligations],
      "unavailable_statuses" .= [object ["status" .= statusLabel status, "id" .= ident, "message" .= reason] | UnavailableStatus status ident reason <- obligations],
      "outputs" .= [object ["field" .= field, "node" .= node lid] | PublicOutput field lid <- obligations]
    ]
      ++ [ "line_conventions" .= lineConventions
         | let lineConventions =
                 [ object ["id" .= ident, "input" .= path, "node" .= node lid, "eitc_undetermined_only" .= eitcOnly, "message" .= message]
                 | ReportedWhenLine ident path lid eitcOnly message <- obligations
                 ],
           not (null lineConventions)
         ]
  where
    obligations = formObligations form
    name = unFormId (formId form)
    lineFor lid = case lookupLine form lid of
      Just ln -> ln
      Nothing -> error "Validated obligation refers to an undefined line"
    node lid = name <> "_" <> verboseLineId (lineFor lid)
    factEntry f =
      object $
        [ "node" .= node (factLine f),
          "unit" .= factUnit f,
          "surfaces" .= map show (factSupply f),
          "policies" .= map policyEntry (factPolicies f),
          "whole_dollars" .= factWholeDollars f,
          "description" .= lineDescription (lineFor (factLine f)),
          "source" .= factSource f
        ]
          ++ case factKind f of
            Bound concept -> ["kind" .= ("bound" :: Text), "concept" .= concept]
            StateFact field ->
              ["kind" .= ("state" :: Text), "field" .= field]
                ++ ["nonnegative_public_amount" .= True | NonnegativePublicAmount field `elem` obligations]
                ++ ["presence_node" .= node lid | FactPresence target lid <- obligations, target == field]
                ++ [ "required_when" .= conditions
                   | let conditions =
                           [object ["id" .= ident, "concepts" .= cs, "unless_standard" .= unlessStandard, "description" .= message] | RequiredWhen target ident cs unlessStandard message <- obligations, target == field]
                             ++ [ object ["id" .= ident, "concepts" .= ([] :: [Text]), "unless_standard" .= False, "statuses" .= map statusLabel statuses, "line" .= node lid, "description" .= message]
                                | RequiredWhenLine target ident statuses lid message <- obligations,
                                  target == field
                                ],
                     not (null conditions)
                   ]
                ++ [ "planning_required_when" .= conditions
                   | let conditions =
                           [ object ["id" .= ident, "statuses" .= map statusLabel statuses, "line" .= node lid, "exempt_outputs" .= map node exempt, "description" .= message]
                           | PlanningRequiredWhenLine target ident statuses lid exempt message <- obligations,
                             target == field
                           ],
                     not (null conditions)
                   ]
            RawFact -> ["kind" .= ("raw" :: Text)]
            DerivedInput _ -> error "A derivation binds only a federal input"
    stubEntry (Stub lid bead reason) =
      object
        [ "node" .= node lid,
          "bead" .= bead,
          "reason" .= reason,
          "outputs" .= [field | PublicOutput field output <- obligations, reachesLine form lid output]
        ]
    rejectionEntry (WhenNonzero ident cs message) =
      object ["id" .= ident, "concepts" .= cs, "predicate" .= ("nonzero" :: Text), "message" .= message]
    invariantEntry req =
      object
        [ "id" .= requireId req,
          "statuses" .= map statusLabel (requireStatuses req),
          "when_present" .= map node (requirePresent req),
          "when_true" .= map node (requireTrue req),
          "predicates" .= map comparison (requirePredicates req),
          "message" .= requireMessage req
        ]
    comparison :: Comparison -> Value
    comparison predicate = case predicate of
      LessEqual a b -> compareValues "le" a b
      Less a b -> compareValues "lt" a b
      Equal a b -> compareValues "eq" a b
    compareValues :: Text -> IntegerQuantity -> IntegerQuantity -> Value
    compareValues op a b = object ["op" .= op, "left" .= quantity a, "right" .= quantity b]
    quantity x = case x of
      IntegerLiteral value -> object ["integer" .= value]
      IntegerLine lid -> object ["node" .= node lid]
      IntegerSum xs -> object ["sum" .= map quantity xs]
      IntegerDifference a b -> object ["subtract" .= [quantity a, quantity b]]
    planningEntry (PlanningNeedsOwner ident statuses cs message) =
      object ["id" .= ident, "statuses" .= map statusLabel statuses, "outputs" .= ("state_dependent" :: Text), "concepts" .= cs, "message" .= message]
    ignoredEntry (IgnoredByLaw ident citation scope) =
      object ["concept" .= ident, "citation" .= citation, "dependency_scope" .= map node scope]

reportedWhenEntry :: Text -> Text -> ReportValue -> ReportCondition -> Text -> Value
reportedWhenEntry ident path value condition message =
  object ["id" .= ident, "input" .= path, "value" .= valueEntry value, "message" .= message, "when" .= reportConditionEntry condition]
  where
    valueEntry (ReportText t) = Aeson.String t
    valueEntry (ReportInteger n) = Aeson.Number (fromInteger n)

inputInvariantEntry :: InputInvariant -> Value
inputInvariantEntry req =
  object
    [ "id" .= inputRequireId req,
      "statuses" .= map statusLabel (inputRequireStatuses req),
      "when_present" .= inputRequirePresent req,
      "when_true" .= ([] :: [Text]),
      "predicates" .= [object ["op" .= ("le" :: Text), "left" .= object ["concept" .= a], "right" .= object ["concept" .= b]] | InputLessEqual a b <- inputRequirePredicates req],
      "message" .= inputRequireMessage req
    ]

reportConditionEntry :: ReportCondition -> Value
reportConditionEntry c = case c of
  ReportAlways -> object ["always" .= True]
  ReportForcedItemized -> object ["forced_itemized" .= True]
  ReportAll cs -> object ["all" .= map reportConditionEntry cs]
  ReportAny cs -> object ["any" .= map reportConditionEntry cs]
  ReportNot x -> object ["not" .= reportConditionEntry x]
  ReportNonzero concept -> object ["nonzero" .= object ["concept" .= concept]]
  ReportPositive concept -> object ["positive" .= object ["concept" .= concept]]
  ReportPresent concept -> object ["present" .= concept]
  ReportStatePresent field -> object ["state_present" .= field]
  ReportStateTrue field -> object ["state_true" .= field]

policyEntry :: (FilingStatus, Absence) -> Value
policyEntry (status, policy) = object (("status" .= statusLabel status) : properties)
  where
    properties = case policy of
      ZeroIfAbsent -> ["absence" .= ("zero" :: Text)]
      Required -> ["absence" .= ("required" :: Text)]
      Baseline value citation -> baseline "baseline" value citation
      SilentBaseline value citation reason -> baseline "silent_baseline" value citation ++ ["uncommon_because" .= reason]
    baseline :: Text -> Bool -> Text -> [Pair]
    baseline kind value citation = ["absence" .= kind, "value" .= value, "citation" .= citation]

statusLabel :: FilingStatus -> Text
statusLabel Single = "Single"
statusLabel MarriedJoint = "Married/Joint"
statusLabel MarriedSeparate = "Married/Sep"
statusLabel HeadOfHousehold = "Head_of_House"
statusLabel QualifyingWidow = "Widow(er)"

inventory :: Form -> Value
inventory form =
  object $
    [ "form" .= unFormId (formId form),
      "bound" .= length [() | Fact {factKind = Bound _} <- facts ++ bindings],
      "state" .= length [() | DeclaredFact Fact {factKind = StateFact _} <- obligations],
      "raw" .= length [() | DeclaredFact Fact {factKind = RawFact} <- obligations],
      "stubs" .= length [() | DeclaredStub _ <- obligations],
      "ignored_by_law" .= length [() | DeclaredIgnored _ <- obligations],
      "rejected" .= sum [length cs | DeclaredRejection (WhenNonzero _ cs _) <- obligations],
      "unclassified" .= [verboseLineId line' | line' <- formInputs form, lineId line' `notElem` classified]
    ]
      ++ [ "derived" .= derived
         | let derived = length [() | Fact {factKind = DerivedInput _} <- bindings],
           derived > 0
         ]
      ++ [ "no_individual_income_tax" .= declarations
         | let declarations =
                 [ object ["statement" .= statement, "node" .= (unFormId (formId form) <> "_" <> verboseLineId line')]
                 | NoIndividualIncomeTax statement lid <- obligations,
                   Just line' <- [lookupLine form lid]
                 ],
           not (null declarations)
         ]
  where
    obligations = formObligations form
    facts = [f | DeclaredFact f <- obligations]
    bindings = [b | DeclaredBinding b <- obligations]
    classified = map factLine (facts ++ bindings)
