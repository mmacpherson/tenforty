-- | Values the federal input lowering computes from public concepts before it
-- writes them to graph inputs. A derivation names a closed expression over
-- concepts, the filing status and the deduction election; the manifest emits
-- it beside the concept catalogue, and a reader evaluates it in place of code.
module TenForty.Derivation
  ( DerivationKind (..),
    Derivation (..),
    Quantity (..),
    Condition (..),
    ContextField (..),
    contextFieldName,
    deductionElections,
    componentParts,
    derivations,
    derivationErrors,
  )
where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import TenForty.Concepts
import TenForty.Types (FilingStatus (..))

-- | 'DerivedConcept' gives a derived concept the value every reader sees;
-- 'Normalize' replaces a base concept's value for every reader; 'Internal'
-- is a federal quantity only a federal binding may read.
data DerivationKind = DerivedConcept | Normalize | Internal
  deriving stock (Eq, Show)

data Derivation = Derivation
  { derivationId :: Text,
    derivationKind :: DerivationKind,
    derivationUnit :: Text,
    derivationValue :: Quantity
  }
  deriving stock (Eq, Show)

-- | A concept reads its normalized value, 0 when absent. 'QCoalesce' takes
-- its first present operand; in a normalization the concept's own id reads
-- the supplied value.
data Quantity
  = QConcept Text
  | QComponent Text Text
  | QInteger Integer
  | QSubtract Quantity Quantity
  | QMax [Quantity]
  | QCoalesce [Quantity]
  | QIf Condition Quantity Quantity
  | QCase ContextField [(Text, Integer)]
  deriving stock (Eq, Show)

data Condition
  = CPresent Text
  | CTrue Text
  | CNonzero Quantity
  | CStatusIn [FilingStatus]
  | CAll [Condition]
  | CNot Condition
  deriving stock (Eq, Show)

data ContextField = DeductionElection
  deriving stock (Eq, Show)

contextFieldName :: ContextField -> Text
contextFieldName DeductionElection = "standard_or_itemized"

deductionElections :: [Text]
deductionElections = ["Auto", "Standard", "Itemized"]

-- | The parts of a concept supplied as an object.
componentParts :: [(Text, [Text])]
componentParts = [("federal-itemized", ["regular_tax", "amt"])]

derivations :: Int -> [Derivation]
derivations year
  | year `elem` [2024, 2025] = releasedDerivations
  | otherwise = []

releasedDerivations :: [Derivation]
releasedDerivations =
  [ Derivation "ctc-qualifying-children" DerivedConcept "Count" $
      QCoalesce [QConcept "ctc-dependent-count", QConcept "dependent-count"],
    Derivation "ctc-other-dependents" DerivedConcept "Count" $
      QSubtract (QConcept "dependent-count") (QConcept "ctc-qualifying-children"),
    Derivation "eitc-qualifying-children" DerivedConcept "Count" $
      QIf
        (CAll [CPresent "eitc-eligibility", CPresent "eitc-child-count"])
        (QConcept "eitc-child-count")
        (QInteger 0),
    Derivation "eitc-eligible-determined" DerivedConcept "Bool" $
      QIf
        (CAll [CTrue "eitc-eligibility", CPresent "eitc-child-count"])
        (QInteger 1)
        (QInteger 0),
    -- Each spouse's own covered wages fill their own wage base once the
    -- caller splits self-employment income by owner. Without the split,
    -- household wages are one person's only on a return with one person.
    Derivation "se-filer-ss-wages" DerivedConcept "Dollars" $
      QIf
        (CPresent "filer-business-income")
        (QConcept "filer-ss-wages")
        ( QIf
            (CAll [CNonzero (QConcept "business-income"), CNot (CStatusIn [MarriedJoint])])
            (QConcept "wages")
            (QInteger 0)
        ),
    -- Whether the caller split self-employment income by owner: then each
    -- spouse's own covered wages are known, which Massachusetts line 11 reads.
    Derivation "se-split" DerivedConcept "Bool" $
      QIf (CPresent "filer-business-income") (QInteger 1) (QInteger 0),
    Derivation "se-filer-profit" DerivedConcept "Dollars" $
      QIf
        (CPresent "filer-business-income")
        (QConcept "filer-business-income")
        (QConcept "business-income"),
    -- The household business income every other reader sees is the sum
    -- of the two owners' amounts once they are supplied.
    Derivation "business-income" Normalize "Dollars" $
      QIf
        (CPresent "filer-business-income")
        (QSubtract (QConcept "filer-business-income") (QSubtract (QInteger 0) (QConcept "spouse-business-income")))
        (QConcept "business-income"),
    Derivation "ordinary-dividends" Normalize "Dollars" $
      QMax [QConcept "ordinary-dividends", QConcept "qualified-dividends"],
    Derivation "itemized-deductions" Normalize "Dollars" $
      QCoalesce [QComponent "federal-itemized" "regular_tax", QConcept "itemized-deductions"],
    Derivation "federal.itemized-amt-difference" Internal "Dollars" $
      QIf
        (CPresent "federal-itemized")
        (QSubtract (QComponent "federal-itemized" "regular_tax") (QComponent "federal-itemized" "amt"))
        (QInteger 0),
    Derivation "federal.deduction-choice" Internal "Dollars" $
      QCase DeductionElection [("Auto", 0), ("Standard", -1), ("Itemized", 1)]
  ]

-- | Every reason the derivation table is malformed: an unknown or object
-- concept read as a value, an unknown component part, a case not covering
-- exactly the three elections, a unit incompatible with its concept, a
-- normalization of a derived concept, an internal id that is a concept, a
-- presence test on a derived concept, or a cycle.
derivationErrors :: [Derivation] -> [Text]
derivationErrors table =
  ["Duplicate derivation id" | length ids /= length (nub ids)]
    ++ concatMap definition table
    ++ concatMap (\d -> map (\e -> derivationId d <> ": " <> e) (quantityErrors (derivationValue d))) table
    ++ ["Derivation cycle" | any cyclic table]
  where
    ids = map derivationId table
    catalogue = Map.fromList [(conceptId c, c) | c <- concepts]
    unitLabel Money = "Dollars"
    unitLabel NumberOfPeople = "Count"
    unitLabel Boolean = "Bool"
    definition d = case derivationKind d of
      DerivedConcept -> case Map.lookup (derivationId d) catalogue of
        Just c
          | conceptMeaning c == Derived && unitLabel (conceptUnit c) == derivationUnit d -> []
        _ -> [derivationId d <> ": a derived concept needs a Derived catalogue entry of its unit"]
      Normalize -> case Map.lookup (derivationId d) catalogue of
        Just c
          | conceptMeaning c /= Derived
              && not (objectConcept (derivationId d))
              && unitLabel (conceptUnit c) == derivationUnit d ->
              []
        _ -> [derivationId d <> ": a normalization needs a base value concept of its unit"]
      Internal ->
        [ derivationId d <> ": an internal derivation needs a unit and an id outside the catalogue"
        | Map.member (derivationId d) catalogue || derivationUnit d `notElem` ["Dollars", "Count", "Bool"]
        ]
    objectConcept c = c `elem` map fst componentParts
    valueConcept c = Map.member c catalogue && not (objectConcept c)
    baseConcept c = maybe False (\concept -> conceptMeaning concept /= Derived || objectConcept c) (Map.lookup c catalogue)
    quantityErrors q = case q of
      QConcept c -> ["unknown or object concept " <> c | not (valueConcept c)]
      QComponent c part -> ["unknown component " <> c <> "." <> part | maybe True (notElem part) (lookup c componentParts)]
      QInteger _ -> []
      QSubtract a b -> quantityErrors a ++ quantityErrors b
      QMax qs -> ["empty max" | null qs] ++ concatMap quantityErrors qs
      QCoalesce qs -> ["empty coalesce" | null qs] ++ concatMap quantityErrors qs
      QIf c a b -> conditionErrors c ++ quantityErrors a ++ quantityErrors b
      QCase DeductionElection cases ->
        ["case must cover Auto, Standard and Itemized once each" | Set.fromList (map fst cases) /= Set.fromList deductionElections || length cases /= length deductionElections]
    conditionErrors c = case c of
      CPresent x -> ["presence of a derived or unknown concept " <> x | not (baseConcept x)]
      CTrue x -> ["truth of a non-Boolean concept " <> x | not (baseConcept x && fmap conceptUnit (Map.lookup x catalogue) == Just Boolean)]
      CNonzero q -> quantityErrors q
      CStatusIn statuses -> ["empty or duplicate statuses" | null statuses || length statuses /= length (nub statuses)]
      CAll cs -> ["empty all" | null cs] ++ concatMap conditionErrors cs
      CNot x -> conditionErrors x
    byId = Map.fromList [(derivationId d, d) | d <- table]
    edges d = [r | r <- nub (quantityRefs (derivationValue d)), Map.member r byId, not (derivationKind d == Normalize && r == derivationId d)]
    cyclic d = reaches Set.empty (edges d) (derivationId d)
    reaches _ [] _ = False
    reaches seen (r : rest) target
      | r == target = True
      | Set.member r seen = reaches seen rest target
      | otherwise = reaches (Set.insert r seen) (maybe [] edges (Map.lookup r byId) ++ rest) target

quantityRefs :: Quantity -> [Text]
quantityRefs q = case q of
  QConcept c -> [c]
  QComponent c _ -> [c]
  QInteger _ -> []
  QSubtract a b -> quantityRefs a ++ quantityRefs b
  QMax qs -> concatMap quantityRefs qs
  QCoalesce qs -> concatMap quantityRefs qs
  QIf c a b -> conditionRefs c ++ quantityRefs a ++ quantityRefs b
  QCase _ _ -> []
  where
    conditionRefs c = case c of
      CPresent x -> [x]
      CTrue x -> [x]
      CNonzero x -> quantityRefs x
      CStatusIn _ -> []
      CAll cs -> concatMap conditionRefs cs
      CNot x -> conditionRefs x
