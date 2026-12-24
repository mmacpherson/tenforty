-- | The release boundary belongs to the year, not to individual forms.
module YearCatalog (Stage (..), Coverage (..), BuiltYear (..), YearSet (..), catalog, selectYear, validateYear, releasedSets) where

import AllForms (allForms)
import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.=))
import Data.Bifunctor (first)
import Data.List (isSuffixOf, nub)
import Data.Text qualified as T
import TenForty
import TenForty.Compile.JSON (verboseLineId)
import TenForty.Compile.Manifest (statusLabel)
import US1040TaxTable_2026 (us1040TaxTable2026)

data Stage a = Released | Development a deriving (Eq, Show)

-- A standalone computation on an already determined line 15.
data Coverage = OrdinaryTaxLookup FormId LineId LineId deriving (Eq, Show)

data BuiltYear = BuiltYear Int (Stage Value) [Form] deriving (Show)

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
    YearSet 2026 (Development (OrdinaryTaxLookup "us_1040_tax_table" "L15" "L16")) [("us_1040_tax_table_2026.json", us1040TaxTable2026)]
  ]
  where
    released y = YearSet y Released (filter (isSuffixOf ("_" ++ show y ++ ".json") . fst) allForms)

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
  destination <- case stage entry of
    Released -> pure Released
    Development scope -> Development <$> compileCoverage forms scope
  pure (BuiltYear y destination forms)

compileCoverage :: [Form] -> Coverage -> Either String Value
compileCoverage forms (OrdinaryTaxLookup owner supplied result) = do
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
  pure $
    object
      [ "kind" .= ("ordinary_tax_lookup" :: T.Text),
        "form" .= unFormId owner,
        "filing_statuses" .= map statusLabel allFilingStatuses,
        "required_input" .= node source,
        "output" .= node target
      ]
