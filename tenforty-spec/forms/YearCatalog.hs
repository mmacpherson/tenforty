-- | The release boundary belongs to the year, not to individual forms.
module YearCatalog (Stage (..), YearSet (..), catalog, selectYear, validateYear, releasedSets) where

import AllForms (allForms)
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.List (isSuffixOf, nub)
import Data.Text qualified as T
import TenForty
import US1040TaxTable_2026 (us1040TaxTable2026)

data Stage = Released | Development deriving (Eq, Show)

data YearSet = YearSet
  { taxYear :: Int,
    stage :: Stage,
    entries :: [(FilePath, Either FormError Form)]
  }

-- Preserve registry order: resolveForms assigns node IDs in this order.
catalog :: [YearSet]
catalog =
  [ released 2024,
    released 2025,
    YearSet 2026 Development [("us_1040_tax_table_2026.json", us1040TaxTable2026)]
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

validateYear :: YearSet -> Either String [Form]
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
  pure forms
