-- | Test-only connections between the isolated 2026 forms.
module FederalChains2026 (creditChain, earningsChain, assemble, connect, prepare, Chain, graph) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import TenForty
import USForm2441_2026
import USForm8880_2026
import USForm8959_2026
import USScheduleSE_2026

data Chain = Chain {graph :: ComputationGraph, required :: [Text]} deriving (Show)

-- Replace an input only in the local copy of the form. All actual
-- calculations still come from the same modules as the isolated tests.
connect :: Form -> [(LineId, LineRef Dollars)] -> Either String Form
connect frm links = do
  forM_ links $ \(lid, _) ->
    unless (lid `elem` map lineId (formInputs frm)) (Left ("Not an input: " ++ show lid))
  let redirect ln = case lookup (lineId ln) links of
        Nothing -> ln
        Just src -> ln {lineType = LineComputed (importForm src), lineImportance = Interior}
  pure frm {formLineMap = Map.map redirect (formLineMap frm)}

-- Producers precede consumers because the reference evaluator runs in
-- node order. Validate dependencies before resolveForms removes imports.
assemble :: [Form] -> Either String Chain
assemble forms = do
  unless (all ((== 2026) . formYear) forms) (Left "Wrong form year")
  let localErrors = concatMap validateForm forms
      errors = validateFormSet forms
      parts = map compileForm forms
      missing = unresolvedImports parts
  unless (null localErrors) (Left (show localErrors))
  unless (null errors) (Left (show errors))
  unless (null missing) (Left (show missing))
  let inputs = [unFormId (formId f) <> "_" <> unLineId (lineId ln) | f <- forms, ln <- formInputs f]
  pure (Chain (resolveForms parts) inputs)

prepare :: Chain -> Map.Map Text Double -> Either String (Map.Map Text Double)
prepare chain values = do
  forM_ (required chain) $ \key ->
    unless (Map.member key values) (Left ("Missing input: " ++ show key))
  unless (Map.size values == length (required chain)) (Left "Unexpected chain input")
  unless (all (\x -> not (isNaN x || isInfinite x)) values) (Left "Nonfinite input")
  pure values

build :: Either FormError Form -> Either String Form
build = either (Left . show) Right

creditChain :: Either String Chain
creditChain = do
  -- The shared AGI is for cases without Form 8880 line 8 adjustments.
  common <- build $ form "shared" 2026 $ do
    _ <- keyInput "AGI" "agi" "Form 1040 line 11a"
    _ <- keyInput "Tax18" "tax" "Form 1040 line 18"
    _ <- keyInput "S1" "foreign" "Schedule 3 line 1"
    _ <- keyInput "S6l" "adjustment" "Schedule 3 line 6l"
    outputs ["AGI", "Tax18", "S1", "S6l"]
  let shared = lineRef "shared"
  care <- build usForm2441_2026
  wiredCare <- connect care [("L7", shared "AGI"), ("Tax18", shared "Tax18"), ("S3L1", shared "S1"), ("S3L6l", shared "S6l")]
  schedule <- build $ form "us_schedule_3" 2026 $ do
    _ <- keyOutput "L2" "care" "Dependent care credit" (importForm (lineRef "us_form_2441" "L11"))
    outputs ["L2"]
  saver <- build usForm8880_2026
  wiredSaver <- connect saver [("L8", shared "AGI"), ("Tax18", shared "Tax18"), ("S1", shared "S1"), ("S6l", shared "S6l"), ("S2", lineRef "us_schedule_3" "L2")]
  assemble [common, wiredCare, schedule, wiredSaver]

earningsChain :: Either String Chain
earningsChain = do
  schedule <- build usScheduleSE_2026
  medicare <- build usForm8959_2026
  wired <- connect medicare [("SE6", lineRef "us_schedule_se" "L6")]
  assemble [schedule, wired]
