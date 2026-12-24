module SEHouseholds2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import WageAdmission2026 (checkResults)
import WagePolicy2026 (Household (OneOwner))
import YearCatalog

spec :: Spec
spec = describe "2026 Single with Schedule C profit only" $
  it "checks both tax carries, the provisional guard and total on the resolved graph" $ do
    BuiltYear _ _ _ graph <- either fail pure (selectYear "2026" >>= validateYear)
    let nodes = cgNodes graph
    names <- mapM (maybe (fail "Unnamed input") pure . nodeName . (nodes Map.!)) (cgInputs graph)
    contents <- readFile "../tests/fixtures/se-households-2026/cases.csv"
    case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
      header : rows | length rows == 25 -> forM_ rows $ \row -> do
        unless (length row == length header) (fail "Malformed SE case")
        let field k = Map.fromList (zip header row) Map.! k
            admitted = field "admit" == "yes"
            -- Rejected rows have no QBI expectation. Supply a sentinel
            -- and check the scope refusal precedes the mismatch guard.
            supplied = if admitted then read (field "F1040_L13b") else 1
            values = Map.fromList [(name, value name) | name <- names]
            value "us_schedule_1_L3_business" = read (field "profit")
            value "se_scope_Supplied" = supplied
            value _ = 0
            result = checkResults OneOwner (graph, values)
        if admitted
          then do
            result `shouldBe` Right ()
            forM_ [("us_schedule_se_L12", "SE_L12"), ("us_schedule_se_L13", "SE_L13"), ("us_form_8959_L18", "F8959_L18"), ("us_1040_L16", "F1040_L16"), ("us_1040_L24a", "F1040_L24a")] $ \(name, column) -> do
              findNodeByName nodes name `shouldNotBe` Nothing
              let actual = evalGraphWithInputs graph Single values name
                  expected = read (field column)
              unless (abs (actual - expected) <= 1e-8) (expectationFailure (show (field "id", column, expected, actual)))
          else result `shouldSatisfy` (`elem` map (Left . ("Nonzero " ++)) ["us_schedule_1_LowAGI", "se_scope_LowSE", "se_scope_Ceiling"])
      _ -> fail "Expected 25 SE cases"
