module RefundableSpec2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import Refundable2026 (partII)
import TenForty
import Test.Hspec
import YearCatalog

-- Only the final branch label can contain commas. The fixture has no
-- embedded quotes or line breaks.
fields :: String -> [String]
fields ('"' : label) = case break (== '"') label of
  (value, "\"") -> [value]
  _ -> error "Malformed quoted branch label"
fields row = case break (== ',') row of
  (value, []) -> [value]
  (value, _ : rest) -> value : fields rest

cases :: String -> Int -> IO [Map.Map String String]
cases file count = do
  contents <- readFile ("../tests/fixtures/eic-actc-2026/" ++ file ++ ".csv")
  case map fields (lines contents) of
    header : rows | length rows == count && all ((== length header) . length) rows -> pure (map (Map.fromList . zip header) rows)
    _ -> fail "Malformed refundable credit evidence"

spec :: Spec
spec = describe "2026 refundable credits" $ do
  it "matches both credit lines and unchanged total tax for the admitted wage returns" $ do
    BuiltYear _ _ _ graph <- either fail pure (selectYear "2026" >>= validateYear)
    rows <- cases "cases" 200
    let admitted = filter ((== "yes") . (Map.! "admit")) rows
    length admitted `shouldBe` 199
    forM_ admitted $ \row -> do
      let field k = row Map.! k
          number :: String -> Double
          number k = case field k of
            "" -> 0
            v -> read v
          status = Map.fromList [("single", Single), ("mfj", MarriedJoint), ("hoh", HeadOfHousehold), ("qss", QualifyingWidow)] Map.! field "status"
          inputs = Map.fromList [(key, number k) | (key, k) <- [("wages_First", "p_box1"), ("wages_Second", "s_box1"), ("wages_FirstMed", "p_box5"), ("wages_SecondMed", "s_box5"), ("us_form_8812_L4", "child_count"), ("us_form_8812_L13", "s8812_L13"), ("refunds_L18a", "earned_income"), ("refunds_B4A", "p_box4"), ("refunds_B6A", "p_box6"), ("refunds_B4B", "s_box4"), ("refunds_B6B", "s_box6")]]
          check (node, k) = unless (null (field k)) $ do
            findNodeByName (cgNodes graph) node `shouldNotBe` Nothing
            let result = evalGraphWithInputs graph status inputs node
            unless (abs (result - number k) <= 1e-8) (expectationFailure (show (field "id", k, number k, result)))
      evalGraphWithInputs graph status inputs "refunds_IIB" `shouldBe` (if field "s8812_partIIB_taken" == "yes" then 1 else 0)
      mapM_ check ([("us_1040_L24a", "f1040_L24a"), ("refunds_L27a", "f1040_L27a"), ("refunds_L28", "f1040_L28")] ++ [("us_form_6251_A" ++ k, "f6251_L" ++ k) | k <- ["4", "6", "7", "10", "11"]] ++ [("refunds_L" ++ k, "s8812_L" ++ k) | k <- ["16a", "16b", "17", "19", "20", "21", "22", "23", "24", "25", "26", "27"]])
  it "exercises the payroll alternative, cap and tie from stipulated lines" $ do
    probe <- either (fail . show) pure $ form "probe" 2026 $ do
      let amountInput k = keyInput k "amount" "Stipulated line"
      result <- partII <$> amountInput "L16b" <*> amountInput "L17" <*> amountInput "L18a" <*> amountInput "L21" <*> amountInput "L22" <*> amountInput "L24"
      _ <- result
      outputs ["L27"]
    rows <- cases "controls" 3
    forM_ rows $ \row -> do
      let keys = ["L16b", "L17", "L18a", "L21", "L22", "L24"]
          values = Map.fromList [(T.pack k, read (row Map.! k)) | k <- keys]
          result = evalGraphWithInputs (compileForm probe) Single values
      result "IIB" `shouldBe` 1
      forM_ ["L19", "L20", "L23", "L25", "L26", "L27"] $ \k -> result k `shouldBe` read (row Map.! k)
