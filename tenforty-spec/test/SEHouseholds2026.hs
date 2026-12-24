module SEHouseholds2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import USScheduleSE_2026 (wageBase)
import WageAdmission2026 (checkMixedResults, checkResults)
import WagePolicy2026 (Household (OneOwner, TwoOwners), box1Floor, mixedBox1Max, mixedBox5Max)
import WageReturn2026 (Credit (NoCredit), assembleWages)
import YearCatalog

spec :: Spec
spec = describe "2026 Schedule C profit" $ do
  it "combines Medicare wages and earned income but uses the one business owner’s Social Security wages" $ do
    (graph, base) <- either fail pure (assembleWages TwoOwners NoCredit [175000, 60000, 185000, 70000])
    let run ownerBox = evalGraphWithInputs graph MarriedJoint (Map.fromList [("us_schedule_1_L3", 10000), ("us_schedule_se_L8a", ownerBox)] <> base)
    forM_ ["us_form_8959_L4", "wages_L1a"] $ \target -> do
      run 184500 target `shouldSatisfy` (> 0)
      run 184500 target `shouldBe` run 70000 target
    run 184500 "us_schedule_se_L12" `shouldSatisfy` (< run 70000 "us_schedule_se_L12")
  it "checks SE alone through total tax" $ checkCases False "se-households-2026" 25
  it "checks one W-2 with SE including both Medicare carries" $ checkCases True "se-w2-households-2026" 31

checkCases :: Bool -> FilePath -> Int -> IO ()
checkCases mixed directory count = do
  BuiltYear _ _ _ graph <- either fail pure (selectYear "2026" >>= validateYear)
  let nodes = cgNodes graph
  names <- mapM (maybe (fail "Unnamed input") pure . nodeName . (nodes Map.!)) (cgInputs graph)
  contents <- readFile ("../tests/fixtures/" ++ directory ++ "/cases.csv")
  case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
    header : rows | length rows == count -> forM_ rows $ \row -> do
      unless (length row == length header) (fail "Malformed SE case")
      let record = Map.fromList (zip header row)
          field k = record Map.! k
          admitted = field "admit" == "yes"
          -- Rejected rows have no QBI expectation. Supply a sentinel
          -- and check the scope refusal precedes the mismatch guard.
          supplied
            | mixed = read (field "QBI_stipulated_value")
            | admitted = read (field "F1040_L13b")
            | otherwise = 1
          box :: String -> Double
          box k = if mixed then read (field k) else 0
          values = Map.fromList [(name, value name) | name <- names]
          value "us_schedule_1_L3_business" = read (field "profit")
          value "se_scope_Supplied" = supplied
          value "wages_First" = box "box1"
          value "wages_FirstMed" = box "box5"
          value "us_schedule_se_L8a_w2_ss_wages" = box "box3"
          value _ = 0
          result
            | not mixed = checkResults OneOwner (graph, values)
            | box "box1" < fromIntegral (box1Floor OneOwner) || box "box1" > fromIntegral mixedBox1Max = Left "box1"
            | box "box5" < box "box1" || box "box5" > fromIntegral mixedBox5Max = Left "box5"
            | box "box3" /= min (box "box5") (fromIntegral wageBase) = Left "box3"
            | otherwise = checkMixedResults OneOwner (graph, values)
      if admitted
        then do
          result `shouldBe` Right ()
          forM_ [("us_form_8959_L12", "F8959_L12"), ("us_schedule_2_L21", "S2_L21"), ("us_schedule_se_L12", "SE_L12"), ("us_schedule_se_L13", "SE_L13"), ("us_form_8959_L18", "F8959_L18"), ("us_1040_L16", "F1040_L16"), ("us_1040_L24a", "F1040_L24a")] $ \(name, column) -> do
            findNodeByName nodes name `shouldNotBe` Nothing
            let actual = evalGraphWithInputs graph Single values name
                expected = read (field column)
            unless (abs (actual - expected) <= 1e-8) (expectationFailure (show (field "id", column, expected, actual)))
        else
          if mixed
            then
              result
                `shouldBe` Left
                  ( case field "id" of
                      "C7" -> "box1"
                      "E2" -> "box5"
                      "C3" -> "Nonzero se_scope_LowSE"
                      "C4" -> "Nonzero se_scope_Minimum"
                      "C5" -> "Nonzero se_scope_Minimum"
                      "A5" -> "Nonzero se_scope_Ceiling"
                      "D2-hi" -> "Nonzero se_scope_Ceiling"
                      other -> error ("Unexpected mixed refusal " ++ other)
                  )
            else result `shouldSatisfy` (`elem` map (Left . ("Nonzero " ++)) ["us_schedule_1_LowAGI", "se_scope_LowSE", "se_scope_Ceiling"])
    _ -> fail ("Unexpected row count in " ++ directory)
