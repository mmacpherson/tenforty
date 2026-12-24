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
    let run ownerBox = evalGraphWithInputs graph MarriedJoint (Map.fromList [("us_schedule_1_FirstBusiness", 10000), ("us_schedule_se_L8a", ownerBox)] <> base)
    forM_ ["us_form_8959_L4", "wages_L1a"] $ \target -> do
      run 184500 target `shouldSatisfy` (> 0)
      run 184500 target `shouldBe` run 70000 target
    run 184500 "us_schedule_se_L12" `shouldSatisfy` (< run 70000 "us_schedule_se_L12")
  it "checks the joint business evidence on the resolved graph" $ checkJoint False
  it "checks two separate businesses on a joint return" $ checkJoint True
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
          value "us_schedule_1_FirstBusiness" = read (field "profit")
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

checkJoint :: Bool -> IO ()
checkJoint dual = do
  let (directory, count) = if dual then ("joint-two-business-2026", 51) else ("joint-one-business-2026", 48)
  contents <- readFile ("../tests/fixtures/" ++ directory ++ "/cases.csv")
  case map (T.splitOn "," . T.pack) (lines contents) of
    header : rows | length rows == count -> forM_ rows $ \row -> do
      unless (length row == length header) (fail "Malformed joint SE case")
      let fields = Map.fromList (zip header row)
          field k = fields Map.! k
          amount k = read (T.unpack (field k)) :: Double
          box owner number = case field ("w2_" <> owner) of
            "no" -> 0
            "no (confirmed absent)" -> 0
            "yes" -> amount ("box" <> number <> "_" <> owner)
            other -> error ("Missing W-2 presence " ++ show other)
          wages = box "A" "1" + box "B" "1"
          medicare = box "A" "5" + box "B" "5"
      (graph, base) <- either fail pure (assembleWages TwoOwners NoCredit [box "A" "1", box "B" "1", box "A" "5", box "B" "5"])
      let businessInputs
            | dual = [("us_schedule_1_FirstBusiness", amount "profit_A"), ("us_schedule_se_L8a", box "A" "3"), ("us_schedule_1_SecondBusiness", amount "profit_B"), ("us_schedule_se_b_L8a", box "B" "3")]
            | otherwise = [("us_schedule_1_FirstBusiness", amount "profit"), ("us_schedule_se_L8a", box (field "owner") "3")]
          taxes
            | dual = [("us_schedule_se_L12", "SE_L12_A"), ("us_schedule_se_b_L12", "SE_L12_B")]
            | otherwise = [("us_schedule_se_L12", "SE_L12")]
          supplied = if T.null (field "QBI_stipulated_value") then 1 else amount "QBI_stipulated_value"
          inputs = Map.fromList (("se_scope_Supplied", supplied) : businessInputs) <> base
          result
            | wages < fromIntegral (box1Floor TwoOwners) || wages > 300000 = Left "box1"
            | any (\who -> box who "3" /= min (box who "5") (fromIntegral wageBase)) ["A", "B"] = Left "box3"
            | medicare > 325000 = Left "box5"
            | otherwise = checkMixedResults TwoOwners (graph, inputs)
      if field "admit" == "yes"
        then do
          result `shouldBe` Right ()
          forM_ (taxes ++ [("us_form_8959_L12", "F8959_L12"), ("us_form_8959_L18", "F8959_L18"), ("us_form_6251_A6", "F6251_L6"), ("us_1040_L16", "F1040_L16"), ("us_1040_L24a", "F1040_L24a")]) $ \(name, column) -> do
            findNodeByName (cgNodes graph) name `shouldNotBe` Nothing
            let actual = evalGraphWithInputs graph MarriedJoint inputs name
                expected = amount column
            unless (abs (actual - expected) <= 1e-8) (expectationFailure (show (field "id", column, expected, actual)))
        else
          result
            `shouldBe` Left
              ( case field "id" of
                  "G2-4n5" -> "box5"
                  "G2-4n1" -> "box1"
                  "G4-1lo" -> "box1"
                  k | k `elem` ["G5-1", "G5-1s"] -> "Nonzero se_scope_LowSE"
                  k | k `elem` ["G5-4", "G5-P4lo", "G5-P5lo", "G5-P5hi"] -> "Nonzero se_scope_Minimum"
                  "G6-P2hi" -> "Nonzero se_scope_Ceiling"
                  "G6-P3hi" -> "Nonzero us_form_6251_OverBand"
                  "G5-1lo" -> "box1"
                  "G6-1" -> "Nonzero se_scope_LowSE"
                  "G7-P2hi" -> "Nonzero se_scope_Ceiling"
                  "G7-P3hi" -> "Nonzero us_form_6251_OverBand"
                  "G8-2" -> "box5"
                  "G8-2v" -> "box3"
                  "G8-3" -> "box1"
                  k | k `elem` ["G6-2", "G6-1n", "G6-P4lo"] -> "Nonzero se_scope_Minimum"
                  other -> error (show other)
              )
    _ -> fail "Missing joint cases"
