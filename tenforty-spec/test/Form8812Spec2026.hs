module Form8812Spec2026 (spec) where

import Control.Monad (forM, forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Form2441Spec2026 (rateAt)
import JointWages2026
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import US1040Core_2026 (TaxRoute (Ordinary))
import USForm2441_2026 (usForm2441_2026)
import USForm8812_2026 (partI)
import WageAdmission2026
import WagePolicy2026
import WageReturn2026

type Row = Map.Map String String

type Prepared = (ComputationGraph, Map.Map T.Text Double)

rows :: FilePath -> IO [Row]
rows = fixtureRows "dependent-households-2026"

fixtureRows :: FilePath -> FilePath -> IO [Row]
fixtureRows folder file = do
  contents <- readFile ("../tests/fixtures/" ++ folder ++ "/" ++ file)
  case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
    header : records | not (null records) -> forM records $ \fields -> do
      unless (length fields == length header) (fail ("Malformed row in " ++ file))
      pure (Map.fromList (zip header fields))
    _ -> fail ("Empty fixture " ++ file)

yes :: (Ord k) => [k] -> Map.Map k Bool
yes keys = Map.fromList [(k, True) | k <- keys]

check :: Row -> FilingStatus -> Prepared -> [(String, String)] -> Expectation
check row status (g, inputs) bindings =
  forM_ bindings $ \(column, label) -> do
    findNodeByName (cgNodes g) label `shouldNotBe` Nothing
    let expected = read (row Map.! column)
        actual = evalGraphWithInputs g status inputs label
    unless (abs (actual - expected) <= 1e-8) $
      expectationFailure (show (row Map.! "id", column, actual, expected))

isolated :: Either FormError ComputationGraph
isolated = compileForm <$> form "us_form_8812" 2026 (partI >> outputs ["L14"])

-- Age is illustrative. Only explicitly supplied eligible counts enter
-- the calculation. A blank limit is allowed in the fixture only where
-- the W-2 range already rules the household out.
admit :: FilingStatus -> Double -> Maybe Double -> Map.Map T.Text Double -> Either String Prepared
admit status wages spouseWages amounts = admitVariant status wages spouseWages (Dependents (yes dependentFacts) amounts)

admitVariant :: FilingStatus -> Double -> Maybe Double -> Credit -> Either String Prepared
admitVariant status wages spouseWages variant = case spouseWages of
  Nothing -> admitWagesWith variant primary
  Just b -> admitJointWith variant primary (SpouseW2 (Just True) (Just True) (Just True) (Just True) (Just True) (Just b) (Just b))
  where
    primary = WageRequest (Just status) (Just Ordinary) (yes dependentConfirmations) (yes dependentExclusions) (Just wages) (Just wages)

spec :: Spec
spec = describe "2026 Schedule 8812 Part I" $ do
  it "checks the survivor's own two wage boxes, joint tax and nonjoint credit threshold" $ do
    cases <- fixtureRows "qss-wages-2026" "cases.csv"
    length cases `shouldBe` 29
    forM_ cases $ \row -> do
      let value k = read (row Map.! k)
          wages = value "box1"
          request = WageRequest (Just QualifyingWidow) (Just Ordinary) (yes dependentConfirmations) (yes dependentExclusions) (Just wages) (Just (value "box5"))
          credit = Dependents (yes (dependentFactsFor Survivor)) (dependentInputs row)
      case admitWagesWith credit request of
        Left reason -> do
          row Map.! "admit" `shouldBe` "no"
          let bound
                | wages < 62974 = "zero-EIC"
                | wages > 200000 = "box 1"
                | otherwise = "Medicare wage"
          reason `shouldBe` ("Outside the verified " ++ bound ++ " range")
        Right prepared -> do
          row Map.! "admit" `shouldBe` "yes"
          let amt = [("F6251_L" ++ k, "us_form_6251_A" ++ k) | k <- ["4", "5", "6", "7", "9", "10", "11"]]
              medicare = [("F8959_L" ++ k, "us_form_8959_L" ++ k) | k <- ["4", "5", "6", "7", "12"]]
          check row QualifyingWidow prepared (("F1040_L12e", "wages_L12e") : amt ++ medicare ++ dependentLines)
  it "isolates the survivor credit phaseout and investment threshold outside household scope" $ do
    controls <- fixtureRows "qss-wages-2026" "controls.csv"
    length controls `shouldBe` 6
    g <- either (fail . show) pure isolated
    forM_ controls $ \row -> do
      let amount key = read (row Map.! key)
      case row Map.! "group" of
        "C1" -> do
          let amounts = Map.fromList [(T.pack k, amount ("S8812_" ++ k)) | k <- ["L1", "L4", "L6", "L13"]]
          check row QualifyingWidow (g, amounts) [("S8812_" ++ k, k) | k <- partLines]
        "C2" -> do
          (graph, base) <- either fail pure (assembleWages Survivor NoCredit [amount "box1", amount "box5"])
          let inputs = Map.insert "us_schedule_b_L1" (amount "taxable_interest") base
          check row QualifyingWidow (graph, inputs) [("F8960_L15", "wages_OverNIIT")]
        other -> expectationFailure other
  it "requires every survivor confirmation and excludes other dependents" $ do
    let flags = dependentFactsFor Survivor
        amounts = Map.fromList [("us_form_8812_L4", 1), ("us_form_8812_L6", 0), ("us_form_8812_L13", 0)]
        refusal facts values = case admitVariant QualifyingWidow 75000 Nothing (Dependents facts values) of
          Left err -> pure err
          Right _ -> fail "Expected refusal"
    forM_ flags $ \k -> do
      refusal (Map.delete k (yes flags)) amounts `shouldReturn` ("Require confirmation: " ++ show k)
      refusal (Map.insert k False (yes flags)) amounts `shouldReturn` ("Require confirmation: " ++ show k)
    refusal (yes flags) (Map.insert "us_form_8812_L6" 1 amounts) `shouldReturn` "Require qualifying children only"
    refusal (yes flags) amounts `shouldReturn` "Nonzero us_form_8812_Mismatch"
  it "requires explicit counts and refuses a provisional amount that disagrees with line 18" $ do
    let supplied = Map.fromList [("us_form_8812_L4", 1), ("us_form_8812_L6", 0), ("us_form_8812_L13", 0)]
        refuse values = case admit HeadOfHousehold 75000 Nothing values of
          Left msg -> pure msg
          Right _ -> expectationFailure "Unexpected admission" >> pure ""
    forM_ dependentKeys $ \k -> refuse (Map.delete k supplied) `shouldReturn` "Missing or unexpected dependent amount"
    forM_ [-1, 0, 1.5, 4, 0 / 0, 1 / 0] $ \bad -> refuse (Map.insert "us_form_8812_L4" bad supplied) `shouldReturn` "Invalid dependent counts or credit limit"
    refuse supplied `shouldReturn` "Nonzero us_form_8812_Mismatch"
  it "requires explicit care facts, covered children, positive expenses and zero benefits" $ do
    let amounts = Map.fromList [("us_form_8812_L4", 2), ("us_form_8812_L6", 0), ("us_form_8812_L13", 0), ("us_form_2441_Persons", 2), ("us_form_2441_L2d", 6000), ("us_form_2441_Box10A", 0), ("us_form_2441_Box10B", 0)]
        refuse facts values = case admitVariant MarriedJoint 72500 (Just 2500) (Care facts values) of
          Left msg -> pure msg
          Right _ -> expectationFailure "Unexpected care admission" >> pure ""
        confirmed = yes careFacts
        change key x = refuse confirmed (Map.insert key x amounts)
    forM_ careFacts $ \k -> refuse (Map.delete k confirmed) amounts `shouldReturn` ("Require confirmation: " ++ show k)
    forM_ (careKeys TwoOwners) $ \k -> refuse confirmed (Map.delete k amounts) `shouldReturn` "Missing or unexpected dependent amount"
    forM_ ["us_form_2441_Box10A", "us_form_2441_Box10B"] $ \k -> change k 1 `shouldReturn` "Dependent care benefits require Part III"
    forM_ [0, 1.5, 3] $ \x -> change "us_form_2441_Persons" x `shouldReturn` "Require eligible children only"
    forM_ [0, 0.001] $ \x -> change "us_form_2441_L2d" x `shouldReturn` "Require positive care expenses in cents"
    refuse confirmed amounts `shouldReturn` "Nonzero us_form_8812_Mismatch"
  it "only combines care and saver amounts for joint, explicitly eligible owners" $ do
    let family = Map.fromList [("us_form_8812_L4", 1), ("us_form_8812_L6", 0), ("us_form_8812_L13", 1.2345), ("us_form_2441_Persons", 1), ("us_form_2441_L2d", 2500), ("us_form_2441_Box10A", 0), ("us_form_2441_Box10B", 0)]
        amounts = family <> Map.fromList [(k, 0) | k <- saverKeys TwoOwners]
        primary = yes combinedSaverFacts
        spouse = yes (saverSpouseFacts TwoOwners)
        variant = CareSaver (yes combinedCareFacts)
        joint credit = case admitVariant MarriedJoint 40000 (Just 40000) credit of
          Left msg -> pure msg
          Right _ -> expectationFailure "Unexpected care and saver admission" >> pure ""
    forM_ [Single, HeadOfHousehold] $ \status -> case admitVariant status 75000 Nothing (variant primary spouse amounts) of
      Left msg -> msg `shouldBe` "Require joint filing for combined credits"
      Right _ -> expectationFailure "Unexpected nonjoint admission"
    forM_ combinedSaverFacts $ \k -> joint (variant (Map.delete k primary) spouse amounts) `shouldReturn` ("Require confirmation: " ++ show k)
    forM_ (saverSpouseFacts TwoOwners) $ \k -> joint (variant primary (Map.insert k False spouse) amounts) `shouldReturn` ("Require confirmation: " ++ show k)
    forM_ (saverKeys TwoOwners) $ \k -> do
      joint (variant primary spouse (Map.delete k amounts)) `shouldReturn` "Missing or unexpected variant amount"
      joint (variant primary spouse (Map.insert k 0.001 amounts)) `shouldReturn` "Expected finite nonnegative amounts in whole cents"
    joint (variant primary spouse amounts) `shouldReturn` "Nonzero us_form_8812_Mismatch"
  it "applies care before saver, then limits the child credit to the remaining tax" $ do
    cases <- fixtureRows "care-saver-households-2026" "cases.csv"
    length cases `shouldBe` 8
    forM_ cases $ \row -> case admitCombined row of
      Left reason -> expectationFailure (row Map.! "id" ++ ": " ++ reason)
      Right prepared -> checkCombined row prepared
  it "checks care rates independently and enforces the wage floor before credits" $ do
    low <- fixtureRows "care-households-2026" "below-floor.csv"
    households <- fixtureRows "care-households-2026" "cases.csv"
    length low `shouldBe` 45
    length households `shouldBe` 102
    graph <- either (fail . show) (pure . compileForm) usForm2441_2026
    forM_ (low ++ households) $ \row -> do
      let value k = read (row Map.! k)
          status = filing row
          agi = value "F2441_L7"
          inputs = Map.fromList [("Persons", value "n_care_persons"), ("L2d", value "total_qualified_expenses"), ("L4", value "F2441_L4"), ("Spouse", value "F2441_L5"), ("L7", agi)]
      (row Map.! "id", rateAt graph status agi) `shouldBe` (row Map.! "id", value "F2441_L8")
      check row status (graph, inputs) [("F2441_L9a", "L9a")]
    forM_ low $ \row -> case admitCare row of
      Left reason -> reason `shouldBe` "Outside the verified zero-EIC range"
      Right _ -> expectationFailure ("Admitted " ++ row Map.! "id")
    forM_ households $ \row -> case admitCare row of
      Left reason -> expectationFailure (row Map.! "id" ++ ": " ++ reason)
      Right prepared -> do
        let linesOf prefix owner keys = [(prefix ++ k, owner ++ k) | k <- keys]
            care = linesOf "F2441_" "us_form_2441_" ["L3", "L5", "L6", "L9a", "L10", "L11"]
            credits = linesOf "S3_" "us_schedule_3_" ["L2", "L4", "L8"]
            child = linesOf "S8812_" "us_form_8812_" (filter (/= "L2d") (drop 1 partLines))
            core = linesOf "F1040_" "us_1040_" ["L11a", "L15", "L16", "L17", "L18", "L21", "L22", "L24a"]
            carries = [("F2441_L4", "wages_EarnedA"), ("F2441_L7", "us_1040_L11a"), ("F2441_L9c", "us_form_2441_L9a"), ("S8812_L1", "us_1040_L11a"), ("F1040_L19", "us_form_8812_L14"), ("F1040_L20", "us_schedule_3_L8"), ("F1040_L23", "us_schedule_2_L21")]
        check row (filing row) prepared (care ++ credits ++ child ++ core ++ carries)
  it "checks phaseout steps independently of the wage limits" $ do
    cases <- rows "phaseout.csv"
    length cases `shouldBe` 16
    g <- either (fail . show) pure isolated
    forM_ cases $ \row -> do
      let status = case row Map.! "filing_status" of
            "married filing jointly" -> MarriedJoint
            "non-joint (all other statuses)" -> Single
            other -> error ("Unexpected status " ++ other)
          -- The isolated limit is stipulated even when the printed form
          -- stops at line 12. In that case only check the zero carry.
          inputs = Map.insert "L13" 5000 (Map.fromList [(T.pack k, read (row Map.! ("S8812_" ++ k))) | k <- ["L1", "L4", "L6"]])
          completed = [("S8812_" ++ k, k) | k <- partLines, row Map.! ("S8812_" ++ k) /= ""]
      check row status (g, inputs) (("credit_from_part_I", "L14") : completed)
  it "checks Part I and the carry to 1040 line 19 from independently classified counts" $ do
    cases <- rows "cases.csv"
    length cases `shouldBe` 33
    forM_ cases $ \row -> do
      let value k = read (row Map.! k)
          status = filing row
          partner = if status == MarriedJoint then Just (value "W2_box1_spouse") else Nothing
          amounts = dependentInputs row
          result = admit status (value "W2_box1_primary") partner amounts
      case result of
        Left reason -> do
          row Map.! "admit" `shouldBe` "REFUSE"
          let scope = if status == MarriedJoint then "joint" else "verified"
              bound = if row Map.! "id" `elem` ["S-A0", "H-A0", "J-A0"] then "zero-EIC" else "box 1"
          reason `shouldBe` ("Outside the " ++ scope ++ " " ++ bound ++ " range")
        Right prepared -> do
          row Map.! "admit" `shouldBe` "ADMIT"
          check row status prepared dependentLines

dependentInputs :: Row -> Map.Map T.Text Double
dependentInputs row = Map.fromList [(node, value column) | (node, column) <- [("us_form_8812_L4", "n_qualifying_children"), ("us_form_8812_L6", "n_other_dependents"), ("us_form_8812_L13", "S8812_L13")], row Map.! column /= ""]
  where
    value k = read (row Map.! k)

dependentLines :: [(String, String)]
dependentLines = carries ++ schedule ++ core
  where
    carries = [("S8812_L1", "us_1040_L11a"), ("F1040_L19", "us_form_8812_L14"), ("F1040_L20", "us_schedule_3_L8"), ("F1040_L23", "us_schedule_2_L21")]
    schedule = [("S8812_" ++ k, "us_form_8812_" ++ k) | k <- drop 1 partLines]
    core = [("F1040_" ++ k, "us_1040_" ++ k) | k <- ["L11a", "L15", "L16", "L17", "L18", "L21", "L22", "L24a"]]

partLines :: [String]
partLines = ["L1", "L2d", "L3", "L4", "L5", "L6", "L7", "L8", "L9", "L10", "L11", "L12", "L13", "L14"]

filing :: Row -> FilingStatus
filing row = case row Map.! "status" of
  "single" -> Single
  "hoh" -> HeadOfHousehold
  "mfj" -> MarriedJoint
  other -> error ("Unexpected status " ++ other)

admitCare :: Row -> Either String Prepared
admitCare row = admitVariant status (value "W2_box1_primary") partner (Care (yes careFacts) amounts)
  where
    value k = read (row Map.! k)
    status = filing row
    partner = if status == MarriedJoint then Just (value "W2_box1_spouse") else Nothing
    amounts =
      Map.fromList $
        [ ("us_form_8812_L4", value "n_qualifying_children"),
          ("us_form_8812_L6", 0),
          ("us_form_2441_Persons", value "n_care_persons"),
          ("us_form_2441_L2d", value "total_qualified_expenses"),
          ("us_form_2441_Box10A", 0)
        ]
          ++ [("us_form_2441_Box10B", 0) | status == MarriedJoint]
          ++ [("us_form_8812_L13", value "S8812_L13") | Map.member "S8812_L13" row]

admitCombined :: Row -> Either String Prepared
admitCombined row = admitJointWith variant primary spouse
  where
    number k = read (row Map.! k)
    primary = WageRequest (Just MarriedJoint) (Just Ordinary) (yes dependentConfirmations) (yes dependentExclusions) (Just (number "W2_box1_primary")) (Just (number "W2_box5_primary"))
    spouse = SpouseW2 (Just True) (Just True) (Just True) (Just True) (Just True) (Just (number "W2_box1_spouse")) (Just (number "W2_box5_spouse"))
    variant = CareSaver (yes combinedCareFacts) (yes combinedSaverFacts) (yes (saverSpouseFacts TwoOwners)) amounts
    amounts =
      Map.fromList $
        [ ("us_form_8812_L4", number "n_qualifying_children"),
          ("us_form_8812_L6", 0),
          ("us_form_8812_L13", number "S8812_L13"),
          ("us_form_2441_Persons", number "n_care_persons"),
          ("us_form_2441_L2d", number "total_qualified_expenses"),
          ("us_form_2441_Box10A", 0),
          ("us_form_2441_Box10B", 0)
        ]
          ++ [("us_form_8880_" <> k, number col) | (k, col) <- [("L1a", "Roth_primary"), ("L1b", "Roth_spouse"), ("L2a", "W2_box12D_primary"), ("L2b", "W2_box12D_spouse"), ("Shared", "dist_shared"), ("OnlyA", "dist_only_primary"), ("OnlyB", "dist_only_spouse")]]

checkCombined :: Row -> Prepared -> Expectation
checkCombined row prepared@(g, inputs) = do
  let value = evalGraphWithInputs g MarriedJoint inputs
      stop
        | value "us_form_8880_L7" == 0 = "line 7 zero"
        | value "us_form_8880_L9" == 0 = "line 9 zero"
        | otherwise = ""
      uncompleted = case stop of
        "line 7 zero" -> [8 .. 12]
        "line 9 zero" -> [10 .. 12]
        _ -> []
      saver = ["L" ++ show n ++ [side] | n <- [1 .. 6 :: Int], side <- "ab"] ++ ["L" ++ show n | n <- [7 .. 12 :: Int], n `notElem` uncompleted, n /= 8]
      bind prefix owner keys = [(prefix ++ key, owner ++ key) | key <- keys]
      amounts = bind "F8880_" "us_form_8880_" saver ++ [("F8880_L8", "us_1040_L11a") | 8 `notElem` uncompleted]
      care = bind "F2441_" "us_form_2441_" ["L6", "L10", "L11"]
      credits = bind "S3_" "us_schedule_3_" ["L2", "L4", "L8"] ++ bind "S8812_" "us_form_8812_" ["L12", "L13", "L14"]
      core = bind "F1040_" "us_1040_" ["L11a", "L15", "L16", "L18", "L21", "L22", "L24a"]
      carries = [("F1040_L19", "us_form_8812_L14"), ("F1040_L20", "us_schedule_3_L8"), ("F8959_L1", "wages_Medicare"), ("F8959_L12", "us_form_8959_L12"), ("F6251_L11", "us_form_6251_A11")]
  (row Map.! "id", stop) `shouldBe` (row Map.! "id", row Map.! "F8880_stop")
  forM_ uncompleted $ \n -> row Map.! ("F8880_L" ++ show n) `shouldBe` ""
  check row MarriedJoint prepared (amounts ++ care ++ credits ++ core ++ carries)
