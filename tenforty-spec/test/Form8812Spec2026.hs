module Form8812Spec2026 (spec) where

import Control.Monad (forM, forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import JointWages2026
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import US1040Core_2026 (TaxRoute (Ordinary))
import USForm8812_2026 (partI)
import WageAdmission2026
import WagePolicy2026
import WageReturn2026

type Row = Map.Map String String

type Prepared = (ComputationGraph, Map.Map T.Text Double)

rows :: FilePath -> IO [Row]
rows file = do
  contents <- readFile ("../tests/fixtures/dependent-households-2026/" ++ file)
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
  Just b -> admitJointWith variant primary (SpouseW2 (Just True) (Just True) (Just True) (Just True) (Just b) (Just b))
  where
    primary = WageRequest (Just status) (Just Ordinary) (yes dependentConfirmations) (yes dependentExclusions) (Just wages) (Just wages)

spec :: Spec
spec = describe "2026 Schedule 8812 Part I" $ do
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
          amounts = Map.fromList [(node, value column) | (node, column) <- [("us_form_8812_L4", "n_qualifying_children"), ("us_form_8812_L6", "n_other_dependents"), ("us_form_8812_L13", "S8812_L13")], row Map.! column /= ""]
          result = admit status (value "W2_box1_primary") partner amounts
          carries = [("S8812_L1", "us_1040_L11a"), ("F1040_L19", "us_form_8812_L14"), ("F1040_L20", "us_schedule_3_L8"), ("F1040_L23", "us_schedule_2_L21")]
          schedule = [("S8812_" ++ k, "us_form_8812_" ++ k) | k <- drop 1 partLines]
          core = [("F1040_" ++ k, "us_1040_" ++ k) | k <- ["L11a", "L15", "L16", "L17", "L18", "L21", "L22", "L24a"]]
      case result of
        Left reason -> do
          row Map.! "admit" `shouldBe` "REFUSE"
          let scope = if status == MarriedJoint then "joint" else "verified"
              bound = if row Map.! "id" `elem` ["S-A0", "H-A0", "J-A0"] then "zero-EIC" else "box 1"
          reason `shouldBe` ("Outside the " ++ scope ++ " " ++ bound ++ " range")
        Right prepared -> do
          row Map.! "admit" `shouldBe` "ADMIT"
          check row status prepared (carries ++ schedule ++ core)

partLines :: [String]
partLines = ["L1", "L2d", "L3", "L4", "L5", "L6", "L7", "L8", "L9", "L10", "L11", "L12", "L13", "L14"]

filing :: Row -> FilingStatus
filing row = case row Map.! "status" of
  "single" -> Single
  "hoh" -> HeadOfHousehold
  "mfj" -> MarriedJoint
  other -> error ("Unexpected status " ++ other)
