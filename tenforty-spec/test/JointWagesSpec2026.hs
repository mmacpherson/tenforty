module JointWagesSpec2026 (spec, writeJoint) where

import Control.Monad (forM, forM_, unless, void)
import Data.Aeson (Value, eitherDecodeFileStrict, encode, object, toJSON, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft, isRight)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import JointWages2026
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import US1040Core_2026 (TaxRoute (..))
import WageAdmission2026
import WagePolicy2026 (Household (TwoOwners))
import WageReturn2026 (Confirmation (..))

directory :: FilePath
directory = "../tests/fixtures/joint-wages-2026/"

primary :: Double -> Double -> WageRequest
primary wages medicare = WageRequest (Just MarriedJoint) (Just Ordinary) facts excluded (Just wages) (Just medicare)
  where
    facts = Map.fromList [(x, True) | x <- [Under65, NotBlind, NotClaimable, ResidentAllYear, NoDependents, OneW2, WagesOnly, StandardDeduction, NoAdjustments, NoAdditionalDeductions, NoCredits, NoOtherTaxes, NoForm1062]]
    excluded = Map.fromList [(x, True) | x <- [NoQualifyingChildForEIC, NoOtherAMTItems, NoForm2555, NoForm4972, NoForm8978, NoScheduleJ, NoSchedule2Line1z, NoForeignTaxCredit, NoForm4137Tips, NoForm8919Wages, NoRailroadCompensation]]

spouse :: Double -> Double -> SpouseW2
spouse wages medicare = SpouseW2 (Just True) (Just True) (Just True) (Just True) (Just True) (Just wages) (Just medicare)

type Row = Map.Map String String

rows :: IO [Row]
rows = do
  contents <- readFile (directory ++ "cases.csv")
  case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
    header : records | length records == 27 -> forM records $ \record -> do
      unless (length record == length header) (fail "Malformed joint case")
      pure (Map.fromList (zip header record))
    _ -> fail "Expected 27 joint cases"

runCase :: Row -> Either String (ComputationGraph, Map.Map T.Text Double)
runCase r = admitJoint (primary (n "box1a") (n "box5a")) (spouse (n "box1b") (n "box5b"))
  where
    n k = read (r Map.! k)

replay :: IO Value
replay = do
  cases <- rows
  let results = [(r Map.! "id", runCase r) | r <- cases]
      graphs = [toJSON g | (_, Right (g, _)) <- results]
      record (key, result) =
        object
          [ "id" .= key,
            case result of
              Right (_, inputs) -> "inputs" .= inputs
              Left reason -> "refusal" .= reason
          ]
  case graphs of
    g : gs | length graphs == 24 && all (== g) gs -> do
      actual <- eitherDecodeFileStrict "development/us_tax_graph_2026.json"
      actual `shouldBe` Right g
      pure (object ["requests" .= map record results])
    _ -> fail "Expected 24 admitted cases with one joint graph"

writeJoint :: IO ()
writeJoint = replay >>= \v -> BL.writeFile (directory ++ "replay.json") (encode v <> "\n")

spec :: Spec
spec = describe "Joint W-2 wages in 2026" $ do
  let a = primary 60000 70000
      b = spouse 40000 50000
      reject x y = admitJoint x y `shouldSatisfy` isLeft
  -- Published table row, 2026 Form 6251 p. 1, line 5 (below phaseout).
  -- https://www.irs.gov/pub/irs-pdf/f6251.pdf
  -- Probe only the exemption node. Household eligibility is separate.
  forM_ [(Single, 90100), (MarriedJoint, 140200), (MarriedSeparate, 70100), (HeadOfHousehold, 90100), (QualifyingWidow, 140200)] $ \(status, exemption) ->
    it ("uses the printed Form 6251 line 5 exemption for " ++ show status) $ do
      (g, values) <- either fail pure (admitJoint a b)
      evalGraphWithInputs g status values "us_form_6251_A5" `shouldBe` exemption
  it "refuses positive Form 8959 tax after graph evaluation" $ do
    (g, values) <- either fail pure (admitJoint a b)
    let outside = Map.insert "wages_SecondMed" 180000.01 values
    checkResults TwoOwners (g, outside) `shouldBe` Left "Nonzero us_form_8959_L12"
  it "requires both owners and all household facts" $ do
    admitJoint a b `shouldSatisfy` isRight
    forM_ [Nothing, Just Single, Just MarriedSeparate, Just HeadOfHousehold, Just QualifyingWidow] $ \s -> reject a {filingStatus = s} b
    forM_ [Nothing, Just Preferential, Just OtherWorksheet, Just Undetermined] $ \route -> reject a {taxRoute = route} b
    forM_ [Nothing, Just False] $ \v -> do
      forM_ [minBound .. maxBound] $ \k -> reject a {household = Map.alter (const v) k (household a)} b
      forM_ [minBound .. maxBound] $ \k -> reject a {exclusions = Map.alter (const v) k (exclusions a)} b
      void (admitJoint a {household = Map.alter (const v) ResidentAllYear (household a)} b) `shouldBe` Left "Require confirmation: ResidentAllYear"
      void (admitJoint a b {spouseResidentAllYear = v}) `shouldBe` Left "Require spouse confirmation: ResidentAllYear"
      forM_ [b {spouseOneW2 = v}, b {spouseUnder65 = v}, b {spouseNotBlind = v}, b {spouseNotClaimable = v}] (reject a)
  it "requires four separate finite cent amounts and positive box 1 for each spouse" $ do
    forM_ [Nothing, Just (-1), Just (0 / 0), Just (1 / 0), Just 0.001] $ \v -> do
      reject a {box1 = v} b
      reject a {box5 = v} b
      reject a b {spouseBox1 = v}
      reject a b {spouseBox5 = v}
    reject a {box1 = Just 0} b
    reject a b {spouseBox1 = Just 0}
  it "matches the joint tax, AMT and Medicare examples" $ do
    cases <- rows
    forM_ cases $ \r -> do
      let key = r Map.! "id"
          node k = case k of
            "L1a" -> "wages_L1a"
            "L12e" -> "wages_L12e"
            "A2a" -> "wages_L12e"
            'A' : _ -> "us_form_6251_" ++ k
            'M' : xs -> "us_form_8959_L" ++ xs
            _ -> "us_1040_" ++ k
      case runCase r of
        Left reason -> case key of
          "J01" -> reason `shouldBe` "Outside the joint zero-EIC range"
          "J21" -> reason `shouldBe` "Outside the joint box 1 range"
          "J27" -> reason `shouldBe` "Outside the joint Medicare wage range"
          _ -> expectationFailure (key ++ reason)
        Right (g, values) -> do
          key `shouldNotSatisfy` (`elem` ["J01", "J21", "J27"])
          forM_ ["L1a", "L11a", "L12e", "L15", "L16", "L17", "L24a", "A1a", "A1b", "A2a", "A4", "A5", "A6", "A7", "A9", "A10", "A11", "M4", "M6", "M7"] $ \k -> do
            findNodeByName (cgNodes g) (node k) `shouldNotBe` Nothing
            let actual = evalGraphWithInputs g MarriedJoint values (node k)
                expected = read (r Map.! k)
            unless (abs (expected - actual) <= 1e-8) (expectationFailure (show (key, k, expected, actual)))
  it "matches the joint graph and inputs sent to Rust" $ do
    expected <- replay
    actual <- eitherDecodeFileStrict (directory ++ "replay.json")
    actual `shouldBe` Right expected
