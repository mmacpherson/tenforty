-- | Independent Form 8889 returns and admission records for Rust.
module HsaHouseholds2026 (spec, writeReplay) where

import Control.Monad (forM, forM_, unless)
import Data.Aeson (Value, eitherDecodeFileStrict, encode, object, toJSON, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import JointWages2026
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import US1040Core_2026 (TaxRoute (Ordinary))
import WageAdmission2026
import WagePolicy2026
import WageReturn2026

type Row = Map.Map String String

type Prepared = (ComputationGraph, Map.Map T.Text Double)

directory :: FilePath
directory = "../tests/fixtures/hsa-households-2026/"

rows :: IO [Row]
rows = do
  contents <- readFile (directory ++ "cases.csv")
  case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
    header : records | length records == 27 -> forM records $ \fields -> do
      unless (length fields == length header) (fail "Malformed hsa case")
      pure (Map.fromList (zip header fields))
    _ -> fail "Expected 27 hsa cases"

yes :: (Ord k) => [k] -> Map.Map k Bool
yes keys = Map.fromList [(k, True) | k <- keys]

request :: Row -> (WageRequest, Maybe SpouseW2, Credit)
request r = (primary, spouse, Hsa (yes hsaFacts) amounts)
  where
    number k = read (r Map.! k)
    joint = r Map.! "status" == "mfj"
    a = Just (number "wagesA")
    b = Just (number "wagesB")
    primary = WageRequest (Just (if joint then MarriedJoint else Single)) (Just Ordinary) (yes hsaConfirmations) (yes requiredExclusions) a a
    spouse = if joint then Just (SpouseW2 (Just True) (Just True) (Just True) (Just True) (Just True) b b) else Nothing
    flag x = if x then 1 else 0
    both = r Map.! "B_cov" /= ""
    family who = r Map.! (who ++ "_cov") == "family"
    split = both && (family "A" || family "B")
    owner who = [(name <> T.pack who, x) | (name, x) <- [("Family", flag (family who)), ("Older", flag (r Map.! (who ++ "_age55") == "yes")), ("L2", amount "L2"), ("L9", amount "L9")]]
      where
        amount field = if who == "A" || both then number (who ++ "_" ++ field) else 0
    amounts = Map.fromList [("us_form_8889_" <> k, v) | (k, v) <- owner "A" ++ if joint then owner "B" ++ [("Both", flag both), ("Share", if split then number "A_L6" else 0)] else []]

run :: (WageRequest, Maybe SpouseW2, Credit) -> Either String Prepared
run (q, Nothing, c) = admitWagesWith c q
run (q, Just b, c) = admitJointWith c q b

refusal :: String -> Maybe String
refusal key
  | key == "G16" = Just "Nonzero us_schedule_1_LowAGI"
  | key `elem` ["G04", "G05", "G07", "G11", "G20", "G21", "G25"] = Just "Nonzero us_form_8889_Excess"
  | otherwise = Nothing

check :: Row -> Prepared -> Expectation
check row (g, inputs) = do
  let status = if row Map.! "status" == "single" then Single else MarriedJoint
      owners = [(who ++ "_" ++ k, "us_form_8889_" ++ k ++ who) | who <- ["A", "B"], row Map.! (who ++ "_cov") /= "", i <- [2, 3, 5, 6, 7, 8, 9, 11, 12, 13 :: Int], let k = "L" ++ show i]
      carries = [("S1_L13", "us_schedule_1_L13"), ("S1_L26", "us_schedule_1_L26"), ("L10", "us_schedule_1_L26"), ("L23", "us_schedule_2_L21")]
      lines1040 = [(k, "us_1040_" ++ k) | k <- ["L11a", "L15", "L16", "L17", "L18", "L22", "L24a"]]
  forM_ (owners ++ carries ++ lines1040) $ \(k, label) -> do
    findNodeByName (cgNodes g) label `shouldNotBe` Nothing
    let actual = evalGraphWithInputs g status inputs label
        expected = read (row Map.! k)
    unless (abs (actual - expected) <= 1e-8) (expectationFailure (show (row Map.! "id", k, actual, expected)))

-- Replay even the rejected requests through Rust so that the graph's
-- own guard is tested, without exposing a result for a refused request.
replay :: IO Value
replay = do
  cases <- rows
  records <- forM cases $ \row -> do
    let (q, b, c) = request row
        (h, w) = case b of
          Nothing -> (OneOwner, [box1 q, box5 q])
          Just s -> (TwoOwners, [box1 q, spouseBox1 s, box5 q, spouseBox5 s])
    amounts <- maybe (fail "Missing box") pure (sequence w)
    (_, inputs) <- either fail pure (assembleWages h c amounts)
    pure (object ["id" .= (row Map.! "id"), "inputs" .= inputs])
  pure (toJSON records)

writeReplay :: IO ()
writeReplay = replay >>= \v -> BL.writeFile (directory ++ "requests.json") (encode v <> "\n")

spec :: Spec
spec = describe "Form 8889 wage households" $ do
  it "checks contributions and carries or the specific exclusion" $ do
    cases <- rows
    forM_ cases $ \row -> case (run (request row), refusal (row Map.! "id")) of
      (Left err, Just expected) -> err `shouldBe` expected
      (Right prepared, Nothing) -> check row prepared
      (Left err, Nothing) -> expectationFailure err
      (Right _, Just err) -> expectationFailure ("Expected " ++ err)
  it "requires complete eligibility, valid flags, allocation and no excess employer contribution" $ do
    cases <- rows
    forM_ (filter ((`elem` ["G01", "G22"]) . (Map.! "id")) cases) $ \row -> case request row of
      (q, b, Hsa facts amounts) -> do
        let reject f m = run (q, b, Hsa f m) `shouldSatisfy` isLeft
            change k x = reject facts (Map.insert ("us_form_8889_" <> k) x amounts)
        forM_ (Map.keys facts) $ \k -> do
          reject (Map.delete k facts) amounts
          reject (Map.insert k False facts) amounts
        forM_ (Map.keys amounts) $ \k -> do
          reject facts (Map.delete k amounts)
          forM_ [-1, 0 / 0, 1 / 0, 0.001] $ \bad -> reject facts (Map.insert k bad amounts)
        change "FamilyA" 0.5
        change "OlderA" 2
        change "L9A" 10000
        change "Share" 8750.01
        change "Both" 0.5
      _ -> expectationFailure "Expected HSA request"
  it "matches the inputs sent to Rust" $ do
    expected <- replay
    actual <- eitherDecodeFileStrict (directory ++ "requests.json")
    actual `shouldBe` Right expected
