-- | Independent Form 8880 returns and admission records for Rust.
module SaverHouseholds2026 (spec, writeReplay) where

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
directory = "../tests/fixtures/saver-households-2026/"

rows :: IO [Row]
rows = do
  contents <- readFile (directory ++ "cases.csv")
  case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
    header : records | length records == 26 -> forM records $ \fields -> do
      unless (length fields == length header) (fail "Malformed saver case")
      pure (Map.fromList (zip header fields))
    _ -> fail "Expected 26 saver cases"

yes :: (Ord k) => [k] -> Map.Map k Bool
yes keys = Map.fromList [(k, True) | k <- keys]

request :: Row -> (WageRequest, Maybe SpouseW2, Credit)
request r = (primary, spouse, Saver owner partner amounts)
  where
    number k = read (r Map.! k)
    joint = r Map.! "status" == "mfj"
    primary = WageRequest (Just (if joint then MarriedJoint else Single)) (Just Ordinary) (yes saverConfirmations) (yes requiredExclusions) (Just (number "box1A")) (Just (number "box5A"))
    spouse = if joint then Just (SpouseW2 (Just True) (Just True) (Just True) (Just True) (Just True) (Just (number "box1B")) (Just (number "box5B"))) else Nothing
    owner = yes [AtLeast18, NotStudent, NotClaimed, NoOtherCredits, NoLine8Adjustments, QualifyingRothAndCodeDOnly, CountedPriorDistributionsOnly]
    partner = if joint then yes [AtLeast18, NotStudent, NotClaimed] else Map.empty
    amounts =
      Map.fromList
        [ ("us_form_8880_" <> key, number field)
        | (key, field) <-
            [("L1a", "rothA"), ("L2a", "deferralA"), ("OnlyA", "onlyA")]
              ++ [pair | joint, pair <- [("L1b", "rothB"), ("L2b", "deferralB"), ("Shared", "shared"), ("OnlyB", "onlyB")]]
        ]

run :: (WageRequest, Maybe SpouseW2, Credit) -> Either String Prepared
run (q, Nothing, c) = admitWagesWith c q
run (q, Just b, c) = admitJointWith c q b

-- Imported aliases resolve to the producing form's node.
node :: String -> String
node "F8" = "us_1040_L11a"
node ('F' : n) = "us_form_8880_L" ++ n
node ('S' : '3' : n) = "us_schedule_3_" ++ n
node "L20" = node "S3L8"
node "L23" = "us_schedule_2_L21"
node n = "us_1040_" ++ n

check :: Row -> Prepared -> Expectation
check row (g, inputs) = do
  let key = row Map.! "id"
      single = row Map.! "status" == "single"
      status = if single then Single else MarriedJoint
      value k = evalGraphWithInputs g status inputs (node k)
      stop
        | value "F7" == 0 = "line 7 zero"
        | value "F9" == 0 = "line 9 zero"
        | otherwise = ""
      columns = ["F" ++ show i ++ [suffix] | i <- [1 .. 6 :: Int], suffix <- "ab"]
      other = ["S3L4", "S3L8", "L11a", "L15", "L16", "L18", "L20", "L21", "L22", "L23", "L24a"]
      blank = [k | single, k <- columns, last k == 'b'] ++ [k | stop == "line 7 zero", k <- ["F8", "F9"]] ++ [k | stop /= "", k <- ["F10", "F11", "F12"]]
  (key, stop) `shouldBe` (key, row Map.! "stop")
  forM_ (columns ++ ["F" ++ show i | i <- [7 .. 12 :: Int]] ++ other) $ \k -> do
    let actual = if k `elem` blank then Nothing else Just (value k)
        expected = case row Map.! k of
          "" -> Nothing
          x -> Just (read x)
    findNodeByName (cgNodes g) (node k) `shouldNotBe` Nothing
    case (actual, expected) of
      (Nothing, Nothing) -> pure ()
      (Just x, Just y) | abs (x - y) <= 1e-8 -> pure ()
      _ -> expectationFailure (show (key, k, actual, expected))

replay :: IO Value
replay = do
  cases <- rows
  records <- forM cases $ \row -> do
    (_, inputs) <- either fail pure (run (request row))
    pure (object ["id" .= (row Map.! "id"), "inputs" .= inputs])
  pure (toJSON records)

writeReplay :: IO ()
writeReplay = replay >>= \v -> BL.writeFile (directory ++ "requests.json") (encode v <> "\n")

spec :: Spec
spec = describe "Wage households with Form 8880" $ do
  it "checks all completed lines and both instructions to stop" $ do
    cases <- rows
    forM_ cases $ \row -> either fail (check row) (run (request row))
  it "requires every owner's eligibility and exact applicable amounts" $ do
    cases <- rows
    let selected = filter ((`elem` ["H01", "H17"]) . (Map.! "id")) cases
    map (Map.! "id") selected `shouldBe` ["H01", "H17"]
    forM_ selected $ \row -> case request row of
      (q, b, Saver a s amounts) -> do
        let reject x = run x `shouldSatisfy` isLeft
            refuse u v m = reject (q, b, Saver u v m)
        forM_ [Nothing, Just False] $ \bad -> do
          forM_ (Map.keys a) $ \k -> refuse (Map.alter (const bad) k a) s amounts
          forM_ (Map.keys s) $ \k -> refuse a (Map.alter (const bad) k s) amounts
          forM_ (Map.keys (household q)) $ \k -> reject (q {household = Map.alter (const bad) k (household q)}, b, Saver a s amounts)
        reject (q {household = Map.insert NoCredits True (household q)}, b, Saver a s amounts)
        forM_ (Map.keys amounts) $ \k -> do
          refuse a s (Map.delete k amounts)
          forM_ [-1, 0 / 0, 1 / 0, 0.001] $ \bad -> refuse a s (Map.insert k bad amounts)
        refuse a s (Map.insert "us_form_8880_S1" 0 amounts)
        case b of
          Nothing -> do
            refuse a (yes [AtLeast18]) amounts
            refuse a s (Map.insert "us_form_8880_Shared" 0 amounts)
          Just spouse -> reject (q, Just spouse {spouseNotClaimable = Just False}, Saver a s amounts)
      _ -> expectationFailure "Expected saver request"
  it "matches the prepared inputs sent to Rust" $ do
    expected <- replay
    actual <- eitherDecodeFileStrict (directory ++ "requests.json")
    actual `shouldBe` Right expected
