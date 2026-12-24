module SeparateWages2026 (spec) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import WageAdmission2026 (checkResults)
import WagePolicy2026
import WageReturn2026 (Credit (NoCredit), assembleWages)

spec :: Spec
spec = describe "2026 separate filer, ordinary wages" $
  it "checks the independent household cases and isolated AMT, Medicare and investment boundaries" $ do
    contents <- readFile "../tests/fixtures/mfs-wages-2026/cases.csv"
    case map (map T.unpack . T.splitOn "," . T.pack) (lines contents) of
      header : rows | length rows == 41 -> forM_ rows $ \row -> do
        unless (length row == length header) (fail "Malformed separate filer case")
        let fields = Map.fromList (zip header row)
            field k = fields Map.! k
            amount k = read (field k) :: Double
            interest = field "taxable_interest" /= ""
        (g, base) <- either fail pure (assembleWages Separate NoCredit [amount "box1", amount "box5"])
        let inputs = if interest then Map.insert "us_schedule_b_L1" (amount "taxable_interest") base else base
            value = evalGraphWithInputs g MarriedSeparate inputs
            check (column, label) = do
              findNodeByName (cgNodes g) label `shouldNotBe` Nothing
              unless (abs (value label - amount column) <= 1e-8) (expectationFailure (show (field "id", column, field column, value label)))
            result
              | interest = Left "interest"
              | amount "box1" < fromIntegral (box1Floor Separate) || amount "box1" > fromIntegral (box1Ceiling Separate) = Left "box1"
              | amount "box5" > fromIntegral (box5Ceiling Separate) = Left "box5"
              | otherwise = checkResults Separate (g, inputs)
        case field "admit" of
          "yes" -> do
            result `shouldBe` Right ()
            mapM_ check [("F1040_L12e", "wages_L12e"), ("F1040_L15", "us_1040_L15"), ("F1040_L16", "us_1040_L16"), ("F1040_L24a", "us_1040_L24a"), ("F6251_L5", "us_form_6251_A5"), ("F6251_L6", "us_form_6251_A6"), ("F6251_L11", "us_form_6251_A11"), ("F8959_L12", "us_form_8959_L12")]
          "no" -> do
            result `shouldBe` Left (case field "group" of "C2" -> "interest"; "G2" -> "box5"; _ -> "box1")
            case field "group" of
              "C1" -> do
                check ("F6251_L6", "us_form_6251_A6")
                (value "us_form_6251_OverBand" > 0) `shouldBe` (field "n_guards" == "2")
              "C2" -> (value "wages_OverNIIT" > 0) `shouldBe` (field "niit_threshold_exceeded" == "yes")
              "G2" -> check ("F8959_L7", "us_form_8959_L7")
              _ -> pure ()
          _ -> fail "Invalid admission marker"
      _ -> fail "Expected 41 separate filer cases"
