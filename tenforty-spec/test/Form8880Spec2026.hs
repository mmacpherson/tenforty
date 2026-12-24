module Form8880Spec2026 (spec) where

import Control.Monad (forM_, unless, when)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import USForm8880_2026 (usForm8880_2026)

-- A one-dollar line 7 exposes the line 9 rate on line 10.
rateAt :: ComputationGraph -> FilingStatus -> Double -> Double
rateAt graph status agi =
  evalGraphWithInputs graph status (Map.fromList [("L1a", 1), ("L8", agi)]) "L10"

spec :: Spec
spec = describe "2026 Form 8880" $
  case compileForm <$> usForm8880_2026 of
    Left err -> it "builds" $ expectationFailure (show err)
    Right graph -> do
      it "computes the Schedule 3 credit in isolation" $ do
        gmYear (cgMeta graph) `shouldBe` 2026
        gmFormId (cgMeta graph) `shouldBe` "us_form_8880"
        cgImports graph `shouldBe` []
        findNodeByName (cgNodes graph) "L12" `shouldSatisfy` maybe False (`elem` cgOutputs graph)
        forM_ ["L4a", "L4b", "L5a", "L5b", "L6a", "L6b", "L7", "L10", "L11"] $ \label ->
          when (isNothing (findNodeByName (cgNodes graph) label)) $ expectationFailure ("Missing " ++ label)

      it "ignores the spouse column and shared amounts on nonjoint returns" $ do
        let base = Map.fromList [("L1a", 1000), ("L8", 20000), ("Tax18", 1000)]
            extra = Map.fromList [("L1b", 2000), ("L2b", 500), ("Shared", 100), ("OnlyB", 200)]
        forM_ (filter (/= MarriedJoint) allFilingStatuses) $ \status ->
          forM_ ["L4a", "L4b", "L6b", "L7", "L12"] $ \label ->
            evalGraphWithInputs graph status (base <> extra) label `shouldBe` evalGraphWithInputs graph status base label

      it "preserves the joint credit when the two columns trade places" $ do
        let joint a b da db =
              let inputs = Map.fromList [("L1a", a), ("L2b", b), ("Shared", 50), ("OnlyA", da), ("OnlyB", db), ("L8", 30000), ("Tax18", 3000)]
               in evalGraphWithInputs graph MarriedJoint inputs "L12"
        joint 1500 3100 350 500 `shouldBe` joint 3100 1500 500 350

      it "matches all three published rate columns at and just over each cutoff" $ do
        bands <- rows "line9-table.csv" "agi_over,agi_not_over,married_filing_jointly,head_of_household,single_married_filing_separately_or_qualifying_surviving_spouse"
        length bands `shouldBe` 10
        ("" : [hi | [_, hi, _, _, _] <- bands]) `shouldBe` [lo | [lo, _, _, _, _] <- bands] ++ [""]
        forM_ bands $ \row -> case row of
          [lo, hi, joint, hoh, other] ->
            forM_ allFilingStatuses $ \status -> do
              let pct = forStatus (byStatus other joint other hoh other) status
                  first = if null lo then 0 else read lo + 0.01
              forM_ (first : [read hi | not (null hi)]) $ \agi ->
                (status, agi, rateAt graph status agi) `shouldBe` (status, agi, read pct)
          _ -> expectationFailure ("Malformed line 9 band " ++ show row)

      it "matches the published distribution example and independent line calculations" $ do
        cases <- rows "cases.csv" "id,status,L1a,L2a,L1b,L2b,shared,onlyA,onlyB,L8,tax18,S1,S2,S3,S6d,S6l,L4a,L4b,L5a,L5b,L6a,L6b,L7,L9,L10,L11,L12"
        length cases `shouldBe` 50
        forM_ cases $ checkCase graph

-- Both fixtures have unquoted fields. Blank fields are defined in evidence.md.
rows :: FilePath -> String -> IO [[String]]
rows name header = do
  contents <- readFile ("../tests/fixtures/form8880-2026/" ++ name)
  let records = lines contents
  take 1 records `shouldBe` [header]
  pure [map T.unpack (T.splitOn "," (T.pack record)) | record <- drop 1 records]

checkCase :: ComputationGraph -> [String] -> Expectation
checkCase graph (name : code : fields) = do
  let status = case code of
        "single" -> Single
        "mfj" -> MarriedJoint
        "mfs" -> MarriedSeparate
        "hoh" -> HeadOfHousehold
        "qss" -> QualifyingWidow
        _ -> error ("Unknown filing status " ++ code)
      inputNames = ["L1a", "L2a", "L1b", "L2b", "Shared", "OnlyA", "OnlyB", "L8", "Tax18", "S1", "S2", "S3", "S6d", "S6l"]
      linesToCheck = ["L4a", "L4b", "L5a", "L5b", "L6a", "L6b", "L7", "L9", "L10", "L11", "L12"]
      (values, expected) = splitAt (length inputNames) fields
      inputs = Map.fromList [(T.pack k, read v) | (k, v) <- zip inputNames values, not (null v)]
      blanks = [k | (k, v) <- zip (inputNames ++ linesToCheck) fields, null v]
  length expected `shouldBe` length linesToCheck
  blanks `shouldBe` if status == MarriedJoint then [] else ["L1b", "L2b", "OnlyB", "L4b", "L5b", "L6b"]
  forM_ (zip linesToCheck expected) $ \(label, value) ->
    unless (null value) $ do
      let actual = case label of
            "L9" -> rateAt graph status (inputs Map.! "L8")
            _ -> evalGraphWithInputs graph status inputs label
          -- Allow binary64 roundoff on cent amounts through sums, differences
          -- and a product. The table decimal itself must match exactly.
          tolerance = if label == "L9" then 0 else 1e-10
      unless (abs (actual - read value) <= tolerance) $
        expectationFailure (show (name, label, value, actual))
checkCase _ row = expectationFailure ("Malformed case " ++ show row)
