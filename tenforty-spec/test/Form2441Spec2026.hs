module Form2441Spec2026 (spec, rateAt) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as T
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import USForm2441_2026 (usForm2441_2026)

-- With one dollar on line 6, line 9a exposes the exact line 8 rate
-- without having to declare a dimensionless rate as a dollar line.
rateAt :: ComputationGraph -> FilingStatus -> Double -> Double
rateAt graph status agi =
  let inputs = Map.fromList [("Persons", 1), ("L2d", 1), ("L4", 1), ("Spouse", 1), ("L7", agi)]
   in evalGraphWithInputs graph status inputs "L9a"

spec :: Spec
spec = describe "2026 Form 2441 Part II" $
  case compileForm <$> usForm2441_2026 of
    Left err -> it "builds" $ expectationFailure (show err)
    Right graph -> do
      it "computes the Schedule 3 credit in isolation" $ do
        gmYear (cgMeta graph) `shouldBe` 2026
        gmFormId (cgMeta graph) `shouldBe` "us_form_2441"
        cgImports graph `shouldBe` []
        findNodeByName (cgNodes graph) "L11" `shouldSatisfy` maybe False (`elem` cgOutputs graph)
        forM_ ["L3", "L5", "L6", "L9a", "L10"] $ \label ->
          unless (isJust (findNodeByName (cgNodes graph) label)) $ expectationFailure ("Missing " ++ label)

      it "checks both edges of every published line 8 band for all five statuses" $ do
        bands <- rows "line8-bands.csv" "group,agi_over,agi_not_over,decimal"
        length bands `shouldBe` 62
        forM_ allFilingStatuses $ \status -> do
          let group = if status == MarriedJoint then "married_filing_jointly" else "any_other_filing_status"
              ranges = [(lo, hi, read pct) | [g, lo, hi, pct] <- bands, g == group]
          length ranges `shouldBe` 31
          ("0" : [hi | (_, hi, _) <- ranges]) `shouldBe` [lo | (lo, _, _) <- ranges] ++ ["no limit"]
          forM_ ranges $ \(lo, hi, pct) ->
            forM_ (read lo + 0.01 : [read hi | hi /= "no limit"]) $ \agi ->
              (status, agi, rateAt graph status agi) `shouldBe` (status, agi, pct)

      it "matches independently derived Part II lines and the Credit Limit Worksheet" $ do
        cases <- rows "cases.csv" "id,status,count,expenses,earned,spouse,agi,tax18,credit1,credit6l,L3,L5,L6,L8,L9a,L10,L11"
        length cases `shouldBe` 39
        forM_ cases $ checkCase graph

-- The two fixtures contain only unquoted fields. See evidence.md beside them.
rows :: FilePath -> String -> IO [[String]]
rows name header = do
  contents <- readFile ("../tests/fixtures/form2441-2026/" ++ name)
  let records = lines contents
  take 1 records `shouldBe` [header]
  pure [map T.unpack (T.splitOn "," (T.pack record)) | record <- drop 1 records]

checkCase :: ComputationGraph -> [String] -> Expectation
checkCase graph [name, code, people, expenses, earned, spouse, agi, tax, credit1, credit6l, l3, l5, l6, l8, l9a, l10, l11] = do
  let status = case code of
        "single" -> Single
        "mfj" -> MarriedJoint
        "mfs" -> MarriedSeparate
        "hoh" -> HeadOfHousehold
        "qss" -> QualifyingWidow
        _ -> error ("Unknown filing status " ++ code)
      inputs =
        Map.fromList $
          [ ("Persons", read people),
            ("L2d", read expenses),
            ("L4", read earned),
            ("L7", read agi),
            ("Tax18", read tax),
            ("S3L1", read credit1),
            ("S3L6l", read credit6l)
          ]
            ++ [("Spouse", read spouse) | status == MarriedJoint]
  (name, rateAt graph status (read agi)) `shouldBe` (name, read l8)
  forM_ [("L3", l3), ("L5", l5), ("L6", l6), ("L9a", l9a), ("L10", l10), ("L11", l11)] $ \(label, expected) -> do
    let actual = evalGraphWithInputs graph status inputs label
        -- Only the rate and its product incur binary64 roundoff. At most
        -- 6000 * 2^-54 + 2^-42 < 1e-12 dollars for these integral bases.
        tolerance = if label `elem` ["L9a", "L11"] then 1e-12 else 0
    unless (abs (actual - read expected) <= tolerance) $
      expectationFailure (show (name, label, expected, actual))
checkCase _ record = expectationFailure ("Malformed case " ++ show record)
