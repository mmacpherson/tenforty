-- | IRS 2026 Form 8959 (created May 27, 2026), p. 1 lines 1–18
-- https://www.irs.gov/pub/irs-pdf/f8959.pdf
-- and 2026 Instructions (Oct 30, 2026), pp. 1, 2 and 4
-- https://www.irs.gov/pub/irs-pdf/i8959.pdf
-- Both retrieved 2026-12-23. Except for the published example, these
-- are independent derivations by Codex (medicare2026), before inspecting
-- tenforty. Dollars, no elections, omitted amounts zero, no rounding.
module Form8959Spec2026 (spec) where

import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty
import Test.Hspec
import USForm8959_2026 (usForm8959_2026)

checkLines :: ComputationGraph -> FilingStatus -> [(Text, Double)] -> [(String, Double)] -> Expectation
checkLines graph status amounts expected =
  forM_ expected $ \(label, amount) -> do
    let actual = evalGraphWithInputs graph status (Map.fromList amounts) label
    -- One Double spacing at $250,000 is 2^-35. Multiplication by
    -- 0.009 scales that below 3e-13. Allow 1e-12 including arithmetic
    -- roundoff on taxes below $200. The checked non-tax lines are integral.
    if abs (actual - amount) <= 1e-12
      then pure ()
      else expectationFailure $ show (status, amounts, label, amount, actual)

spec :: Spec
spec = describe "2026 Form 8959" $
  case compileForm <$> usForm8959_2026 of
    Left err -> it "builds" $ expectationFailure (show err)
    Right graph -> do
      it "exposes separate Schedule 2 amounts without importing other forms" $ do
        gmYear (cgMeta graph) `shouldBe` 2026
        gmFormId (cgMeta graph) `shouldBe` "us_form_8959"
        cgImports graph `shouldBe` []
        forM_ ["L12", "L18"] $ \label ->
          findNodeByName (cgNodes graph) label `shouldSatisfy` maybe False (`elem` cgOutputs graph)

      -- Published worked example, Instructions p. 4, Part IV line 18.
      -- \$250,000 - $130,000 = $120,000 left for SE income.
      -- ($140,000 - $120,000) × 0.009 = $180.
      it "reproduces Kathleen and Liam's joint return" $
        checkLines
          graph
          MarriedJoint
          [("L1", 130000), ("SE6", 140000)]
          [("L13", 140000), ("L16", 120000), ("L17", 20000), ("L18", 180)]

      -- Lines 5, 9 and 14. One cent above each threshold produces
      -- \$0.01 × 0.009 = $0.00009 before any return-level rounding.
      forM_ [(Single, 200000), (MarriedJoint, 250000), (MarriedSeparate, 125000), (HeadOfHousehold, 200000), (QualifyingWidow, 200000)] $ \(status, cutoff) ->
        it ("checks each threshold to the cent for " ++ show status) $
          forM_ [(-0.01, 0), (0, 0), (0.01, 0.00009)] $ \(offset, tax) -> do
            let amount = cutoff + offset
            checkLines graph status [("L1", amount)] [("L7", tax), ("L12", tax), ("L18", 0)]
            checkLines graph status [("L8", amount)] [("L11", tax), ("L12", tax), ("L18", 0)]
            checkLines graph status [("SE6", amount)] [("L12", 0), ("L18", tax)]

      -- Lines 4–12. $199,000 + $2,000 + $3,000 leaves $4,000 taxable
      -- wages. RRTA excess is $10,000. $36 + $90 = $126 on line 12.
      -- Lines 13–18. No threshold remains. $6,000 × 0.009 = $54.
      let earnings = [("L1", 199000), ("L2", 2000), ("L3", 3000), ("L8", 210000)]
      it "counts tips and Form 8919 wages and floors the unused threshold at zero" $
        checkLines
          graph
          Single
          (("SE6", 6000) : earnings)
          [("L4", 204000), ("L7", 36), ("L11", 90), ("L12", 126), ("L16", 0), ("L18", 54)]
      it "disregards a loss on line 13 without reducing line 12" $
        checkLines
          graph
          Single
          (("SE6", -6000) : earnings)
          [("L12", 126), ("L13", 0), ("L18", 0)]

      -- Independent derivation by boundary_evidence (2026-12-23), same
      -- Form 8959 source, lines 1-7 and 12-18. Isolate each extra wage
      -- input. $1,000 excess x .009 = $9. A loss contributes zero.
      it "counts either extra wage source and keeps losses out of the remaining threshold" $ do
        forM_ ["L2", "L3"] $ \line ->
          checkLines
            graph
            Single
            [("L1", 199000), (line, 2000), ("SE6", -6000)]
            [("L4", 201000), ("L7", 9), ("L12", 9), ("L13", 0), ("L16", 0), ("L18", 0)]
        -- Without extra wages the entire $1,000 of unused threshold remains.
        checkLines
          graph
          Single
          [("L1", 199000), ("SE6", -6000)]
          [("L4", 199000), ("L7", 0), ("L12", 0), ("L13", 0), ("L16", 1000), ("L18", 0)]

      -- RRTA adds $20,000 × 0.009 = $180 to line 12. Only Medicare
      -- wages reduce line 16 to $10,000. $10 excess adds $0.09 on line 18.
      it "excludes RRTA from the remaining self-employment threshold" $
        forM_ [(9990, 0), (10000, 0), (10010, 0.09)] $ \(se, tax) ->
          checkLines
            graph
            Single
            [("L1", 190000), ("L8", 220000), ("SE6", se)]
            [("L12", 180), ("L16", 10000), ("L18", tax)]
