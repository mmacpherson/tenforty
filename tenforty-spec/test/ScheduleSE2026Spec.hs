-- | Independent derivation by Codex, 2026-12-23, before reading the
-- implementation. IRS sources retrieved 2026-12-23:
--
-- * 2026 Schedule SE (created 4/27/26), p. 1, Part I lines 2-13
--   https://www.irs.gov/pub/irs-pdf/f1040sse.pdf#page=1
-- * 2026 Instructions for Schedule SE (Aug 5, 2026), p. 1, Who Must
--   File Schedule SE, and p. 2, joint returns (one schedule per earner)
--   https://www.irs.gov/pub/irs-pdf/i1040sse.pdf#page=1
--
-- Single, one Schedule C business, regular method, W-2 boxes 3 + 7
-- for the same person. All other income and adjustments on SE zero.
-- Keep full precision throughout, without a whole-dollar election.
-- Line 3 = 2. Line 4c = 4a = positive profit x .9235, else the loss
-- or zero. Stop below $400 (line 6 and downstream amounts taken as 0).
-- Otherwise line 6 = 4c. Line 9 = max(0, 184500 - wages). Line 10 =
-- .124 x min(6, 9). Line 11 = .029 x 6. Line 12 = 10 + 11. Line 13 = 12/2.
module ScheduleSE2026Spec (spec) where

import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import ReferenceEvaluator (evalGraphWithInputs, findNodeByName)
import TenForty (ComputationGraph (cgNodes, cgOutputs), FilingStatus (Single), compileForm)
import Test.Hspec
import USScheduleSE_2026 (usScheduleSE_2026)

spec :: Spec
spec = describe "2026 Schedule SE regular method" $ do
  let graph = either (error . show) compileForm usScheduleSE_2026
      check profit wages adjusted earnings ss medicare total deduction =
        it ("profit " ++ show profit ++ ", covered wages " ++ show wages) $ do
          let value = evalGraphWithInputs graph Single (Map.fromList [("L2", profit), ("L8a", wages)])
          forM_ [("L4a", adjusted), ("L6", earnings), ("L10", ss), ("L11", medicare), ("L12", total), ("L13", deduction)] $ \(line, expected) -> do
            -- Allow only binary64 representation and arithmetic error
            -- (inputs, rates, two products, addition and expected literal).
            let actual = value line
            unless (abs (actual - expected) <= 8 * 2 ** (-52) * abs expected) $
              expectationFailure (line ++ ": expected " ++ show expected ++ ", got " ++ show actual)

  it "exports earnings, tax and deduction under the printed line numbers" $
    map (findNodeByName (cgNodes graph)) ["L6", "L12", "L13"]
      `shouldMatchList` map Just (cgOutputs graph)

  describe "line 4c stop rule" $ do
    check (-100) 0 (-100) 0 0 0 0 0
    check 0 0 0 0 0 0 0 0
    check 433 0 399.8755 0 0 0 0 0
    -- Independent derivation by boundary_evidence (2026-12-23), same
    -- Schedule SE source. Lines 4a and 4c use the full product here.
    -- \$433.13 x .9235 = $399.995555, which stops before line 6.
    -- \$433.14 x .9235 = $400.004790. Multiple employers put wages
    -- over the base, leaving only .029 x $400.004790 and half of that.
    check 433.13 0 399.995555 0 0 0 0 0
    check 433.14 190000 400.00479 400.00479 0 11.60013891 11.60013891 5.800069455
    -- Binary64 evaluator boundary only. No whole-cent profit gives $400.
    check (400 / 0.9235) 0 400 400 49.6 11.6 61.2 30.6
    check 434 0 400.799 400.799 49.699076 11.623171 61.322247 30.6611235

  describe "Social Security wage base and uncapped Medicare" $ do
    -- \$20,000 x .9235 = $18,470. Wages of $166,030 leave exactly that much.
    check 20000 0 18470 18470 2290.28 535.63 2825.91 1412.955
    check 20000 166029 18470 18470 2290.28 535.63 2825.91 1412.955
    check 20000 166030 18470 18470 2290.28 535.63 2825.91 1412.955
    check 20000 166031 18470 18470 2290.156 535.63 2825.786 1412.893
    check 20000 184499 18470 18470 0.124 535.63 535.754 267.877
    check 20000 184500 18470 18470 0 535.63 535.63 267.815
    check 20000 184501 18470 18470 0 535.63 535.63 267.815
    -- \$200,000 x .9235 = $184,700, of which $184,500 x .124 = $22,878.
    check 200000 0 184700 184700 22878 5356.30 28234.30 14117.15
