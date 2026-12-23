{-# LANGUAGE OverloadedStrings #-}

module EicTableSpec (spec) where

import Control.Monad (forM_, void)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import ReferenceEvaluator (evalGraphNode)
import ScheduleEICCommon (EicColumn, tableEntry)
import TenForty
import Test.Hspec
import USScheduleEIC_2026 (eicColumns2026)

-- ReferenceEvaluator supplies its test amount to L1a. This probe takes the
-- worksheet lookup amount directly, without deciding who qualifies.
probe :: EicColumn -> Either FormError Form
probe column = form "eic_lookup" 2026 $ do
  amount <- keyInput "L1a" "amount" "EIC worksheet amount"
  void (keyOutput "credit" "credit" "Table credit" (tableEntry column amount))

spec :: Spec
spec = describe "Publication 1040 (2026), EIC Table, pp. 16-27" $
  it "matches both ends of every interval for all statuses and child columns" $ do
    csv <- T.lines <$> T.readFile "../tests/fixtures/eic_table/eic_table_2026.csv"
    let rows = map (map (read . T.unpack) . T.splitOn ",") (drop 1 csv) :: [[Int]]
        (c0, c1, c2, c3) = eicColumns2026
    take 1 csv `shouldBe` ["at_least,but_less_than,single_0,single_1,single_2,single_3,mfj_0,mfj_1,mfj_2,mfj_3"]
    length rows `shouldBe` 1413
    all ((== 10) . length) rows `shouldBe` True
    let starts = map (!! 0) rows
        ends = map (!! 1) rows
    starts ++ [70250] `shouldBe` 1 : ends
    and (zipWith (<) starts ends) `shouldBe` True
    forM_ (zip [0 ..] [c0, c1, c2, c3]) $ \(children, column) ->
      case probe column of
        Left err -> expectationFailure (show err)
        Right frm -> do
          let graph = compileForm frm
          forM_ [Single, MarriedJoint, MarriedSeparate, HeadOfHousehold, QualifyingWidow] $ \status -> do
            let credit amount = evalGraphNode graph status amount "credit"
                index = children + if status == MarriedJoint then 6 else 2
            credit 0.99 `shouldBe` 0
            credit 70250 `shouldBe` 0
            forM_ rows $ \row -> do
              let lo = fromIntegral (row !! 0)
                  hi = fromIntegral (row !! 1)
                  expected = fromIntegral (row !! index)
              forM_ [lo, hi - 0.01] $ \amount ->
                (status, children, amount, credit amount) `shouldBe` (status, children, amount, expected)
