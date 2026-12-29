{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module ReferenceEvaluator
  ( evalGraph,
    evalGraphDetailed,
    evalGraphNode,
    evalGraphWithInputs,
    evalExactNode,
    findNodeByName,
  )
where

import Data.Graph (SCC (..), stronglyConnComp)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Numeric (floatToDigits)
import TenForty.Compile.JSON
import TenForty.Expr (TaxTableQuantizeMode (..))
import TenForty.Types (FilingStatus (..))

evalGraph :: ComputationGraph -> FilingStatus -> Double -> Double
evalGraph graph status wages =
  let (_, _, tax) = evalGraphDetailed graph status wages
   in tax

evalGraphNode :: ComputationGraph -> FilingStatus -> Double -> String -> Double
evalGraphNode graph status wages targetLine =
  let evaluated = evaluateGraph graph status wages
      nodeMap = cgNodes graph
   in fromMaybe 0 $ findNodeByName nodeMap targetLine >>= flip Map.lookup evaluated

evalGraphWithInputs ::
  ComputationGraph ->
  FilingStatus ->
  Map.Map T.Text Double ->
  String ->
  Double
evalGraphWithInputs graph status inputValues targetLine =
  let evaluated = evaluateGraphInputs graph status inputValues
      nodeMap = cgNodes graph
   in fromMaybe 0 $ findNodeByName nodeMap targetLine >>= flip Map.lookup evaluated

evaluateGraph :: ComputationGraph -> FilingStatus -> Double -> Map.Map Int Double
evaluateGraph graph status wages =
  evaluateGraphInputs graph status (Map.singleton "L1a" wages)

-- Local forms are emitted in evaluation order. Resolution preserves form
-- order, so a 1040 -> 6251 -> Schedule 2 -> 1040 chain needs node-level
-- ordering. Only change the traversal, never the graph or its node IDs.
evaluationOrder :: ComputationGraph -> [(Int, Node)]
evaluationOrder graph
  | gmFormId (cgMeta graph) /= "resolved" = Map.toAscList nodes
  | otherwise = map unwrap (stronglyConnComp vertices)
  where
    nodes = cgNodes graph
    vertices = [(pair, i, dependencies (nodeOp n)) | pair@(i, n) <- Map.toList nodes]
    unwrap (AcyclicSCC pair) = pair
    unwrap (CyclicSCC cycleNodes) = error ("Cyclic resolved graph: " ++ show (map fst cycleNodes))
    dependencies = \case
      OpInput -> []
      OpFact {} -> []
      OpPresent i -> [i]
      OpUnimplemented {} -> []
      OpImport {} -> error "Unresolved import in resolved graph"
      OpLiteral {} -> []
      OpAdd a b -> [a, b]
      OpSub a b -> [a, b]
      OpMul a b -> [a, b]
      OpDiv a b -> [a, b]
      OpNeg a -> [a]
      OpMax a b -> [a, b]
      OpMin a b -> [a, b]
      OpFloor a -> [a]
      OpTaxTableQuantize _ _ _ a -> [a]
      OpIfPositive c a b -> [c, a, b]
      OpBracketTax _ a -> [a]
      OpPhaseOut _ _ _ a -> [a]
      OpByStatus (StatusNodeIds a b c d e) -> [a, b, c, d, e]

-- Admission guards compare with zero exactly. Interpret the fixture's
-- shortest decimal digits as a rational, as in the native value evaluator.
evalExactNode :: ComputationGraph -> FilingStatus -> Map.Map T.Text Double -> Int -> Rational
evalExactNode graph status values node =
  evaluateGraphInputs graph status (fmap decimal values) Map.! node
  where
    decimal x =
      let (digits, exponent10) = floatToDigits 10 (abs x)
          mantissa = foldl' (\n digit -> n * 10 + fromIntegral digit) 0 digits
       in (if x < 0 then negate mantissa else mantissa) * 10 ^^ (exponent10 - length digits)

evaluateGraphInputs ::
  forall a.
  (RealFrac a) =>
  ComputationGraph ->
  FilingStatus ->
  Map.Map T.Text a ->
  Map.Map Int a
evaluateGraphInputs graph status inputValues =
  let nodeMap = cgNodes graph
      tables = cgTables graph

      evaluated :: Map.Map Int a
      evaluated = foldl' evalAndInsert Map.empty (evaluationOrder graph)

      evalAndInsert :: Map.Map Int a -> (Int, Node) -> Map.Map Int a
      evalAndInsert acc (nid, n) =
        let !v = evalOp acc nid (nodeOp n)
         in Map.insert nid v acc

      lookupInput :: T.Text -> a
      lookupInput nm =
        case Map.lookup nm inputValues of
          Just v -> v
          Nothing ->
            case [v | (k, v) <- Map.toList inputValues, (k <> "_") `T.isPrefixOf` nm] of
              (v : _) -> v
              [] -> 0

      evalOp :: Map.Map Int a -> Int -> Op -> a
      evalOp acc nid = \case
        OpInput -> maybe 0 lookupInput (nodeName (nodeMap Map.! nid))
        OpFact {} -> error "Reference evaluator expects a legacy federal graph"
        OpPresent {} -> error "Reference evaluator expects a legacy federal graph"
        OpUnimplemented {} -> 0
        OpImport {} -> 0 -- Imports from other forms treated as 0 in tests
        OpLiteral v -> fromRational v
        OpAdd l r -> lkp l + lkp r
        OpSub l r -> lkp l - lkp r
        OpMul l r -> lkp l * lkp r
        OpDiv l r -> let rv = lkp r in if rv == 0 then 0 else lkp l / rv
        OpNeg a -> negate (lkp a)
        OpMax l r -> max (lkp l) (lkp r)
        OpMin l r -> min (lkp l) (lkp r)
        OpFloor a -> fromIntegral (floor (lkp a) :: Int)
        OpTaxTableQuantize mode exactStep exactOffset a ->
          let step = fromRational exactStep
              scaled = lkp a / step
              shifted = case mode of TableFloor -> scaled; TableRound -> scaled + 0.5
           in step * fromIntegral (floor shifted :: Integer) + fromRational exactOffset
        OpIfPositive c t e -> if lkp c > 0 then lkp t else lkp e
        OpBracketTax tblId incomeNode ->
          evalBracketTaxFromTable tables tblId status (lkp incomeNode)
        OpPhaseOut base threshold phaseRate agiNode ->
          let agiVal = lkp agiNode
              thresholdVal = getStatusValue status threshold
              excess = max 0 (agiVal - thresholdVal)
              reduction = excess * fromRational phaseRate
           in max 0 (fromRational base - reduction)
        OpByStatus sn -> lkp (getStatusNodeId status sn)
        where
          lkp i = acc Map.! i

      evalBracketTaxFromTable :: Map.Map T.Text BracketTable -> T.Text -> FilingStatus -> a -> a
      evalBracketTaxFromTable tbls tid fs inc =
        case Map.lookup tid tbls of
          Nothing -> 0
          Just bt ->
            let brackets = getStatusBrackets fs (btBrackets bt)
             in computeBracketTax brackets inc

      getStatusBrackets :: FilingStatus -> StatusBrackets -> [Bracket]
      getStatusBrackets fs sb = case fs of
        Single -> sbSingle sb
        MarriedJoint -> sbMarriedJoint sb
        MarriedSeparate -> sbMarriedSeparate sb
        HeadOfHousehold -> sbHeadOfHousehold sb
        QualifyingWidow -> sbQualifyingWidow sb

      computeBracketTax :: [Bracket] -> a -> a
      computeBracketTax brackets inc = go 0 0 brackets
        where
          go !acc _ [] = acc
          go !acc prevThresh (b : bs) =
            let thresh = maybe inc fromRational (brThreshold b)
                bracketRate = fromRational (brRate b)
                taxableInBracket = min inc thresh - prevThresh
             in if inc <= prevThresh
                  then acc
                  else go (acc + max 0 taxableInBracket * bracketRate) thresh bs

      getStatusValue :: FilingStatus -> StatusValues -> a
      getStatusValue fs sv = fromRational $ case fs of
        Single -> svSingle sv
        MarriedJoint -> svMarriedJoint sv
        MarriedSeparate -> svMarriedSeparate sv
        HeadOfHousehold -> svHeadOfHousehold sv
        QualifyingWidow -> svQualifyingWidow sv

      getStatusNodeId :: FilingStatus -> StatusNodeIds -> Int
      getStatusNodeId fs sn = case fs of
        Single -> snSingle sn
        MarriedJoint -> snMarriedJoint sn
        MarriedSeparate -> snMarriedSeparate sn
        HeadOfHousehold -> snHeadOfHousehold sn
        QualifyingWidow -> snQualifyingWidow sn
   in evaluated

evalGraphDetailed :: ComputationGraph -> FilingStatus -> Double -> (Double, Double, Double)
evalGraphDetailed graph status wages =
  let evaluated = evaluateGraph graph status wages
      nodeMap = cgNodes graph
      agi = fromMaybe 0 $ findNodeByName nodeMap "L11" >>= flip Map.lookup evaluated
      taxableIncome = fromMaybe 0 $ findNodeByName nodeMap "L15" >>= flip Map.lookup evaluated
      tax = fromMaybe 0 $ findNodeByName nodeMap "L16" >>= flip Map.lookup evaluated
   in (agi, taxableIncome, tax)

findNodeByName :: Map.Map Int Node -> String -> Maybe Int
findNodeByName nodeMap name =
  let target = T.pack name
      matches nm = nm == target || (target <> "_") `T.isPrefixOf` nm
   in case [ nodeId n
           | n <- Map.elems nodeMap,
             Just nm <- [nodeName n],
             matches nm
           ] of
        (nid : _) -> Just nid
        [] -> Nothing
