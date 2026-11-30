{-# LANGUAGE LambdaCase #-}

module OperationCorpusReference (checkCorpus) where

import Control.Monad (forM, unless)
import Data.Aeson (FromJSON (parseJSON), Value (..), eitherDecode, withArray, withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, (%))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Text.Read (readMaybe)

data Node = Node {nodeName :: Text, nodeOp :: Op} deriving (Show)

data Op
  = Input
  | Import
  | Literal Rational
  | Add Int Int
  | Sub Int Int
  | Mul Int Int
  | Div Int Int
  | Max Int Int
  | Min Int Int
  | Neg Int
  | Floor Int
  | Quantize Int Rational Rational Text
  | Bracket Text Int
  | Phase Rational (Map.Map Text Rational) Rational Int
  | Status (Map.Map Text Int)
  | Conditional Int Int Int
  | Unknown Text
  deriving (Show)

data Error = Error {stage :: Text, kind :: Text, errorNode :: Maybe Int, errorName :: Maybe Text} deriving (Eq, Show)

data Graph = Graph {nodes :: Map.Map Int Node, outputs :: [Int], tables :: Map.Map Text (Map.Map Text [(Rational, Rational)])} deriving (Show)

scalar :: Value -> Parser Rational
scalar = withObject "exact scalar" $ \o -> do
  unless (Set.fromList (KM.keys o) == Set.fromList ["n", "d"]) $ fail "scalar fields must be n and d"
  n <- o .: "n" >>= integer
  d <- o .: "d" >>= integer
  if d <= 0 then fail "nonpositive denominator" else pure (n % d)
  where
    integer t = maybe (fail "invalid integer") pure (readMaybe (T.unpack t))

instance FromJSON Node where
  parseJSON = withObject "node" $ \o -> Node <$> o .: "name" <*> (o .: "op" >>= parseOp)

parseOp :: Value -> Parser Op
parseOp = withObject "op" $ \o -> do
  typ <- o .: "type"
  let binary c = c <$> o .: "left" <*> o .: "right"
  case typ of
    "input" -> pure Input
    "import" -> pure Import
    "literal" -> Literal <$> (o .: "value" >>= scalar)
    "add" -> binary Add
    "sub" -> binary Sub
    "mul" -> binary Mul
    "div" -> binary Div
    "max" -> binary Max
    "min" -> binary Min
    "neg" -> Neg <$> o .: "arg"
    "floor" -> Floor <$> o .: "arg"
    "tax_table_quantize" -> Quantize <$> o .: "arg" <*> (o .: "step" >>= scalar) <*> (o .: "output_offset" >>= scalar) <*> o .: "mode"
    "bracket_tax" -> Bracket <$> o .: "table" <*> o .: "income"
    "phase_out" -> Phase <$> (o .: "base" >>= scalar) <*> (o .: "threshold" >>= statusScalars) <*> (o .: "rate" >>= scalar) <*> o .: "agi"
    "by_status" -> Status <$> o .: "values"
    "if_positive" -> Conditional <$> o .: "cond" <*> o .: "then" <*> o .: "otherwise"
    _ -> pure (Unknown typ)

statusScalars :: Value -> Parser (Map.Map Text Rational)
statusScalars = withObject "status scalars" $ \o -> Map.fromList <$> traverse (\(k, v) -> (,) (Key.toText k) <$> scalar v) (KM.toList o)

parseGraph :: Value -> Parser Graph
parseGraph = withObject "graph" $ \o -> do
  ns <- o .: "nodes" >>= withObject "nodes" (traverse parseJSON)
  parsedNodes <- forM (KM.toList ns) $ \(k, v) -> case readMaybe (T.unpack (Key.toText k)) of
    Nothing -> fail "invalid node id"
    Just i -> pure (i, v)
  rawTables <- o .:? "tables" .!= KM.empty
  ts <- forM (KM.toList rawTables) $ \(name, val) -> do
    brackets <- withObject "table" (.: "brackets") val
    byStatus <-
      withObject
        "brackets"
        ( \b -> forM (KM.toList b) $ \(k, v) -> do
            rows <- withArray "brackets" (traverse $ withObject "bracket" $ \r -> (,) <$> (r .: "threshold" >>= scalar) <*> (r .: "rate" >>= scalar)) v
            pure (Key.toText k, V.toList rows)
        )
        brackets
    pure (Key.toText name, Map.fromList byStatus)
  Graph (Map.fromList parsedNodes) <$> o .: "outputs" <*> pure (Map.fromList ts)

(.!=) :: Parser (Maybe a) -> a -> Parser a
p .!= d = fromMaybe d <$> p

validate :: Graph -> Either Error ()
validate g = mapM_ check (Map.toList (nodes g))
  where
    check (i, Node _ (Quantize _ step _ mode))
      | step <= 0 || denominator step /= 1 || mode `notElem` ["floor", "round"] = Left (Error "load" "invalid_quantizer" (Just i) Nothing)
    check (_, Node _ (Unknown name)) = Left (Error "load" "unknown_variant" Nothing (Just name))
    check _ = Right ()

type Cache = Map.Map Int Rational

eval :: Graph -> Text -> Map.Map Text Rational -> Set.Set Int -> Cache -> Int -> Either Error (Rational, Cache)
eval g status inputs active cache i
  | Just v <- Map.lookup i cache = Right (v, cache)
  | Set.member i active = Left (Error "eval" "cycle" Nothing Nothing)
  | otherwise = case Map.lookup i (nodes g) of
      Nothing -> Left (Error "eval" "node_not_found" (Just i) Nothing)
      Just (Node name op) -> do
        (v, c) <- run name op
        pure (v, Map.insert i v c)
  where
    visit = eval g status inputs (Set.insert i active)
    unary f a = do (x, c) <- visit cache a; pure (f x, c)
    binary f a b = do (x, c) <- visit cache a; (y, d) <- visit c b; pure (f x y, d)
    run name = \case
      Input -> pure (Map.findWithDefault 0 name inputs, cache)
      Import -> pure (Map.findWithDefault 0 name inputs, cache)
      Literal x -> pure (x, cache)
      Add a b -> binary (+) a b
      Sub a b -> binary (-) a b
      Mul a b -> binary (*) a b
      Div a b -> do
        (x, c) <- visit cache a
        (y, d) <- visit c b
        if y == 0 then Left (Error "eval" "division_by_zero" (Just i) Nothing) else pure (x / y, d)
      Max a b -> binary max a b
      Min a b -> binary min a b
      Neg a -> unary negate a
      Floor a -> unary (fromInteger . floor) a
      Quantize a step offset mode -> unary (\x -> step * fromInteger (floor (x / step + if mode == "round" then 1 % 2 else 0)) + offset) a
      Bracket table a -> do
        schedule <- maybe (Left (Error "eval" "table_not_found" Nothing (Just table))) Right (Map.lookup table (tables g) >>= Map.lookup status)
        unary (bracketTax schedule) a
      Phase base thresholds rate a -> case Map.lookup status thresholds of
        Nothing -> Left (Error "eval" "status_not_found" Nothing (Just status))
        Just threshold -> unary (\x -> max 0 (base - max 0 (x - threshold) * rate)) a
      Status variants -> maybe (Left (Error "eval" "status_not_found" Nothing (Just status))) (visit cache) (Map.lookup status variants)
      Conditional cond yes no -> do
        (x, c) <- visit cache cond
        visit c (if x > 0 then yes else no)
      Unknown typ -> Left (Error "load" "unknown_variant" Nothing (Just typ))

bracketTax :: [(Rational, Rational)] -> Rational -> Rational
bracketTax rows income = go 0 (max 0 income) rows
  where
    go _ _ [] = 0
    go lower x [(_, rate)] = max 0 (x - lower) * rate
    go lower x ((upper, rate) : rest) = min (max 0 (x - lower)) (upper - lower) * rate + go upper x rest

parseSets :: Value -> Parser (Either Error (Map.Map Text Rational))
parseSets = withArray "sets" $ \xs -> foldl step (pure (Right Map.empty)) (V.toList xs)
  where
    step acc value = do
      soFar <- acc
      withObject
        "set"
        ( \o -> do
            name <- o .: "name"
            nonfinite <- o .:? "nonfinite"
            case nonfinite :: Maybe Text of
              Just _ -> pure (Left (Error "set" "nonfinite_input" Nothing (Just name)))
              Nothing -> do
                x <- o .: "value" >>= scalar
                pure (Map.insert name x <$> soFar)
        )
        value

parseExpectedError :: Value -> Parser Error
parseExpectedError = withObject "expected error" $ \o -> Error <$> o .: "stage" <*> o .: "kind" <*> o .:? "node" <*> o .:? "name"

checkCase :: Value -> Parser [String]
checkCase = withObject "case" $ \o -> do
  ident <- o .: "id"
  g <- o .: "graph" >>= parseGraph
  status <- o .: "status"
  sets <- o .: "sets" >>= parseSets
  expected <- o .: "expected"
  withObject
    "expected"
    ( \e -> do
        expectedError <- traverse parseExpectedError =<< e .:? "error"
        value <- traverse (withObject "expected value" (\v -> v .: "value" >>= scalar)) =<< e .:? "value"
        uncached <- e .:? "uncached_after_value" .!= []
        let outcome = do
              validate g
              inputs <- sets
              output <- case outputs g of [i] -> Right i; _ -> Left (Error "load" "output_count" Nothing Nothing)
              eval g status inputs Set.empty Map.empty output
            problems = case (expectedError, value, outcome) of
              (Just want, Nothing, Left actual) | want == actual -> []
              (Nothing, Just want, Right (actual, cache)) ->
                ["value: expected " <> show want <> ", got " <> show actual | actual /= want]
                  <> ["unexpected cached node " <> show i | i <- uncached, Map.member i cache]
              _ -> ["expected " <> show (expectedError, value) <> ", got " <> show outcome]
        pure [T.unpack ident <> ": " <> problem | problem <- problems]
    )
    expected

parseCorpus :: Value -> Parser [String]
parseCorpus = withObject "corpus" $ \o -> do
  version <- o .: "schema_version" :: Parser Int
  unless (version == 2) $ fail "unsupported corpus version"
  supported <- o .: "supported_ops" :: Parser [Text]
  cases <- o .: "cases" :: Parser [Value]
  identities <- forM cases $ withObject "case" $ \c -> (,) <$> c .: "id" <*> c .: "focus"
  let ids = map fst identities :: [Text]
      focuses = Set.fromList (map snd identities :: [Text])
      implemented = Set.fromList ["input", "import", "literal", "add", "sub", "mul", "div", "max", "min", "neg", "floor", "tax_table_quantize", "bracket_tax", "phase_out", "by_status", "if_positive"]
  unless (length ids == Set.size (Set.fromList ids)) $ fail "duplicate case id"
  unless (Set.fromList supported == implemented && focuses == implemented `Set.union` Set.fromList ["abs", "clamp"]) $ fail "operation inventory mismatch"
  concat <$> traverse checkCase cases

checkCorpus :: FilePath -> IO [String]
checkCorpus path = do
  bytes <- BL.readFile path
  pure $ case eitherDecode bytes >>= parseEither parseCorpus of
    Left err -> [err]
    Right errors -> errors
