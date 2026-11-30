{-# LANGUAGE LambdaCase #-}

module OperationCorpusReference (checkCorpus, checkCorpusQueries, Graph (..), Node (..), Op (..), jet, rawJet) where

import Control.Monad (forM, unless)
import Data.Aeson (FromJSON (parseJSON), Value (..), eitherDecode, withArray, withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString.Lazy qualified as BL
import Data.List (elemIndex)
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
        queries <- e .:? "queries" .!= []
        queryKinds <- traverse (withObject "query" (\q -> (,) <$> q .: "query" <*> q .: "requires")) queries
        let permitted :: [(Text, Text)]
            permitted = if ident == ("planning-domain-error-probe" :: Text) then [("speculative_planning", "resolver_trace"), ("speculative_planning", "resource_budget")] else []
        unless (queryKinds == permitted) $ fail ("unhandled queries in " <> T.unpack ident)
        gradients <- e .:? "gradients" .!= []
        directions <- e .:? "directions" .!= []
        directionalProblems <- case (sets, outputs g) of
          (Right inputValues, [output]) -> do
            directional <- concat <$> traverse (checkDirection g status inputValues output) directions
            smooth <- concat <$> traverse (checkSmooth g status inputValues output) gradients
            pure (directional <> smooth)
          _ | null directions -> pure []
          _ -> fail "directions without valid inputs"
        pure [T.unpack ident <> ": " <> problem | problem <- problems <> directionalProblems]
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

type Jet = (Rational, Rational)

jetAdd :: Jet -> Jet -> Jet
jetAdd (x, dx) (y, dy) = (x + y, dx + dy)

jetNeg :: Jet -> Jet
jetNeg (x, dx) = (-x, -dx)

jetMul :: Jet -> Jet -> Jet
jetMul (x, dx) (y, dy) = (x * y, dx * y + x * dy)

jetFloor :: Jet -> Jet
jetFloor (x, dx) = (fromInteger (floor x - if denominator x == 1 && dx < 0 then 1 else 0), 0)

jet :: Graph -> Text -> Map.Map Text Rational -> Map.Map Int Rational -> Bool -> Set.Set Int -> Int -> Either Error Jet
jet g status inputs seeds planning active i
  | Set.member i active = Left (Error "directional" "cycle" Nothing Nothing)
  | otherwise = case Map.lookup i (nodes g) of
      Nothing -> Left (Error "directional" "node_not_found" (Just i) Nothing)
      Just (Node name op) -> run name op
  where
    visit = jet g status inputs seeds planning (Set.insert i active)
    unary f a = f <$> visit a
    binary f a b = f <$> visit a <*> visit b
    constant x = (x, 0)
    run name = \case
      Input -> pure (Map.findWithDefault 0 name inputs, Map.findWithDefault 0 i seeds)
      Import -> pure (Map.findWithDefault 0 name inputs, Map.findWithDefault 0 i seeds)
      Literal x -> pure (constant x)
      Add a b -> binary jetAdd a b
      Sub a b -> binary (\x y -> jetAdd x (jetNeg y)) a b
      Mul a b -> binary jetMul a b
      Div a b -> do
        (x, dx) <- visit a
        (y, dy) <- visit b
        if y == 0 then Left (Error "directional" "division_by_zero" (Just i) Nothing) else pure (x / y, (dx * y - x * dy) / (y * y))
      Max a b -> binary max a b
      Min a b -> binary min a b
      Neg a -> unary jetNeg a
      Floor a -> jetFloor <$> jet g status inputs seeds False (Set.insert i active) a
      Quantize a step offset mode -> do
        (_, dx) <- visit a
        trueMotion <- jet g status inputs seeds False (Set.insert i active) a
        let shifted = jetAdd (jetMul trueMotion (constant (1 / step))) (constant (if mode == "round" then 1 % 2 else 0))
            (band, _) = jetFloor shifted
        pure (step * band + offset, if planning then dx else 0)
      Bracket table a -> do
        schedule <- maybe (Left (Error "directional" "table_not_found" Nothing (Just table))) Right (Map.lookup table (tables g) >>= Map.lookup status)
        unary (bracketJet schedule) a
      Phase base thresholds rate a -> case Map.lookup status thresholds of
        Nothing -> Left (Error "directional" "status_not_found" Nothing (Just status))
        Just threshold -> unary (\x -> max (constant 0) (jetAdd (constant base) (jetNeg (jetMul (max (constant 0) (jetAdd x (constant (-threshold)))) (constant rate))))) a
      Status variants -> maybe (Left (Error "directional" "status_not_found" Nothing (Just status))) visit (Map.lookup status variants)
      Conditional cond yes no -> do
        c <- jet g status inputs seeds False (Set.insert i active) cond
        if c > constant 0
          then visit yes
          else do
            legal <- visit no
            probe <- visit cond
            if planning && fst c == 0 && snd c == 0 && snd probe > 0
              then case visit yes of
                Right candidate | fst candidate == fst legal -> pure candidate
                Right _ -> pure legal
                Left err | kind err `elem` ["division_by_zero", "table_not_found"] -> pure legal
                Left err -> Left err
              else pure legal
      Unknown typ -> Left (Error "load" "unknown_variant" Nothing (Just typ))

bracketJet :: [(Rational, Rational)] -> Jet -> Jet
bracketJet rows income = go 0 (max (0, 0) income) rows
  where
    go _ _ [] = (0, 0)
    go lower x [(_, rate)] = jetMul (max (0, 0) (jetAdd x (-lower, 0))) (rate, 0)
    go lower x ((upper, rate) : rest) = jetAdd (jetMul (min (upper - lower, 0) (max (0, 0) (jetAdd x (-lower, 0)))) (rate, 0)) (go upper x rest)

parseSeed :: Value -> Parser (Int, Rational)
parseSeed = withObject "seed" $ \o -> (,) <$> o .: "input" <*> (o .: "delta" >>= scalar)

parseJetExpectation :: Value -> Parser (Either Error (Maybe Jet))
parseJetExpectation = withObject "jet" $ \o -> do
  deferred <- o .:? "deferred" :: Parser (Maybe Text)
  err <- o .:? "error"
  case (deferred, err) of
    (Just reason, Nothing)
      | reason `elem` ["public_jump_derivative_unsettled", "inactive_domain_error"] -> pure (Right Nothing)
      | otherwise -> fail ("unknown directional deferral: " <> T.unpack reason)
    (Nothing, Just value) -> Left <$> parseExpectedError value
    (Nothing, Nothing) -> do
      limit <- o .: "limit" >>= withObject "limit" (\v -> v .: "value" >>= scalar)
      tangent <- o .: "tangent" >>= withObject "tangent" (\v -> v .: "value" >>= scalar)
      pure (Right (Just (limit, tangent)))
    _ -> fail "ambiguous jet expectation"

checkDirection :: Graph -> Text -> Map.Map Text Rational -> Int -> Value -> Parser [String]
checkDirection g status inputs output = withObject "direction" $ \o -> do
  seeds <- Map.fromListWith (+) <$> (o .: "seeds" >>= traverse parseSeed)
  expectedTrue <- o .: "true" >>= parseJetExpectation
  expectedPlanning <- o .: "planning" >>= parseJetExpectation
  classification <- o .: "classification"
  let compareJet mode expected = case expected of
        Right Nothing -> []
        Left want -> [mode <> ": expected " <> show want <> ", got " <> show actual | actual /= Left want]
          where
            actual = jet g status inputs seeds (mode == "planning") Set.empty output
        Right (Just want) -> [mode <> ": expected " <> show want <> ", got " <> show actual | actual /= Right want]
          where
            actual = jet g status inputs seeds (mode == "planning") Set.empty output
  let actualClassification = classify g status inputs output
      classificationErrors = ["classification: expected " <> show classification <> ", got " <> show actualClassification | actualClassification /= Right classification]
  pure (compareJet "true" expectedTrue <> compareJet "planning" expectedPlanning <> classificationErrors)

checkSmooth :: Graph -> Text -> Map.Map Text Rational -> Int -> Value -> Parser [String]
checkSmooth g status inputs output = withObject "gradient" $ \o -> do
  group <- o .: "inputs"
  expected <- o .:? "smooth_true"
  planning <- o .: "planning"
  let seeds = Map.fromListWith (+) [(i, 1) | i <- group]
      compareTangent mode want =
        let actual = snd <$> jet g status inputs seeds (mode == "planning") Set.empty output
         in [mode <> ": expected " <> show want <> ", got " <> show actual | actual /= Right want]
  smoothErrors <- case expected of
    Nothing -> pure []
    Just value -> do
      want <- withObject "smooth true" (\v -> v .: "value" >>= scalar) value
      bound <- maybe (pure 0) scalar =<< o .:? "fd_truncation_bound"
      let h = 1 % 1024
          move sign =
            foldl
              ( \acc (i, delta) -> do
                  moved <- acc
                  Node name _ <- maybe (Left (Error "eval" "node_not_found" (Just i) Nothing)) Right (Map.lookup i (nodes g))
                  pure (Map.insertWith (+) name (sign * h * delta) moved)
              )
              (Right inputs)
              (Map.toList seeds)
          sample sign = do
            shifted <- move sign
            fst <$> eval g status shifted Set.empty Map.empty output
          difference = (\plus minus -> (plus - minus) / (2 * h)) <$> sample 1 <*> sample (-1)
          fdErrors = case difference of
            Left err -> ["finite difference: " <> show err]
            Right actual -> ["finite difference: expected " <> show want <> ", got " <> show actual | abs (actual - want) > bound]
      pure (compareTangent "true" want <> fdErrors)
  planningWant <- withObject "planning" (\v -> v .: "value" >>= scalar) planning
  reverseWant <- o .: "reverse" >>= withObject "reverse" (\v -> v .: "value" >>= scalar)
  let reverseActual = snd <$> rawJet g status inputs seeds Set.empty output
      reverseErrors = ["reverse: expected " <> show reverseWant <> ", got " <> show reverseActual | reverseActual /= Right reverseWant]
  pure (smoothErrors <> compareTangent "planning" planningWant <> reverseErrors)

classify :: Graph -> Text -> Map.Map Text Rational -> Int -> Either Error Text
classify g status inputs output = case Map.lookup output (nodes g) of
  Nothing -> Left (Error "directional" "node_not_found" (Just output) Nothing)
  Just (Node _ op) -> case op of
    Max a b -> tie a b
    Min a b -> tie a b
    Floor a -> do
      x <- value a
      pure (if denominator x == 1 then "jump" else "smooth")
    Quantize a step _ mode -> do
      x <- value a
      let coordinate = x / step + if mode == "round" then 1 % 2 else 0
      pure (if denominator coordinate == 1 then "jump" else "smooth")
    Bracket table a -> do
      x <- value a
      schedule <- maybe (Left (Error "directional" "table_not_found" Nothing (Just table))) Right (Map.lookup table (tables g) >>= Map.lookup status)
      pure (if x == 0 || x `elem` map fst schedule then "continuous_tie" else "smooth")
    Phase base thresholds rate a -> do
      x <- value a
      threshold <- maybe (Left (Error "directional" "status_not_found" Nothing (Just status))) Right (Map.lookup status thresholds)
      pure (if x == threshold || (rate /= 0 && x == threshold + base / rate) then "continuous_tie" else "smooth")
    Conditional c a b -> do
      x <- value c
      if x /= 0
        then pure "smooth"
        else case (value a, value b) of
          (Right y, Right z) -> pure (if y == z then "continuous_tie" else "jump")
          _ -> pure "deferred"
    _ -> pure "smooth"
  where
    value i = fst <$> eval g status inputs Set.empty Map.empty i
    tie a b = do
      x <- value a
      y <- value b
      pure (if x == y then "continuous_tie" else "smooth")

rawJet :: Graph -> Text -> Map.Map Text Rational -> Map.Map Int Rational -> Set.Set Int -> Int -> Either Error Jet
rawJet g status inputs seeds active i
  | Set.member i active = Left (Error "directional" "cycle" Nothing Nothing)
  | otherwise = case Map.lookup i (nodes g) of
      Nothing -> Left (Error "directional" "node_not_found" (Just i) Nothing)
      Just (Node name op) -> run name op
  where
    visit = rawJet g status inputs seeds (Set.insert i active)
    unary f a = f <$> visit a
    binary f a b = f <$> visit a <*> visit b
    constant x = (x, 0)
    run name = \case
      Input -> pure (Map.findWithDefault 0 name inputs, Map.findWithDefault 0 i seeds)
      Import -> pure (Map.findWithDefault 0 name inputs, Map.findWithDefault 0 i seeds)
      Literal x -> pure (constant x)
      Add a b -> binary jetAdd a b
      Sub a b -> binary (\x y -> jetAdd x (jetNeg y)) a b
      Mul a b -> binary jetMul a b
      Div a b -> do
        (x, dx) <- visit a
        (y, dy) <- visit b
        if y == 0 then Left (Error "directional" "division_by_zero" (Just i) Nothing) else pure (x / y, (dx * y - x * dy) / (y * y))
      Max a b -> binary (\x y -> if fst x >= fst y then x else y) a b
      Min a b -> binary (\x y -> if fst x <= fst y then x else y) a b
      Neg a -> unary jetNeg a
      Floor a -> unary (\(x, _) -> (fromInteger (floor x), 0)) a
      Quantize a step offset mode -> do
        (x, dx) <- visit a
        let band = floor (x / step + if mode == "round" then 1 % 2 else 0)
        pure (step * fromInteger band + offset, dx)
      Bracket table a -> do
        schedule <- maybe (Left (Error "directional" "table_not_found" Nothing (Just table))) Right (Map.lookup table (tables g) >>= Map.lookup status)
        unary (bracketRaw schedule) a
      Phase base thresholds rate a -> case Map.lookup status thresholds of
        Nothing -> Left (Error "directional" "status_not_found" Nothing (Just status))
        Just threshold -> unary (\(x, dx) -> (max 0 (base - max 0 (x - threshold) * rate), if x > threshold && base - (x - threshold) * rate > 0 then -(rate * dx) else 0)) a
      Status variants -> maybe (Left (Error "directional" "status_not_found" Nothing (Just status))) visit (Map.lookup status variants)
      Conditional cond yes no -> do
        (c, _) <- visit cond
        visit (if c > 0 then yes else no)
      Unknown typ -> Left (Error "load" "unknown_variant" Nothing (Just typ))

bracketRaw :: [(Rational, Rational)] -> Jet -> Jet
bracketRaw schedule (income, dx) = (bracketTax schedule income, slope schedule income * dx)
  where
    slope _ x | x <= 0 = 0
    slope [] _ = 0
    slope [(_, rate)] _ = rate
    slope ((upper, rate) : rest) x = if x <= upper then rate else slope rest x

-- This resolver is deliberately scoped to the corpus probe query. Every request,
-- including cache hits and failed speculative work, consumes budget and is traced.
data ProbeState = ProbeState {remaining :: Maybe Int, requests :: [Int], probeCache :: Cache} deriving (Show)

resolveProbe :: Graph -> Text -> Map.Map Text Rational -> Set.Set Int -> Int -> ProbeState -> (Either Error Rational, ProbeState)
resolveProbe g status inputs active i state
  | Just 0 <- remaining state = (Left (Error "directional" "resource_limit" Nothing Nothing), state)
  | otherwise =
      let next = state {remaining = subtract 1 <$> remaining state, requests = requests state <> [i]}
       in case Map.lookup i (probeCache next) of
            Just x -> (Right x, next)
            Nothing
              | Set.member i active -> (Left (Error "directional" "cycle" Nothing Nothing), next)
              | otherwise -> case Map.lookup i (nodes g) of
                  Nothing -> (Left (Error "directional" "node_not_found" (Just i) Nothing), next)
                  Just (Node name op) -> save next name op
  where
    visit = resolveProbe g status inputs (Set.insert i active)
    save current name op =
      let (result, after) = run current name op
       in (result, case result of Right x -> after {probeCache = Map.insert i x (probeCache after)}; Left _ -> after)
    run current name = \case
      Input -> (Right (Map.findWithDefault 0 name inputs), current)
      Import -> (Right (Map.findWithDefault 0 name inputs), current)
      Literal x -> (Right x, current)
      Quantize a step offset mode ->
        let (x, after) = visit a current
         in (fmap (\v -> step * fromInteger (floor (v / step + if mode == "round" then 1 % 2 else 0)) + offset) x, after)
      Bracket table a -> case Map.lookup table (tables g) >>= Map.lookup status of
        Nothing -> (Left (Error "directional" "table_not_found" Nothing (Just table)), current)
        Just schedule -> let (x, after) = visit a current in (bracketTax schedule <$> x, after)
      _ -> (Left (Error "directional" "unsupported_probe_operation" (Just i) Nothing), current)

runProbe :: Graph -> Text -> Map.Map Text Rational -> Map.Map Int Rational -> Int -> Maybe Int -> (Either Error (Text, Maybe Text), ProbeState)
runProbe g status inputs seeds output budget =
  let initial = ProbeState budget [] Map.empty
   in case Map.lookup output (nodes g) of
        Just (Node _ (Conditional cond yes no)) ->
          let (condition, s1) = resolveProbe g status inputs Set.empty cond initial
           in case condition of
                Left err -> (Left err, s1)
                Right x
                  | x /= 0 -> (Left (Error "directional" "unexpected_probe_condition" (Just cond) Nothing), s1)
                  | otherwise ->
                      let (legal, s2) = resolveProbe g status inputs Set.empty no s1
                       in case legal of
                            Left err -> (Left err, s2)
                            Right ordinary -> case jet g status inputs seeds True Set.empty cond of
                              Left err -> (Left err, s2)
                              Right (_, movement)
                                | movement <= 0 -> (Left (Error "directional" "probe_not_triggered" (Just cond) Nothing), s2)
                                | otherwise ->
                                    let (candidate, s3) = resolveProbe g status inputs Set.empty yes s2
                                     in case candidate of
                                          Left err | kind err `elem` ["division_by_zero", "table_not_found"] -> (Right ("reject_domain_error", Just (kind err)), s3)
                                          Left err -> (Left err, s3)
                                          Right v -> (Right (if v == ordinary then "adopt" else "reject_unequal", Nothing), s3)
        _ -> (Left (Error "directional" "unsupported_probe_root" (Just output) Nothing), initial)

checkCorpusQueries :: FilePath -> IO [String]
checkCorpusQueries path = do
  bytes <- BL.readFile path
  pure $ case eitherDecode bytes >>= parseEither (withObject "corpus" (\o -> (o .: "cases" :: Parser [Value]) >>= fmap concat . traverse checkCaseQueries)) of
    Left err -> [err]
    Right errors -> errors

checkCaseQueries :: Value -> Parser [String]
checkCaseQueries = withObject "case" $ \o -> do
  ident <- o .: "id"
  g <- o .: "graph" >>= parseGraph
  status <- o .: "status"
  sets <- o .: "sets" >>= parseSets
  expected <- o .: "expected"
  withObject
    "expected"
    ( \e -> do
        queries <- e .:? "queries" .!= []
        if null queries
          then pure []
          else do
            inputValues <- either (fail . show) pure sets
            output <- case outputs g of [i] -> pure i; _ -> fail "probe needs one output"
            groups <- e .: "gradients"
            group <- case groups of [v] -> withObject "gradient" (.: "inputs") v; _ -> fail "probe needs one gradient"
            let seeds = Map.fromListWith (+) [(i, 1) | i <- group]
            concat <$> traverse (checkQuery ident g status inputValues seeds output) queries
    )
    expected

checkQuery :: Text -> Graph -> Text -> Map.Map Text Rational -> Map.Map Int Rational -> Int -> Value -> Parser [String]
checkQuery ident g status inputs seeds output = withObject "query" $ \q -> do
  query <- q .: "query" :: Parser Text
  requirement <- q .: "requires" :: Parser Text
  budget <- q .:? "budget"
  (expectedOutcome, expectedKind) <- q .: "expected" >>= withObject "query expectation" (\e -> (,) <$> e .: "outcome" <*> e .: "error_kind")
  unless (query == "speculative_planning" && requirement `elem` ["resolver_trace", "resource_budget"]) $ fail "unsupported corpus query"
  let (actual, state) = runProbe g status inputs seeds output budget
      candidate = case Map.lookup output (nodes g) of Just (Node _ (Conditional _ yes _)) -> Just yes; _ -> Nothing
      (_, fullTrace) = runProbe g status inputs seeds output Nothing
      probeBudgetResult = do
        node <- candidate
        prefix <- elemIndex node (requests fullTrace)
        pure (fst (runProbe g status inputs seeds output (Just prefix)))
      problem = case (expectedOutcome :: Text, actual) of
        ("reject_domain_error", Right (actualOutcome, observedKind)) ->
          ["domain rejection or candidate request mismatch" | actualOutcome /= "reject_domain_error" || observedKind /= Just expectedKind || maybe True (`notElem` requests state) candidate]
        ("propagate_error", Left err) ->
          ["wrong propagated error: " <> show err | kind err /= expectedKind]
            <> ["resource error was swallowed during speculative work: " <> show probeBudgetResult | fmap (either kind (const "no error")) probeBudgetResult /= Just "resource_limit"]
        _ -> ["unexpected probe outcome: " <> show actual]
  pure [T.unpack ident <> ": " <> p | p <- problem]
