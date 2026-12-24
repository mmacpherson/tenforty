module Main (main) where

import AllForms (allForms)
import Control.Monad (forM_, unless, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson qualified as Aeson
import Data.Aeson.Encode.Pretty qualified as AP
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import Options.Applicative
import System.Directory (createDirectoryIfMissing)
import System.Exit (die, exitFailure)
import System.FilePath (replaceExtension, (</>))
import System.IO (hPutStrLn, stderr)
import TenForty
import TenForty.Compile.Manifest (compileManifest)
import YearCatalog

data Options = Options
  { optForm :: Text,
    optOutput :: Maybe FilePath,
    optPretty :: Bool
  }

optionsParser :: Parser Options
optionsParser =
  Options
    <$> strArgument
      ( metavar "FORM"
          <> help "Released form name, all, released, development, or resolve_YEAR[_STATE...]"
      )
    <*> optional
      ( strOption
          ( long "output"
              <> short 'o'
              <> metavar "FILE"
              <> help "Output file (stdout if not specified)"
          )
      )
    <*> switch
      ( long "pretty"
          <> short 'p'
          <> help "Pretty-print JSON output"
      )

optionsInfo :: ParserInfo Options
optionsInfo =
  info
    (optionsParser <**> helper)
    ( fullDesc
        <> progDesc "Compile tax forms to JSON computation graphs"
        <> header "tenforty-compile - Tax form DSL compiler"
    )

main :: IO ()
main = do
  opts <- execParser optionsInfo
  let formName = T.toLower (optForm opts)

  case formName of
    "all" -> compileReleased opts False
    "released" -> compileReleased opts True
    "development" -> do
      let sets = filter ((== Development) . stage) catalog
      validated <- traverse checked sets
      mapM_ (uncurry (writeResolved [])) validated
    _ | Just selector <- T.stripPrefix "resolve_" formName -> case T.splitOn "_" selector of
      yr : states -> do
        entry <- either die pure (selectYear (T.unpack yr))
        let matches st (name, _) = (st <> "_") `T.isPrefixOf` T.pack name
        unless (null states || (stage entry == Released && all (\st -> T.length st == 2 && any (matches st) (entries entry)) states)) $
          die "Unknown or unsupported state selection"
        let wanted = if null states then entries entry else filter (\item -> any (`matches` item) ("us" : states)) (entries entry)
        checked entry {entries = wanted} >>= uncurry (writeResolved states)
      [] -> die "Missing year"
    _ -> case lookup (T.unpack formName ++ ".json") allForms of
      Just res -> compileAndOutput opts res
      Nothing -> die ("Unknown form: " ++ T.unpack formName)

checked :: YearSet -> IO (YearSet, [Form])
checked entry = do
  _ <- either die pure (selectYear (show (taxYear entry)))
  forms <- either die pure (validateYear entry)
  pure (entry, forms)

compileReleased :: Options -> Bool -> IO ()
compileReleased opts includeResolved = do
  sets <- either die pure releasedSets
  validated <- traverse checked sets
  forM_ allForms $ uncurry (compileToFile opts)
  when includeResolved $ do
    mapM_ (uncurry (writeResolved [])) validated
    createDirectoryIfMissing True "generated"
    let index = [(taxYear entry, map fst (entries entry)) | entry <- sets]
    BL.writeFile "generated/released.json" (AP.encodePretty index <> "\n")

writeResolved :: [Text] -> YearSet -> [Form] -> IO ()
writeResolved states entry forms = do
  let yr = taxYear entry
      dir = case stage entry of
        Released -> "dist"
        Development -> "development"
      stem = if null states then "us_tax_graph_" ++ show yr else "resolve_" ++ show yr ++ "_" ++ T.unpack (T.intercalate "_" states)
      path = dir </> (stem ++ ".json")
      graph = Aeson.encode (resolveForms (map compileForm forms)) <> "\n"
      digest = T.pack (concatMap hexByte (BS.unpack (SHA256.hashlazy graph)))
      hexByte byte = let hexadecimal = showHex byte "" in if byte < 16 then '0' : hexadecimal else hexadecimal
      manifest = compileManifest yr digest forms
      staged = case (stage entry, manifest) of
        (Development, Aeson.Object obj) -> Aeson.Object (KM.insert "stage" "development" obj)
        (Released, _) -> manifest
        _ -> error "Expected manifest object"
  createDirectoryIfMissing True dir
  BL.writeFile path graph
  BL.writeFile (replaceExtension path "manifest.json") (Aeson.encode staged <> "\n")
  putStrLn ("Wrote " ++ path)

compileAndOutput :: Options -> Either FormError Form -> IO ()
compileAndOutput opts formResult =
  case formResult of
    Left err -> do
      hPutStrLn stderr $ "Form validation error: " ++ show err
      exitFailure
    Right frm -> do
      let graph = compileForm frm
          json =
            if optPretty opts
              then AP.encodePretty graph
              else compileFormToJSON frm
      case optOutput opts of
        Nothing -> BL.putStr json >> putStrLn ""
        Just fp -> BL.writeFile fp (json <> BL8.pack "\n")

compileToFile :: Options -> FilePath -> Either FormError Form -> IO ()
compileToFile opts fp formResult =
  case formResult of
    Left err -> do
      hPutStrLn stderr $ "Form validation error for " ++ fp ++ ": " ++ show err
      exitFailure
    Right frm -> do
      let outPath = "dist/" ++ fp
          graph = compileForm frm
          json =
            if optPretty opts
              then AP.encodePretty graph
              else compileFormToJSON frm
      createDirectoryIfMissing True "dist"
      BL.writeFile outPath (json <> BL8.pack "\n")
      putStrLn $ "Compiled: " ++ outPath
