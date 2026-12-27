{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, try)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Version (showVersion)
import Paths_utsuroi (version)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hPutStrLn, hSetBinaryMode, stderr, stdin, stdout, withBinaryFile)
import System.IO.Error (ioeGetErrorString)
import Utsuroi (Key (..), Score)
import Utsuroi.Clearance (RunnerPath, SweepOptions, Timing, defaultSweepOptions)
import Utsuroi.Command
import Utsuroi.Json
import Utsuroi.Mcp (runMcp)
import Utsuroi.Retiming (RetimingRequest)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> putStr usage
    ["--help"] -> putStr usage
    ["help"] -> putStr usage
    ["--version"] -> putStrLn ("utsuroi " <> showVersion version)
    ["mcp"] -> runMcp (showVersion version)
    _ -> do
      command <- readCommand args
      case command >>= execute LocalCommand of
        Left err -> hPutStrLn stderr ("utsuroi: " <> err) >> exitFailure
        Right result -> do
          hSetBinaryMode stdout True
          BB.hPutBuilder stdout (jsonBuilder result <> BB.char7 '\n')

usage :: String
usage = unlines
  [ "Usage: utsuroi COMMAND"
  , "  preset FORM                           helix, bloom, torus or orbit"
  , "  validate SCORE                        check and expand score defaults"
  , "  sample SCORE BEAT [STRAND BEAD]       sample one frame or one bead"
  , "  delay-strand SCORE STRAND BEATS       set a strand's delay"
  , "  delay-bead SCORE STRAND BEAD BEATS    set a bead's additional delay"
  , "  trail SCORE STRAND BEAD FROM TO N     sample one bead along a beat interval"
  , "  events PHENOMENON [FROM TO]           scale-wake or seed-lanterns"
  , "  sweep SCORE RUNNER [OPTIONS]          bound clearance along a moving path"
  , "  search SCORE SEARCH                   compare supplied timing choices"
  , "  retime SCORE RETIME                   adjust allowed strands for several paths"
  , "  windows SCORE RUNNER FROM TO DEPTH [OPTIONS]"
  , "                                        find certified global phase bands"
  , "  mcp                                   run the stdio tool endpoint"
  , "  --version                             print the installed version"
  , ""
  , "SCORE, RUNNER, SEARCH and OPTIONS are UTF-8 JSON files. Use - for stdin once."
  , "Time is in beats. Positions and radii are in metres. Indices are zero-based."
  ]

readCommand :: [String] -> IO (Either String Command)
readCommand ["preset", name] = pure (Right (Preset (T.pack name)))
readCommand ["validate", source] = scoreCommand source (Right Validate)
readCommand ["sample", source, time] = scoreCommand source $ do
  beat <- commandDouble "beat" time
  pure (\score -> Sample score beat Nothing)
readCommand ["sample", source, time, strand, bead] = scoreCommand source $ do
  beat <- commandDouble "beat" time
  selected <- commandKey strand bead
  pure (\score -> Sample score beat (Just selected))
readCommand ["delay-strand", source, strand, delay] = scoreCommand source $ do
  index <- commandInt "strand" strand
  dt <- commandDouble "delay" delay
  pure (\score -> SetStrandDelay score index dt)
readCommand ["delay-bead", source, strand, bead, delay] = scoreCommand source $ do
  selected <- commandKey strand bead
  dt <- commandDouble "delay" delay
  pure (\score -> SetBeadDelay score selected dt)
readCommand ["trail", source, strand, bead, from, to, points] = scoreCommand source $ do
  selected <- commandKey strand bead
  start <- commandDouble "from" from
  end <- commandDouble "to" to
  count <- commandInt "points" points
  pure (\score -> Trail score selected start end count)
readCommand ["events", name] = pure (Right (Events (T.pack name) Nothing))
readCommand ["events", name, from, to] = pure $
  Events (T.pack name) . Just <$> ((,) <$> commandDouble "from" from <*> commandDouble "to" to)
readCommand ["sweep", source, runner] = loadTrajectory source runner Nothing Sweep
readCommand ["sweep", source, runner, options] = loadTrajectory source runner (Just options) Sweep
readCommand ["search", source, searchFile] = singleStdin [source, searchFile] $
  withScore source $ \score -> withInput searchFile searchSpec $ \(path, options, candidates) ->
    pure (Right (Search score path options candidates))
readCommand ["retime", source, retimingFile] = singleStdin [source, retimingFile] $
  withScore source $ \score -> withInput retimingFile retimingSpec $ \(options, request) ->
    pure (Right (Retime score options request))
readCommand ["windows", source, runner, from, to, depth] = loadWindows source runner from to depth Nothing
readCommand ["windows", source, runner, from, to, depth, options] = loadWindows source runner from to depth (Just options)
readCommand _ = pure (Left "unknown command or wrong number of arguments; use utsuroi --help")

searchSpec :: Json -> Either String (RunnerPath, SweepOptions, [Timing])
searchSpec input = do
  fields <- closedObject "search" ["runner", "options", "candidates"] input
  searchFromJson "search" fields

retimingSpec :: Json -> Either String (SweepOptions, RetimingRequest)
retimingSpec input = do
  fields <- closedObject "retime" ["paths", "edits", "protected", "options"] input
  retimingFromJson "retime" fields

commandKey :: String -> String -> Either String Key
commandKey strand bead = Key <$> commandInt "strand" strand <*> commandInt "bead" bead

commandDouble :: String -> String -> Either String Double
commandDouble label = commandScalar label asDouble

commandInt :: String -> String -> Either String Int
commandInt label = commandScalar label asInt

commandScalar :: String -> (String -> Json -> Either String a) -> String -> Either String a
commandScalar label decode value = do
  input <- first (\err -> label <> ": " <> describeJsonError err) (decodeJson (TE.encodeUtf8 (T.pack value)))
  decode label input

loadWindows :: FilePath -> FilePath -> String -> String -> String -> Maybe FilePath -> IO (Either String Command)
loadWindows source runner from to depth options = case interval of
  Left err -> pure (Left err)
  Right (lo, hi, divisions) -> loadTrajectory source runner options $ \score path opts ->
    Windows score path opts lo hi divisions
 where
  interval = (,,) <$> commandDouble "from" from <*> commandDouble "to" to <*> commandInt "depth" depth

loadTrajectory :: FilePath -> FilePath -> Maybe FilePath -> (Score -> RunnerPath -> SweepOptions -> Command) -> IO (Either String Command)
loadTrajectory source runner options build = singleStdin ([source, runner] <> maybe [] pure options) $
  withScore source $ \score -> withInput runner (runnerFromJson "runner") $ \path -> case options of
    Nothing -> pure (Right (build score path defaultSweepOptions))
    Just file -> withInput file (sweepOptionsFromJson "options") (pure . Right . build score path)

singleStdin :: [FilePath] -> IO (Either String a) -> IO (Either String a)
singleStdin paths action
  | length (filter (== "-") paths) > 1 = pure (Left "only one input may be read from stdin")
  | otherwise = action

scoreCommand :: FilePath -> Either String (Score -> Command) -> IO (Either String Command)
scoreCommand _ (Left err) = pure (Left err)
scoreCommand source (Right build) = withScore source (pure . Right . build)

withScore :: FilePath -> (Score -> IO (Either String a)) -> IO (Either String a)
withScore source = withInput source scoreFromJson

withInput :: FilePath -> (Json -> Either String a) -> (a -> IO (Either String b)) -> IO (Either String b)
withInput source decode next = do
  bytes <- readInput source
  let inputName = if source == "-" then "stdin" else show source
      parsed = do
        input <- first ioeGetErrorString bytes
        value <- first describeJsonError (decodeJson input)
        decode value
  case parsed of
    Left err -> pure (Left (inputName <> ": " <> err))
    Right value -> next value

readInput :: FilePath -> IO (Either IOException BS.ByteString)
readInput source = try $
  if source == "-"
    then hSetBinaryMode stdin True >> readBounded stdin
    else withBinaryFile source ReadMode readBounded
 where
  readBounded handle = BS.hGet handle (jsonByteLimit + 1)
