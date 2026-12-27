{-# LANGUAGE OverloadedStrings #-}

module Utsuroi.Mcp (runMcp) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.IO (hFlush, hSetBinaryMode, stdin, stdout)
import Utsuroi (Score)
import Utsuroi.Clearance (defaultSweepOptions)
import Utsuroi.Command
import Utsuroi.Json

data Session = BeforeInitialize | AwaitInitialized | Ready deriving (Eq)

data InputLine = Buffered !Int [BS.ByteString] | TooLong

emptyLine :: InputLine
emptyLine = Buffered 0 []

appendChunk :: InputLine -> BS.ByteString -> InputLine
appendChunk TooLong _ = TooLong
appendChunk line bytes | BS.null bytes = line
appendChunk (Buffered total chunks) bytes
  | size > jsonByteLimit = TooLong
  | otherwise = Buffered size (bytes : chunks)
 where
  size = total + BS.length bytes

runMcp :: String -> IO ()
runMcp version = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  readChunk BeforeInitialize emptyLine
 where
  readChunk session line = do
    bytes <- BS.hGetSome stdin 32768
    if BS.null bytes
      then case line of
        Buffered 0 _ -> pure ()
        _ -> do
          _ <- processLine session line
          pure ()
      else consume session line bytes

  consume session line bytes = do
    let (prefix, suffix) = BS.break (== 10) bytes
        appended = appendChunk line prefix
    if BS.null suffix
      then readChunk session appended
      else do
        next <- processLine session appended
        consume next emptyLine (BS.drop 1 suffix)

  processLine session TooLong = send (errorResponse Null (-32700) (T.pack ("MCP line exceeds " <> jsonInputSize))) >> pure session
  processLine session (Buffered _ chunks) = case decodeJson (BS.concat (reverse chunks)) of
    Left err -> send (errorResponse Null (-32700) (T.pack (describeJsonError err))) >> pure session
    Right message -> do
      let (next, response) = respond version session message
      mapM_ send response
      pure next

  send value = do
    BB.hPutBuilder stdout (jsonBuilder value <> BB.char7 '\n')
    hFlush stdout

type Fields = [(Text, Json)]

data Request = Request (Maybe Json) Text Json

readRequest :: Json -> Either String Request
readRequest value = do
  fields <- asObject "request" value
  unless (lookup "jsonrpc" fields == Just (String "2.0")) (Left "jsonrpc must equal \"2.0\"")
  name <- required "request" "method" fields asString
  let identifier = lookup "id" fields
  mapM_ checkId identifier
  pure (Request identifier name (maybe (Object []) id (lookup "params" fields)))
 where
  checkId (String _) = Right ()
  checkId number = () <$ asInteger "request.id" number

data RpcError = InvalidParams String | UnknownMethod | WrongState String

respond :: String -> Session -> Json -> (Session, Maybe Json)
respond version session message = case readRequest message of
  Left err -> (session, Just (errorResponse Null (-32600) (T.pack err)))
  Right (Request Nothing "notifications/initialized" _)
    | session == AwaitInitialized -> (Ready, Nothing)
  Right (Request Nothing _ _) -> (session, Nothing)
  Right (Request (Just identifier) name params) -> case dispatch version session name params of
    Left err -> (session, Just (rpcErrorResponse identifier err))
    Right (next, result) -> (next, Just (Object [("jsonrpc", String "2.0"), ("id", identifier), ("result", result)]))

dispatch :: String -> Session -> Text -> Json -> Either RpcError (Session, Json)
dispatch version session "initialize" params
  | session == BeforeInitialize = (AwaitInitialized,) <$> invalid (initialize version params)
  | otherwise = Left (WrongState "session has already been initialized")
dispatch _ session "ping" params = do
  _ <- invalid (asObject "params" params)
  pure (session, Object [])
dispatch _ session name params
  | session /= Ready = Left (WrongState "send initialize and notifications/initialized before using tools")
  | name == "tools/list" = (session,) <$> invalid (listTools params)
  | name == "tools/call" = (session,) <$> invalid (callTool params)
  | otherwise = Left UnknownMethod

invalid :: Either String a -> Either RpcError a
invalid = first InvalidParams

rpcErrorResponse :: Json -> RpcError -> Json
rpcErrorResponse identifier err = case err of
  InvalidParams message -> errorResponse identifier (-32602) (T.pack message)
  UnknownMethod -> errorResponse identifier (-32601) "method not found"
  WrongState message -> errorResponse identifier (-32000) (T.pack message)

errorResponse :: Json -> Int -> Text -> Json
errorResponse identifier code message = Object
  [ ("jsonrpc", String "2.0")
  , ("id", identifier)
  , ("error", Object [("code", integral code), ("message", String message)])
  ]

initialize :: String -> Json -> Either String Json
initialize version params = do
  fields <- asObject "params" params
  requested <- required "params" "protocolVersion" fields asString
  _ <- required "params" "capabilities" fields asObject
  client <- required "params" "clientInfo" fields asObject
  _ <- required "params.clientInfo" "name" client asString
  _ <- required "params.clientInfo" "version" client asString
  let latest = "2025-11-25"
      negotiated = if requested `elem` [latest, "2025-06-18"] then requested else latest
  pure (Object
    [ ("protocolVersion", String negotiated)
    , ("capabilities", Object [("tools", Object [("listChanged", Boolean False)])])
    , ("serverInfo", Object [("name", String "utsuroi"), ("version", String (T.pack version))])
    ])

listTools :: Json -> Either String Json
listTools params = do
  fields <- asObject "params" params
  unless (lookup "cursor" fields == Nothing) (Left "tools/list has a single page")
  pure (Object [("tools", Array (map describeTool tools))])

callTool :: Json -> Either String Json
callTool params = do
  fields <- asObject "params" params
  name <- required "params" "name" fields asString
  args <- optional "params" "arguments" fields asObject []
  tool <- case filter ((== name) . toolName) tools of
    x : _ -> Right x
    [] -> Left "unknown Utsuroi tool; use tools/list for available names"
  let decodeAndRun = do
        _ <- closedObject "arguments" (map fst (toolProperties tool)) (Object args)
        toolCommand tool args >>= execute McpTool
  pure (toolResult decodeAndRun)

toolResult :: Either String Json -> Json
toolResult (Left err) = Object [("isError", Boolean True), ("content", textContent (T.pack err))]
toolResult (Right result)
  | BL.length bytes > budget = toolResult (Left ("MCP result exceeds " <> jsonInputSize <> "; use the command line for the full result"))
  | otherwise = Object
      [ ("isError", Boolean False)
      , ("content", textContent (TE.decodeUtf8 (BL.toStrict bytes)))
      , ("structuredContent", result)
      ]
 where
  budget = fromIntegral jsonByteLimit
  bytes = BL.take (budget + 1) (BB.toLazyByteString (jsonBuilder result))

textContent :: Text -> Json
textContent message = Array [Object [("type", String "text"), ("text", String message)]]

data Tool = Tool
  { toolName :: Text
  , toolDescription :: Text
  , toolProperties :: Fields
  , toolRequired :: [Text]
  , toolCommand :: Fields -> Either String Command
  }

describeTool :: Tool -> Json
describeTool tool = Object
  [ ("name", String (toolName tool))
  , ("description", String (toolDescription tool))
  , ("inputSchema", objectSchema (toolProperties tool) (toolRequired tool))
  , ("annotations", Object [("readOnlyHint", Boolean True), ("openWorldHint", Boolean False)])
  ]

tools :: [Tool]
tools =
  [ Tool "utsuroi_preset" "Get an editable Utsuroi score for a built-in form."
      [("form", enumSchema presetNames)] ["form"]
      (fmap Preset . arg "form" asString)
  , Tool "utsuroi_validate" "Validate an inline score and fill in preset defaults."
      [("score", scoreSchema)] ["score"] (fmap Validate . scoreArg)
  , Tool "utsuroi_sample" "Get one frame in world space. Specify a key to restrict it to one bead."
      [("score", scoreSchema), ("beat", beatSchema), ("key", keySchema)] ["score", "beat"]
      (\fields -> Sample <$> scoreArg fields <*> arg "beat" asDouble fields
        <*> optional "arguments" "key" fields (\label value -> Just <$> keyFromJson label value) Nothing)
  , Tool "utsuroi_delay_strand" "Set a strand delay in beats. Zero clears the edit. Returns a score."
      [("score", scoreSchema), ("strand", strandSchema), ("beats", beatSchema)] ["score", "strand", "beats"]
      (\fields -> SetStrandDelay <$> scoreArg fields <*> arg "strand" asInt fields <*> arg "beats" asDouble fields)
  , Tool "utsuroi_delay_bead" "Set one bead's additional delay in beats. Zero clears the edit. Returns a score."
      [("score", scoreSchema), ("key", keySchema), ("beats", beatSchema)] ["score", "key", "beats"]
      (\fields -> SetBeadDelay <$> scoreArg fields <*> arg "key" keyFromJson fields <*> arg "beats" asDouble fields)
  , Tool "utsuroi_trail" "Sample one bead at equally spaced beats, including both endpoints."
      [("score", scoreSchema), ("key", keySchema), ("from", beatSchema), ("to", beatSchema), ("points", numberRange "integer" 2 1024)]
      ["score", "key", "from", "to", "points"]
      (\fields -> Trail <$> scoreArg fields <*> arg "key" keyFromJson fields <*> arg "from" asDouble fields
        <*> arg "to" asDouble fields <*> arg "points" asInt fields)
  , Tool "utsuroi_events" "List lifecycle events in a built-in phenomenon. Pass both from and to to filter by beat."
      [("phenomenon", enumSchema eventNames), ("from", beatSchema), ("to", beatSchema)] ["phenomenon"]
      (\fields -> Events <$> arg "phenomenon" asString fields <*> eventInterval fields)
  , Tool "utsuroi_sweep" "Bound minimum gap from a moving sphere to a score along a piecewise linear path."
      [("score", scoreSchema), ("runner", runnerSchema), ("options", optionsSchema)] ["score", "runner"]
      (\fields -> Sweep <$> scoreArg fields <*> arg "runner" runnerFromJson fields
        <*> optional "arguments" "options" fields sweepOptionsFromJson defaultSweepOptions)
  , Tool "utsuroi_search" "Compare clearance of supplied timing choices. Returns the best choice and its edited score."
      [("score", scoreSchema), ("runner", runnerSchema), ("options", optionsSchema), ("candidates", candidatesSchema)]
      ["score", "runner", "candidates"]
      (\fields -> do
        score <- scoreArg fields
        (path, options, candidates) <- searchFromJson "arguments" fields
        pure (Search score path options candidates))
  , Tool "utsuroi_retime" "Choose strand delays that certify clearance across several runner paths."
      (("score", scoreSchema) : retimingProperties) ["score", "paths", "edits"]
      (\fields -> do
        score <- scoreArg fields
        (options, request) <- retimingFromJson "arguments" fields
        pure (Retime score options request))
  , Tool "utsuroi_windows" "Find certified clear and blocked bands of global phase, with unresolved bands preserved."
      [("score", scoreSchema), ("runner", runnerSchema), ("options", optionsSchema), ("from", beatSchema), ("to", beatSchema), ("depth", numberRange "integer" 0 14)]
      ["score", "runner", "from", "to", "depth"]
      (\fields -> Windows <$> scoreArg fields <*> arg "runner" runnerFromJson fields
        <*> optional "arguments" "options" fields sweepOptionsFromJson defaultSweepOptions
        <*> arg "from" asDouble fields <*> arg "to" asDouble fields <*> arg "depth" asInt fields)
  ]

arg :: Text -> (String -> Json -> Either String a) -> Fields -> Either String a
arg name decoder fields = required "arguments" name fields decoder

scoreArg :: Fields -> Either String Score
scoreArg = arg "score" (const scoreFromJson)

eventInterval :: Fields -> Either String (Maybe (Double, Double))
eventInterval fields = case (lookup "from" fields, lookup "to" fields) of
  (Nothing, Nothing) -> Right Nothing
  (Just from, Just to) -> Just <$> ((,) <$> asDouble "arguments.from" from <*> asDouble "arguments.to" to)
  _ -> Left "from and to must be supplied together"

objectSchema :: Fields -> [Text] -> Json
objectSchema properties requiredNames = Object
  [ ("type", String "object")
  , ("properties", Object properties)
  , ("required", Array (map String requiredNames))
  , ("additionalProperties", Boolean False)
  ]

enumSchema :: [Text] -> Json
enumSchema choices = Object [("type", String "string"), ("enum", Array (map String choices))]

numberRange :: Text -> Double -> Double -> Json
numberRange kind lo hi = Object [("type", String kind), ("minimum", decimal lo), ("maximum", decimal hi)]

numberSchema, nonnegativeNumber, beatSchema, strandSchema, beadSchema, keySchema, v3Schema :: Json
numberSchema = Object [("type", String "number")]
nonnegativeNumber = Object [("type", String "number"), ("minimum", integral (0 :: Int))]
beatSchema = numberRange "number" (-1000000) 1000000
strandSchema = numberRange "integer" 0 65535
beadSchema = numberRange "integer" 0 2047
keySchema = tupleSchema [strandSchema, beadSchema]
v3Schema = tupleSchema (replicate 3 numberSchema)

tupleSchema :: [Json] -> Json
tupleSchema entries = Object
  [ ("type", String "array")
  , ("prefixItems", Array entries)
  , ("minItems", integral (length entries))
  , ("maxItems", integral (length entries))
  ]

arraySchema :: Int -> Int -> Json -> Json
arraySchema lo hi item = Object
  [ ("type", String "array"), ("items", item), ("minItems", integral lo), ("maxItems", integral hi) ]

scoreSchema, offsetSchema, runnerSchema, optionsSchema, candidatesSchema :: Json
scoreSchema = objectSchema
  [ ("form", enumSchema presetNames)
  , ("strands", numberRange "integer" 1 65536)
  , ("beads", numberRange "integer" 1 2048)
  , ("spanRadius", numberRange "number" 0.001 10000)
  , ("height", numberRange "number" 0 10000)
  , ("turns", numberRange "number" (-64) 64)
  , ("period", numberRange "number" 0.01 100000)
  , ("core", numberRange "number" 0.0001 1000)
  , ("phase", beatSchema)
  , ("offsets", offsetSchema)
  , ("pins", arraySchema 0 65536 (tupleSchema [strandSchema, beadSchema, beatSchema]))
  ] ["form"]
offsetSchema = arraySchema 0 65536 (tupleSchema [strandSchema, beatSchema])
runnerSchema = objectSchema
  [ ("radius", nonnegativeNumber)
  , ("waypoints", arraySchema 1 1024 (objectSchema [("beat", beatSchema), ("position", v3Schema)] ["beat", "position"]))
  ] ["radius", "waypoints"]
optionsSchema = objectSchema
  [ ("margin", nonnegativeNumber), ("tolerance", nonnegativeNumber), ("maxSplits", numberRange "integer" 0 10000) ] []
candidatesSchema = arraySchema 1 64 (objectSchema [("phase", beatSchema), ("offsets", offsetSchema)] ["phase"])

retimingProperties :: Fields
retimingProperties =
  [ ("paths", arraySchema 1 retimingPathLimit runnerSchema)
  , ("edits", arraySchema 0 retimingEditLimit strandEditsSchema)
  , ("protected", arraySchema 0 65536 strandSchema)
  , ("options", optionsSchema)
  ]
 where
  strandEditsSchema = objectSchema
    [("strand", strandSchema), ("deltas", arraySchema 0 retimingDeltaLimit deltaSchema)] ["strand", "deltas"]
  deltaSchema = numberRange "number" (-2000000) 2000000
