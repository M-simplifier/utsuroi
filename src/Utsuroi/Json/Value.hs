{-# LANGUAGE OverloadedStrings #-}

module Utsuroi.Json.Value
  ( Json (..)
  , JsonError
  , describeJsonError
  , jsonByteLimit
  , jsonInputSize
  , decodeJson
  , encodeJson
  , jsonBuilder
  , integral
  , decimal
  , asObject
  , closedObject
  , asArray
  , asString
  , asInteger
  , asInt
  , asDouble
  , required
  , optional
  , boundedArray
  ) where

import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, ord)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Numeric (showHex)
import Text.Read (readMaybe)

newtype JsonNumber = JsonNumber Text
  deriving (Eq, Show)

data Json
  = Object [(Text, Json)]
  | Array [Json]
  | String !Text
  | Number !JsonNumber
  | Boolean !Bool
  | Null
  deriving (Eq, Show)

data JsonError
  = ByteLimitExceeded
  | InvalidUtf8
  | InvalidSyntax !Int !String
  deriving (Eq, Show)

jsonByteLimit :: Int
jsonByteLimit = jsonInputMiB * 1024 * 1024

jsonInputMiB :: Int
jsonInputMiB = 8

jsonInputSize :: String
jsonInputSize = show jsonInputMiB <> " MiB"

describeJsonError :: JsonError -> String
describeJsonError ByteLimitExceeded = "JSON input exceeds " <> jsonInputSize
describeJsonError InvalidUtf8 = "input is not UTF-8"
describeJsonError (InvalidSyntax offset message) =
  "at character " <> show offset <> ": " <> message

data Cursor = Cursor
  { remaining :: !Text
  , position :: !Int
  , nodesLeft :: !Int
  }

parseError :: Cursor -> String -> Either JsonError a
parseError cursor = Left . InvalidSyntax (position cursor)

-- JSON whitespace is deliberately narrower than Unicode whitespace.
space :: Char -> Bool
space c = c == ' ' || c == '\t' || c == '\r' || c == '\n'

skipSpace :: Cursor -> Cursor
skipSpace = snd . takeWhileCursor space

takeWhileCursor :: (Char -> Bool) -> Cursor -> (Text, Cursor)
takeWhileCursor predicate cursor =
  let (prefix, rest) = T.span predicate (remaining cursor)
  in (prefix, advance (T.length prefix) rest cursor)

advance :: Int -> Text -> Cursor -> Cursor
advance count rest cursor = cursor
  { remaining = rest
  , position = position cursor + count
  }

step :: Cursor -> Maybe (Char, Cursor)
step cursor = do
  (c, rest) <- T.uncons (remaining cursor)
  pure (c, advance 1 rest cursor)

strip :: Text -> Cursor -> Maybe Cursor
strip prefix cursor = do
  rest <- T.stripPrefix prefix (remaining cursor)
  pure (advance (T.length prefix) rest cursor)

decodeJson :: BS.ByteString -> Either JsonError Json
decodeJson bytes
  | BS.length bytes > jsonByteLimit = Left ByteLimitExceeded
  | otherwise = do
      input <- either (const (Left InvalidUtf8)) Right (TE.decodeUtf8' bytes)
      (value, end) <- parseValue 0 (Cursor input 1 600000)
      let rest = skipSpace end
      unless (T.null (remaining rest)) (parseError rest "unexpected trailing input")
      pure value

parseValue :: Int -> Cursor -> Either JsonError (Json, Cursor)
parseValue depth input
  | nodesLeft input <= 0 = parseError input "JSON value count limit exceeded"
  | otherwise =
      let cursor = skipSpace input { nodesLeft = nodesLeft input - 1 }
      in case step cursor of
          Just ('{', rest) -> container parseObject cursor rest
          Just ('[', rest) -> container parseArray cursor rest
          Just ('"', rest) -> do
            (name, end) <- parseString rest
            pure (String name, end)
          Just ('t', _) -> literal cursor "true" (Boolean True)
          Just ('f', _) -> literal cursor "false" (Boolean False)
          Just ('n', _) -> literal cursor "null" Null
          Just (c, _) | c == '-' || digit c -> parseNumber cursor
          _ -> parseError cursor "expected a JSON value"
 where
  container parse start rest
    | depth < 32 = parse (depth + 1) rest
    | otherwise = parseError start "JSON nesting limit exceeded"
  literal cursor token value = case strip token cursor of
    Just rest -> Right (value, rest)
    Nothing -> parseError cursor ("expected " <> T.unpack token)

parseObject :: Int -> Cursor -> Either JsonError (Json, Cursor)
parseObject depth input = case step (skipSpace input) of
  Just ('}', rest) -> Right (Object [], rest)
  _ -> fields Set.empty [] (skipSpace input)
 where
  fields seen acc cursor = case step cursor of
    Just ('"', rest) -> do
      (name, afterKey) <- parseString rest
      when (Set.member name seen) (parseError cursor ("duplicate key " <> quoted name))
      let delimiter = skipSpace afterKey
      case step delimiter of
        Just (':', afterColon) -> do
          (value, afterValue) <- parseValue depth afterColon
          let nextAcc = (name, value) : acc
              end = skipSpace afterValue
          case step end of
            Just ('}', remainder) -> Right (Object (reverse nextAcc), remainder)
            Just (',', remainder) -> fields (Set.insert name seen) nextAcc (skipSpace remainder)
            _ -> parseError end "expected ',' or '}'"
        _ -> parseError delimiter "expected ':'"
    _ -> parseError cursor "expected a quoted object key"

parseArray :: Int -> Cursor -> Either JsonError (Json, Cursor)
parseArray depth input = case step (skipSpace input) of
  Just (']', rest) -> Right (Array [], rest)
  _ -> values [] input
 where
  values acc cursor = do
    (value, afterValue) <- parseValue depth cursor
    let nextAcc = value : acc
        delimiter = skipSpace afterValue
    case step delimiter of
      Just (']', rest) -> Right (Array (reverse nextAcc), rest)
      Just (',', rest) -> values nextAcc rest
      _ -> parseError delimiter "expected ',' or ']'"

parseString :: Cursor -> Either JsonError (Text, Cursor)
parseString input = chunks [] input
 where
  chunks acc cursor =
    let (text, afterText) = takeWhileCursor stringContent cursor
        nextAcc = text : acc
    in do
      when (position afterText - position input > 65536)
        (parseError input "JSON string exceeds 65536 source characters")
      case step afterText of
        Just ('"', rest) -> Right (T.concat (reverse nextAcc), rest)
        Just ('\\', rest) -> do
          (escaped, afterEscape) <- parseEscape rest
          chunks (T.singleton escaped : nextAcc) afterEscape
        Just _ -> parseError afterText "unescaped control character in string"
        Nothing -> parseError afterText "unterminated string"
  stringContent c = c >= '\x20' && c /= '"' && c /= '\\'

parseEscape :: Cursor -> Either JsonError (Char, Cursor)
parseEscape cursor = case step cursor of
  Just ('"', rest) -> Right ('"', rest)
  Just ('\\', rest) -> Right ('\\', rest)
  Just ('/', rest) -> Right ('/', rest)
  Just ('b', rest) -> Right ('\b', rest)
  Just ('f', rest) -> Right ('\f', rest)
  Just ('n', rest) -> Right ('\n', rest)
  Just ('r', rest) -> Right ('\r', rest)
  Just ('t', rest) -> Right ('\t', rest)
  Just ('u', rest) -> parseUnicode rest
  _ -> parseError cursor "invalid string escape"

parseUnicode :: Cursor -> Either JsonError (Char, Cursor)
parseUnicode input = do
  (code, rest) <- hexQuad input
  if code >= 0xd800 && code <= 0xdbff
    then case strip "\\u" rest of
      Nothing -> parseError rest "expected a low surrogate escape"
      Just next -> do
        (low, end) <- hexQuad next
        unless (low >= 0xdc00 && low <= 0xdfff) (parseError next "expected a low surrogate")
        pure (chr (0x10000 + (code - 0xd800) * 0x400 + low - 0xdc00), end)
    else do
      when (code >= 0xdc00 && code <= 0xdfff) (parseError input "unexpected low surrogate")
      pure (chr code, rest)
 where
  hexQuad = digits 4 0
  digits :: Int -> Int -> Cursor -> Either JsonError (Int, Cursor)
  digits 0 acc cursor = Right (acc, cursor)
  digits n acc cursor = case step cursor of
    Just (c, rest) | Just value <- hexDigit c -> digits (n - 1) (acc * 16 + value) rest
    _ -> parseError cursor "expected a hexadecimal digit"
  hexDigit c
    | digit c = Just (ord c - ord '0')
    | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
    | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
    | otherwise = Nothing

digit :: Char -> Bool
digit c = c >= '0' && c <= '9'

parseNumber :: Cursor -> Either JsonError (Json, Cursor)
parseNumber cursor = do
  let (token, rest) = takeWhileCursor numberChar cursor
  when (T.length token > 128) (parseError cursor "JSON number exceeds 128 characters")
  unless (validNumber token) (parseError cursor "invalid JSON number")
  pure (Number (JsonNumber token), rest)
 where
  numberChar c = digit c || c `elem` ("-+.eE" :: String)

validNumber :: Text -> Bool
validNumber token = validWhole && validFraction && validExponent
 where
  (whole, afterWhole) = T.span digit (stripSign '-' token)
  (fraction, afterFraction) = T.span digit (stripSign '.' afterWhole)
  validWhole = not (T.null whole) && (not ("0" `T.isPrefixOf` whole) || whole == "0")
  validFraction = not ("." `T.isPrefixOf` afterWhole) || not (T.null fraction)
  validExponent = case T.uncons afterFraction of
    Nothing -> True
    Just (marker, suffix) | marker == 'e' || marker == 'E' ->
      let exponentDigits = stripSign '+' (stripSign '-' suffix)
      in not ("-+" `T.isPrefixOf` suffix) && not (T.null exponentDigits) && T.all digit exponentDigits
    _ -> False

stripSign :: Char -> Text -> Text
stripSign sign token = case T.uncons token of
  Just (marker, suffix) | marker == sign -> suffix
  _ -> token

-- Exponent arithmetic stays exact before a bounded conversion. In particular,
-- an index such as 1.00000000000000001 can't round to a valid integer.
decimalParts :: Text -> (Integer, Integer)
decimalParts token = (coefficient, scientificPower - fromIntegral (T.length fraction))
 where
  (mantissa, exponentPart) = T.break (\c -> c == 'e' || c == 'E') token
  (whole, suffix) = T.break (== '.') (stripSign '-' mantissa)
  fraction = stripSign '.' suffix
  coefficient = if "-" `T.isPrefixOf` mantissa then negate magnitude else magnitude
  magnitude = digitsToInteger whole * 10 ^ T.length fraction + digitsToInteger fraction
  scientificPower = case T.uncons exponentPart of
    Nothing -> 0
    Just (_, raw) -> case T.uncons raw of
      Just ('-', ds) -> negate (digitsToInteger ds)
      _ -> digitsToInteger (stripSign '+' raw)
  digitsToInteger = T.foldl' (\acc c -> 10 * acc + fromIntegral (ord c - ord '0')) 0

integral :: (Integral a) => a -> Json
integral = Number . JsonNumber . T.pack . show . toInteger

decimal :: Double -> Json
decimal n
  | isNaN n || isInfinite n = Null
  | otherwise = Number (JsonNumber (T.pack (show n)))

asInteger :: String -> Json -> Either String Integer
asInteger _ (Number (JsonNumber token))
  | coefficient == 0 = Right 0
  | power >= 0 && power <= 128 = Right (coefficient * 10 ^ power)
  | power < 0 && power >= -128
  , (whole, 0) <- quotRem coefficient (10 ^ negate power) = Right whole
 where
  (coefficient, power) = decimalParts token
asInteger label _ = Left (label <> " must be a bounded integer")

asInt :: String -> Json -> Either String Int
asInt label value = do
  n <- asInteger label value
  if n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int)
    then Right (fromInteger n)
    else Left (label <> " is outside the supported integer range")

asDouble :: String -> Json -> Either String Double
asDouble _ (Number (JsonNumber token))
  | coefficient == 0 || power < -600 = Right (if "-" `T.isPrefixOf` token then -0 else 0)
  | power <= 400
  , Just n <- readMaybe (show coefficient <> "e" <> show power)
  , not (isInfinite n || isNaN n) = Right n
 where
  (coefficient, power) = decimalParts token
asDouble label _ = Left (label <> " must be a finite number")

asObject :: String -> Json -> Either String [(Text, Json)]
asObject _ (Object fields) = Right fields
asObject label _ = Left (label <> " must be an object")

closedObject :: String -> [Text] -> Json -> Either String [(Text, Json)]
closedObject label allowed value = do
  fields <- asObject label value
  validateFields Set.empty fields
  pure fields
 where
  validateFields _ [] = Right ()
  validateFields seen ((name, _) : fields)
    | name `notElem` allowed = Left (label <> " has an unknown field " <> quoted name)
    | Set.member name seen = Left (label <> " has a duplicate field " <> quoted name)
    | otherwise = validateFields (Set.insert name seen) fields

asArray :: String -> Json -> Either String [Json]
asArray _ (Array values) = Right values
asArray label _ = Left (label <> " must be an array")

asString :: String -> Json -> Either String Text
asString _ (String value) = Right value
asString label _ = Left (label <> " must be a string")

required :: String -> Text -> [(Text, Json)] -> (String -> Json -> Either String a) -> Either String a
required objectName name fields decoder = case lookup name fields of
  Just value -> decoder label value
  Nothing -> Left (label <> " is required")
 where
  label = objectName <> "." <> T.unpack name

optional :: String -> Text -> [(Text, Json)] -> (String -> Json -> Either String a) -> a -> Either String a
optional objectName name fields decoder fallback = case lookup name fields of
  Just value -> decoder (objectName <> "." <> T.unpack name) value
  Nothing -> Right fallback

boundedArray :: Int -> (String -> Json -> Either String a) -> String -> Json -> Either String [a]
boundedArray limit decoder label input = do
  values <- asArray label input
  when (limit < 0 || not (null (drop limit values)))
    (Left (label <> " exceeds " <> show limit <> " entries"))
  traverse (uncurry decoder) (zipWith tag [0 :: Int ..] values)
 where
  tag i value = (label <> "[" <> show i <> "]", value)

quoted :: Text -> String
quoted value = show (T.unpack (T.take 72 value)) <> if T.length value > 72 then "..." else ""

encodeJson :: Json -> BS.ByteString
encodeJson = BL.toStrict . BB.toLazyByteString . jsonBuilder

jsonBuilder :: Json -> Builder
jsonBuilder (Object fields) = BB.char7 '{' <> separated entry fields <> BB.char7 '}'
 where
  entry (name, value) = stringBuilder name <> BB.char7 ':' <> jsonBuilder value
jsonBuilder (Array values) = BB.char7 '[' <> separated jsonBuilder values <> BB.char7 ']'
jsonBuilder (String value) = stringBuilder value
jsonBuilder (Number (JsonNumber value)) = BB.byteString (TE.encodeUtf8 value)
jsonBuilder (Boolean True) = BB.string7 "true"
jsonBuilder (Boolean False) = BB.string7 "false"
jsonBuilder Null = BB.string7 "null"

separated :: (a -> Builder) -> [a] -> Builder
separated _ [] = mempty
separated build (value : values) = build value <> foldMap (\entry -> BB.char7 ',' <> build entry) values

stringBuilder :: Text -> Builder
stringBuilder value = BB.char7 '"' <> encoded value <> BB.char7 '"'
 where
  encoded source =
    let (plain, rest) = T.break needsEscape source
        prefix = BB.byteString (TE.encodeUtf8 plain)
    in case T.uncons rest of
      Nothing -> prefix
      Just (c, suffix) -> prefix <> escape c <> encoded suffix
  needsEscape c = c == '"' || c == '\\' || c < '\x20'
  escape '"' = BB.string7 "\\\""
  escape '\\' = BB.string7 "\\\\"
  escape c =
    let digits = showHex (ord c) ""
    in BB.string7 ("\\u" <> replicate (4 - length digits) '0' <> digits)
