{-# LANGUAGE OverloadedStrings #-}

-- | Strict UTF-8 JSON for scores and values shared by the CLI and MCP tools.
module Utsuroi.Json
  ( ScoreJsonError (..)
  , describeScoreJsonError
  , decodeScore
  , encodeScore
  , scoreFromJson
  , scoreToJson
  , presetNames
  , presetScore
  , keyFromJson
  , keyToJson
  , v3FromJson
  , v3ToJson
  , beadToJson
  , offsetsFromJson
  , module Utsuroi.Json.Value
  ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Utsuroi
import Utsuroi.Json.Value

data ScoreJsonError
  = ScoreJsonSyntax !JsonError
  | ScoreJsonFields !String
  deriving (Eq, Show)

describeScoreJsonError :: ScoreJsonError -> String
describeScoreJsonError (ScoreJsonSyntax err) = describeJsonError err
describeScoreJsonError (ScoreJsonFields message) = message

decodeScore :: ByteString -> Either ScoreJsonError Score
decodeScore input = do
  value <- first ScoreJsonSyntax (decodeJson input)
  first ScoreJsonFields (scoreFromJson value)

encodeScore :: Score -> ByteString
encodeScore = encodeJson . scoreToJson

presets :: [(Text, Score)]
presets = [("helix", helix), ("bloom", bloom), ("torus", torus), ("orbit", orbit)]

presetNames :: [Text]
presetNames = map fst presets

presetScore :: Text -> Either String Score
presetScore name = case lookup name presets of
  Just score -> Right score
  Nothing -> Left "form must be helix, bloom, torus or orbit"

formName :: Form -> Text
formName Helix = "helix"
formName Bloom = "bloom"
formName Torus = "torus"
formName Orbit = "orbit"

scoreFromJson :: Json -> Either String Score
scoreFromJson input = do
  fields <- closedObject "score"
    [ "form", "strands", "beads", "spanRadius", "height", "turns"
    , "period", "core", "phase", "offsets", "pins"
    ] input
  template <- required "score" "form" fields asString >>= presetScore
  let readField name decoder field = optional "score" name fields decoder (field template)
  score <- Score (form template)
    <$> readField "strands" asInt strands
    <*> readField "beads" asInt beads
    <*> readField "spanRadius" asDouble spanRadius
    <*> readField "height" asDouble height
    <*> readField "turns" asDouble turns
    <*> readField "period" asDouble period
    <*> readField "core" asDouble core
    <*> readField "phase" asDouble phase
    <*> readField "offsets" offsetsFromJson offsets
    <*> readField "pins" pinsFromJson pins
  first ("score: " <>) (check score)

scoreToJson :: Score -> Json
scoreToJson score = Object
  [ ("form", String (formName (form score)))
  , ("strands", integral (strands score))
  , ("beads", integral (beads score))
  , ("spanRadius", decimal (spanRadius score))
  , ("height", decimal (height score))
  , ("turns", decimal (turns score))
  , ("period", decimal (period score))
  , ("core", decimal (core score))
  , ("phase", decimal (phase score))
  , ("offsets", Array [Array [integral i, decimal dt] | (i, dt) <- offsets score])
  , ("pins", Array [Array [integral i, integral j, decimal dt] | (Key i j, dt) <- pins score])
  ]

offsetsFromJson :: String -> Json -> Either String [(Int, Beat)]
offsetsFromJson = boundedArray 65536 offset
 where
  offset row (Array [index, dt]) = (,) <$> asInt (row <> "[0]") index <*> asDouble (row <> "[1]") dt
  offset row _ = Left (row <> " must be [strand, beats]")

pinsFromJson :: String -> Json -> Either String [(Key, Beat)]
pinsFromJson = boundedArray 65536 pin
 where
  pin row (Array [strand, bead, dt]) =
    (,) <$> keyFromJson row (Array [strand, bead]) <*> asDouble (row <> "[2]") dt
  pin row _ = Left (row <> " must be [strand, bead, beats]")

keyFromJson :: String -> Json -> Either String Key
keyFromJson label (Array [strand, bead]) =
  Key <$> asInt (label <> "[0]") strand <*> asInt (label <> "[1]") bead
keyFromJson label _ = Left (label <> " must be [strand, bead]")

keyToJson :: Key -> Json
keyToJson (Key strand bead) = Array [integral strand, integral bead]

v3FromJson :: String -> Json -> Either String V3
v3FromJson label (Array [x, y, z]) =
  V3 <$> asDouble (label <> "[0]") x <*> asDouble (label <> "[1]") y <*> asDouble (label <> "[2]") z
v3FromJson label _ = Left (label <> " must be [x, y, z]")

v3ToJson :: V3 -> Json
v3ToJson (V3 x y z) = Array (map decimal [x, y, z])

beadToJson :: Bead -> Json
beadToJson bead = Object
  [ ("key", keyToJson (key bead))
  , ("center", v3ToJson (center bead))
  , ("radius", decimal (radius bead))
  , ("velocity", v3ToJson (velocity bead))
  ]
