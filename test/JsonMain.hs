{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Utsuroi
import Utsuroi.Json

main :: IO ()
main = do
  let presets = [helix, bloom, torus, orbit]
      edited score = delayBead (Key 0 5) (-0.25) (delayStrand 1 0.125 score) { phase = 1.75, core = 0.0001 }
      allPins = bloom
        { strands = 256
        , beads = 256
        , pins = [(Key i j, 0.625) | i <- [0 .. 255], j <- [0 .. 255]]
        }
      allStrands = bloom
        { strands = 65536
        , beads = 1
        , offsets = [(i, -1.7976931348623157e-308) | i <- [0 .. 65535]]
        , pins = [(Key i 0, -1.7976931348623157e-308) | i <- [0 .. 65535]]
        }
  forM_ (presets <> map edited presets <> [allPins, allStrands]) $ \score ->
    assert "canonical score round-trip" (decodeScore (encodeScore score) == Right score)
  assert "required form selects the defaults" (decodeScore "{\"form\":\"orbit\"}" == Right orbit)
  assert "decimal and exponent integer syntax are exact"
    (decodeScore "{\"form\":\"bloom\",\"strands\":2.00,\"beads\":2e+1}" == Right bloom { strands = 2, beads = 20 })
  assert "UTF-8 plus escaped surrogate pairs and control characters"
    (decodeJson "[\"\\ud83d\\ude80\",\"\\u0000\\n\\u00e9\"]" == Right (Array [String "\x1f680", String "\0\né"]))
  let escaped = Object [("é", String "\"\\\t\b\f\r\n\x1f680"), ("count", integral (23 :: Int)), ("flag", Boolean False)]
  assert "generic JSON output reads back" (decodeJson (encodeJson escaped) == Right escaped)
  forM_ invalidSyntax $ \(label, bytes) -> assert label (isLeft (decodeJson bytes))
  forM_ invalidScores $ \(label, bytes) -> assert label (isLeft (decodeScore bytes))
  assert "closed object rejects duplicate constructed keys"
    (isLeft (scoreFromJson (Object [("form", String "helix"), ("form", String "helix")])))
  putStrLn "Score and JSON boundary tests passed."

assert :: String -> Bool -> IO ()
assert label expected = unless expected (fail label)

invalidSyntax :: [(String, BS.ByteString)]
invalidSyntax =
  [ ("invalid UTF-8", BS.pack [0x22, 0xc0, 0x80, 0x22])
  , ("duplicate escaped object key", "{\"form\":0,\"f\\u006frm\":1}")
  , ("unescaped control character", BS.pack [0x22, 0x09, 0x22])
  , ("lone high surrogate", "\"\\ud800\"")
  , ("lone low surrogate", "\"\\udc00\"")
  , ("mismatched surrogate pair", "\"\\ud800\\u0041\"")
  , ("trailing data", "[]{}")
  , ("trailing comma in array", "[0,]")
  , ("trailing comma in object", "{\"a\":0,}")
  , ("unquoted keys", "{form: 0}")
  , ("hexadecimal numbers", "0x0")
  , ("leading zero", "01")
  , ("leading plus", "+1")
  , ("leading dot", ".1")
  , ("trailing dot", "1.")
  , ("incomplete exponent", "1e+")
  , ("two exponent signs", "1e-+1")
  , ("nan", "NaN")
  , ("infinity", "Infinity")
  , ("overly deep input", BS.replicate 33 91 <> "0" <> BS.replicate 33 93)
  , ("overly deep empty arrays", BS.replicate 33 91 <> BS.replicate 33 93)
  , ("overly long number", BS.replicate 129 49)
  , ("overly long string", "\"" <> BS.replicate 65537 97 <> "\"")
  , ("overly large input", BS.replicate (jsonByteLimit + 1) 32)
  ]

invalidScores :: [(String, BS.ByteString)]
invalidScores =
  [ ("missing form", "{}")
  , ("unknown form", "{\"form\":\"spiral\"}")
  , ("unknown field", "{\"form\":\"helix\",\"heigth\":3}")
  , ("invalid physical core", "{\"form\":\"helix\",\"core\":0}")
  , ("wrong field type", "{\"form\":\"helix\",\"beads\":\"2\"}")
  , ("fractional index near an integer", "{\"form\":\"helix\",\"beads\":2.00000000000000001}")
  , ("huge positive exponent", "{\"form\":\"helix\",\"phase\":1e99999999999999999999}")
  , ("too many beads", "{\"form\":\"helix\",\"strands\":256,\"beads\":2048}")
  , ("too many strands", "{\"form\":\"helix\",\"strands\":65537,\"beads\":1}")
  , ("bad pin tuple length", "{\"form\":\"helix\",\"pins\":[[1,0]]}")
  , ("out-of-range key", "{\"form\":\"helix\",\"pins\":[[2,0,0.2]]}")
  , ("duplicate pins", "{\"form\":\"helix\",\"pins\":[[0,1,0.2],[0,1,0.3]]}")
  , ("duplicate offsets", "{\"form\":\"helix\",\"offsets\":[[0,0.2],[0,0.3]]}")
  , ("out-of-range delay", "{\"form\":\"helix\",\"offsets\":[[0,1000001]]}")
  ]
