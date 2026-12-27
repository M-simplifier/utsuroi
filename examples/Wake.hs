{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Text as Text
import System.IO (hSetBinaryMode, stdout)
import Utsuroi (Beat, V3 (..))
import Utsuroi.Json.Value (Json (..), decimal, encodeJson)
import Utsuroi.Phenomena
import Utsuroi.Phenomena.Examples

main :: IO ()
main = do
  hSetBinaryMode stdout True
  BS.putStr (encodeJson scenes)
  BS.putStr "\n"

scenes :: Json
scenes = Object
  [ ("scaleWake", scene wakeDuration scaleWake
      [("release", decimal wakeReleaseBeat), ("tailFlip", decimal wakeFlipBeat)])
  , ("seedLanterns", scene lanternDuration seedLanterns [])
  ]

scene :: Beat -> Phenomenon -> [(Text.Text, Json)] -> Json
scene duration effect cues = Object
  [ ("duration", decimal duration)
  , ("cues", Object cues)
  , ("frames", Array [frame (duration * fromIntegral tick / fromIntegral subdivisions)
                     | tick <- [0 .. subdivisions]])
  ]
  where
    subdivisions = 80 :: Int
    frame beat = Object
      [ ("beat", decimal beat)
      , ("marks", Array (map renderMark (samplePhenomenon effect beat)))
      ]

renderMark :: Mark -> Json
renderMark sample =
  let V3 x y z = position (markMotion sample)
      Look radius (Color r g b) opacity glow = markLook sample
  in Object
       [ ("id", Array (map (String . Text.pack) (idParts (markId sample))))
       , ("tag", String (Text.pack (markTag sample)))
       , ("xyz", Array (map rounded [x, y, z]))
       , ("rgb", Array (map rounded [r, g, b]))
       , ("radius", rounded radius)
       , ("opacity", rounded opacity)
       , ("glow", rounded glow)
       ]
  where
    rounded n
      | isNaN n || isInfinite n = decimal n
      | otherwise = decimal (fromInteger (round (n * 10000)) / 10000)
