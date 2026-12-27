-- | Two original effects built from the same point, attachment and release API.
module Utsuroi.Phenomena.Examples
  ( scaleWake
  , wakeDuration
  , wakeReleaseBeat
  , wakeFlipBeat
  , seedLanterns
  , lanternDuration
  ) where

import Utsuroi (Beat, V3 (..), cross, scale, sub)
import Utsuroi.Phenomena

wakeDuration, wakeReleaseBeat, wakeFlipBeat :: Beat
wakeDuration = 5
wakeReleaseBeat = 2
wakeFlipBeat = wakeReleaseBeat + 0.5

-- | A fish leaves a copy of its luminous scales in the water. The afterimage
-- keeps its silhouette long enough for a single delayed tail stroke.
scaleWake :: Phenomenon
scaleWake = fish <> litWake
  where
    silhouettes = selectMarks makesAfterimage fish
    offspring = branchAt "wake" (Window wakeReleaseBeat wakeDuration) silhouettes
    drifting = releaseAt wakeReleaseBeat wakeFlight offspring
    litWake = mapLooks wakeLight $ retag wakeTag drifting

    makesAfterimage identifier tag = case tag of
      "fish-scale" -> variation 14 identifier "reflection" < 0.84
      "fish-tail" -> True
      "fish-crest" -> True
      "fish-iris" -> True
      _ -> False

    wakeTag _ tag = case tag of
      "fish-tail" -> "wake-fin"
      "fish-crest" -> "wake-crest"
      "fish-iris" -> "wake-eye"
      _ -> "wake-scale"

fish :: Phenomenon
fish = mconcat
  [ mark (pieceId part) (pieceTag part) (Window 0 4.35)
      (fishPoint (piecePoint part)) (fishLight part)
  | part <- bodyScales ++ tailRays ++ crest ++ pectoralFin ++ face
  ]

data Piece = Piece
  { pieceId :: !MarkId
  , pieceTag :: !String
  , piecePoint :: !V3
  , pieceLook :: !Look
  }

bodyScales :: [Piece]
bodyScales =
  [ let layer = fromIntegral row / fromIntegral rows
        stagger = if odd column then 0.034 else 0
        y = spine + width * layer
        z = 0.16 * (1 - layer * layer) - x * 0.045
        point = V3 (x + stagger * abs layer) y z
        rim = abs layer > 0.9
        radius = (0.13 + 0.13 * width) * if rim then 0.78 else 1
        belly = Color 0.48 0.86 0.72
        ridge = Color 0.18 0.63 0.83
        flash = Color 0.98 0.64 0.34
        base = blend ((1 + layer) / 2) belly ridge
        color = if column == 5 && row == 0 then blend 0.72 base flash else base
        look = Look radius color (if rim then 0.72 else 0.9) 0.48
    in piece "scale" [column, row + rows] "fish-scale" point look
  | (column, (x, spine, width, rows)) <- zip [0..] profile
  , row <- [-rows .. rows]
  ]
  where
    profile :: [(Double, Double, Double, Int)]
    profile =
      [ (-1.46, 0.05, 0.105, 1), (-1.16, 0.035, 0.235, 1)
      , (-0.84, 0.04, 0.36, 1), (-0.48, 0.035, 0.48, 2)
      , (-0.10, 0.03, 0.54, 2), (0.27, 0.029, 0.50, 2)
      , (0.61, 0.015, 0.41, 2), (0.9, 0.006, 0.28, 1)
      , (1.14, 0.004, 0.14, 1)
      ]

tailRays :: [Piece]
tailRays =
  [ let point = V3 (-1.49 - along * (0.65 + 0.46 * abs ray))
          (0.05 + along * (0.66 * ray + 0.035) + 0.055 * sin (pi * along))
          (along * (-0.10 + 0.14 * ray))
        color = blend along (Color 0.45 0.9 0.78) (Color 0.91 0.53 0.36)
        look = Look (0.126 - 0.036 * along) color (0.93 - 0.18 * along) 0.64
    in piece "tail" [rayIndex, nodeIndex] "fish-tail" point look
  | (rayIndex, ray) <- zip [0..] [-1, -0.60, -0.13, 0.35, 1]
  , (nodeIndex, along) <- zip [0..] [0.3, 0.55, 0.79, 1]
  ]

crest :: [Piece]
crest =
  [ piece "crest" [index] "fish-crest" (V3 x y 0.025)
      (Look radius (Color 0.52 0.82 1) 0.79 0.58)
  | (index, (x, y, radius)) <- zip [0..]
      [ (-0.79, 0.44, 0.080), (-0.65, 0.63, 0.083), (-0.56, 0.82, 0.071)
      , (-0.39, 0.69, 0.091), (-0.19, 0.57, 0.108), (0.02, 0.53, 0.072)
      ]
  ]

pectoralFin :: [Piece]
pectoralFin =
  [ piece "pectoral" [index] "fish-pectoral" (V3 x y z)
      (Look radius (Color 0.92 0.55 0.39) 0.72 0.47)
  | (index, (x, y, z, radius)) <- zip [0..]
      [ (0.32, -0.15, 0.24, 0.104), (0.17, -0.29, 0.27, 0.090)
      , (0.03, -0.44, 0.22, 0.083), (-0.16, -0.55, 0.17, 0.073)
      , (-0.34, -0.65, 0.08, 0.058)
      ]
  ]

face :: [Piece]
face =
  [ piece "face" [0] "fish-iris" (V3 0.84 0.153 0.32)
      (Look 0.107 (Color 1 0.82 0.48) 1 1.03)
  , piece "face" [1] "fish-pupil" (V3 0.859 0.149 0.365)
      (Look 0.062 (Color 0.028 0.077 0.13) 1 0)
  , piece "face" [2] "fish-glint" (V3 0.88 0.175 0.39)
      (Look 0.029 (Color 1 0.99 0.91) 1 0.79)
  , piece "face" [3] "fish-nose" (V3 1.27 0.064 0.048)
      (Look 0.092 (Color 0.65 0.92 0.82) 0.94 0.43)
  , piece "face" [4] "fish-gill" (V3 0.48 0.003 0.21)
      (Look 0.053 (Color 0.88 0.63 0.34) 0.91 0.69)
  , piece "face" [5] "fish-gill" (V3 0.437 (-0.106) 0.19)
      (Look 0.044 (Color 0.88 0.63 0.34) 0.76 0.58)
  ]

piece :: String -> [Int] -> String -> V3 -> Look -> Piece
piece section indices tag point look =
  Piece (foldl childId (childId (rootId "fish") section) (map show indices)) tag point look

fishPoint :: V3 -> Motion
fishPoint (V3 x y z) = attach fishFrame $ Motion $ \beat ->
  let flex = clamp ((-x + 0.57) / 3.17)
      waveRate = 2 * pi * 0.87
      wave = waveRate * (beat - wakeReleaseBeat) + 1.16 * (x + 2.01)
      px = 0.051 * flex * sin (2 * wave)
      py = (0.031 + 0.38 * flex * flex) * sin wave
      pz = 0.37 * flex * flex * cos wave
      vx = 0.102 * flex * waveRate * cos (2 * wave)
      vy = (0.031 + 0.38 * flex * flex) * waveRate * cos wave
      vz = -0.37 * flex * flex * waveRate * sin wave
  in Kinematics (V3 (x + px) (y + py) (z + pz)) (V3 vx vy vz)

fishFrame :: FrameMotion
fishFrame = rotatingZ swim posture
  where
    swim = Motion $ \beat ->
      let dart = max 0 (beat - 1.63)
          rise = 0.85 * beat - 0.71
      in Kinematics
           (V3 (-4.1 + 1.14 * beat + 1.47 * dart * dart)
                (0.13 + 0.35 * sin rise + 0.11 * dart * dart)
                (0.31 * sin (0.91 * beat) + 0.15 * dart * dart))
           (V3 (1.14 + 2.94 * dart) (0.2975 * cos rise + 0.22 * dart)
                (0.2821 * cos (0.91 * beat) + 0.30 * dart))
    posture beat =
      (0.085 * sin (1.73 * beat - 0.27), 0.14705 * cos (1.73 * beat - 0.27))

fishLight :: Piece -> Beat -> Look
fishLight part beat = original
  { lookColor = blend (0.19 * reflected) (lookColor original) (Color 0.79 0.99 0.95)
  , lookOpacity = lookOpacity original * (1 - ramp 3.7 4.35 beat)
  , lookGlow = lookGlow original * (0.8 + 0.43 * reflected)
  }
  where
    original = pieceLook part
    V3 x y _ = piecePoint part
    shimmer = 6.8 * beat - 2.7 * x + 2.3 * y
    reflected = max 0 (sin shimmer) ^ (3 :: Int)

wakeFlight :: MarkId -> Kinematics -> Motion
wakeFlight identifier initial =
  let scatter = variation 74 identifier "drift" - 0.5
      current = V3 (0.08 + 0.13 * scatter) (0.03 - 0.09 * scatter) (0.17 * scatter)
      drift = damped 6.8 current initial
  in case idParts identifier of
       "fish" : "tail" : _ -> addMotion drift (tailFlick (position initial))
       _ -> drift

tailFlick :: V3 -> Motion
tailFlick releasedPoint = Motion $ \age ->
  let (amount, rate) = flick (age + wakeReleaseBeat)
      angle = -0.94 * amount
      angular = -0.94 * rate
      V3 x y z = releasedPoint `sub` hinge
      rotated = V3 (x * cos angle - y * sin angle) (x * sin angle + y * cos angle) z
  in Kinematics (rotated `sub` V3 x y z) (cross (V3 0 0 angular) rotated)
  where
    hinge = position (atMotion (fishPoint (V3 (-1.49) 0.05 0)) wakeReleaseBeat)

flick :: Beat -> (Double, Double)
flick beat
  | beat <= peak = smoothStep wakeFlipBeat peak beat
  | otherwise = let (value, speed) = smoothStep peak (wakeFlipBeat + 0.52) beat
                in (1 - value, -speed)
  where
    peak = wakeFlipBeat + 0.20

wakeLight :: MarkId -> String -> Beat -> Look -> Look
wakeLight identifier tag beat original = Look radius color opacity glow
  where
    age = beat - wakeReleaseBeat
    fleck = variation 42 identifier "light"
    wave = 0.74 + 0.26 * cos (4.1 * age + 2 * pi * fleck)
    tailPulse = if tag == "wake-fin" then fst (flick beat) else 0
    initial = 0.37 + 0.63 * ramp 0 0.23 age
    fade = 1 - ramp (1.27 + 0.38 * fleck) (wakeDuration - wakeReleaseBeat) age
    radius = lookRadius original * (0.73 + 0.23 * fleck + 0.13 * tailPulse)
    color = blend (0.22 + 0.43 * fleck) (Color 0.49 0.70 1) (Color 0.92 1 0.82)
    opacity = (0.66 + 0.18 * tailPulse) * initial * wave * fade
    glow = (0.73 + 0.42 * fleck + 0.45 * tailPulse) * initial * fade

lanternDuration :: Beat
lanternDuration = 5

-- | An opening lantern sheds coloured seeds at different beats. Their
-- inherited momentum arcs into a slow current through a baked force field.
seedLanterns :: Phenomenon
seedLanterns = lantern <> mconcat [releaseSeed index source | (index, source) <- zip [0..] seedSources]
  where
    lantern = mconcat [lanternPetal tier index | (tier, count) <- lanternTiers, index <- [0 .. count - 1]]
    seedSources = [lanternPetal tier index | (tier, count) <- drop 1 lanternTiers, index <- [0 .. count - 1]]

lanternTiers :: [(Int, Int)]
lanternTiers = [(0, 6), (1, 8), (2, 8), (3, 6)]

lanternPetal :: Int -> Int -> Phenomenon
lanternPetal tier index = mark identifier "lantern" (Window 0 4.5) motion look
  where
    identifier = childId (childId (rootId "lantern") (show tier)) (show index)
    count = if tier == 0 || tier == 3 then 6 else 8
    azimuth = 2 * pi * fromIntegral index / (count :: Double) + 0.41 * fromIntegral tier
    height = (fromIntegral tier - 1.5) * 0.31
    spread = 0.84 - 0.29 * abs (fromIntegral tier - 1.5)
    motion = attach (translating lanternAscent) $ Motion $ \beat ->
      let spin = 1.8 + 0.13 * fromIntegral tier
          phase = azimuth + spin * beat
          opening = 1 - exp (-0.93 * beat)
          openingRate = 0.93 * exp (-0.93 * beat)
          radius = spread * (0.44 + 1.08 * opening)
          rate = 1.08 * spread * openingRate
          yaw = 0.5 + height * 0.3
          cp = cos phase
          sp = sin phase
      in Kinematics
           (V3 (radius * cp) (height + yaw * radius * sp) (0.79 * radius * sp))
           (V3 (rate * cp - radius * spin * sp)
                (yaw * (rate * sp + radius * spin * cp))
                (0.79 * (rate * sp + radius * spin * cp)))
    look beat = Look (0.088 + 0.062 * gleam) color (0.86 * life) (0.59 + gleam * life)
      where
        gleam = 0.5 + 0.5 * cos (azimuth + 2.9 * beat)
        life = 1 - ramp 3.05 4.5 beat
        color = blend gleam (Color 0.85 0.28 0.53) (Color 1 0.83 0.49)

lanternAscent :: Motion
lanternAscent = Motion $ \beat ->
  let rise = 1 - exp (-0.81 * beat)
  in Kinematics (V3 (0.39 * sin (0.92 * beat)) (-1.47 + 2.36 * rise) 0)
                (V3 (0.3588 * cos (0.92 * beat)) (1.9116 * exp (-0.81 * beat)) 0)

releaseSeed :: Int -> Phenomenon -> Phenomenon
releaseSeed index source = mapLooks seedLight $ retag (\_ _ -> "lantern-seed") flight
  where
    birth = 0.95 + 0.11 * fromIntegral index
    child = branchAt "seed" (Window birth lanternDuration) source
    flight = case prepareReleaseAt birth bakeSeed child of
      Right ready -> ready
      Left _ -> releaseAt birth (\_ -> ballistic (V3 0 0 0)) child

    bakeSeed identifier initial = bakeMotion 240 (1 / 60) field initial
      where
        hue = variation 306 identifier "hue"
        target = ballistic (V3 0 0 0) (Kinematics (position initial) (V3 0 (-0.14) 0))
        orbit = Field $ \age state ->
          let lever = position state `sub` position (atMotion target age)
          in scale (0.52 + 0.19 * sin (2.8 * age)) (cross (V3 0 0 1) lever)
        field = orbit <> springTo 0.31 target <> linearDrag 0.7 (V3 0 0.17 0)
                <> uniformField (V3 (0.35 - 0.42 * hue) (-0.24) (0.12 * hue))

    seedLight identifier _ beat original = Look size tint (0.91 * fade) (1.27 * fade)
      where
        hue = variation 306 identifier "hue"
        age = beat - birth
        fade = (0.53 + 0.47 * ramp 0 0.23 age) * (1 - ramp (birth + 0.6) lanternDuration beat)
        size = lookRadius original * (0.72 + 0.1 * cos (hue + 6.7 * age))
        tint = blend hue (Color 1 0.43 0.28) (Color 0.94 0.74 1)

clamp :: Double -> Double
clamp value = min 1 (max 0 value)

blend :: Double -> Color -> Color -> Color
blend amount (Color r g b) (Color r' g' b') =
  let lerp start end = start + amount * (end - start)
  in Color (lerp r r') (lerp g g') (lerp b b')

ramp :: Beat -> Beat -> Beat -> Double
ramp start end beat = fst (smoothStep start end beat)

smoothStep :: Beat -> Beat -> Beat -> (Double, Double)
smoothStep start end beat =
  let progress = clamp ((beat - start) / (end - start))
  in (progress * progress * (3 - 2 * progress), 6 * progress * (1 - progress) / (end - start))
