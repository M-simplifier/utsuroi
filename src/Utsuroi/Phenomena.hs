-- | Keyed, seekable 3D effects. Time is in beats, positions in metres and
-- velocities in metres per beat, in the same right-handed Y-up space as scores.
module Utsuroi.Phenomena
  ( Kinematics (..)
  , Motion (..)
  , stationary
  , ballistic
  , damped
  , addMotion
  , Frame (..)
  , FrameMotion (..)
  , translating
  , rotatingZ
  , attach
  , Field (..)
  , uniformField
  , linearDrag
  , springTo
  , IntegrationError (..)
  , bakeMotion
  , MarkId
  , rootId
  , childId
  , idParts
  , variation
  , Color (..)
  , Look (..)
  , Mark (..)
  , Window (..)
  , Phenomenon
  , mark
  , scope
  , selectMarks
  , retag
  , mapLooks
  , delayMarks
  , branchAt
  , releaseAt
  , prepareReleaseAt
  , samplePhenomenon
  , EventAction (..)
  , PhenomenonEvent (..)
  , phenomenonEvents
  ) where

import Data.Array (Array, (!), listArray)
import Data.Bits (shiftR, xor)
import Data.Char (ord)
import Data.Functor.Identity (Identity (..))
import Data.List (findIndex, scanl', sortOn)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Utsuroi (Beat, V3 (..), add, cross, scale, sub)

data Kinematics = Kinematics
  { position :: !V3
  , velocity :: !V3
  }
  deriving (Eq, Show)

-- | A point and its derivative as functions of the same finite time.
newtype Motion = Motion { atMotion :: Beat -> Kinematics }

stationary :: V3 -> Motion
stationary point = Motion (const (Kinematics point zero))

-- | Motion from the supplied state at beat zero, under constant acceleration.
ballistic :: V3 -> Kinematics -> Motion
ballistic acceleration (Kinematics origin speed) = Motion $ \beat ->
  Kinematics
    (origin `add` scale beat speed `add` scale (0.5 * beat * beat) acceleration)
    (speed `add` scale beat acceleration)

-- | Exponential convergence toward a current velocity. A positive rate is
-- the drag coefficient per beat. A nonpositive rate preserves velocity.
damped :: Double -> V3 -> Kinematics -> Motion
damped rate current initial@(Kinematics origin speed)
  | not (finite rate) || rate <= 0 = ballistic zero initial
  | otherwise = Motion $ \beat ->
      let relative = speed `sub` current
          dragAge = rate * beat
          decay = exp (negate dragAge)
          -- Series near zero keeps the travel integral accurate at release.
          travel
            | abs dragAge < 1e-4 = beat * (1 - dragAge / 2 + dragAge * dragAge / 6)
            | otherwise = (1 - decay) / rate
      in Kinematics
           (origin `add` scale beat current `add` scale travel relative)
           (current `add` scale decay relative)

addMotion :: Motion -> Motion -> Motion
addMotion (Motion left) (Motion right) = Motion $ \beat ->
  let Kinematics leftPoint leftSpeed = left beat
      Kinematics rightPoint rightSpeed = right beat
  in Kinematics (leftPoint `add` rightPoint) (leftSpeed `add` rightSpeed)

-- | A rigid frame with orthonormal axes in world coordinates. Angular
-- velocity is also in world coordinates, in radians per beat.
data Frame = Frame
  { frameOrigin :: !Kinematics
  , frameX :: !V3
  , frameY :: !V3
  , frameZ :: !V3
  , frameAngularVelocity :: !V3
  }
  deriving (Eq, Show)

newtype FrameMotion = FrameMotion { atFrame :: Beat -> Frame }

translating :: Motion -> FrameMotion
translating motion = rotatingZ motion (const (0, 0))

-- | Rotate about local Z by a supplied angle in radians and its derivative.
rotatingZ :: Motion -> (Beat -> (Double, Double)) -> FrameMotion
rotatingZ (Motion origin) angleAt = FrameMotion $ \beat ->
  let (angle, angularSpeed) = angleAt beat
      c = cos angle
      s = sin angle
  in Frame (origin beat) (V3 c s 0) (V3 (-s) c 0) (V3 0 0 1) (V3 0 0 angularSpeed)

-- | Bind a local motion to a frame. The result includes the frame's linear
-- velocity, its angular contribution and the transformed local velocity.
attach :: FrameMotion -> Motion -> Motion
attach (FrameMotion frameAt) (Motion localAt) = Motion $ \beat ->
  let Frame (Kinematics origin originSpeed) xAxis yAxis zAxis angular = frameAt beat
      Kinematics localPoint localSpeed = localAt beat
      rotate (V3 x y z) = scale x xAxis `add` scale y yAxis `add` scale z zAxis
      displacement = rotate localPoint
  in Kinematics
       (origin `add` displacement)
       (originSpeed `add` cross angular displacement `add` rotate localSpeed)

-- | An acceleration field in metres per beat squared. The time passed by
-- 'bakeMotion' is elapsed time from the initial state. Fields add pointwise.
newtype Field = Field { accelerationAt :: Beat -> Kinematics -> V3 }

instance Semigroup Field where
  Field left <> Field right = Field $ \beat state -> left beat state `add` right beat state

instance Monoid Field where
  mempty = uniformField zero

uniformField :: V3 -> Field
uniformField acceleration = Field (\_ _ -> acceleration)

-- | Accelerate toward the supplied current velocity with a coefficient per beat.
linearDrag :: Double -> V3 -> Field
linearDrag rate current = Field $ \_ state -> scale rate (current `sub` velocity state)

-- | Accelerate toward a moving target, with stiffness in inverse beats squared.
springTo :: Double -> Motion -> Field
springTo stiffness target = Field $ \beat state ->
  scale stiffness (position (atMotion target beat) `sub` position state)

data IntegrationError
  = InvalidStepCount
  | InvalidStepDuration
  | InvalidHistoryDuration
  | NonFiniteState !Int
  deriving (Eq, Show)

-- | Bake one finite history with explicit midpoint steps and sample it with
-- piecewise cubic Hermite interpolation. Grid states keep their velocities.
-- Outside the history the boundary states continue at constant velocity.
-- Construction is O(steps) in time and space. Sampling is O(1).
bakeMotion :: Int -> Beat -> Field -> Kinematics -> Either IntegrationError Motion
bakeMotion steps step field initial
  | steps < 1 || steps == maxBound = Left InvalidStepCount
  | not (finite step) || step <= 0 = Left InvalidStepDuration
  | not (finite duration) = Left InvalidHistoryDuration
  | Just index <- findIndex (not . finiteState) states = Left (NonFiniteState index)
  | otherwise = history `seq` Right (Motion sampleHistory)
  where
    duration = fromIntegral steps * step
    states = scanl' advance initial [0 .. steps - 1]
    history :: Array Int Kinematics
    history = listArray (0, steps) states
    advance state index = midpointStep step field (fromIntegral index * step) state
    sampleHistory beat
      | not (finite beat) = initial
      | beat < 0 = atMotion (ballistic zero initial) beat
      | beat >= duration = atMotion (ballistic zero (history ! steps)) (beat - duration)
      | otherwise =
          let index = min (steps - 1) (floor (beat / step))
              fraction = (beat - fromIntegral index * step) / step
          in hermite step fraction (history ! index) (history ! (index + 1))

midpointStep :: Beat -> Field -> Beat -> Kinematics -> Kinematics
midpointStep step (Field field) beat state@(Kinematics point speed) =
  let half = step / 2
      middleSpeed = speed `add` scale half (field beat state)
      middle = Kinematics (point `add` scale half speed) middleSpeed
  in Kinematics
       (point `add` scale step middleSpeed)
       (speed `add` scale step (field (beat + half) middle))

hermite :: Beat -> Double -> Kinematics -> Kinematics -> Kinematics
hermite step t (Kinematics start startSpeed) (Kinematics end endSpeed) =
  let t2 = t * t
      t3 = t2 * t
      delta = end `sub` start
      point = start
        `add` scale (3 * t2 - 2 * t3) delta
        `add` scale (step * (t3 - 2 * t2 + t)) startSpeed
        `add` scale (step * (t3 - t2)) endSpeed
      speed = scale ((6 * t - 6 * t2) / step) delta
        `add` scale (3 * t2 - 4 * t + 1) startSpeed
        `add` scale (3 * t2 - 2 * t) endSpeed
  in Kinematics point speed

newtype MarkId = MarkId [String]
  deriving (Eq, Ord, Show)

rootId :: String -> MarkId
rootId label = MarkId [label]

childId :: MarkId -> String -> MarkId
childId (MarkId labels) label = MarkId (labels ++ [label])

idParts :: MarkId -> [String]
idParts (MarkId labels) = labels

-- | A deterministic value in @[0,1)@ keyed by seed, full ID and channel.
-- Adding another mark or sampling in a different order leaves it alone.
variation :: Word64 -> MarkId -> String -> Double
variation seed (MarkId labels) channel =
  let mixed = mix64 (List.foldl' hashLabel (14695981039346656037 `xor` seed) (channel : labels))
  in fromIntegral (mixed `shiftR` 11) / 9007199254740992
  where
    hashLabel value label = hashUnit (List.foldl' hashChar value label) 0x110000
    hashChar value char = hashUnit value (fromIntegral (ord char))
    hashUnit value unit = (value `xor` unit) * 1099511628211
    mix64 value =
      let first = (value `xor` (value `shiftR` 30)) * 0xbf58476d1ce4e5b9
          second = (first `xor` (first `shiftR` 27)) * 0x94d049bb133111eb
      in second `xor` (second `shiftR` 31)

-- | sRGB channels in @[0,1]@.
data Color = Color !Double !Double !Double
  deriving (Eq, Show)

data Look = Look
  { lookRadius :: !Double
  , lookColor :: !Color
  , lookOpacity :: !Double
  , lookGlow :: !Double
  }
  deriving (Eq, Show)

data Mark = Mark
  { markId :: !MarkId
  , markTag :: !String
  , markMotion :: !Kinematics
  , markLook :: !Look
  }
  deriving (Eq, Show)

-- | Active on @[birth, end)@. Zero, inverted and nonfinite windows are empty.
data Window = Window
  { birthBeat :: !Beat
  , endBeat :: !Beat
  }
  deriving (Eq, Show)

data Track = Track
  { trackWindow :: !Window
  , trackTag :: !String
  , trackMotion :: Motion
  , trackLook :: Beat -> Look
  , trackReleases :: [Beat]
  }

newtype Phenomenon = Phenomenon (Map.Map MarkId Track)

-- | Overlay keyed tracks. For the same ID the left operand wins, including
-- its entire window. Use 'scope' to give independent copies distinct IDs.
instance Semigroup Phenomenon where
  Phenomenon left <> Phenomenon right = Phenomenon (Map.union left right)

instance Monoid Phenomenon where
  mempty = Phenomenon Map.empty

-- | Add one mark. Motion and look receive scene time. The tag is for the
-- consumer of the samples, for example to choose a drawing primitive.
mark :: MarkId -> String -> Window -> Motion -> (Beat -> Look) -> Phenomenon
mark identifier tag window motion look
  | validWindow window = Phenomenon (Map.singleton identifier (Track window tag motion look []))
  | otherwise = mempty

scope :: String -> Phenomenon -> Phenomenon
scope label (Phenomenon tracks) =
  Phenomenon (Map.mapKeysMonotonic (\(MarkId labels) -> MarkId (label : labels)) tracks)

selectMarks :: (MarkId -> String -> Bool) -> Phenomenon -> Phenomenon
selectMarks keep (Phenomenon tracks) =
  Phenomenon (Map.filterWithKey (\identifier track -> keep identifier (trackTag track)) tracks)

retag :: (MarkId -> String -> String) -> Phenomenon -> Phenomenon
retag change (Phenomenon tracks) = Phenomenon (Map.mapWithKey changeTag tracks)
  where
    changeTag identifier track = track { trackTag = change identifier (trackTag track) }

mapLooks :: (MarkId -> String -> Beat -> Look -> Look) -> Phenomenon -> Phenomenon
mapLooks change (Phenomenon tracks) = Phenomenon (Map.mapWithKey changeLook tracks)
  where
    changeLook identifier track = track
      { trackLook = \beat -> change identifier (trackTag track) beat (trackLook track beat) }

-- | Delay each whole track, including its window, motion, look and releases.
-- A positive value delays. A shift that yields an empty window drops the track.
delayMarks :: (MarkId -> Beat) -> Phenomenon -> Phenomenon
delayMarks delay (Phenomenon tracks) = Phenomenon (Map.mapMaybeWithKey shiftTrack tracks)
  where
    shiftTrack identifier track
      | validWindow shifted = Just track
          { trackWindow = shifted
          , trackMotion = Motion (atMotion (trackMotion track) . subtract amount)
          , trackLook = trackLook track . subtract amount
          , trackReleases = map (+ amount) (trackReleases track)
          }
      | otherwise = Nothing
      where
        amount = delay identifier
        Window birth end = trackWindow track
        shifted = Window (birth + amount) (end + amount)

-- | Copy the marks present at the new window's birth. The child IDs append
-- a path component. Each clone starts out following its parent's motion and
-- look with a new lifetime, so its path can then be released independently.
branchAt :: String -> Window -> Phenomenon -> Phenomenon
branchAt label window (Phenomenon tracks)
  | validWindow window = Phenomenon $ Map.fromList
      [ (childId identifier label, track
          { trackWindow = window
          , trackReleases = filter (activeAt window) (trackReleases track)
          })
      | (identifier, track) <- Map.toAscList tracks
      , activeAt (trackWindow track) (birthBeat window)
      ]
  | otherwise = mempty

-- | Release currently present tracks into new motions. The continuation
-- receives the state at the release beat. It runs in elapsed time, with
-- its initial position and velocity anchored to that state.
releaseAt :: Beat -> (MarkId -> Kinematics -> Motion) -> Phenomenon -> Phenomenon
releaseAt beat continuation = runIdentity . prepareReleaseAt beat
  (\identifier state -> Identity (continuation identifier state))

-- | Variant for continuations built with a checked operation such as
-- 'bakeMotion'. A release at birth is valid. Programming a release earlier
-- than an existing release replaces that track's later motion and events.
prepareReleaseAt
  :: Applicative f
  => Beat -> (MarkId -> Kinematics -> f Motion) -> Phenomenon -> f Phenomenon
prepareReleaseAt beat continuation (Phenomenon tracks) =
  Phenomenon <$> Map.traverseWithKey change tracks
  where
    change identifier track
      | activeAt (trackWindow track) beat =
          let previous = trackMotion track
              initial = atMotion previous beat
          in splice track previous initial <$> continuation identifier initial
      | otherwise = pure track

    splice track previous initial next = track
      { trackMotion = Motion $ \now ->
          if now <= beat then atMotion previous now else afterRelease (now - beat)
      , trackReleases = takeWhile (< beat) (trackReleases track) ++ [beat]
      }
      where
        Kinematics startPoint startSpeed = atMotion next 0
        originShift = position initial `sub` startPoint
        speedShift = velocity initial `sub` startSpeed
        afterRelease elapsed =
          let Kinematics point speed = atMotion next elapsed
          in Kinematics (point `add` originShift `add` scale elapsed speedShift)
                        (speed `add` speedShift)

-- | Sample in ascending ID order. Transparent marks remain in the result.
-- Only finite scene times belong to any window.
samplePhenomenon :: Phenomenon -> Beat -> [Mark]
samplePhenomenon (Phenomenon tracks) beat =
  [ Mark identifier (trackTag track) (atMotion (trackMotion track) beat) (trackLook track beat)
  | (identifier, track) <- Map.toAscList tracks
  , activeAt (trackWindow track) beat
  ]

data EventAction = Born | Released | Ended
  deriving (Eq, Ord, Show)

data PhenomenonEvent = PhenomenonEvent
  { eventBeat :: !Beat
  , eventId :: !MarkId
  , eventAction :: !EventAction
  }
  deriving (Eq, Show)

-- | Lifecycle events, sorted by beat, ID and action. A child created by
-- 'branchAt' records its parent in the ID path.
phenomenonEvents :: Phenomenon -> [PhenomenonEvent]
phenomenonEvents (Phenomenon tracks) = sortOn order
  [ PhenomenonEvent beat identifier action
  | (identifier, track) <- Map.toAscList tracks
  , let Window birth end = trackWindow track
  , (beat, action) <- (birth, Born) : (end, Ended)
      : [(release, Released) | release <- trackReleases track,
                               activeAt (trackWindow track) release]
  ]
  where
    order event = (eventBeat event, eventId event, eventAction event)

validWindow :: Window -> Bool
validWindow (Window birth end) = finite birth && finite end && birth < end

activeAt :: Window -> Beat -> Bool
activeAt (Window birth end) beat = birth <= beat && beat < end

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

finiteState :: Kinematics -> Bool
finiteState (Kinematics point speed) = finiteVector point && finiteVector speed
  where
    finiteVector (V3 x y z) = finite x && finite y && finite z

zero :: V3
zero = V3 0 0 0
