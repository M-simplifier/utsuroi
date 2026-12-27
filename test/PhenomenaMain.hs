module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (die)
import Utsuroi (Beat, V3 (..), norm, scale, sub)
import Utsuroi.Phenomena
import Utsuroi.Phenomena.Examples

main :: IO ()
main = do
  attachment
  composition
  release
  fixedHistory
  exampleScenes
  putStrLn "Phenomena tests passed."

attachment :: IO ()
attachment = do
  let origin = ballistic zero (Kinematics (V3 3 4 5) (V3 2 0 0))
      local = ballistic zero (Kinematics (V3 2 1 2) (V3 0.5 0.3 (-0.4)))
      attached = attach (rotatingZ origin (\beat -> (2 * beat, 2))) local
      state0 = atMotion attached 0
  assert "rotating attachment position" (position state0 == V3 5 5 7)
  assert "rotating attachment includes tangential velocity"
    (nearVector 1e-12 (velocity state0) (V3 0.5 4.3 (-0.4)))
  assert "translation is pointwise addition"
    (atMotion (attach (translating origin) local) 0.87 == atMotion (addMotion origin local) 0.87)
  forM_ [0, 0.125, 0.5, 3.2] $ \beat ->
    assert "attached velocity agrees with position derivative"
      (nearVector 2e-8 (velocity (atMotion attached beat)) (derivative attached beat))

composition :: IO ()
composition = do
  let parent = rootId "parent"
      child = childId parent "drop"
      independent = rootId "independent"
      root = mark parent "root" (Window 1 2) (stationary zero) (const transparent)
      other = mark independent "other" (Window 0 3) (stationary zero) (const transparent)
      branch = branchAt "drop" (Window 1.5 2.25) root
      combined = root <> other <> branch
      delayed = delayMarks (\identifier -> if identifier == child then 0.5 else 0) combined
      emptyWindow = mark (rootId "empty") "empty" (Window 2 2) (stationary zero) (const transparent)
      replacement = mark parent "replacement" (Window 0 3) (stationary zero) (const transparent)
  assert "birth inclusive, transparent marks present" (ids (root <> other) 1 == [independent, parent])
  assert "end exclusive" (ids root 2 == [])
  assert "seeking before birth gives no sample" (ids root 0.999 == [])
  assert "nonfinite queries have no samples"
    (all (null . ids combined) [0 / 0, 1 / 0, -1 / 0])
  assert "empty windows emit neither marks nor events"
    (null (ids emptyWindow 2) && null (phenomenonEvents emptyWindow))
  assert "branch appends an ID, starts where it can see the parent, and outlives it"
    (ids branch 1.499 == [] && ids branch 1.5 == [child]
      && ids branch 2 == [child] && null (ids branch 2.25)
      && null (phenomenonEvents (branchAt "drop" (Window 2 3) root)))
  assert "per-ID half-beat delay shifts just the child"
    (ids delayed 1.5 == [independent, parent] && ids delayed 2 == [independent, child]
      && ids delayed 2.75 == [independent])
  assert "namespaces allow independent overlays"
    (map idParts (ids (scope "a" root <> scope "b" root) 1) == [["a", "parent"], ["b", "parent"]])
  assert "duplicate ID has one left-biased track for the whole window"
    (map markTag (samplePhenomenon (root <> replacement) 1) == ["root"]
      && null (ids (root <> replacement) 0))
  assert "overlay is associative and empty is its identity"
    (all (\beat -> samplePhenomenon ((root <> replacement) <> other) beat
                    == samplePhenomenon (mempty <> root <> (replacement <> other) <> mempty) beat)
         [0, 1, 1.5, 2, 2.9, 4])
  assert "keyed variation is bounded, repeatable and depends on identity and channel"
    (let value = variation 404 child "hue"
     in value >= 0 && value < 1 && value == variation 404 child "hue"
        && value /= variation 404 child "other channel" && value /= variation 404 parent "hue"
        && variation 404 (childId (rootId "ab") "c") "hue"
           /= variation 404 (childId (rootId "a") "bc") "hue")

release :: IO ()
release = do
  let identifier = rootId "traveller"
      source = ballistic zero (Kinematics (V3 3 0 0) (V3 1 1 0))
      root = mark identifier "traveller" (Window 1 4) source (const transparent)
      continuation _ _ = ballistic (V3 0 (-2) 0) (Kinematics (V3 92 17 (-1)) (V3 (-8) 4 2))
      detached = releaseAt 2 continuation root
      delayed = delayMarks (const 0.5) detached
      edited = releaseAt 1.75 (\_ -> ballistic zero) detached
  before <- requireMark identifier detached 1.75
  boundary <- requireMark identifier detached 2
  after <- requireMark identifier detached 2.5
  assert "pre-release motion unchanged" (markMotion before == atMotion source 1.75)
  assert "release inherits exact position and velocity" (markMotion boundary == atMotion source 2)
  assert "continuation is anchored even when authored with a different origin and velocity"
    (markMotion after == Kinematics (V3 5.5 2.25 0) (V3 1 0 0))
  assert "delaying a mark shifts its release, position and velocity together"
    (samplePhenomenon delayed 3 == [after]
      && timeline delayed == [(1.5, Born), (2.5, Released), (4.5, Ended)])
  assert "an earlier release replaces future release history"
    (timeline edited == [(1, Born), (1.75, Released), (4, Ended)])
  assert "birth and release can coincide, birth event first"
    (timeline (releaseAt 1 continuation root) == [(1, Born), (1, Released), (4, Ended)])
  assert "a release at end has no track"
    (timeline (releaseAt 4 continuation root) == [(1, Born), (4, Ended)])
  let checked _ = bakeMotion 0 0.1 mempty
  assert "checked release propagates a failed continuation" $ case prepareReleaseAt 2 checked root of
    Left InvalidStepCount -> True
    _ -> False
  assert "checked release skips a track outside its window" $ case prepareReleaseAt 0 checked root of
    Right ready -> timeline ready == timeline root
    Left _ -> False

fixedHistory :: IO ()
fixedHistory = do
  let initial = Kinematics (V3 2 4 (-3)) (V3 1 2 (-1))
      gravity = V3 0 (-3.8) 0.25
      analytical = ballistic gravity initial
      force = uniformField gravity
  baked <- requireRight (bakeMotion 120 (1 / 120) force initial)
  forM_ [0, 1 / 120, 0.127, 0.5, 0.999, 1] $ \beat -> do
    let Kinematics point speed = atMotion baked beat
        Kinematics expected expectedSpeed = atMotion analytical beat
    assert "constant acceleration reaches analytical position and velocity"
      (nearVector 1e-11 point expected && nearVector 1e-11 speed expectedSpeed)
  assert "outside history continues from boundary at its speed"
    (atMotion baked (-1) == Kinematics (V3 1 2 (-2)) (velocity initial)
      && nearVector 1e-11 (position (atMotion baked 2))
           (position (atMotion (ballistic zero (atMotion analytical 1)) 1)))
  assert "fixed stepping uses local clock and a reproducible grid"
    (let beats = [0.122, 0.413, 0.901, 1]
     in map (atMotion baked) beats == reverse (map (atMotion baked) (reverse beats)))
  assert "Hermite position has the velocity reported between steps"
    (nearVector 2e-8 (derivative baked 0.357) (velocity (atMotion baked 0.357)))
  let wind = V3 0.47 0 0
      dragField = linearDrag 1.6 wind
      dampedMotion = damped 1.6 wind initial
  coarse <- requireRight (bakeMotion 8 (1 / 8) dragField initial)
  fine <- requireRight (bakeMotion 16 (1 / 16) dragField initial)
  let errorOf motion = norm (position (atMotion motion 1) `sub` position (atMotion dampedMotion 1))
  assert "halving the drag step improves the position error by over threefold"
    (3 * errorOf fine < errorOf coarse)
  assert "a nonfinite state is rejected during baking"
    (case bakeMotion 1 0.1 (uniformField (V3 (0 / 0) 0 0)) initial of
       Left (NonFiniteState 1) -> True
       _ -> False)

exampleScenes :: IO ()
exampleScenes = do
  let fishAtRelease = samplePhenomenon scaleWake wakeReleaseBeat
      live = Map.fromList [(markId sample, sample) | sample <- fishAtRelease, not (isWake sample)]
      children = filter isWake fishAtRelease
      stateByChild = Map.fromList [(childId key "wake", markMotion sample) | (key, sample) <- Map.toList live]
      isWake = (`elem` ["wake-scale", "wake-fin", "wake-crest", "wake-eye"]) . markTag
      tailTip = foldl childId (rootId "fish") ["tail", "4", "3", "wake"]
      markHeight sample = let V3 _ y _ = position (markMotion sample) in y
  assert "fish is present before a substantial wake is born"
    (Map.size live > 55 && length children > 35
      && all (not . isWake) (samplePhenomenon scaleWake (wakeReleaseBeat - 0.001)))
  assert "every scale in the wake inherits its precise parent state"
    (all (\sample -> Map.lookup (markId sample) stateByChild == Just (markMotion sample)) children)
  assert "tail flick is scheduled half a beat after release" (wakeFlipBeat - wakeReleaseBeat == 0.5)
  beforeFlick <- requireMark tailTip scaleWake wakeFlipBeat
  peakFlick <- requireMark tailTip scaleWake (wakeFlipBeat + 0.2)
  afterFlick <- requireMark tailTip scaleWake (wakeFlipBeat + 0.65)
  assert "wake tail rises visibly at its single beat accent and settles"
    (markHeight peakFlick > markHeight beforeFlick + 0.7
      && abs (markHeight beforeFlick - markHeight afterFlick) < 0.14)
  assert "sample window finishes both scenes" (null (ids scaleWake wakeDuration) && null (ids seedLanterns lanternDuration))
  let seedReleases = [eventBeat event | event <- phenomenonEvents seedLanterns, eventAction event == Released]
  assert "lantern releases seeds at distinct times and seeds outlast their parent"
    (length seedReleases == 22 && Set.size (Set.fromList seedReleases) == 22
      && not (null (ids seedLanterns 4.7))
      && all ((== "lantern-seed") . markTag) (samplePhenomenon seedLanterns 4.7))
  forM_ [scaleWake, seedLanterns] $ \effect ->
    forM_ [0, 0.395, 0.781, 1.2, 2, 2.75, 3.2, 4.87] $ \beat -> do
      let samples = samplePhenomenon effect beat
      assert "demo marks are finite and have unique IDs" (all validSample samples
        && length samples == Set.size (Set.fromList (ids effect beat)))

validSample :: Mark -> Bool
validSample sample =
  let Kinematics (V3 x y z) (V3 vx vy vz) = markMotion sample
      Look radius (Color r g b) opacity glow = markLook sample
  in all (\n -> not (isNaN n || isInfinite n)) [x, y, z, vx, vy, vz, radius, r, g, b, opacity, glow]
       && all (\n -> n >= 0 && n <= 1) [opacity, r, g, b] && radius > 0 && glow >= 0

ids :: Phenomenon -> Beat -> [MarkId]
ids effect = map markId . samplePhenomenon effect

timeline :: Phenomenon -> [(Beat, EventAction)]
timeline = map (\event -> (eventBeat event, eventAction event)) . phenomenonEvents

derivative :: Motion -> Beat -> V3
derivative motion beat =
  scale 50000 (position (atMotion motion (beat + 1e-5)) `sub` position (atMotion motion (beat - 1e-5)))

nearVector :: Double -> V3 -> V3 -> Bool
nearVector tolerance left right = norm (left `sub` right) <= tolerance

transparent :: Look
transparent = Look 0.1 (Color 1 1 1) 0 0

zero :: V3
zero = V3 0 0 0

assert :: String -> Bool -> IO ()
assert label condition = unless condition (die label)

requireMark :: MarkId -> Phenomenon -> Beat -> IO Mark
requireMark identifier effect beat = case find ((== identifier) . markId) (samplePhenomenon effect beat) of
  Just sample -> pure sample
  Nothing -> die ("Missing mark " <> show identifier <> " at beat " <> show beat)

requireRight :: Show err => Either err a -> IO a
requireRight (Right result) = pure result
requireRight (Left problem) = die (show problem)
