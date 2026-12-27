-- | Schedule a score once. Forecast and afterglow carry no collision.
-- All windows are half open. The score's local beat is zero at 'onset'.
module Utsuroi.Cue
  ( Cue, cue, arrayCue, onset, end, Role(..), Stage(..), Light(..)
  , stageAt, lights, activeSegments, interval, candidateSegments
  ) where

import Utsuroi
import Utsuroi.Array (Formation, sampleArray)
import qualified Utsuroi.Spatial as Spatial

-- | In a decorative score the live core is visible but never solid.
data Role = Solid | Decorative deriving (Eq,Show)
data Stage = Forecast | Live | Afterglow deriving (Eq,Show)
data Cue = Cue !(Beat -> [Bead]) !Role !Beat !Beat !Beat !Beat Spatial.Index

-- | Score, role, start of live motion, lead-in, live duration, fade-out.
-- The 'Score' itself keeps moving in all three phases.
cue :: Score -> Role -> Beat -> Beat -> Beat -> Beat -> Either String Cue
cue s role start lead duration fade = do
  p <- compile s
  schedule (frame p) (Spatial.scores s p) role start lead duration fade

-- | A line, fan or custom placement on the same half-open timeline.
arrayCue :: Formation -> Role -> Beat -> Beat -> Beat -> Beat -> Either String Cue
arrayCue f = schedule (sampleArray f) (Spatial.arrays f)

schedule :: (Beat -> [Bead]) -> Spatial.Index -> Role -> Beat -> Beat -> Beat -> Beat -> Either String Cue
schedule p space role start lead duration fade = do
  let a = start-lead
      b = start+duration
      c = b+fade
  if lead >= 0 && duration > 0 && fade >= 0 && b > start
     && a >= -1000000 && c <= 1000000 && c-start <= 1000000 && lead <= 1000000
     && (lead == 0 || a < start) && (fade == 0 || c > b)
    then Right (Cue p role a start b c space)
    else Left "need representable lead >= 0, duration > 0, fade >= 0 within the beat domain"

onset, end :: Cue -> Beat
onset (Cue _ _ _ t _ _ _) = t
-- | Exclusive end of the live interval.
end (Cue _ _ _ _ t _ _) = t

stageAt :: Cue -> Beat -> Maybe Stage
stageAt (Cue _ _ a b c d _) t
  | t >= a && t < b = Just Forecast
  | t >= b && t < c = Just Live
  | t >= c && t < d = Just Afterglow
  | otherwise = Nothing

data Light = Light
  { body :: !Bead, stage :: !Stage, solid :: !Bool
  , rgb :: !V3  -- ^ Suggested linear RGB. Render a different silhouette per stage.
  , intensity :: !Double
  } deriving (Eq,Show)

lights :: Cue -> Beat -> [Light]
lights q@(Cue p role a b c d _) t = case stageAt q t of
  Nothing -> []
  Just st ->
    let (colour,power) = case st of
          Forecast -> (V3 0.13 0.8 1, 0.2+0.6*(t-a)/(b-a))
          Live | role == Solid -> (V3 1 0.41 0.15, 1)
               | otherwise -> (V3 0.4 1 0.78, 0.85)
          Afterglow -> (V3 0.72 0.49 1, (d-t)/(d-c))
    in [Light x st (st == Live && role == Solid) colour power | x <- p (t-b)]

-- | Clip a forward simulation step @[from,to)@ to its solid subinterval.
-- An endpoint at 'end' is a limit only, never a new contact.
interval :: Cue -> Beat -> Beat -> Maybe (Beat,Beat)
interval (Cue _ role _ b c _ _) from to
  | role == Solid && from < to && from >= -1000000 && to <= 1000000
    && max from b < min to c = Just (max from b,min to c)
  | otherwise = Nothing

-- | Sample both endpoints of 'interval', including newly born cores even
-- when the entire live window lies between two simulation ticks.
activeSegments :: Cue -> Beat -> Beat -> [(Bead,Bead)]
activeSegments q@(Cue p _ _ b _ _ _) from to = case interval q from to of
  Nothing -> []
  Just (x,y) -> zip (p (x-b)) (p (y-b))

-- | Ordered broad-phase subset of 'activeSegments' for a query ball in
-- local space. Includes potential contacts and may include extra keys.
-- The spatial index is built on the first query and reused by this cue.
candidateSegments :: Cue -> Beat -> Beat -> V3 -> Double -> [(Bead,Bead)]
candidateSegments q@(Cue _ _ _ b _ _ index) from to point r
  | not (r >= 0 && r <= 1e100) = []
  | otherwise = case interval q from to of
      Nothing -> []
      Just (x,y) -> Spatial.nearby index (x-b) (y-b) point r
