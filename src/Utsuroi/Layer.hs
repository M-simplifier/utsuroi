-- | Renderer-independent admission and projection. Budgeting never changes
-- painter order and never drops an active essential layer.
module Utsuroi.Layer
  ( Space(..), Blend(..), Clock(..), Quality(..), Times(..), Life(..)
  , Layer(..), base, clockTime, localTime, alive, project, plan ) where

import qualified Data.IntSet as Set
import qualified Data.List as List
import Data.Ord (Down(..))

data Space = World | Screen deriving (Eq,Ord,Show)
data Blend = Opaque | Alpha | Additive deriving (Eq,Ord,Show)
data Clock = Seconds | Beats | Ticks deriving (Eq,Ord,Show)
data Quality = Low | Medium | High deriving (Eq,Ord,Show)
data Times a = Times { seconds :: !a, beats :: !a, ticks :: !a }
  deriving (Eq,Show)
data Life a = Always | During !a !a deriving (Eq,Show)
data Layer a d = Layer
  { space :: !Space, blend :: !Blend, clock :: !Clock, life :: !(Life a)
  , priority :: !Int, essential :: !Bool, minimumQuality :: !Quality
  , cost :: !Int, payload :: d
  } deriving (Eq,Show,Functor)

base :: d -> Layer a d
base = Layer World Alpha Seconds Always 0 False Low 1

clockTime :: Times a -> Clock -> a
clockTime t Seconds = seconds t
clockTime t Beats = beats t
clockTime t Ticks = ticks t

localTime :: Num a => Times a -> Layer a d -> a
localTime t l = clockTime t (clock l) - case life l of
  Always -> 0
  During start _ -> start

alive :: RealFloat a => Times a -> Layer a d -> Bool
alive t l = finite now && case life l of
  Always -> True
  During a b -> finite a && finite b && a <= now && now < b
  where
    now = clockTime t (clock l)
    finite x = not (isNaN x || isInfinite x)

-- | Project or cull the payload. 'space' remains the source space.
project :: (Space -> d -> Maybe e) -> Layer a d -> Maybe (Layer a e)
project f l = (\e -> l {payload=e}) <$> f (space l) (payload l)

-- | Greedy admission. Negative costs and budgets are interpreted as zero.
-- Essentials take precedence over quality and budget. Ties keep input order.
-- No payload needs to be built to settle the budget.
plan :: RealFloat a => Times a -> Quality -> Int -> [Layer a d] -> [Layer a d]
plan t quality budget layers
  | allFit (max 0 budget) visible = visible
  | otherwise = [l | (i,l) <- numbered, Set.member i kept]
  where
    visible = filter (\l -> alive t l && (essential l || minimumQuality l <= quality)) layers
    numbered = zip [0..] visible
    allFit _ [] = True
    allFit n (l:ls) = let c = max 0 (cost l) in n >= c && allFit (n-c) ls
    order (_,l) = (Down (essential l), Down (priority l))
    (_,kept) = List.foldl' takeLayer (max 0 budget, Set.empty) (List.sortOn order numbered)
    takeLayer (n,ks) (i,l)
      | essential l || c <= n = let left = max 0 (n-c) in left `seq` (left,Set.insert i ks)
      | otherwise = (n,ks)
      where c = max 0 (cost l)
