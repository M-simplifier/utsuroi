module Main (main) where

import Utsuroi
import Utsuroi.Clearance
import Utsuroi.Retiming

main :: IO ()
main = do
  result <- either (fail . show) pure (retime defaultSweepOptions flower request)
  putStrLn ("Original routes " ++ show (map clearanceVerdict (retimingBaseline result)))
  case (retimingStatus result, retimingPlan result, retimingVerification result) of
    (Retimed, Just plan, Just verification) -> do
      mapM_ print (retimedChanges plan)
      mapM_ printGap verification
    _ -> fail (show result)
  where
    flower = delayBead (Key 0 2) 0.14 (delayStrand 4 0.125 bloom)
    request = RetimingRequest [dive 3.65 0, dive 3.75 0.08] allowed [4]
    allowed = [StrandEdits i [-0.5, -0.375, -0.25, -0.125, 0.125, 0.25, 0.375, 0.5] | i <- [0, 1, 4]]
    dive x start = RunnerPath 0.47
      [Waypoint start (V3 x 4 0.1), Waypoint (start + 1.5) (V3 x (-4) 0.1)]
    printGap report = putStrLn ("Minimum gap lower bound " ++ show (clearanceLowerBound report) ++ " m")
