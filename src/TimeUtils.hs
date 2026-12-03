module TimeUtils (formatDuration, timed) where

import Data.Time.Clock (NominalDiffTime, diffUTCTime, getCurrentTime)
import Text.Printf (printf)

{- | Format a duration for human display:
  seconds with one decimal below a minute, minutes with integer
  seconds at or above a minute.

>>> formatDuration 0
"0.0s"
>>> formatDuration 12.34
"12.3s"
>>> formatDuration 59.4
"59.4s"
>>> formatDuration 59.6
"1m 0s"
>>> formatDuration 60
"1m 0s"
>>> formatDuration 65.4
"1m 5s"
>>> formatDuration 185.9
"3m 5s"
-}
formatDuration :: NominalDiffTime -> String
formatDuration d
  | rounded < 60 = printf "%.1fs" (realToFrac d :: Double)
  | otherwise =
      let (m, s) = rounded `divMod` 60
       in printf "%dm %ds" m s
 where
  rounded = round (realToFrac d :: Double) :: Integer

{- | Run an IO action, print its duration to stdout as @LABEL: DURATION@,
  and return the action's result unchanged. Composes like the action
  itself, so it can wrap any IO computation.

  The duration uses 'formatDuration' (seconds with one decimal below
  a minute, minutes with integer seconds above).
-}
timed :: String -> IO a -> IO a
timed label action = do
  t0 <- getCurrentTime
  r <- action
  t1 <- getCurrentTime
  printf "%s: %s\n" label (formatDuration (diffUTCTime t1 t0))
  pure r
