module GHC.Clock (getMonotonicTime, getMonotonicTimeNSec) where

import Data.Word (Word64)
import System.IO.TimeMilli (getBootTimeMicro)

getMonotonicTime :: IO Double
getMonotonicTime = (/ 1000000) . fromIntegral <$> getBootTimeMicro

getMonotonicTimeNSec :: IO Word64
getMonotonicTimeNSec = (* 1000) . fromIntegral <$> getBootTimeMicro
