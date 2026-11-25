-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import GHC.Prim
import GHC.Types (IO(..))
import RefVoidField (Box(..), runBox, bump, newCounter)

{-# NOINLINE countF #-}
countF :: MutVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
countF v x s = case bump v s of s1 -> (# s1, 2 * x #)

{-# NOINLINE runAll #-}
runAll :: (Int -> State# RealWorld -> (# State# RealWorld, Int #)) -> [Int]
       -> State# RealWorld -> (# State# RealWorld, [Int] #)
runAll _ [] s = (# s, [] #)
runAll f (x:xs) s =
  case runBox (Box f) x of
    IO io ->
      case io s of
        (# s1, r #) ->
          case runAll f xs s1 of
            (# s2, rs #) -> (# s2, r : rs #)

main :: IO ()
main = IO (\s0 ->
  case newCounter s0 of
    (# s1, v #) ->
      case runAll (countF v) [0, 1, -1, 17, -17, 42] s1 of
        (# s2, rs #) ->
          case readMutVar# v s2 of
            (# s3, n #) ->
              case putStr (unlines (map show rs ++ [show (n :: Int)])) of
                IO io -> io s3)
