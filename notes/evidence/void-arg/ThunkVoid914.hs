{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- VN-8 probe: a lazily selected action, reached through an unknown call or
-- through catch#, must be entered and then run exactly once (GHC stg_ap_v
-- THUNK case). Native differential for the RTS enterNullary /
-- enterNullaryAction path: the JVM must not return the evaluated action
-- unrun. The cth line is the genuine-THUNK evidence: -O0 -ddump-stg-final
-- shows the catch# action as `{b} \u [] case b of {...}` (updatable thunk);
-- stg_catchzh takes its stg_ap_v THUNK case. The th/thb lines pin the same
-- end-to-end value through shapes GHC eta-expands to `\r [void]` FUNs.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)
import Control.Exception (SomeException, catch)
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (getArgs)

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

bump :: State# RealWorld -> State# RealWorld
bump s = case unIO (modifyIORef' counter (+1)) s of (# s', () #) -> s'
{-# NOINLINE bump #-}

a1, a2 :: State# RealWorld -> (# State# RealWorld, Int #)
a1 s = case bump s of s' -> (# s', 101 #)
{-# NOINLINE a1 #-}
a2 s = case bump s of s' -> (# s', 202 #)
{-# NOINLINE a2 #-}

-- Passed unevaluated across a NOINLINE boundary: the callee receives a THUNK.
getAct :: Bool -> (State# RealWorld -> (# State# RealWorld, Int #))
getAct b = if b then a1 else a2
{-# NOINLINE getAct #-}

-- Unknown void application: enter the thunk, then apply the void.
runThunk :: (State# RealWorld -> (# State# RealWorld, Int #))
         -> State# RealWorld -> (# State# RealWorld, Int #)
runThunk th s = th s
{-# NOINLINE runThunk #-}

-- Cell-parked shape: the action sits unevaluated behind NOINLINE boundaries
-- (STG: the cell holds the eta-expanded `{b} \r [void] getAct b void#` FUN,
-- like the th line's let-floated sat; a case-scrutinised Box simplifies away
-- the same way at -O0). Same end-to-end value as th; the genuine-THUNK
-- evidence is the cth line (see the header comment).
type Act = State# RealWorld -> (# State# RealWorld, Int #)

mkCell :: Bool -> IO (IORef Act)
mkCell b = newIORef (getAct b)
{-# NOINLINE mkCell #-}

useCell :: IORef Act -> IO Int
useCell r = do th <- readIORef r; apV (runThunk th)
{-# NOINLINE useCell #-}

apV :: (State# RealWorld -> (# State# RealWorld, a #)) -> IO a
apV f = IO f
{-# NOINLINE apV #-}

main :: IO ()
main = do
  [a] <- getArgs
  let b = (read a :: Int) > 100
  writeIORef counter 0
  v <- apV (runThunk (getAct b))
  c <- readIORef counter
  putStrLn ("th=" ++ show v ++ "," ++ show c)
  writeIORef counter 0
  cell <- mkCell b
  vb <- useCell cell
  cb <- readIORef counter
  putStrLn ("thb=" ++ show vb ++ "," ++ show cb)
  -- catch#-shaped end-to-end anchor: lazily selected action under catch.
  writeIORef counter 0
  w <- catch (IO (if b then a1 else a2)) (\(_ :: SomeException) -> return (-1))
  d <- readIORef counter
  putStrLn ("cth=" ++ show w ++ "," ++ show d)
