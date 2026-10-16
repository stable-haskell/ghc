-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Heap-overflow report acceptance program (Goal 0028, heap-report leg).
--
-- STATUS: acceptance prep; native capture + JVM execution are QUEUED
-- (see STAGED-COMMANDS.sh), NOT run.
--
-- The import mirrors @GHC.Internal.Conc.Sync@ (Sync.hs:941-942): an unsafe
-- ccall to the RTS symbol with an @IO ()@ shape. The continuation marker
-- proves the report leg returns without exit, throw, or flush: it can only
-- print if control comes back from 'reportHeapOverflow'. The program
-- returns normally after the marker; the 251 exit belongs to the
-- integrator's Haskell-caller slice, not to this fixture.
module Main (main) where

foreign import ccall unsafe "reportHeapOverflow" reportHeapOverflow :: IO ()

main :: IO ()
main = do
  reportHeapOverflow
  putStrLn "heapreport-continued"
