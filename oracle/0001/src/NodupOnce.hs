-- SPDX-License-Identifier: Apache-2.0
-- STACK-006 analog: exception after a noDuplicate-protected effect,
-- before a successful thunk update. Retry must not replay the effect.
module Main (main) where

import Control.Exception
import Data.IORef
import GHC.IO
import System.IO.Unsafe

main :: IO ()
main = do
  n <- newIORef (0 :: Int)
  let
    thunk =
      unsafePerformIO $ do
        noDuplicate
        modifyIORef' n (+ 1)
        throwIO (userError "STACK-006 before update")
  r1 <- try @SomeException (evaluate thunk)
  r2 <- try @SomeException (evaluate thunk)
  c <- readIORef n
  print ("STACK-006", c, isLeft r1, isLeft r2)
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
