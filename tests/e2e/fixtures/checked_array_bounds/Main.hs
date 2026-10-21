-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import GHC.Internal.Arr (Array, listArray, (!))

check :: String -> Bool -> IO ()
check label ok =
  if ok then putStrLn ("ok " ++ label) else error ("FAIL " ++ label)

raisesErrorCall :: Int -> IO Bool
raisesErrorCall index = do
  let values = listArray (3, 5) [10, 20, 30] :: Array Int Int
  result <- try (evaluate (values ! index)) :: IO (Either ErrorCall Int)
  pure $ case result of
    Left _ -> True
    Right _ -> False

main :: IO ()
main = do
  let values = listArray (3, 5) [10, 20, 30] :: Array Int Int
  check "lower bound read returns first element" (values ! 3 == 10)
  check "upper bound read returns last element" (values ! 5 == 30)
  below <- raisesErrorCall 2
  check "below lower bound raises ErrorCall" below
  above <- raisesErrorCall 6
  check "above upper bound raises ErrorCall" above
  check "valid read continues after caught bounds errors" (values ! 4 == 20)
