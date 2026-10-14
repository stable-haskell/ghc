-- SPDX-License-Identifier: Apache-2.0
module Main where
import VecByteArrayScalarModel

-- Every lane prints as an unsigned raw word. Float and Double rows never
-- convert their signaling NaNs, payloads, signs or signed zeros through FP.
main :: IO ()
main = mapM_ printShape (zip [0..] shapes)
  where
    printShape (i, (bytes, lanes)) = do
      putStrLn (unwords (show i : "ordinary" : map show (rawLanes i bytes lanes False)))
      putStrLn (unwords (show i : "as" : map show (rawLanes i bytes lanes True)))
    shapes = [(1,16),(2,8),(4,4),(8,2),(1,32),(2,16),(4,8),(8,4),
              (1,64),(2,32),(4,16),(8,8),(1,16),(2,8),(4,4),(8,2),
              (1,32),(2,16),(4,8),(8,4),(1,64),(2,32),(4,16),(8,8),
              (4,4),(8,2),(4,8),(8,4),(4,16),(8,8)]
