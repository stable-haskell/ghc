-- SPDX-License-Identifier: Apache-2.0
-- Read-only: equal-length $out hash change in a source path string changes Fingerprint.
module Main where

import GHC.Utils.Fingerprint
import Numeric (showHex)
import System.Environment (getArgs)

fpHex :: Fingerprint -> String
fpHex (Fingerprint w1 w2) =
  let pad w = let s = showHex w "" in replicate (16 - length s) '0' ++ s
  in pad w1 ++ pad w2

main :: IO ()
main = do
  args <- getArgs
  let (baseHash, checkHash) = case args of
        [a,b] -> (a,b)
        _ -> ("6i4sqadhsr8vp0w68kw8asaxqbmrw863","s2cc547lzcy2l2i475s6zh375jnv7bh1")
      prefix = "/nix/store/"
      suffix = "-ghc-jvm-native-oracle-9.14/stage2/src/time-1.15/lib/Data/Format.hs"
      pathB = prefix ++ baseHash ++ suffix
      pathC = prefix ++ checkHash ++ suffix
      neg = prefix ++ "deadbeefdeadbeefdeadbeefdeadbeef" ++ suffix
  putStrLn $ "path_b=" ++ pathB
  putStrLn $ "path_c=" ++ pathC
  putStrLn $ "paths_equal_length=" ++ show (length pathB == length pathC)
  putStrLn $ "fp_fs_b=" ++ fpHex (fingerprintString pathB)
  putStrLn $ "fp_fs_c=" ++ fpHex (fingerprintString pathC)
  putStrLn $ "fp_fs_neg=" ++ fpHex (fingerprintString neg)
  putStrLn $ "fp_fs_b_vs_c_differ=" ++ show (fingerprintString pathB /= fingerprintString pathC)
  putStrLn $ "fp_fs_b_vs_neg_differ=" ++ show (fingerprintString pathB /= fingerprintString neg)
  putStrLn $ "fp_fs_identity_equal=" ++ show (fingerprintString pathB == fingerprintString pathB)
  -- Positive: only the 32-char store hash token differs
  putStrLn $ "only_hash_token_differs=" ++ show (length pathB == length pathC && pathB /= pathC)
