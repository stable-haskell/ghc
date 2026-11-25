-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source shape for the pinned GHC 9.14, 64-bit Word# profile.
-- Actual source capture and native/JAR differential qualification remain UNRUN.
module Main (main) where

import GHC.Exts (Word#, quotWord#, remWord#)
import GHC.Word (Word (W#))
import System.Environment (getArgs)

{-# NOINLINE rawQuotWord #-}
rawQuotWord :: Word# -> Word# -> Word#
rawQuotWord dividend divisor = quotWord# dividend divisor

{-# NOINLINE rawRemWord #-}
rawRemWord :: Word# -> Word# -> Word#
rawRemWord dividend divisor = remWord# dividend divisor

{-# NOINLINE observeQ #-}
observeQ :: Word -> Word -> Word
observeQ (W# dividend) (W# divisor) = W# (rawQuotWord dividend divisor)

{-# NOINLINE observeR #-}
observeR :: Word -> Word -> Word
observeR (W# dividend) (W# divisor) = W# (rawRemWord dividend divisor)

pairs :: [(Word, Word)]
pairs =
  [(0, 1), (1, 1), (7, 3), (100, 7), (maxBound, 1), (maxBound, 2)
  ,(0x8000000000000000, 3), (0x0123456789abcdef, 0xfedcba987654321)
  ,(0xfedcba9876543210, 17), (maxBound, maxBound)]

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [dividend, divisor] -> do
      print (observeQ (read dividend :: Word) (read divisor :: Word))
      print (observeR (read dividend :: Word) (read divisor :: Word))
    _ -> do
      mapM_ (print . uncurry observeQ) pairs
      mapM_ (print . uncurry observeR) pairs
