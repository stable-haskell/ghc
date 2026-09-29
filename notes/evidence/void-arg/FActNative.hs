{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import GHC.Exts
import System.Environment (getArgs)
fident :: a -> a
fident x = x
{-# NOINLINE fident #-}
act :: State# RealWorld -> Int#
act _ = 42#
{-# NOINLINE act #-}
entry :: Int -> Int
entry (I# _) = I# (fident act realWorld#)
{-# NOINLINE entry #-}
main :: IO ()
main = do { [a] <- getArgs; print (entry (read a)) }
