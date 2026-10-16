{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Compact-graph fixture shapes (Goal 0028 slice): a Leaf/Pair program
-- exercising evaluated sharing/nonsharing, a static scalar, and a
-- pointer-bearing static cycle with sharing.
--
-- Typecheck-only in this slice; execution (running this program and
-- comparing against the JVM compact copy) queues behind the single heavy
-- lease. See README.md.
module Main (main) where

import Control.Exception (evaluate)

-- | Scalar leaf: one word payload, zero GC-pointer fields.
data Leaf = Leaf !Int deriving (Show)

-- | Pair shapes: two leaves, two sub-pairs, or a leaf beside a sub-pair.
data Pair = PP Leaf Leaf | NN Pair Pair | LP Leaf Pair deriving (Show)

-- | One leaf shared by two parents (evaluated sharing).
sharingRoot :: Pair
sharingRoot = PP sharedLeaf sharedLeaf
  where
    sharedLeaf = Leaf 41

-- | Two structurally equal but distinct leaves (nonsharing).
nonSharingRoot :: Pair
nonSharingRoot = PP (Leaf 1) (Leaf 1)

-- | Top-level scalar: the static elision candidate.
staticScalar :: Leaf
staticScalar = Leaf 7

-- | Pointer-bearing static cycle: a recursive top-level pair whose
-- evaluated form is a two-edge cycle (copies only with sharing).
cycPair :: Pair
cycPair = NN cycPair cycPair

-- | Bounded observer so the cyclic binding stays printable.
bounded :: Int -> Pair -> String
bounded 0 _ = "..."
bounded _ (PP a b) = "PP " ++ show a ++ " " ++ show b
bounded n (LP l p) = "LP " ++ show l ++ " (" ++ bounded (n - 1) p ++ ")"
bounded n (NN a b) = "NN (" ++ bounded (n - 1) a ++ ") (" ++ bounded (n - 1) b ++ ")"

main :: IO ()
main = do
  s <- evaluate sharingRoot
  print s
  n <- evaluate nonSharingRoot
  print n
  print staticScalar
  putStrLn (bounded 3 cycPair)
