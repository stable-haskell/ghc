-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Disjoint/adjacent-cell pointer CAS and exchange.
--
-- Two adjacent cells (offsets 0 and 8 in one array) plus one disjoint
-- cell in a separate array. Each cell runs an independent CAS win/loss
-- or exchange while the others are read back to prove non-interference.
-- Compared values are small tags plus carrier-identity booleans — never
-- native numeric addresses.
module AtomicCasAddrDisjoint (main) where

import Foreign.Marshal.Array (mallocArray, pokeArray)
import Foreign.Ptr (plusPtr)
import Foreign.Storable (peek)
import GHC.Exts
import GHC.IO (IO (..))

tagOf :: Ptr a -> IO Int
tagOf (Ptr a) = IO $ \s ->
  case readIntOffAddr# a 0# s of
    (# s', tag #) -> (# s', I# tag #)

casCell :: Ptr (Ptr Int) -> Ptr Int -> Ptr Int -> IO (Ptr Int)
casCell (Ptr c) (Ptr e) (Ptr u) = IO $ \s ->
  case atomicCasAddrAddr# c e u s of
    (# s', w #) -> (# s', Ptr w #)

xchgCell :: Ptr (Ptr Int) -> Ptr Int -> IO (Ptr Int)
xchgCell (Ptr c) (Ptr u) = IO $ \s ->
  case atomicExchangeAddrAddr# c u s of
    (# s', w #) -> (# s', Ptr w #)

b :: Bool -> String
b True = "1"
b False = "0"

main :: IO ()
main = do
  pair <- mallocArray 2 :: IO (Ptr (Ptr Int))
  solo <- mallocArray 1 :: IO (Ptr (Ptr Int))
  t0 <- mallocArray 1 :: IO (Ptr Int)
  t1 <- mallocArray 1 :: IO (Ptr Int)
  t2 <- mallocArray 1 :: IO (Ptr Int)
  t3 <- mallocArray 1 :: IO (Ptr Int)
  pokeArray t0 [11]
  pokeArray t1 [22]
  pokeArray t2 [33]
  pokeArray t3 [44]
  pokeArray pair [t0, t1]
  pokeArray solo [t2]
  let c0 = pair
      c1 = pair `plusPtr` 8
  -- CAS win on c0: t0 -> t3; witness tag must be 11.
  w1 <- casCell c0 t0 t3
  tag1 <- tagOf w1
  -- Adjacent c1 untouched: still t1 (tag 22).
  a1 <- peek c1 >>= tagOf
  -- CAS loss on c1: expect t0 (wrong); witness t1 (22), cell unchanged.
  w2 <- casCell c1 t0 t3
  tag2 <- tagOf w2
  a2 <- peek c1 >>= tagOf
  -- Disjoint solo: exchange t2 -> t1; prior tag 33.
  w3 <- xchgCell solo t1
  tag3 <- tagOf w3
  -- c0 still t3 (44): the disjoint op did not touch the pair.
  a3 <- peek c0 >>= tagOf
  -- Carrier identity: each witness names the same target it replaced.
  e0 <- tagOf t0
  e1 <- tagOf t1
  e2 <- tagOf t2
  let ids = [tag1 == e0, tag2 == e1, tag3 == e2]
  putStrLn (unwords (map show [tag1, a1, tag2, a2, tag3, a3] ++ map b ids))
