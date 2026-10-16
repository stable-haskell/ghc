-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Exchange-sweep success shapes plus null-cell CAS transitions.
--
-- One cell sweeps t0 -> t1 -> null -> t0 through unconditional
-- exchanges, then exercises a CAS win out of the null state and a CAS
-- loss against a stale expectation. Compared values are small tags read
-- back through the winning pointer plus win/lose booleans — never
-- native numeric addresses.
module AtomicExchangeSweep (main) where

import Foreign.Marshal.Array (mallocArray, pokeArray)
import Foreign.Ptr (nullPtr)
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
  cell <- mallocArray 1 :: IO (Ptr (Ptr Int))
  t0 <- mallocArray 1 :: IO (Ptr Int)
  t1 <- mallocArray 1 :: IO (Ptr Int)
  pokeArray t0 [55]
  pokeArray t1 [66]
  pokeArray cell [t0]
  -- Exchange t0 -> t1; prior tag 55.
  w1 <- xchgCell cell t1
  g1 <- tagOf w1
  -- Exchange t1 -> null; prior tag 66.
  w2 <- xchgCell cell nullPtr
  g2 <- tagOf w2
  -- CAS null-win installing t0; witness must be null, cell reads 55.
  w3 <- casCell cell nullPtr t0
  back <- peek cell >>= tagOf
  -- CAS loss: expect t1, cell holds t0; witness tag 55, cell unchanged.
  w4 <- casCell cell t1 t1
  g4 <- tagOf w4
  back2 <- peek cell >>= tagOf
  putStrLn (unwords (map show [g1, g2, back, g4, back2] ++ [b (w3 == nullPtr)]))
