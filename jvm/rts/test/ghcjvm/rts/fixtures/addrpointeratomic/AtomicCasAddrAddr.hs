-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Pointer-cell-aware 'atomicCasAddrAddr#' / 'atomicExchangeAddrAddr#'
-- reader template with a self-sufficient native proof 'main'.
--
-- Pinned GHC compiles and runs this file natively (-O0/-O1): one
-- pointer cell plus two distinct tagged targets. Native setup uses
-- @newCString@/@poke@; that does not authorize a JVM pointer-word
-- fabricator. The JVM side feeds the same compiled reader from trusted
-- RTS registered cells only (unregistered/stale witnesses refuse).
--
-- Compared values are small tags observed through the winning pointer
-- plus win/lose booleans — never native numeric addresses.
--
-- Source record only: this slice never compiles, links, or executes
-- this file (see fixtures README).
module AtomicCasAddrAddr (main) where

import GHC.Exts
import GHC.IO (IO (..))
import Foreign.C.String (newCString, peekCString)
import Foreign.Marshal.Array (pokeArray, mallocArray)
import Foreign.Ptr (Ptr (..), nullPtr)

-- | Tag each target with a distinct single-word payload: the payload
-- lives one word past a NUL-terminated marker so the reader can prove
-- which target won without comparing addresses.
tagOf :: Ptr a -> IO Int
tagOf (Ptr a) = IO $ \s ->
  case readIntOffAddr# a 0# s of
    (# s', tag #) -> (# s', I# tag #)

main :: IO ()
main = do
  cell <- mallocArray 1 :: IO (Ptr (Ptr Int))
  t0 <- mallocArray 1 :: IO (Ptr Int)
  t1 <- mallocArray 1 :: IO (Ptr Int)
  pokeArray t0 [101]
  pokeArray t1 [202]
  pokeArray cell [t0]
  -- CAS win: expect t0, install t1; witness must be t0 (tag 101).
  w1 <- casCell cell t0 t1
  tag1 <- tagOf w1
  -- CAS loss: expect t0 again (cell now holds t1); witness t1 (tag 202).
  w2 <- casCell cell t0 t0
  tag2 <- tagOf w2
  -- Exchange back to t0; prior must be t1 (tag 202).
  w3 <- xchgCell cell t0
  tag3 <- tagOf w3
  -- Exchange null for the cell; prior must be t0 (tag 101).
  w4 <- xchgCell cell nullPtr
  tag4 <- tagOf w4
  putStrLn (unwords (map show [tag1, tag2, tag3, tag4]))
  _ <- newCString "hold" >>= peekCString
  return ()
  where
    casCell :: Ptr (Ptr Int) -> Ptr Int -> Ptr Int -> IO (Ptr Int)
    casCell (Ptr c) (Ptr e) (Ptr u) = IO $ \s ->
      case atomicCasAddrAddr# c e u s of
        (# s', w #) -> (# s', Ptr w #)
    xchgCell :: Ptr (Ptr Int) -> Ptr Int -> IO (Ptr Int)
    xchgCell (Ptr c) (Ptr u) = IO $ \s ->
      case atomicExchangeAddrAddr# c u s of
        (# s', w #) -> (# s', Ptr w #)
