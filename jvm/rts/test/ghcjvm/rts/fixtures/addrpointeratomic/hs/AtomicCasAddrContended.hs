-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Contended pointer-CAS increment with a deterministic final tag.
--
-- Four 'forkIO' threads each increment a shared pointer cell 250 times
-- through a CAS-retry loop (read tag through the cell pointer, allocate
-- a fresh cell holding tag+1, CAS until the witness tag matches the tag
-- read). Installed tags strictly increase, so witness-tag equality
-- proves same-carrier success with no ABA aliasing. Joins use blocking
-- 'MVar's only — no spinning, no vectors. The only compared value is
-- the final tag (1000), which is schedule-independent.
module AtomicCasAddrContended (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, replicateM_)
import Foreign.Marshal.Array (mallocArray, pokeArray)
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

incr :: Ptr (Ptr Int) -> IO ()
incr cell = do
  w <- peek cell
  t <- tagOf w
  new <- mallocArray 1 :: IO (Ptr Int)
  pokeArray new [t + 1]
  w2 <- casCell cell w new
  t2 <- tagOf w2
  if t2 == t then return () else incr cell

nThreads :: Int
nThreads = 4

perThread :: Int
perThread = 250

main :: IO ()
main = do
  cell <- mallocArray 1 :: IO (Ptr (Ptr Int))
  z <- mallocArray 1 :: IO (Ptr Int)
  pokeArray z [0]
  pokeArray cell [z]
  dones <- mapM (const newEmptyMVar) [1 .. nThreads]
  forM_ dones $ \d -> forkIO (replicateM_ perThread (incr cell) >> putMVar d ())
  mapM_ takeMVar dones
  final <- peek cell >>= tagOf
  putStrLn (show (final :: Int))
