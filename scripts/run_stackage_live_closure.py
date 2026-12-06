#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Live multi-module package-closure smoke probe (WO 10-2A).

Compiles a small diamond dependency graph (Base <- Left/Right <- Top
<- Main exercising typeclasses, GADTs, strict data, plus a mutual
``ClosurePing``/``ClosurePong`` pair joined by a real ``.hs-boot``
interface file) as ONE frontend batch -- the ``-c`` (``-no-link``) lane
``SourceDriver``/``DriverPipeline`` uses (``.hs -> .jstg -> .class`` +
``Loader.check``) -- via the real ``ghc-jvm-frontend --jstg-out``
binary, links the emitted documents through the real
``UpstreamTestsuiteBatchDriver`` into a program JAR, runs it under
``ghcjvm.rts.Main`` on Temurin 25, and compares JVM stdout
byte-for-byte against the pinned native oracle ``ghc`` run
(``INV-QUAL-001``/``INV-QUAL-002`` differential oracle).

Negative probes (fail-closed, ``INV-QUAL-007`` ``-`` leg): a corrupt
module and a two-module import cycle (no ``.hs-boot``) must both be
refused (nonzero frontend exit, no usable ``.jstg.json``).

Usage:
  python3 scripts/run_stackage_live_closure.py [--workdir DIR]
      [--frontend BIN] [--ghc BIN] [--build-root DIR] [--skip-jvm]
      [--fixture {closure,slice4,slice5,slice6,slice7,slice8}]
      [--write-report]

``--fixture closure`` runs the diamond + ``.hs-boot`` pair smoke;
``--fixture slice4`` runs the flagship-feature closure (STM/MVar/
async exceptions, ``DerivingVia``/``Generic``, ``ByteArray#``
primops, unboxed tuples/sums, ``TypeFamilies``/``DataKinds``, plus
the ``.hs-boot`` pair) backing the simplex-chat / cardano-node
admission claims with live JVM-vs-native differential evidence;
``--fixture slice5`` runs the deep typeclass/newtype/STM-queue/MVar
closure (multi-param classes + fundeps + associated types +
existential + RankNTypes, GND newtype over IO, standalone deriving,
pattern synonyms + view patterns, ``TQueue``/``TChan``/``orElse``,
``modifyMVar``/``withMVar``) with the genuine unit-``stm`` closure
document, plus the same corrupt/cycle refusal probes;
``--fixture slice6`` runs the bracketed-exception + masked-async
STM-queue-worker + strict binary-frame + pure-SHA-256 flagship
closure (``bracket``/``mask``/``getMaskingState``/``throwTo``/
``finally`` lifecycle, length-prefixed frame codec with explicit
truncated-input refusal, NIST-vector pure SHA-256 digests) with the
same closure set, plus the corrupt/cycle probes, the
non-allowlisted-FFM refusal probe, and the unmasked-async lock-leak
probe (``NEGATIVE_UNMASKED`` via ``run_unmasked_leak_probe``);
``--fixture slice7`` runs the strict-State/CPS-parser + IORef/MVar
worker-pool + ``mask``/``bracketOnError`` structured-cleanup +
deterministic JSON/wire-framing flagship closure (seeded multi-input
corpus, byte-identical across seeds) with the same closure set, plus
the corrupt/cycle probes, the unclosed-delimiter differential probe
(``NEGATIVE7_UNCLOSED`` via ``run_unclosed_delim_probe``), the
corrupted-closure-dependency refusal probe (``run_corrupt_dep_probe``),
and the unmasked-async lock-leak probe;
``--fixture slice8`` runs the STM ``retry``/``orElse`` bounded work
queue + streaming chunk-checksum accumulator + masked
exception-safe-teardown flagship closure (``pushQ``/``popQ``
back-pressure, ``popOrElse`` fallback, width-3 chunked FNV digests,
``bracket`` + async-cancellation cleanup, seeded multi-input corpus,
byte-identical across seeds) with the same closure set, plus the
corrupt/cycle probes, the truncated-chunk differential probe
(``NEGATIVE8_TRUNC`` via ``run_truncated_chunk_probe``), the
corrupted-stream-dependency refusal probe
(``run_corrupt_stream_dep_probe``), and the unmasked-async
lock-leak probe.

Exit status: 0 all green; 1 mismatch/refusal failure; 2 missing inputs.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import queue
import signal
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

TOOL = "run_stackage_live_closure.py"
TOOL_VERSION = "2.0"

ROOT = Path(__file__).resolve().parents[1]

FRONTEND_CANDIDATES = (
    ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend",
    Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend/bin/ghc-jvm-frontend"),
    Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend-dev/ghc-jvm-frontend"),
)
ORACLE_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")

FRONTEND_TIMEOUT = 300
ORACLE_TIMEOUT = 300
DRIVER_TIMEOUT = 300
RUNTIME_TIMEOUT = 120

DEFAULT_BUILD_ROOT = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build")

# ---------------------------------------------------------------------------
# Fixture: diamond closure with typeclass + GADT + strict data, plus a
# mutual ClosurePing/ClosurePong pair joined by a real .hs-boot interface
# (boot-style mutual interface: Pong imports {-# SOURCE #-} Ping, Ping
# imports Pong normally; GHC resolves the cycle via ClosurePing.hs-boot).
# ---------------------------------------------------------------------------

FIXTURE: dict[str, str] = {
    "ClosureBase.hs": """{-# LANGUAGE StrictData #-}
module ClosureBase (Item(..), Summable(..), mkItem, total) where

data Item = Item { itemName :: !String, itemQty :: !Int }
  deriving (Show, Eq)

class Summable a where
  weight :: a -> Int

instance Summable Item where
  weight (Item _ q) = q

mkItem :: String -> Int -> Item
mkItem = Item

total :: [Item] -> Int
total = sum . map weight
""",
    "ClosureLeft.hs": """module ClosureLeft (leftItems, leftTotal) where

import ClosureBase (Item, mkItem, total)

leftItems :: [Item]
leftItems = [mkItem "left-a" 3, mkItem "left-b" 4]

leftTotal :: Int
leftTotal = total leftItems
""",
    "ClosureRight.hs": """module ClosureRight (rightItems, rightTotal) where

import ClosureBase (Item, mkItem, total)

rightItems :: [Item]
rightItems = [mkItem "right-a" 5, mkItem "right-b" 6]

rightTotal :: Int
rightTotal = total rightItems
""",
    "ClosurePing.hs-boot": """module ClosurePing where

pingVal :: Int
""",
    "ClosurePing.hs": """module ClosurePing (pingVal) where

import ClosurePong (pongVal)

pingVal :: Int
pingVal = pongVal + 1
""",
    "ClosurePong.hs": """module ClosurePong (pongVal, pingPlusPong) where

import {-# SOURCE #-} ClosurePing (pingVal)

pongVal :: Int
pongVal = 10

pingPlusPong :: Int
pingPlusPong = pingVal + pongVal
""",
    "ClosureTop.hs": """{-# LANGUAGE GADTs #-}
module ClosureTop (Box(..), boxTotal, describe) where

import ClosureBase (Item)
import ClosurePong (pingPlusPong)
import ClosureLeft (leftItems, leftTotal)
import ClosureRight (rightItems, rightTotal)
import ClosureBase (total)

data Box where
  MkBox :: [Item] -> Box

boxTotal :: Box
boxTotal = MkBox (leftItems ++ rightItems)

describe :: Box -> String
describe (MkBox items) =
  "left=" ++ show leftTotal
  ++ " right=" ++ show rightTotal
  ++ " total=" ++ show (total items)
  ++ " pingpong=" ++ show pingPlusPong
""",
    "Main.hs": """module Main (main) where

import ClosureTop (boxTotal, describe)

main :: IO ()
main = do
  putStrLn (describe boxTotal)
  putStrLn ("items=" ++ show (length (words (describe boxTotal))) ++ " words")
""",
}

EXPECTED_LINES = ("left=7 right=11 total=18 pingpong=21",)


def fixture_sources() -> dict[str, str]:
    """Return the closure fixture (module file -> source text)."""
    return dict(FIXTURE)


#: Slice-4 flagship-feature closure: the diamond/typeclass/GADT/
#: strict-data/``.hs-boot`` shape of ``FIXTURE`` extended with the
#: multi-module language features the simplex-chat / cardano-node
#: admission models classify as admitted — STM transactions (ledger
#: + ``retry`` coordination across ``forkIO``), ``MVar`` + ``mask``/
#: ``bracket``-style async ``throwTo`` interruption, ``DerivingVia``/
#: ``Generic`` dictionaries, ``ByteArray#`` primops (new/write/
#: freeze/index/sizeof/copy), unboxed tuples/sums, and a
#: ``TypeFamilies``/``DataKinds``/``PolyKinds`` GADT module — all
#: compiled as one frontend ``-c`` batch and run live on Temurin
#: byte-identically against the pinned native oracle.
FIXTURE_SLICE4: dict[str, str] = {
    "SliceBase.hs": """{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE StrictData #-}
module SliceBase (Item(..), Count(..), Summable(..), mkItem, total, ctotal, gtag) where

import GHC.Generics (Generic, datatypeName, from)

data Item = Item { itemName :: !String, itemQty :: !Int }
  deriving (Show, Eq, Generic)

class Summable a where weight :: a -> Int

instance Summable Item where weight (Item _ q) = q

mkItem :: String -> Int -> Item
mkItem = Item

total :: [Item] -> Int
total = sum . map weight

newtype Count = Count Int deriving (Show, Eq, Generic)
  deriving (Semigroup, Monoid) via (Sum Int)

newtype Sum a = Sum a
instance Num a => Semigroup (Sum a) where Sum x <> Sum y = Sum (x + y)
instance Num a => Monoid (Sum a) where mempty = Sum 0

ctotal :: [Count] -> Count
ctotal = mconcat

gtag :: Item -> String
gtag = datatypeName . from
""",
    "SliceLedger.hs": """module SliceLedger (runLedger, runCoord) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM

runLedger :: IO Int
runLedger = do
  a <- newTVarIO (10 :: Int)
  b <- newTVarIO (20 :: Int)
  atomically (do { x <- readTVar a; y <- readTVar b; writeTVar a (x + 1); writeTVar b (y + 2) })
  x <- readTVarIO a
  y <- readTVarIO b
  return (x + y)

runCoord :: IO Int
runCoord = do
  gate <- newTVarIO False
  val <- newTVarIO (0 :: Int)
  ready <- newEmptyMVar
  _ <- forkIO (do { threadDelay 200000; atomically (do { writeTVar gate True; writeTVar val 7 }); putMVar ready () })
  n <- atomically (do { g <- readTVar gate; if g then readTVar val else retry })
  takeMVar ready
  return n
""",
    "SliceWorker.hs": """module SliceWorker (runVictim, runPool) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception

runVictim :: IO String
runVictim = do
  done <- newEmptyMVar
  out <- newEmptyMVar
  tid <- forkIO (mask_ (do
    r <- try (threadDelay 5000000) :: IO (Either SomeException ())
    case r of
      Left e -> putMVar out ("interrupted:" ++ show (fromException e == Just ThreadKilled))
      Right _ -> putMVar out "slept-through"
    putMVar done ()))
  threadDelay 100000
  throwTo tid ThreadKilled
  takeMVar done
  takeMVar out

runPool :: IO Int
runPool = do
  t <- newTVarIO (0 :: Int)
  done <- newEmptyMVar
  _ <- forkIO (do { atomically (modifyTVar' t (+21)); putMVar done () })
  takeMVar done
  atomically (modifyTVar' t (*2))
  readTVarIO t
""",
    "SliceBuf.hs": """{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module SliceBuf (bufSum, bufSize, bufCopy) where

import GHC.Exts

toInt :: Word8# -> Int
toInt w = I# (word2Int# (word8ToWord# w))

bufSum :: Int
bufSum = case newByteArray# 8# realWorld# of
  (# s1, mb #) -> case writeWord8Array# mb 0# (wordToWord8# 7##) s1 of
    s2 -> case writeWord8Array# mb 1# (wordToWord8# 8##) s2 of
      s3 -> case unsafeFreezeByteArray# mb s3 of
        (# _, ba #) -> toInt (indexWord8Array# ba 0#) + toInt (indexWord8Array# ba 1#)

bufSize :: Int
bufSize = I# (sizeofByteArray# frozen)
  where frozen = case newByteArray# 4# realWorld# of
          (# s1, mb #) -> case unsafeFreezeByteArray# mb s1 of
            (# _, ba #) -> ba

bufCopy :: Int
bufCopy = case newByteArray# 4# realWorld# of
  (# s1, src #) -> case writeWord8Array# src 0# (wordToWord8# 42##) s1 of
    s2 -> case newByteArray# 4# s2 of
      (# s3, dst #) -> case copyMutableByteArray# src 0# dst 0# 4# s3 of
        s4 -> case unsafeFreezeByteArray# dst s4 of
          (# _, ba #) -> toInt (indexWord8Array# ba 0#)
""",
    "SliceUnboxed.hs": """{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnboxedSums #-}
module SliceUnboxed (getFst, showPick) where

import GHC.Exts (Int(..))

pair :: Int -> (# Int, Int #)
pair (I# x) = (# I# x, I# x #)

getFst :: Int -> Int
getFst n = case pair n of (# a, _ #) -> a

pick :: Bool -> (# Int | String #)
pick True = (# 7 | #)
pick False = (# | "seven" #)

showPick :: Bool -> String
showPick b = case pick b of
  (# n | #) -> "n=" ++ show n
  (# | s #) -> s
""",
    "SliceFam.hs": """{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE GADTs #-}
module SliceFam (Tag(..), Count(..), count, gbox, describe) where

import Data.Kind (Type)

data Tag = A | B

type family Count (t :: Tag) :: Type where
  Count 'A = Int
  Count 'B = String

count :: Count 'A -> Count 'B -> String
count n s = show (n + length s)

data GBox where
  MkGBox :: [Int] -> GBox

gbox :: GBox -> Int
gbox (MkGBox xs) = sum xs

describe :: String
describe = count (41 :: Int) "!" ++ "/gbox=" ++ show (gbox (MkGBox [1, 2, 3]))
""",
    "SlicePing.hs-boot": """module SlicePing where

pingVal :: Int
""",
    "SlicePing.hs": """module SlicePing (pingVal) where

import SlicePong (pongVal)

pingVal :: Int
pingVal = pongVal + 1
""",
    "SlicePong.hs": """module SlicePong (pongVal, pingPlusPong) where

import {-# SOURCE #-} SlicePing (pingVal)

pongVal :: Int
pongVal = 10

pingPlusPong :: Int
pingPlusPong = pingVal + pongVal
""",
    "SliceTop.hs": """module SliceTop (report) where

import SliceBase (Item, mkItem, total, ctotal, gtag, Count(..))
import SliceLedger (runLedger, runCoord)
import SliceWorker (runVictim, runPool)
import SliceBuf (bufSum, bufSize, bufCopy)
import SliceUnboxed (getFst, showPick)
import SliceFam (describe)
import SlicePong (pingPlusPong)

report :: IO [String]
report = do
  let items = [mkItem "s4-a" 5, mkItem "s4-b" 6]
  ledger <- runLedger
  coord <- runCoord
  victim <- runVictim
  pool <- runPool
  return
    [ "base=" ++ show (total items)
    , "via=" ++ show (ctotal [Count 1, Count 2, Count 3]) ++ "/tag=" ++ gtag (mkItem "t" 1)
    , "ledger=" ++ show ledger ++ "/coord=" ++ show coord
    , "victim=" ++ victim ++ "/pool=" ++ show pool
    , "buf=" ++ show bufSum ++ "/" ++ show bufSize ++ "/" ++ show bufCopy
    , "unboxed=" ++ show (getFst 41) ++ "/" ++ showPick True ++ "/" ++ showPick False
    , "fam=" ++ describe
    , "boot=" ++ show pingPlusPong
    ]
""",
    "Main.hs": """module Main (main) where

import SliceTop (report)

main :: IO ()
main = do
  lines_ <- report
  mapM_ putStrLn lines_
""",
}

EXPECTED_SLICE4_LINES = (
    "base=11",
    "via=Count 6/tag=Item",
    "ledger=33/coord=7",
    "victim=interrupted:True/pool=42",
    "buf=15/4/42",
    "unboxed=41/n=7/seven",
    "fam=42/gbox=6",
    "boot=21",
)


def fixture_slice4_sources() -> dict[str, str]:
    """Return the slice-4 flagship closure (module file -> source text)."""
    return dict(FIXTURE_SLICE4)


#: Slice-5 flagship closure: the deep typeclass/newtype/STM-queue/MVar
#: patterns real simplex-chat / cardano-node module graphs need beyond
#: slice 4 — a multi-parameter typeclass with functional dependencies,
#: an associated type family, an existential peer wrapper and a
#: RankNTypes runner (``typed-protocols`` shape), a GND newtype over IO
#: (``unliftio`` ``MonadIO``-stack shape), standalone deriving, pattern
#: synonyms with a view-pattern use site, STM ``TQueue`` traffic
#: (``readTQueue``'s ``$w`` worker survives ``-O1``/``-O2`` out of line,
#: so the link needs the genuine unit-``stm`` closure document — see
#: ``tests/ecosystem-closure/PROVENANCE.md``), ``TChan`` round-trip,
#: ``orElse``/``check`` coordination across ``forkIO``, and
#: ``modifyMVar``/``withMVar`` counters — compiled as ONE frontend
#: ``-c`` batch and run live on Temurin byte-identically against the
#: pinned native oracle.
FIXTURE_SLICE5: dict[str, str] = {
    "Proto.hs": """{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TypeApplications #-}
module Proto (Peer(..), Msg(..), runPeer, SomePeer(..), withPeer, peerName) where

import Data.Kind (Type)

class Peer ps pr (st :: Type) m | ps m -> pr st where
  type Failure ps :: Type
  yieldMsg :: ps -> st -> m (pr, st)
  peerTag :: ps -> String

data Msg a where
  MkMsg :: Show a => a -> Msg a

data SomePeer m = forall ps pr st. Peer ps pr st m => SomePeer ps

withPeer :: SomePeer IO -> String
withPeer (SomePeer ps) = peerTag @_ @_ @_ @IO ps

data Ping = Ping
data Pong = Pong

instance Peer Ping Pong Int IO where
  type Failure Ping = String
  yieldMsg _ st = return (Pong, st + 1)
  peerTag _ = "ping"

peerName :: String
peerName = withPeer (SomePeer Ping)

runPeer :: (forall a. m a -> IO a) -> ps -> st -> IO String
runPeer _ _ _ = return "ran"
""",
    "Store.hs": """{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
module Store (AppM(..), runAppM, pattern Single, pattern Pair, classify, bumpCounter, withCounted, headOr, Tag(..)) where

import Control.Concurrent.MVar
import Control.Monad.IO.Class (MonadIO(..))

newtype AppM a = AppM { unAppM :: IO a }
  deriving newtype (Functor, Applicative, Monad, MonadIO)

runAppM :: AppM a -> IO a
runAppM = unAppM

newtype Tag = Tag String deriving (Eq)
deriving instance Show Tag

pattern Single :: a -> [a]
pattern Single x = [x]

pattern Pair :: a -> a -> [a]
pattern Pair x y = [x, y]

classify :: [Int] -> String
classify (Single x) = "single=" ++ show x
classify (Pair x y) = "pair=" ++ show (x + y)
classify xs = "many=" ++ show (length xs)

stripHead :: [a] -> Maybe (a, [a])
stripHead [] = Nothing
stripHead (x:xs) = Just (x, xs)

headOr :: a -> [a] -> a
headOr _ (stripHead -> Just (x, _)) = x
headOr d _ = d

bumpCounter :: MVar Int -> IO Int
bumpCounter mv = modifyMVar mv (\\n -> return (n + 1, n + 1))

withCounted :: MVar Int -> (Int -> IO a) -> IO a
withCounted mv action = withMVar mv action
""",
    "Queue.hs": """module Queue (runQueue, runRace, runQueueExtras) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Concurrent.STM.TQueue
import Control.Concurrent.STM.TChan

runQueue :: IO Int
runQueue = do
  q <- newTQueueIO :: IO (TQueue Int)
  atomically (writeTQueue q 20 >> writeTQueue q 22)
  a <- atomically (readTQueue q)
  b <- atomically (readTQueue q)
  return (a + b)

runQueueExtras :: IO String
runQueueExtras = do
  q <- newTQueueIO :: IO (TQueue Int)
  e0 <- atomically (isEmptyTQueue q)
  atomically (writeTQueue q 5 >> writeTQueue q 6)
  e1 <- atomically (isEmptyTQueue q)
  m1 <- atomically (tryReadTQueue q)
  atomically (unGetTQueue q 7)
  v <- atomically (readTQueue q)
  rest <- atomically (flushTQueue q)
  e2 <- atomically (isEmptyTQueue q)
  mp <- atomically (tryPeekTQueue q)
  return (show e0 ++ "/" ++ show e1 ++ "/" ++ show m1 ++ "/" ++ show v ++ "/" ++ show rest ++ "/" ++ show e2 ++ "/" ++ show mp)

runRace :: IO String
runRace = do
  fast <- newTVarIO False
  slow <- newTVarIO False
  _ <- forkIO (do { threadDelay 50000; atomically (writeTVar fast True) })
  _ <- forkIO (do { threadDelay 5000000; atomically (writeTVar slow True) })
  winner <- atomically ((do { f <- readTVar fast; check f; return "fast" }) `orElse` (do { s <- readTVar slow; check s; return "slow" }))
  ch <- newTChanIO :: IO (TChan String)
  atomically (writeTChan ch winner)
  atomically (readTChan ch)
""",
    "Main.hs": """module Main (main) where

import Proto (peerName)
import Store (runAppM, classify, bumpCounter, withCounted, headOr, Tag(..), AppM(..))
import Queue (runQueue, runRace, runQueueExtras)
import Control.Concurrent.MVar (newMVar)

main :: IO ()
main = do
  putStrLn ("peer=" ++ peerName)
  putStrLn ("tag=" ++ show (Tag "t"))
  q <- runQueue
  putStrLn ("queue=" ++ show q)
  x <- runQueueExtras
  putStrLn ("qextra=" ++ x)
  r <- runRace
  putStrLn ("race=" ++ r)
  mv <- newMVar (41 :: Int)
  n <- runAppM (AppM (bumpCounter mv))
  putStrLn ("counter=" ++ show n)
  putStrLn (classify [1])
  putStrLn (classify [1, 2])
  putStrLn (classify [1, 2, 3])
  putStrLn ("heads=" ++ show (headOr 0 [8, 9]) ++ "/" ++ show (headOr 0 ([] :: [Int])))
  s <- withCounted mv return
  putStrLn ("with=" ++ show s)
""",
}

EXPECTED_SLICE5_LINES = (
    "peer=ping",
    'tag=Tag "t"',
    "queue=42",
    "qextra=True/False/Just 5/7/[6]/True/Nothing",
    "race=fast",
    "counter=42",
    "single=1",
    "pair=3",
    "many=3",
    "heads=8/0",
    "with=42",
)


def fixture_slice5_sources() -> dict[str, str]:
    """Return the slice-5 flagship closure (module file -> source text)."""
    return dict(FIXTURE_SLICE5)

#: Slice-6 flagship closure: the bracketed-exception + masked-async
#: STM-queue-worker + strict binary-frame + pure-SHA-256 patterns real
#: simplex-chat / cardano-node module graphs need beyond slice 5 — a
#: ``bracket`` acquire/release log with an in-body exception caught
#: deterministically, a masked STM ``TQueue`` worker processing
#: length-prefixed big-endian binary frames (strict fields, explicit
#: ``Left`` refusal on truncated header/payload), a from-scratch pure
#: ``SHA-256`` (NIST vectors as the allowlist) digesting each encoded
#: frame, ``mask``/``getMaskingState``/``throwTo``/``finally`` worker
#: lifecycle with ``takeMVar``-observed cleanup — compiled as ONE
#: frontend ``-c`` batch and run live on Temurin byte-identically
#: against the pinned native oracle.
FIXTURE_SLICE6: dict[str, str] = {
    "Frame.hs": """{-# LANGUAGE StrictData #-}
module Frame (Frame(..), encodeFrame, decodeFrame) where

import Data.Word (Word8, Word32)
import Data.Bits (shiftR, shiftL, (.&.), (.|.))

data Frame = Frame { frameTag :: !Word8, framePayload :: ![Word8] }
  deriving (Show, Eq)

word32BE :: Word32 -> [Word8]
word32BE w =
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

word32FromBE :: [Word8] -> Word32
word32FromBE [b3, b2, b1, b0] =
  (fromIntegral b3 `shiftL` 24) .|. (fromIntegral b2 `shiftL` 16) .|.
  (fromIntegral b1 `shiftL` 8) .|. fromIntegral b0
word32FromBE _ = 0

encodeFrame :: Frame -> [Word8]
encodeFrame (Frame tag payload) =
  tag : word32BE (fromIntegral (length payload)) ++ payload

decodeFrame :: [Word8] -> Either String (Frame, [Word8])
decodeFrame (tag:b3:b2:b1:b0:rest) =
  let len = fromIntegral (word32FromBE [b3, b2, b1, b0]) :: Int
  in if len <= length rest
     then Right (Frame tag (take len rest), drop len rest)
     else Left "truncated-payload"
decodeFrame _ = Left "truncated-header"
""",
    "Sha256.hs": """module Sha256 (sha256Hex) where

import Data.Word (Word8, Word32, Word64)
import Data.Bits (xor, shiftR, shiftL, rotateR, (.&.), (.|.))
import Data.List (foldl')

kTable :: [Word32]
kTable =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5
  , 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc
  , 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7
  , 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3
  , 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5
  , 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

hInit :: [Word32]
hInit =
  [ 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

ch :: Word32 -> Word32 -> Word32 -> Word32
ch x y z = (x .&. y) `xor` ((0xffffffff `xor` x) .&. z)

maj :: Word32 -> Word32 -> Word32 -> Word32
maj x y z = (x .&. y) `xor` (x .&. z) `xor` (y .&. z)

bigS0 :: Word32 -> Word32
bigS0 x = rotateR x 2 `xor` rotateR x 13 `xor` rotateR x 22

bigS1 :: Word32 -> Word32
bigS1 x = rotateR x 6 `xor` rotateR x 11 `xor` rotateR x 25

smallS0 :: Word32 -> Word32
smallS0 x = rotateR x 7 `xor` rotateR x 18 `xor` shiftR x 3

smallS1 :: Word32 -> Word32
smallS1 x = rotateR x 17 `xor` rotateR x 19 `xor` shiftR x 10

bytesToWord32BE :: [Word8] -> Word32
bytesToWord32BE [b3, b2, b1, b0] =
  (fromIntegral b3 `shiftL` 24) .|. (fromIntegral b2 `shiftL` 16) .|.
  (fromIntegral b1 `shiftL` 8) .|. fromIntegral b0
bytesToWord32BE _ = 0

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

padMessage :: [Word8] -> [Word8]
padMessage msg = msg ++ [0x80] ++ zeros ++ lenBE
  where
    bitLen :: Word64
    bitLen = fromIntegral (length msg) * 8
    lenBE =
      [ fromIntegral ((bitLen `shiftR` 56) .&. 0xff)
      , fromIntegral ((bitLen `shiftR` 48) .&. 0xff)
      , fromIntegral ((bitLen `shiftR` 40) .&. 0xff)
      , fromIntegral ((bitLen `shiftR` 32) .&. 0xff)
      , fromIntegral ((bitLen `shiftR` 24) .&. 0xff)
      , fromIntegral ((bitLen `shiftR` 16) .&. 0xff)
      , fromIntegral ((bitLen `shiftR` 8) .&. 0xff)
      , fromIntegral (bitLen .&. 0xff)
      ]
    total = length msg + 1 + 8
    padLen = (64 - (total `mod` 64)) `mod` 64
    zeros = replicate padLen 0

atWord :: [Word32] -> Int -> Word32
atWord (y:_) 0 = y
atWord (_:ys) n = atWord ys (n - 1)
atWord [] _ = 0

buildSchedule :: [Word32] -> [Word32]
buildSchedule w16 = take 64 (w16 ++ [ step i | i <- [16..63] ])
  where
    ext j
      | j < 16 = atWord w16 j
      | otherwise = step j
    step i = smallS1 (ext (i - 2)) + ext (i - 7) +
             smallS0 (ext (i - 15)) + ext (i - 16)

compress :: [Word32] -> [Word32] -> [Word32]
compress [a,b,c,d,e,f,g,h] ws = [a',b',c',d',e',f',g',h']
  where
    (_, a', b', c', d', e', f', g', h') =
      foldl' stepRound (0,a,b,c,d,e,f,g,h) (zip kTable ws)
    stepRound (_, ra, rb, rc, rd, re, rf, rg, rh) (ki, wi) =
      let t1 = rh + bigS1 re + ch re rf rg + ki + wi
          t2 = bigS0 ra + maj ra rb rc
      in (0, t1 + t2, ra, rb, rc, rd + t1, re, rf, rg)
compress _ _ = hInit

processBlock :: [Word32] -> [Word8] -> [Word32]
processBlock st blk =
  zipWith (+) st (compress st (buildSchedule (map bytesToWord32BE (chunksOf 4 blk))))

digestWords :: [Word8] -> [Word32]
digestWords msg = foldl' processBlock hInit (chunksOf 64 (padMessage msg))

hexDigit :: Word8 -> Char
hexDigit n
  | n == 0 = '0' | n == 1 = '1' | n == 2 = '2' | n == 3 = '3'
  | n == 4 = '4' | n == 5 = '5' | n == 6 = '6' | n == 7 = '7'
  | n == 8 = '8' | n == 9 = '9' | n == 10 = 'a' | n == 11 = 'b'
  | n == 12 = 'c' | n == 13 = 'd' | n == 14 = 'e' | otherwise = 'f'

byteHex :: Word8 -> String
byteHex b = [hexDigit (b `shiftR` 4), hexDigit (b .&. 0x0f)]

word32Hex :: Word32 -> String
word32Hex w = concatMap byteHex
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

sha256Hex :: [Word8] -> String
sha256Hex msg = concatMap word32Hex (digestWords msg)
""",
    "Bracket.hs": """module Bracket (bracketLog, maskedState) where

import Control.Exception (bracket, try, mask_, getMaskingState, IOException)
import Control.Concurrent.MVar (newMVar, modifyMVar_, readMVar)

bracketLog :: IO String
bracketLog = do
  lg <- newMVar ([] :: [String])
  let note s = modifyMVar_ lg (\\xs -> return (xs ++ [s]))
  r <- try (bracket (note "acq") (\\_ -> note "rel") (\\_ -> do
    note "body"
    ioError (userError "Boom"))) :: IO (Either IOException ())
  en <- readMVar lg
  let outcome = case r of
        Left _ -> "caught"
        Right _ -> "ok"
  return (comma en ++ "/" ++ outcome)

comma :: [String] -> String
comma [] = ""
comma [x] = x
comma (x:xs) = x ++ "," ++ comma xs

maskedState :: IO String
maskedState = mask_ (do
  st <- getMaskingState
  return (show st))
""",
    "QueueWorker.hs": """module QueueWorker (runWorker) where

import Control.Concurrent (forkIO, throwTo)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, takeMVar, putMVar, modifyMVar_, readMVar)
import Control.Concurrent.STM (atomically)
import Control.Concurrent.STM.TQueue (newTQueueIO, writeTQueue, readTQueue, TQueue)
import Control.Exception (mask, mask_, finally, AsyncException(ThreadKilled))
import Frame (Frame(..), encodeFrame)
import Sha256 (sha256Hex)

worker :: TQueue (Maybe Frame) -> TQueue String -> IO ()
worker jobs results = loop `finally` return ()
  where
    loop = do
      mf <- atomically (readTQueue jobs)
      case mf of
        Nothing -> return ()
        Just f -> do
          let d = sha256Hex (encodeFrame f)
          mask_ (atomically (writeTQueue results d))
          loop

runWorker :: IO String
runWorker = mask (\\_ -> do
  jobs <- newTQueueIO
  results <- newTQueueIO
  cleaned <- newEmptyMVar
  seen <- newMVar (0 :: Int)
  tid <- forkIO ((worker jobs results >> return ()) `finally` putMVar cleaned ())
  let frames = [Frame 1 [104, 105], Frame 2 [106], Frame 7 []]
  mapM_ (atomically . writeTQueue jobs . Just) frames
  ds <- mapM (\\_ -> atomically (readTQueue results)) frames
  mapM_ (\\_ -> modifyMVar_ seen (\\n -> return (n + 1))) ds
  throwTo tid ThreadKilled
  takeMVar cleaned
  n <- readMVar seen
  return ("processed=" ++ show n ++ "/cleanup=True/d0=" ++ take 8 (head ds)))
  where
    head (x:_) = x
    head [] = ""
""",
    "Main.hs": """module Main (main) where

import Data.Word (Word8)
import Bracket (bracketLog, maskedState)
import QueueWorker (runWorker)
import Frame (Frame(..), encodeFrame, decodeFrame)
import Sha256 (sha256Hex)

bytes :: String -> [Word8]
bytes = map (fromIntegral . fromEnum)

decodeAll :: [Word8] -> Either String [Frame]
decodeAll [] = Right []
decodeAll bs = case decodeFrame bs of
  Left e -> Left e
  Right (f, rest) -> case decodeAll rest of
    Left e -> Left e
    Right fs -> Right (f : fs)

errOnly :: Either String a -> String
errOnly (Left e) = e
errOnly (Right _) = "decoded?!"

main :: IO ()
main = do
  b <- bracketLog
  putStrLn ("bracket=" ++ b)
  m <- maskedState
  putStrLn ("mask=" ++ m)
  w <- runWorker
  putStrLn ("worker=" ++ w)
  putStrLn ("sha-abc=" ++ sha256Hex (bytes "abc"))
  putStrLn ("sha-empty=" ++ sha256Hex [])
  putStrLn ("sha-multi=" ++ sha256Hex (bytes "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))
  let frames = [Frame 1 [104, 105], Frame 2 (bytes "ok!"), Frame 7 []]
  let enc = concatMap encodeFrame frames
  let framesCheck = case decodeAll enc of
        Right fs | fs == frames -> "ok"
        _ -> "MISMATCH"
  putStrLn ("frames=" ++ show (length frames) ++ "/" ++ framesCheck)
  let full1 = encodeFrame (Frame 9 [1, 2, 3])
  let cut = take (length full1 - 1) full1
  putStrLn ("corrupt=" ++ errOnly (decodeFrame (take 3 enc)) ++ "/" ++ errOnly (decodeFrame cut))
""",
}

EXPECTED_SLICE6_LINES = (
    "bracket=acq,body,rel/caught",
    "mask=MaskedInterruptible",
    "worker=processed=3/cleanup=True/d0=028bcceb",
    "sha-abc=ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
    "sha-empty=e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
    "sha-multi=248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1",
    "frames=3/ok",
    "corrupt=truncated-header/truncated-payload",
)


def fixture_slice6_sources() -> dict[str, str]:
    """Return the slice-6 flagship closure (module file -> source text)."""
    return dict(FIXTURE_SLICE6)

#: Slice-7 flagship closure: strict State/CPS parser combinators +
#: IORef/MVar worker pool + mask/bracketOnError structured cleanup +
#: deterministic JSON/wire framing — compiled as ONE frontend -c batch
#: and run live on Temurin byte-identically against the pinned oracle.
FIXTURE_SLICE7: dict[str, str] = {
    "StrictParse.hs": """{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE BangPatterns #-}
module StrictParse
  ( PState(..)
  , PErr(..)
  , Parser(..)
  , runParserFull
  , pFail
  , pChar
  , pString
  , pChoice
  , pMany
  , pMany1
  , pSepBy
  , JVal(..)
  , parseJValFull
  ) where

-- | Strict parser state: byte offset plus nesting depth. Both fields
-- are strict so no live Haskell state ever hides in a lazy thunk.
data PState = PState { pOff :: !Int, pDepth :: !Int }
  deriving (Show, Eq)

-- | Parse failure: byte offset plus a deterministic message.
data PErr = PErr { eOff :: !Int, eMsg :: String }
  deriving (Show, Eq)

-- | CPS parser: the success continuation receives the value, the
-- forced next state, and the remaining input; the failure
-- continuation receives the error. Backtracking restores the exact
-- input state captured at the choice point.
newtype Parser a = Parser
  { runParser :: forall r. PState -> String
              -> (a -> PState -> String -> r)
              -> (PErr -> r)
              -> r }

instance Functor Parser where
  fmap f (Parser p) = Parser $ \\st inp ok fk ->
    p st inp (\\x st' inp' -> ok (f x) st' inp') fk

instance Applicative Parser where
  pure x = Parser $ \\st inp ok _ -> ok x st inp
  (Parser pf) <*> (Parser px) = Parser $ \\st inp ok fk ->
    pf st inp (\\f st' inp' -> px st' inp' (\\x st'' inp'' -> ok (f x) st'' inp'') fk) fk

instance Monad Parser where
  return = pure
  (Parser p) >>= f = Parser $ \\st inp ok fk ->
    p st inp (\\x st' inp' -> runParser (f x) st' inp' ok fk) fk

pFail :: String -> Parser a
pFail msg = Parser $ \\st _ _ fk -> fk (PErr (pOff st) msg)

pItem :: Parser Char
pItem = Parser $ \\st inp ok fk -> case inp of
  [] -> fk (PErr (pOff st) "unexpected-end")
  (c:cs) ->
    let !st' = PState (pOff st + 1) (pDepth st)
    in ok c st' cs

pSatisfy :: (Char -> Bool) -> String -> Parser Char
pSatisfy want what = Parser $ \\st inp ok fk -> case inp of
  (c:cs) | want c ->
    let !st' = PState (pOff st + 1) (pDepth st)
    in ok c st' cs
  _ -> fk (PErr (pOff st) ("expected-" ++ what))

pChar :: Char -> Parser Char
pChar c = pSatisfy (== c) [c]

pString :: String -> Parser String
pString [] = pure []
pString (c:cs) = do
  _ <- pSatisfy (== c) [c]
  _ <- pString cs
  pure (c:cs)

pChoice :: Parser a -> Parser a -> Parser a
pChoice (Parser p) (Parser q) = Parser $ \\st inp ok fk ->
  p st inp ok (\\_ -> q st inp ok fk)

pMany :: Parser a -> Parser [a]
pMany (Parser p) = Parser $ \\st inp ok _ ->
  let go !s !rest !acc =
        p s rest (\\x s' rest' -> go s' rest' (x : acc)) (\\_ -> ok (reverse acc) s rest)
  in go st inp []

pMany1 :: Parser a -> Parser [a]
pMany1 p = do
  x <- p
  xs <- pMany p
  pure (x : xs)

pSepBy :: Parser a -> Parser s -> Parser [a]
pSepBy p sep = pChoice (do
  x <- p
  xs <- pMany (sep >> p)
  pure (x : xs)) (pure [])

isHSpace :: Char -> Bool
isHSpace c = c == ' ' || c == '\\n' || c == '\\t' || c == '\\r'

isDigitC :: Char -> Bool
isDigitC c = c >= '0' && c <= '9'

pSpaces :: Parser ()
pSpaces = do
  _ <- pMany (pSatisfy isHSpace "space")
  pure ()

pEnter :: Parser ()
pEnter = Parser $ \\st inp ok _ ->
  let !st' = PState (pOff st) (pDepth st + 1)
  in ok () st' inp

-- | Tiny JSON value language (ecosystem wire idiom).
data JVal
  = JStr String
  | JNum Int
  | JArr [JVal]
  | JObj [(String, JVal)]
  deriving (Show, Eq)

pQuoted :: Parser String
pQuoted = do
  _ <- pChar '"'
  Parser $ \\st inp ok fk ->
    let go !s rest !acc = case rest of
          [] -> fk (PErr (pOff s) "unclosed-quote")
          ('"':cs) ->
            let !s' = PState (pOff s + 1) (pDepth s)
            in ok (reverse acc) s' cs
          ('\\\\':c:cs) ->
            let !s' = PState (pOff s + 2) (pDepth s)
            in case c of
              '"' -> go s' cs ('"':acc)
              '\\\\' -> go s' cs ('\\\\':acc)
              'n' -> go s' cs ('\\n':acc)
              _ -> fk (PErr (pOff s) "bad-escape")
          (c:cs) ->
            let !s' = PState (pOff s + 1) (pDepth s)
            in go s' cs (c:acc)
    in go st inp []

parseJStr :: Parser JVal
parseJStr = fmap JStr pQuoted

parseJNum :: Parser JVal
parseJNum = do
  neg <- pChoice (pChar '-' >> pure True) (pure False)
  ds <- pMany1 (pSatisfy isDigitC "digit")
  let !n = foldl step 0 ds
      step a d = a * 10 + (fromEnum d - fromEnum '0')
  pure (JNum (if neg then negate n else n))

parseJArr :: Parser JVal
parseJArr = do
  _ <- pChar '['
  _ <- pEnter
  _ <- pSpaces
  vs <- pChoice (do
    v <- parseJVal
    rest <- pMany (do _ <- pSpaces; _ <- pChar ','; _ <- pSpaces; parseJVal)
    _ <- pSpaces
    pure (v : rest)) (pure [])
  _ <- pSpaces
  end <- pChoice (pChar ']' >> pure True) (pure False)
  if end then pure (JArr vs) else pFail "unclosed-bracket"

parsePair :: Parser (String, JVal)
parsePair = do
  k <- pQuoted
  _ <- pSpaces
  _ <- pChar ':'
  _ <- pSpaces
  v <- parseJVal
  pure (k, v)

parseJObj :: Parser JVal
parseJObj = do
  _ <- pChar '{'
  _ <- pEnter
  _ <- pSpaces
  kvs <- pChoice (do
    kv <- parsePair
    rest <- pMany (do _ <- pSpaces; _ <- pChar ','; _ <- pSpaces; parsePair)
    _ <- pSpaces
    pure (kv : rest)) (pure [])
  _ <- pSpaces
  end <- pChoice (pChar '}' >> pure True) (pure False)
  if end then pure (JObj kvs) else pFail "unclosed-brace"

-- | Look at the next input character without consuming it.
pPeek :: Parser (Maybe Char)
pPeek = Parser $ \\st inp ok _ -> case inp of
  [] -> ok Nothing st inp
  (c:_) -> ok (Just c) st inp

parseJVal :: Parser JVal
parseJVal = do
  _ <- pSpaces
  mc <- pPeek
  v <- case mc of
    Just '"' -> parseJStr
    Just '[' -> parseJArr
    Just '{' -> parseJObj
    Just c | c == '-' || isDigitC c -> parseJNum
    _ -> pFail "expected-value"
  _ <- pSpaces
  pure v

runParserFull :: Parser a -> String -> Either PErr (a, PState)
runParserFull (Parser p) inp =
  p (PState 0 0) inp okC Left
  where
    okC x st rest = case rest of
      [] -> Right (x, st)
      _ -> Left (PErr (pOff st) "trailing-input")

parseJValFull :: String -> Either PErr (JVal, PState)
parseJValFull = runParserFull parseJVal
""",
    "JsonWire.hs": """{-# LANGUAGE StrictData #-}
module JsonWire
  ( encodeJVal
  , jvalBytes
  , ascii
  , encodeMsg
  , decodeMsg
  , frameAll
  , unframeAll
  , parseMsgText
  , errOf
  , frameErrOf
  ) where

import Data.Word (Word8, Word32)
import Data.Bits (shiftR, shiftL, (.&.), (.|.))
import Data.List (intercalate)
import StrictParse (JVal(..), PErr(..), parseJValFull)

-- | Canonical JSON encoding: fixed key order, no whitespace, minimal
-- escapes. Byte-identical output is a lance requirement, so the
-- encoder never consults ambient state.
encodeJVal :: JVal -> String
encodeJVal (JStr s) = '"' : escapeStr s ++ "\\""
encodeJVal (JNum n) = show n
encodeJVal (JArr vs) = "[" ++ intercalate "," (map encodeJVal vs) ++ "]"
encodeJVal (JObj kvs) = "{" ++ intercalate "," (map encPair kvs) ++ "}"
  where
    encPair (k, v) = '"' : escapeStr k ++ "\\":" ++ encodeJVal v

escapeStr :: String -> String
escapeStr = concatMap esc
  where
    esc '"' = "\\\\\\""
    esc '\\\\' = "\\\\\\\\"
    esc '\\n' = "\\\\n"
    esc c = [c]

-- | Our corpus is ASCII by construction; the byte projection is exact.
jvalBytes :: JVal -> [Word8]
jvalBytes = map (fromIntegral . fromEnum) . encodeJVal

ascii :: String -> [Word8]
ascii = map (fromIntegral . fromEnum)

word32BE :: Word32 -> [Word8]
word32BE w =
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

word32FromBE :: [Word8] -> Word32
word32FromBE [b3, b2, b1, b0] =
  (fromIntegral b3 `shiftL` 24) .|. (fromIntegral b2 `shiftL` 16) .|.
  (fromIntegral b1 `shiftL` 8) .|. fromIntegral b0
word32FromBE _ = 0

-- | Length-prefixed wire frame: tag byte, big-endian 32-bit length,
-- payload bytes.
encodeMsg :: Word8 -> [Word8] -> [Word8]
encodeMsg tag payload = tag : word32BE (fromIntegral (length payload)) ++ payload

decodeMsg :: [Word8] -> Either String (Word8, [Word8], [Word8])
decodeMsg (tag:b3:b2:b1:b0:rest) =
  let len = fromIntegral (word32FromBE [b3, b2, b1, b0]) :: Int
  in if len <= length rest
     then Right (tag, take len rest, drop len rest)
     else Left "truncated-payload"
decodeMsg _ = Left "truncated-header"

frameAll :: [(Word8, [Word8])] -> [Word8]
frameAll = concatMap (\\(t, p) -> encodeMsg t p)

unframeAll :: [Word8] -> Either String [(Word8, [Word8])]
unframeAll [] = Right []
unframeAll bs = case decodeMsg bs of
  Left e -> Left e
  Right (t, p, rest) -> case unframeAll rest of
    Left e -> Left e
    Right ps -> Right ((t, p) : ps)

-- | Parse framed JSON text back to a value; failures surface the
-- deterministic parser message (unclosed-*, bad-escape, ...).
parseMsgText :: [Word8] -> Either String JVal
parseMsgText bytes = case parseJValFull (map (toEnum . fromIntegral) bytes) of
  Left err -> Left (eMsg err)
  Right (v, _) -> Right v

errOf :: Either String JVal -> String
errOf (Left e) = e
errOf (Right _) = "parsed?!"

frameErrOf :: Either String a -> String
frameErrOf (Left e) = e
frameErrOf (Right _) = "framed?!"
""",
    "WorkPool.hs": """{-# LANGUAGE BangPatterns #-}
module WorkPool
  ( runPoolJobs
  , fnvHex
  ) where

import Control.Concurrent (forkIO, ThreadId, killThread)
import Control.Concurrent.MVar
import Control.Exception (mask, bracketOnError, finally)
import Data.Bits (xor, shiftR, (.&.))
import Data.IORef
import Data.List (foldl', sortBy)
import Data.Word (Word8, Word32)

-- | FNV-1a 32-bit digest, hex-encoded. Pure and total: the worker
-- pool's deterministic stand-in for a content hash over each payload.
fnvHex :: [Word8] -> String
fnvHex = word32Hex . foldl' step 0x811c9dc5
  where
    step h b = (h `xor` fromIntegral b) * 0x01000193

word32Hex :: Word32 -> String
word32Hex w = concatMap byteHex
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

hexDigit :: Word8 -> Char
hexDigit n
  | n == 0 = '0' | n == 1 = '1' | n == 2 = '2' | n == 3 = '3'
  | n == 4 = '4' | n == 5 = '5' | n == 6 = '6' | n == 7 = '7'
  | n == 8 = '8' | n == 9 = '9' | n == 10 = 'a' | n == 11 = 'b'
  | n == 12 = 'c' | n == 13 = 'd' | n == 14 = 'e' | otherwise = 'f'

byteHex :: Word8 -> String
byteHex b = [hexDigit (b `shiftR` 4), hexDigit (b .&. 0x0f)]

-- | Fixed worker pool over indexed payloads. Spawning is masked and
-- guarded by 'bracketOnError' (a mid-spawn failure kills the workers
-- already started); each worker digests payloads until the job queue
-- drains. Results are sorted by job index before returning, so stdout
-- is identical for every schedule.
runPoolJobs :: Int -> [[Word8]] -> IO [(Int, String)]
runPoolJobs nWanted payloads = mask $ \\restore -> do
  let nWorkers = max 1 nWanted
  jobs <- newMVar (zip [0 :: Int ..] payloads)
  results <- newMVar ([] :: [(Int, String)])
  counter <- newIORef (0 :: Int)
  done <- newEmptyMVar
  let worker = loop
        where
          loop = do
            mj <- modifyMVar jobs (\\js -> return (drop 1 js, take 1 js))
            case mj of
              [] -> return ()
              ((i, p) : _) -> do
                let !d = fnvHex p
                atomicModifyIORef' counter (\\c -> (c + 1, ()))
                modifyMVar_ results (\\rs -> return ((i, d) : rs))
                putMVar done ()
                loop
  _tids <- bracketOnError
    (mapM (\\_ -> forkIO (restore worker `finally` return ())) [1..nWorkers])
    (\\started -> mapM_ killThread started)
    (\\tids -> return tids)
  mapM_ (\\_ -> takeMVar done) payloads
  rs <- readMVar results
  _n <- readIORef counter
  return (sortBy (\\(a, _) (b, _) -> compare a b) rs)
""",
    "Cleanup.hs": """module Cleanup
  ( onErrorLog
  , cleanPathLog
  , maskStateName
  , maskedKillLog
  ) where

import Control.Concurrent (forkIO, threadDelay, throwTo)
import Control.Concurrent.MVar
import Control.Exception

commas :: [String] -> String
commas [] = ""
commas [x] = x
commas (x:xs) = x ++ "," ++ commas xs

-- | 'bracketOnError' with a failing body: the release still runs and
-- the exception is caught deterministically.
onErrorLog :: IO String
onErrorLog = do
  lg <- newMVar ([] :: [String])
  let note s = modifyMVar_ lg (\\xs -> return (xs ++ [s]))
  r <- try (bracketOnError (note "acq") (\\_ -> note "rel") (\\_ -> do
    note "body"
    ioError (userError "S7-Boom"))) :: IO (Either IOException ())
  en <- readMVar lg
  let outcome = case r of
        Left _ -> "caught"
        Right _ -> "ok"
  return ("onerror=" ++ commas en ++ "/" ++ outcome)

-- | 'bracketOnError' success path: no failure, so no release.
cleanPathLog :: IO String
cleanPathLog = do
  lg <- newMVar ([] :: [String])
  let note s = modifyMVar_ lg (\\xs -> return (xs ++ [s]))
  r <- bracketOnError (note "a") (\\_ -> note "r") (\\_ -> note "b" >> return (42 :: Int))
  en <- readMVar lg
  return ("cleanpath=" ++ commas en ++ "/" ++ show r)

-- | Masking-state observation under uninterruptible mask.
maskStateName :: IO String
maskStateName = uninterruptibleMask $ \\_ -> do
  st <- getMaskingState
  return ("maskstate=" ++ show st)

-- | Masked parent kills a blocked child: the child's 'finally'
-- cleanup observably runs before we report.
maskedKillLog :: IO String
maskedKillLog = mask_ $ do
  cleaned <- newEmptyMVar
  started <- newEmptyMVar
  tid <- forkIO ((do putMVar started (); threadDelay 5000000) `finally` putMVar cleaned ())
  takeMVar started
  throwTo tid ThreadKilled
  takeMVar cleaned
  return "maskedkill=cleaned"
""",
    "App.hs": """module App
  ( seedDocs
  , reportFor
  , refusals
  , prelude
  ) where

import Cleanup (onErrorLog, cleanPathLog, maskStateName, maskedKillLog)
import JsonWire
import StrictParse (JVal(..), PState(..), parseJValFull)
import WorkPool (runPoolJobs, fnvHex)

-- | Deterministic per-seed corpus: four JSON documents whose names
-- and tags derive from the seed. Pure and total.
seedDocs :: Int -> [JVal]
seedDocs seed =
  [ JObj [ ("id", JNum i)
         , ("name", JStr ("n" ++ show (seed + i)))
         , ("tags", JArr [JStr "a", JNum (seed * i)])
         ]
  | i <- [1..4]
  ]

depthOf :: [JVal] -> String
depthOf (d:_) = case parseJValFull (encodeJVal d) of
  Right (_, st) -> "depth=" ++ show (pDepth st)
  Left _ -> "depth=FAIL"
depthOf [] = "depth=empty"

-- | One seed's end-to-end lane: canonical encode, wire framing,
-- round-trip check, reparse check, pooled digest. The single line
-- carries every stage verdict.
reportFor :: Int -> IO String
reportFor seed = do
  let docs = seedDocs seed
      msgs = zip [1..] (map jvalBytes docs)
      wire = frameAll msgs
      rt = case unframeAll wire of
        Right ps | map snd ps == map snd msgs -> "ok"
        _ -> "MISMATCH"
      reparsed = map (parseMsgText . snd) msgs
      pok = if reparsed == map Right docs then "ok" else "MISMATCH"
  hashed <- runPoolJobs 3 (map (\\(t, p) -> encodeMsg t p) msgs)
  let combo = fnvHex (ascii (concatMap snd hashed))
  return ("seed=" ++ show seed
          ++ "/jobs=" ++ show (length msgs)
          ++ "/" ++ depthOf docs
          ++ "/roundtrip=" ++ rt
          ++ "/reparse=" ++ pok
          ++ "/pool=" ++ show (length hashed)
          ++ "/digest=" ++ combo)

-- | Fail-closed legs: unclosed delimiters and truncated frames refuse
-- with deterministic messages on every runtime.
refusals :: [String]
refusals =
  [ "unclosed=" ++ errOf (parseMsgText (ascii "\\"abc"))
      ++ "/" ++ errOf (parseMsgText (ascii "{\\"a\\":1"))
      ++ "/" ++ errOf (parseMsgText (ascii "[1,2"))
  , "truncated=" ++ frameErrOf (decodeMsg [9, 0])
      ++ "/" ++ frameErrOf (decodeMsg (take 7 (encodeMsg 9 [1, 2, 3])))
  ]

prelude :: IO [String]
prelude = sequence [onErrorLog, cleanPathLog, maskStateName, maskedKillLog]
""",
    "Main.hs": """module Main (main) where

import App (prelude, reportFor, refusals)

main :: IO ()
main = do
  intro <- prelude
  mapM_ putStrLn intro
  mapM_ (\\s -> reportFor s >>= putStrLn) [7, 13, 42]
  mapM_ putStrLn refusals
""",
}

EXPECTED_SLICE7_LINES = (
    "onerror=acq,body,rel/caught",
    "cleanpath=a,b/42",
    "maskstate=MaskedUninterruptible",
    "maskedkill=cleaned",
    "seed=7/jobs=4/depth=2/roundtrip=ok/reparse=ok/pool=4/digest=cca4c6f3",
    "seed=13/jobs=4/depth=2/roundtrip=ok/reparse=ok/pool=4/digest=715060f4",
    "seed=42/jobs=4/depth=2/roundtrip=ok/reparse=ok/pool=4/digest=6624ec2a",
    "unclosed=unclosed-quote/unclosed-brace/unclosed-bracket",
    "truncated=truncated-header/truncated-payload",
)


def fixture_slice7_sources() -> dict[str, str]:
    """Return the slice-7 flagship closure (module file -> source text)."""
    return dict(FIXTURE_SLICE7)


#: Slice-8 flagship closure: STM retry/orElse bounded work queue +
#: streaming ByteString/chunk checksum accumulator + masked
#: exception-safe teardown (bracket + async cancellation) -
#: compiled as ONE frontend -c batch and run live on Temurin
#: byte-identically against the pinned native oracle.
FIXTURE_SLICE8: dict[str, str] = {
    "Queue.hs": """module Queue
  ( BQueue
  , newBQueue
  , pushQ
  , popQ
  , popOrElse
  , queueDepth
  ) where

import Control.Concurrent.STM

-- | Bounded STM work queue. Pushing to a full queue retried
-- (blocks); popping an empty queue retries; 'popOrElse' falls back
-- to a default through 'orElse' instead of blocking.
data BQueue a = BQueue (TVar [a]) (TVar Int) Int

newBQueue :: Int -> IO (BQueue a)
newBQueue cap = do
  xs <- newTVarIO []
  n <- newTVarIO 0
  return (BQueue xs n cap)

pushQ :: BQueue a -> a -> STM ()
pushQ (BQueue xs n cap) x = do
  c <- readTVar n
  if c >= cap
    then retry
    else do
      items <- readTVar xs
      writeTVar xs (items ++ [x])
      writeTVar n (c + 1)

popQ :: BQueue a -> STM a
popQ (BQueue xs n _) = do
  items <- readTVar xs
  case items of
    [] -> retry
    (y:ys) -> do
      writeTVar xs ys
      c <- readTVar n
      writeTVar n (c - 1)
      return y

popOrElse :: BQueue a -> a -> STM a
popOrElse q def = popQ q `orElse` return def

queueDepth :: BQueue a -> STM Int
queueDepth (BQueue _ n _) = readTVar n
""",
    "Stream.hs": """{-# LANGUAGE BangPatterns #-}
module Stream
  ( Chunk
  , splitChunks
  , fnvHex
  , accumulate
  , streamDigest
  ) where

import Data.Bits (xor, shiftR, (.&.))
import Data.List (foldl')
import Data.Word (Word8, Word32)

-- | A stream chunk: a byte window of the logical ByteString payload.
type Chunk = [Word8]

-- | Split a payload into fixed-size chunks (last chunk may be short).
-- Refuses non-positive widths fail-closed with an empty stream.
splitChunks :: Int -> [Word8] -> [Chunk]
splitChunks w _
  | w <= 0 = []
splitChunks _ [] = []
splitChunks w xs = take w xs : splitChunks w (drop w xs)

-- | FNV-1a 32-bit digest, hex-encoded. Pure and total.
fnvHex :: [Word8] -> String
fnvHex = word32Hex . foldl' step 0x811c9dc5
  where
    step h b = (h `xor` fromIntegral b) * 0x01000193

word32Hex :: Word32 -> String
word32Hex w = concatMap byteHex
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

hexDigit :: Word8 -> Char
hexDigit n
  | n == 0 = '0' | n == 1 = '1' | n == 2 = '2' | n == 3 = '3'
  | n == 4 = '4' | n == 5 = '5' | n == 6 = '6' | n == 7 = '7'
  | n == 8 = '8' | n == 9 = '9' | n == 10 = 'a' | n == 11 = 'b'
  | n == 12 = 'c' | n == 13 = 'd' | n == 14 = 'e' | otherwise = 'f'

byteHex :: Word8 -> String
byteHex b = [hexDigit (b `shiftR` 4), hexDigit (b .&. 0x0f)]

-- | Streaming accumulator: fold chunks left-to-right, counting bytes
-- and threading the running digest over the concatenation.
accumulate :: [Chunk] -> (Int, String)
accumulate chunks = (total, fnvHex (concat chunks))
  where
    total = foldl' (\\ !a c -> a + length c) 0 chunks

-- | One-shot streaming digest: chunk the payload at width @w@, then
-- accumulate. Widths <= 0 refuse fail-closed to the empty digest.
streamDigest :: [Word8] -> Int -> String
streamDigest bytes w = snd (accumulate (splitChunks w bytes))
""",
    "Pipe.hs": """module Pipe
  ( runPipeline
  , drainOrDefault
  , pipelineCombo
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Concurrent.STM (atomically, retry)
import Data.List (sortBy)
import Data.Word (Word8)
import Queue (BQueue, newBQueue, pushQ, popQ, popOrElse, queueDepth)
import Stream (splitChunks, fnvHex)

-- | Drain whatever is left without blocking: 'orElse' falls back to
-- the default when the queue is empty instead of retry-blocking.
drainOrDefault :: BQueue Int -> Int -> IO Int
drainOrDefault q def = atomically (popOrElse q def)

-- | Bounded-queue streaming pipeline. The producer pushes indexed
-- payloads through a capacity-2 queue (exercising push-side 'retry'
-- back-pressure); two consumers pop (pop-side 'retry' while empty),
-- chunk each payload at width 3, and digest the chunks. Results are
-- sorted by job index so stdout is schedule-independent.
runPipeline :: [[Word8]] -> IO [(Int, String)]
runPipeline payloads = do
  q <- newBQueue 2
  results <- newMVar ([] :: [(Int, String)])
  done <- newEmptyMVar
  let worker = loop
        where
          loop = do
            (i, p) <- atomically (popQ q)
            case i of
              -1 -> return ()
              _ -> do
                let d = fnvHex (concat (splitChunks 3 p))
                modifyMVar_ results (\\rs -> return ((i, d) : rs))
                putMVar done ()
                loop
  _ <- mapM (\\_ -> forkIO worker) [1..(2 :: Int)]
  let indexed = zip [0 :: Int ..] payloads
  mapM_ (\\(i, p) -> atomically (pushQ q (i, p))) indexed
  mapM_ (\\_ -> takeMVar done) indexed
  -- Poison pills: one per worker so both consumers terminate; wait
  -- until both pills are consumed (depth returns to zero).
  mapM_ (\\_ -> atomically (pushQ q (-1, []))) [1..(2 :: Int)]
  atomically (do
    d <- queueDepth q
    if d == 0 then return () else retry)
  rs <- readMVar results
  return (sortBy (\\(a, _) (b, _) -> compare a b) rs)

-- | Checksum over the ordered per-job digests.
pipelineCombo :: [(Int, String)] -> String
pipelineCombo rs =
  fnvHex (map (fromIntegral . fromEnum) (concatMap snd rs))
""",
    "Teardown.hs": """module Teardown
  ( teardownLog
  , maskedState
  , cancelLog
  ) where

import Control.Concurrent (forkIO, threadDelay, throwTo)
import Control.Concurrent.MVar
import Control.Exception

commas :: [String] -> String
commas [] = ""
commas [x] = x
commas (x:xs) = x ++ "," ++ commas xs

-- | 'bracket' with a failing body: acquire runs, the body throws, the
-- release still runs, and the exception is caught deterministically.
teardownLog :: IO String
teardownLog = do
  lg <- newMVar ([] :: [String])
  let note s = modifyMVar_ lg (\\xs -> return (xs ++ [s]))
  r <- try (bracket (note "open") (\\_ -> note "close") (\\_ -> do
    note "work"
    ioError (userError "S8-Boom"))) :: IO (Either IOException ())
  en <- readMVar lg
  let outcome = case r of
        Left _ -> "caught"
        Right _ -> "ok"
  return ("teardown=" ++ commas en ++ "/" ++ outcome)

-- | Masking-state observation under an interruptible mask.
maskedState :: IO String
maskedState = mask_ (do
  st <- getMaskingState
  return ("maskstate=" ++ show st))

-- | Masked parent kills a blocked child: the child's 'finally'
-- cleanup observably runs before we report.
cancelLog :: IO String
cancelLog = mask_ $ do
  cleaned <- newEmptyMVar
  started <- newEmptyMVar
  tid <- forkIO ((do putMVar started (); threadDelay 5000000) `finally` putMVar cleaned ())
  takeMVar started
  throwTo tid ThreadKilled
  takeMVar cleaned
  return "cancelled=cleaned"
""",
    "App.hs": """module App
  ( seedPayloads
  , reportFor
  , refusals
  , prelude
  ) where

import Data.Word (Word8)
import Pipe (runPipeline, drainOrDefault, pipelineCombo)
import Queue (newBQueue)
import Stream (splitChunks, streamDigest, accumulate)
import Teardown (teardownLog, maskedState, cancelLog)

-- | Deterministic per-seed corpus: four payloads whose bytes derive
-- from the seed. Pure and total.
seedPayloads :: Int -> [[Word8]]
seedPayloads seed =
  [ [ fromIntegral ((seed * (i + 1) + j) `mod` 251)
    | j <- [0 .. 5 + i] ]
  | i <- [1..4]
  ]

-- | One seed's end-to-end lane: bounded-queue streaming pipeline,
-- ordered per-job digests, combo checksum, 'orElse' drain verdict,
-- and chunk-width census.
reportFor :: Int -> IO String
reportFor seed = do
  let payloads = seedPayloads seed
  jobs <- runPipeline payloads
  emptyQ <- newBQueue 4
  drained <- drainOrDefault emptyQ (-99)
  let combo = pipelineCombo jobs
      widths = map (length . splitChunks 3) payloads
      bytes = sum (map length payloads)
  return ("seed=" ++ show seed
          ++ "/jobs=" ++ show (length jobs)
          ++ "/bytes=" ++ show bytes
          ++ "/widths=" ++ show widths
          ++ "/drain=" ++ show drained
          ++ "/combo=" ++ combo)

-- | Fail-closed legs: non-positive chunk widths refuse to the empty
-- digest, and truncated streams surface deterministic messages.
refusals :: [String]
refusals =
  [ "zerowidth=" ++ streamDigest [1, 2, 3] 0
  , "negwidth=" ++ streamDigest [1, 2, 3] (-2)
  , "emptyacc=" ++ show (accumulate (splitChunks 3 []))
  ]

prelude :: IO [String]
prelude = sequence [teardownLog, maskedState, cancelLog]
""",
    "Main.hs": """module Main (main) where

import App (prelude, reportFor, refusals)

main :: IO ()
main = do
  intro <- prelude
  mapM_ putStrLn intro
  mapM_ (\\s -> reportFor s >>= putStrLn) [11, 23, 57]
  mapM_ putStrLn refusals
""",
}

EXPECTED_SLICE8_LINES = (
    "teardown=open,work,close/caught",
    "maskstate=MaskedInterruptible",
    "cancelled=cleaned",
    "seed=11/jobs=4/bytes=34/widths=[3,3,3,4]/drain=-99/combo=6b44f898",
    "seed=23/jobs=4/bytes=34/widths=[3,3,3,4]/drain=-99/combo=25a52987",
    "seed=57/jobs=4/bytes=34/widths=[3,3,3,4]/drain=-99/combo=49a9c3a8",
    "zerowidth=811c9dc5",
    "negwidth=811c9dc5",
    'emptyacc=(0,"811c9dc5")',
)


def fixture_slice8_sources() -> dict[str, str]:
    """Return the slice-8 flagship closure (module file -> source text)."""
    return dict(FIXTURE_SLICE8)


def write_closure(src_dir: Path,
                  fixture: dict[str, str] | None = None) -> list[Path]:
    """Write the fixture into ``src_dir``; return compiled units (.hs).

    The mutual ``.hs-boot`` interface (``ClosurePing``/``SlicePing``)
    ships beside the sources so GHC (and the frontend) resolve the
    Ping/Pong cycle through it; only ``.hs`` files are passed on the
    compile argv. ``fixture`` defaults to the diamond closure.
    """
    src_dir.mkdir(parents=True, exist_ok=True)
    paths = []
    for name, text in (fixture if fixture is not None
                       else fixture_sources()).items():
        path = src_dir / name
        path.write_text(text, encoding="utf-8")
        if path.suffix == ".hs":
            paths.append(path)
    return sorted(paths)


# Note [B3 live-closure single-pass env scrub]: the secret-name
# tuple was rebuilt on every child spawn and each variable name was
# upper-cased once per secret (7 allocations per variable);
# ``_SECRET_SUBS`` is hoisted and each name is upper-cased once per
# spawn. Scrubbed environments are unchanged.
_SECRET_SUBS = frozenset(("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH"))


def _sanitized_env() -> dict[str, str]:
    env: dict[str, str] = {}
    for k, v in os.environ.items():
        upper = k.upper()
        if any(s in upper for s in _SECRET_SUBS):
            continue
        env[k] = v
    env["LC_ALL"] = "C"
    env["GHC_DAEMON"] = "0"
    return env


def _run_child(argv: list[str], *, timeout: float,
               cwd: Path | None = None) -> subprocess.CompletedProcess:
    proc = subprocess.Popen(
        [str(a) for a in argv], stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, cwd=None if cwd is None else str(cwd),
        env=_sanitized_env(), text=True, start_new_session=True)
    try:
        out, err = proc.communicate(timeout=timeout)
    except subprocess.TimeoutExpired:
        pgid = proc.pid
        try:
            os.killpg(pgid, signal.SIGTERM)
        except OSError:
            pass
        deadline = time.time() + 0.5
        while time.time() < deadline:
            try:
                os.killpg(pgid, 0)
            except OSError:
                break
            time.sleep(0.05)
        try:
            os.killpg(pgid, signal.SIGKILL)
        except OSError:
            pass
        proc.wait()
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def resolve_frontend(explicit: str | None) -> Path | None:
    """Locate the real ``ghc-jvm-frontend`` binary, else None."""
    cands: list[Path] = []
    if explicit:
        cands.append(Path(explicit))
    cands.extend(FRONTEND_CANDIDATES)
    for cand in cands:
        if cand.is_file():
            return cand
    return None


def resolve_ghc(explicit: str | None) -> Path | None:
    """Locate the pinned native oracle ``ghc``, else None."""
    if explicit and Path(explicit).is_file():
        return Path(explicit)
    env = os.environ.get("GHC_BIN", "")
    if env and Path(env).is_file():
        return Path(env)
    if ORACLE_GHC.is_file():
        return ORACLE_GHC
    return None


def _build_root_complete(candidate: Path) -> bool:
    """True when ``candidate`` can serve the live JVM leg.

    The link driver needs the compiler/RTS jars *and* the boot
    archive (``boot-archive.jar`` plus its boot docs); a partial
    ``.build`` shadow — fresh jars but no boot data, as produced
    inside a worktree that never ran ``prepare-demo-stage`` — must
    not win over a complete toolchain root.
    """
    jars = ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar")
    if not all((candidate / "jvm" / jar).is_file() for jar in jars):
        return False
    return (candidate / "boot-archive" / "boot-archive.jar").is_file()


def resolve_build_root(explicit: str | None) -> Path | None:
    """Locate the built JVM toolchain dir (``jvm/`` jars), else None.

    Explicit roots (``--build-root`` / ``JVM_GHC_BUILD_ROOT``) are
    honored verbatim. Auto-discovery prefers a *complete* root —
    jars plus the boot archive the link driver requires — so a
    partial worktree ``.build`` shadow falls through to the
    complete toolchain instead of failing deep inside the driver.
    """
    if explicit:
        cand = Path(explicit)
        return cand if cand.is_dir() else None
    env = os.environ.get("JVM_GHC_BUILD_ROOT", "")
    if env and Path(env).is_dir():
        return Path(env)
    if _build_root_complete(ROOT / ".build"):
        return ROOT / ".build"
    if _build_root_complete(DEFAULT_BUILD_ROOT):
        return DEFAULT_BUILD_ROOT
    return None


def resolve_java() -> str | None:
    """Locate the Temurin 25 ``java`` launcher, else None."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin/java").is_file():
        return str(Path(home, "bin/java"))
    import glob
    for cand in sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java")):
        if Path(cand).is_file():
            return cand
    return None


#: Committed ecosystem closure documents (genuine frontend-minted JSTG
#: closing a demonstrated link gap; see each directory's PROVENANCE.md).
#: The batch driver replaces its default closure set whenever
#: ``--closure-doc`` is passed, so the lane always passes the three
#: defaults plus any slice extras explicitly (never relying on ambient
#: ``.build`` state).
DEFAULT_CLOSURE_DOCS: tuple[str, ...] = (
    "tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json",
    "tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json",
    "s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json",
)

#: Slice-5 ecosystem closure: the three defaults plus the genuine
#: unit-``stm-2.5.3.1`` ``Control.Concurrent.STM.TQueue`` document that
#: closes the ``$wreadTQueue`` link refusal (see
#: ``tests/ecosystem-closure/PROVENANCE.md``).
SLICE5_CLOSURE_DOCS: tuple[str, ...] = DEFAULT_CLOSURE_DOCS + (
    "tests/ecosystem-closure/Control.Concurrent.STM.TQueue.jstg.json",
)

#: Slice-6 ecosystem closure: the same four documents slice 5 needs —
#: the three defaults plus the genuine unit-``stm-2.5.3.1``
#: ``Control.Concurrent.STM.TQueue`` document closing the
#: ``$wreadTQueue`` link gap. Slice 6 adds no new out-of-line worker
#: (its masked worker uses the covered ``readTQueue``/``writeTQueue``
#: surface), so no new mint is required.
SLICE6_CLOSURE_DOCS: tuple[str, ...] = SLICE5_CLOSURE_DOCS

#: Slice-7 ecosystem closure: the same four documents slices 5/6 need.
#: Slice 7's worker pool uses only ``MVar``/``IORef``/``forkIO``
#: (no new out-of-line STM worker), so no new mint is required.
SLICE7_CLOSURE_DOCS: tuple[str, ...] = SLICE6_CLOSURE_DOCS

#: Slice-8 ecosystem closure: the same four documents slices 5/6/7
#: need. Slice 8's bounded queue uses only ``TVar``/``retry``/
#: ``orElse`` (the slice-4-covered STM surface), so no new mint is
#: required.
SLICE8_CLOSURE_DOCS: tuple[str, ...] = SLICE7_CLOSURE_DOCS


def closure_doc_paths(names: tuple[str, ...] | list[str]) -> list[Path]:
    """Resolve closure doc names against the repo root; [] on any miss.

    Paths are anchored at this script's checkout (not the driver's),
    so the lane stays hermetic to the worktree under test.
    """
    out: list[Path] = []
    for name in names:
        cand = ROOT / name
        if not cand.is_file():
            return []
        out.append(cand)
    return out


class BatchDriver:
    """Persistent warm-JVM link driver (``UpstreamTestsuiteBatchDriver``).

    One JVM serves the whole closure link (``-c`` objects -> program
    JAR); startup reads the ``ready`` banner carrying ``rts_jar``,
    ``bc_jar``, and ``posi_lib`` for the later ``ghcjvm.rts.Main`` run.
    Extra ``closure_docs`` are forwarded as ``--closure-doc`` (which
    replaces the driver's default closure set, so callers pass the
    defaults plus extras via :data:`SLICE5_CLOSURE_DOCS`-style lists).
    """

    def __init__(self, build_root: Path, java_bin: str,
                 closure_docs: list[Path] | None = None) -> None:
        self.build_root = build_root
        self.java_bin = java_bin
        self.closure_docs = list(closure_docs) if closure_docs else []
        self.proc: subprocess.Popen[str] | None = None
        self.info: dict[str, object] = {}

    def start(self) -> dict[str, object]:
        """Start the driver JVM and return its ``ready`` record."""
        cp = (f"{self.build_root}/jvm/rts:{self.build_root}/jvm/compiler:"
              f"{self.build_root}/jvm/compiler-test")
        argv = [self.java_bin, "-Xmx4g", "-XX:ActiveProcessorCount=4",
                "-cp", cp, "ghcjvm.compiler.UpstreamTestsuiteBatchDriver"]
        for doc in self.closure_docs:
            argv += ["--closure-doc", str(doc)]
        try:
            self.proc = subprocess.Popen(
                argv,
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL, text=True, bufsize=1,
                start_new_session=True, env=_sanitized_env())
            line = self._readline(DRIVER_TIMEOUT)
            ready = json.loads(line)
            if ready.get("event") != "ready":
                raise RuntimeError(f"driver fatal at startup: {ready}")
        except Exception:
            self.stop()
            raise
        self.info = ready
        return ready

    def _readline(self, timeout: float) -> str:
        assert self.proc is not None and self.proc.stdout is not None
        holder: queue.Queue[str] = queue.Queue()
        threading.Thread(
            target=lambda: holder.put(self.proc.stdout.readline()),
            daemon=True).start()
        try:
            line = holder.get(timeout=timeout)
        except queue.Empty:
            raise RuntimeError("driver read timed out")
        if line == "":
            raise RuntimeError("driver exited (EOF on stdout)")
        return line

    def compile(self, slice_id: str, jstg: list[Path],
                out_jar: Path) -> dict[str, object]:
        """Link one program; returns the driver's result object."""
        assert self.proc is not None and self.proc.stdin is not None
        req = json.dumps({"id": slice_id,
                          "jstg": [str(p) for p in jstg],
                          "out": str(out_jar)})
        self.proc.stdin.write(req + "\n")
        self.proc.stdin.flush()
        res = json.loads(self._readline(DRIVER_TIMEOUT))
        if res.get("id") != slice_id:
            raise RuntimeError(f"driver id mismatch: {res.get('id')!r}")
        return res

    def stop(self) -> None:
        """Terminate the owned driver process group (cleanup only)."""
        proc, self.proc = self.proc, None
        if proc is None:
            return
        pgid = proc.pid
        try:
            if proc.stdin is not None:
                try:
                    proc.stdin.write(json.dumps({"cmd": "quit"}) + "\n")
                    proc.stdin.flush()
                except (OSError, ValueError):
                    pass
        except Exception:
            pass
        try:
            proc.wait(timeout=5)
        except Exception:
            pass
        try:
            os.killpg(pgid, signal.SIGTERM)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        deadline = time.time() + 1.0
        alive = True
        while time.time() < deadline:
            try:
                os.killpg(pgid, 0)
            except (ProcessLookupError, PermissionError, OSError):
                alive = False
                break
            time.sleep(0.05)
        if alive:
            try:
                os.killpg(pgid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError, OSError):
                pass
        try:
            if proc.poll() is None:
                proc.wait(timeout=5)
        except Exception:
            pass
        for stream in (proc.stdin, proc.stdout, proc.stderr):
            try:
                if stream is not None:
                    stream.close()
            except Exception:
                pass


def run_rts_jvm(java_bin: str, info: dict[str, object],
                program_jar: Path, entry: str,
                rundir: Path) -> tuple[int | None, bytes, str]:
    """Run a linked program under ``ghcjvm.rts.Main`` (bounded).

    Returns (rc, stdout, detail). ``--profile native`` matches the
    campaign slice legs; ``--io`` selects the IO program runner.
    """
    rundir.mkdir(parents=True, exist_ok=True)
    argv = [java_bin, "--enable-native-access=ALL-UNNAMED",
            f"-Dghcjvm.posi.lib={info['posi_lib']}", "-Xmx1g",
            "-XX:ActiveProcessorCount=4",
            "-cp", f"{info['rts_jar']}:{info['bc_jar']}",
            "ghcjvm.rts.Main",
            "--profile", "native", "--io", str(program_jar), entry]
    try:
        proc = _run_child(argv, timeout=RUNTIME_TIMEOUT, cwd=rundir)
    except subprocess.TimeoutExpired:
        return None, b"", f"JVM runtime timeout after {RUNTIME_TIMEOUT}s"
    out = proc.stdout
    out_b = out.encode("utf-8", "replace") if isinstance(out, str) else out
    if proc.returncode != 0:
        err = proc.stderr
        detail = (err if isinstance(err, str) else "")[-500:]
        return proc.returncode, out_b, f"rts rc={proc.returncode}: {detail}"
    return proc.returncode, out_b, ""


def link_and_run_jvm(jstg_dir: Path, stems: list[str], workdir: Path,
                     build_root: Path, java_bin: str,
                     entry: str = "Main.main",
                     closure_docs: list[Path] | None = None
                     ) -> dict[str, object]:
    """Link the closure docs to a JAR and run it; return the JVM record.

    Uses the real driver ``-c`` objects -> program JAR lane plus
    ``Loader.check`` inside the driver, then the real RTS. Failures
    carry their stage (``link``/``run``) instead of passing silently.
    ``closure_docs`` (when given) replace the driver's default closure
    set with explicit documents (defaults plus slice extras).
    """
    record: dict[str, object] = {}
    docs = [jstg_dir / f"{stem}.jstg.json" for stem in sorted(stems)]
    missing = [str(p) for p in docs if not p.is_file()]
    if missing:
        return {"stage": "link", "ok": False,
                "detail": f"missing docs for link: {missing}"}
    jar = workdir / "jvm" / "program.jar"
    jar.parent.mkdir(parents=True, exist_ok=True)
    driver = BatchDriver(build_root, java_bin, closure_docs)
    try:
        info = driver.start()
        res = driver.compile("live-closure", docs, jar)
    except (RuntimeError, OSError, ValueError) as exc:
        return {"stage": "link", "ok": False,
                "detail": f"driver link failed: {exc}"}
    finally:
        driver.stop()
    record["link_status"] = res.get("status")
    record["link_refused"] = res.get("refused", [])
    record["link_modules"] = res.get("modules", [])
    if res.get("status") != "ok" or not jar.is_file():
        return {"stage": "link", "ok": False,
                "detail": f"lower: {res.get('status')}: "
                f"{str(res.get('message', ''))[:300]}",
                "link_status": res.get("status"),
                "link_refused": res.get("refused", []),
                "link_modules": res.get("modules", [])}
    rc, out, detail = run_rts_jvm(java_bin, driver.info, jar, entry,
                                 workdir / "jvm" / "run")
    record.update({"stage": "run", "ok": rc == 0, "jvm_rc": rc,
                   "jvm_stdout_sha256": hashlib.sha256(out).hexdigest(),
                   "jvm_stdout": out.decode("utf-8", "replace"),
                   "detail": detail})
    return record


def compile_frontend_batch(frontend: Path, src_dir: Path,
                           out_dir: Path, obj_dir: Path,
                           modules: list[Path]) -> tuple[int | None, str]:
    """One frontend ``-c`` batch over the whole closure (``-no-link``).

    Returns (rc, stderr_tail). Emitted ``.jstg.json`` docs land in
    ``out_dir``. A corrupt module or import cycle must yield nonzero rc.
    """
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir.mkdir(parents=True, exist_ok=True)
    argv = [str(frontend), "--jstg-out", str(out_dir), "-O1", "-no-link",
            "-XHaskell2010", f"-i{src_dir}",
            "-outputdir", str(obj_dir)] + [str(m) for m in modules]
    try:
        proc = _run_child(argv, timeout=FRONTEND_TIMEOUT)
    except subprocess.TimeoutExpired:
        return None, "frontend timeout"
    return proc.returncode, (proc.stderr or "")[-1500:]


# Note [B3 live-closure single-pass doc probe]: the ``.jstg.json``
# suffix was interpolated by f-string per stem; the suffix is hoisted
# once so the per-stem probe performs no per-stem formatting.
_JSTG_JSON_SUFFIX = ".jstg.json"


def validate_docs(out_dir: Path, stems: list[str]) -> tuple[list[str], list[str]]:
    """Split expected stems into (ok, missing-or-corrupt)."""
    ok, bad = [], []
    for stem in stems:
        doc = out_dir / (stem + _JSTG_JSON_SUFFIX)
        try:
            text = doc.read_text(encoding="utf-8")
            json.loads(text)
            ok.append(stem)
        except (OSError, ValueError):
            bad.append(stem)
    return ok, bad


def compile_native(ghc: Path, src_dir: Path,
                   staging: Path) -> tuple[bool, bytes, str]:
    """Compile + run the closure with the native oracle; (ok, stdout, detail)."""
    staging.mkdir(parents=True, exist_ok=True)
    main = src_dir / "Main.hs"
    obj_dir = staging / "oracle-obj"
    binary = staging / "oracle-bin"
    argv = [str(ghc), f"-i{src_dir}", "-outputdir", str(obj_dir),
            "-o", str(binary), str(main)]
    try:
        proc = _run_child(argv, timeout=ORACLE_TIMEOUT, cwd=staging)
    except subprocess.TimeoutExpired:
        return False, b"", "native oracle compile timeout"
    if proc.returncode != 0 or not binary.is_file():
        return False, b"", f"native oracle compile rc={proc.returncode}: " \
            + (proc.stderr or "")[-800:]
    try:
        run = subprocess.run([str(binary)], capture_output=True,
                             timeout=ORACLE_TIMEOUT,
                             env=_sanitized_env(), cwd=str(staging))
    except subprocess.TimeoutExpired:
        return False, b"", "native oracle run timeout"
    if run.returncode != 0:
        return False, b"", f"native oracle rc={run.returncode}"
    return True, run.stdout, ""


NEGATIVE_CYCLE: dict[str, str] = {
    "CycA.hs": "module CycA (aVal) where\nimport CycB (bVal)\naVal :: Int\naVal = bVal + 1\n",
    "CycB.hs": "module CycB (bVal) where\nimport CycA (aVal)\nbVal :: Int\nbVal = aVal + 1\n",
}

NEGATIVE_CORRUPT = "module Corrupt (x) where\nx :: Int\nx = (1 +\n"


def check_negative_refusals(frontend: Path,
                            workdir: Path) -> dict[str, object]:
    """Verify corrupt source and import cycles fail closed.

    Returns a record with per-probe (refused: bool, rc, detail).
    """
    record: dict[str, object] = {}
    # Corrupt probe: syntax error must not emit a usable doc.
    cdir = workdir / "neg-corrupt"
    cdir.mkdir(parents=True, exist_ok=True)
    (cdir / "Corrupt.hs").write_text(NEGATIVE_CORRUPT, encoding="utf-8")
    cout, cobj = cdir / "jstg", cdir / "obj"
    rc, err = compile_frontend_batch(
        frontend, cdir, cout, cobj, [cdir / "Corrupt.hs"])
    doc = cout / "Corrupt.jstg.json"
    usable = False
    if doc.is_file():
        try:
            json.loads(doc.read_text(encoding="utf-8"))
            usable = True
        except ValueError:
            usable = False
    record["corrupt"] = {"rc": rc, "refused": rc != 0 and not usable,
                         "detail": err[-300:]}
    # Cycle probe: mutual imports without hs-boot must be refused.
    ydir = workdir / "neg-cycle"
    ydir.mkdir(parents=True, exist_ok=True)
    for name, text in NEGATIVE_CYCLE.items():
        (ydir / name).write_text(text, encoding="utf-8")
    yout, yobj = ydir / "jstg", ydir / "obj"
    rc2, err2 = compile_frontend_batch(
        frontend, ydir, yout, yobj,
        [ydir / "CycA.hs", ydir / "CycB.hs"])
    docs = list(yout.glob("*.jstg.json"))
    record["cycle"] = {"rc": rc2, "refused": rc2 != 0 and not docs,
                       "detail": err2[-300:]}
    return record


#: Slice-5 FFM-boundary negative probe: a ``foreign import ccall`` of a
#: symbol outside every FFM allowlist (INV-FFI-001) is valid Haskell, so
#: the frontend batch succeeds — but the program must fail closed at
#: link/run time (nonzero RTS exit, explicit REFUSED diagnostics, empty
#: stdout), never silently run with a dangling import.
NEGATIVE_FFM: dict[str, str] = {
    "FfmBad.hs": """{-# LANGUAGE ForeignFunctionInterface #-}
module FfmBad (badCall) where

foreign import ccall unsafe "totally_bogus_symbol_xyz" badCall :: IO Int
""",
    "Main.hs": """module Main (main) where

import FfmBad (badCall)

main :: IO ()
main = do
  n <- badCall
  putStrLn ("bad=" ++ show n)
""",
}


def run_ffm_refusal_probe(workdir: Path, frontend: Path,
                          build_root: Path, java_bin: str,
                          closure_docs: list[Path] | None = None
                          ) -> dict[str, object]:
    """Verify a non-allowlisted FFM import fails closed (slice-5 ``-``).

    Compiles the probe as a real frontend ``-c`` batch (rc 0: the
    import is valid Haskell), links it through the real driver lane,
    and requires a nonzero RTS exit carrying an explicit REFUSED
    diagnostic with empty stdout. Returns the refusal record.
    """
    fdir = workdir / "neg-ffm"
    fdir.mkdir(parents=True, exist_ok=True)
    src_dir = fdir / "src"
    modules = write_closure(src_dir, NEGATIVE_FFM)
    jstg_dir, obj_dir = fdir / "jstg", fdir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    ok, bad = validate_docs(jstg_dir, [p.stem for p in modules])
    record: dict[str, object] = {
        "frontend_rc": rc,
        "frontend_emitted": sorted(ok),
        "frontend_missing": sorted(bad),
        "frontend_stderr_tail": err[-300:],
    }
    if rc != 0 or bad:
        record["refused"] = False
        record["detail"] = "frontend unexpectedly refused valid FFI source"
        return record
    jvm_rec = link_and_run_jvm(
        jstg_dir, sorted(ok), fdir / "jvm-run", build_root, java_bin,
        closure_docs=closure_docs)
    detail = str(jvm_rec.get("detail", ""))
    stdout = jvm_rec.get("jvm_stdout", "")
    refused = (jvm_rec.get("ok") is not True
               and "REFUSED" in detail
               and stdout == "")
    record["jvm"] = jvm_rec
    record["refused"] = refused
    record["detail"] = detail[-300:]
    return record


#: Slice-6 unmasked-async negative probe: a worker that takes an
#: ``MVar`` lock *unmasked*, signals entry, then sleeps while holding
#: it. The main thread kills it with ``throwTo ... ThreadKilled``
#: exactly while it holds the lock. Correct async semantics leak the
#: lock deterministically (``leaked=True``); a runtime that silently
#: masked the kill (or dropped it) would print ``False`` or diverge.
#: The probe holds only when native and JVM agree byte-for-byte on
#: the leak — the bug stays observable, so the slice-6 masked/
#: ``bracket`` worker pattern is load-bearing, never incidental.
NEGATIVE_UNMASKED: dict[str, str] = {
    "LeakDemo.hs": """module LeakDemo (runLeak) where

import Control.Concurrent (forkIO, threadDelay, throwTo)
import Control.Exception (AsyncException(ThreadKilled))
import Control.Concurrent.MVar (newMVar, newEmptyMVar, takeMVar, putMVar, isEmptyMVar)

runLeak :: IO String
runLeak = do
  lock <- newMVar ()
  entered <- newEmptyMVar
  tid <- forkIO $ do
    takeMVar lock
    putMVar entered ()
    threadDelay 5000000
    putMVar lock ()
  takeMVar entered
  throwTo tid ThreadKilled
  threadDelay 100000
  leaked <- isEmptyMVar lock
  return ("leaked=" ++ show leaked)
""",
    "Main.hs": """module Main (main) where

import LeakDemo (runLeak)

main :: IO ()
main = do
  r <- runLeak
  putStrLn r
""",
}


def run_unmasked_leak_probe(workdir: Path, frontend: Path,
                            ghc: Path | None,
                            build_root: Path, java_bin: str,
                            closure_docs: list[Path] | None = None
                            ) -> dict[str, object]:
    """Verify the unmasked-async lock leak stays observable (slice-6 ``-``).

    Compiles the probe as a real frontend ``-c`` batch, runs it under
    the native oracle, links it through the real driver lane, and
    requires JVM stdout byte-identical to the native stdout with both
    carrying ``leaked=True``. Returns the probe record (``holds`` is
    the negative-leg verdict).
    """
    ldir = workdir / "neg-unmasked"
    ldir.mkdir(parents=True, exist_ok=True)
    src_dir = ldir / "src"
    modules = write_closure(src_dir, NEGATIVE_UNMASKED)
    jstg_dir, obj_dir = ldir / "jstg", ldir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    ok, bad = validate_docs(jstg_dir, [p.stem for p in modules])
    record: dict[str, object] = {
        "frontend_rc": rc,
        "frontend_emitted": sorted(ok),
        "frontend_missing": sorted(bad),
        "frontend_stderr_tail": err[-300:],
    }
    if rc != 0 or bad or ghc is None:
        record["holds"] = False
        record["detail"] = "frontend refused valid leak source or no oracle"
        return record
    ok_nat, out_nat, detail_nat = compile_native(
        ghc, src_dir, ldir / "oracle")
    record["native_ok"] = ok_nat
    record["native_detail"] = detail_nat
    record["native_stdout"] = out_nat.decode("utf-8", "replace")
    if not ok_nat:
        record["holds"] = False
        return record
    jvm_rec = link_and_run_jvm(
        jstg_dir, sorted(ok), ldir / "jvm-run", build_root, java_bin,
        closure_docs=closure_docs)
    record["jvm"] = jvm_rec
    native_text = record["native_stdout"]
    jvm_text = jvm_rec.get("jvm_stdout")
    identical = (jvm_rec.get("ok") is True
                 and isinstance(jvm_text, str)
                 and jvm_text.encode("utf-8", "replace") == out_nat)
    record["byte_identical_native"] = identical
    record["holds"] = bool(
        identical and "leaked=True" in native_text
        and "leaked=True" in str(jvm_text))
    return record


#: Slice-7 unclosed-delimiter negative probe: the real slice-7 parser +
#: wire modules driven by delimiter-truncated inputs only. Both runtimes
#: must print the same deterministic refusal lines (fail-closed
#: differential leg: the refusal stays observable, never silently
#: parsed).
NEGATIVE7_BADMAIN: str = """module Main (main) where

import JsonWire (ascii, decodeMsg, encodeMsg, errOf, frameErrOf, parseMsgText)

main :: IO ()
main = do
  putStrLn ("bad-quote=" ++ errOf (parseMsgText (ascii "\\"abc")))
  putStrLn ("bad-brace=" ++ errOf (parseMsgText (ascii "{\\"a\\":1")))
  putStrLn ("bad-bracket=" ++ errOf (parseMsgText (ascii "[1,2")))
  putStrLn ("bad-trailing=" ++ errOf (parseMsgText (ascii "1 2")))
  putStrLn ("bad-trunc=" ++ frameErrOf (decodeMsg [7, 0])
    ++ "/" ++ frameErrOf (decodeMsg (take 7 (encodeMsg 5 [9, 9, 9]))))
"""

NEGATIVE7_MARKERS: tuple[str, ...] = (
    "bad-quote=unclosed-quote",
    "bad-brace=unclosed-brace",
    "bad-bracket=unclosed-bracket",
    "bad-trailing=trailing-input",
    "bad-trunc=truncated-header/truncated-payload",
)

NEGATIVE7_UNCLOSED: dict[str, str] = dict(
    fixture_slice7_sources(), **{"Main.hs": NEGATIVE7_BADMAIN})


def run_unclosed_delim_probe(workdir: Path, frontend: Path,
                             ghc: Path | None,
                             build_root: Path, java_bin: str,
                             closure_docs: list[Path] | None = None
                             ) -> dict[str, object]:
    """Verify unclosed delimiters refuse identically on both runtimes.

    Compiles the slice-7 parser/wire modules with a refusal-only Main
    as a real frontend ``-c`` batch, runs it under the native oracle,
    links it through the real driver lane, and requires JVM stdout
    byte-identical to the native stdout with every marker present.
    """
    udir = workdir / "neg-unclosed"
    udir.mkdir(parents=True, exist_ok=True)
    src_dir = udir / "src"
    modules = write_closure(src_dir, NEGATIVE7_UNCLOSED)
    jstg_dir, obj_dir = udir / "jstg", udir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    ok, bad = validate_docs(jstg_dir, [p.stem for p in modules])
    record: dict[str, object] = {
        "frontend_rc": rc,
        "frontend_emitted": sorted(ok),
        "frontend_missing": sorted(bad),
        "frontend_stderr_tail": err[-300:],
    }
    if rc != 0 or bad or ghc is None:
        record["holds"] = False
        record["detail"] = ("frontend refused valid refusal-only source"
                            " or no oracle")
        return record
    ok_nat, out_nat, detail_nat = compile_native(
        ghc, src_dir, udir / "oracle")
    record["native_ok"] = ok_nat
    record["native_detail"] = detail_nat
    record["native_stdout"] = out_nat.decode("utf-8", "replace")
    if not ok_nat:
        record["holds"] = False
        return record
    jvm_rec = link_and_run_jvm(
        jstg_dir, sorted(ok), udir / "jvm-run", build_root, java_bin,
        closure_docs=closure_docs)
    record["jvm"] = jvm_rec
    native_text = record["native_stdout"]
    jvm_text = jvm_rec.get("jvm_stdout")
    identical = (jvm_rec.get("ok") is True
                 and isinstance(jvm_text, str)
                 and jvm_text.encode("utf-8", "replace") == out_nat)
    record["byte_identical_native"] = identical
    record["holds"] = bool(
        identical
        and all(m in native_text for m in NEGATIVE7_MARKERS)
        and all(m in str(jvm_text) for m in NEGATIVE7_MARKERS))
    return record


def run_corrupt_dep_probe(workdir: Path, frontend: Path) -> dict[str, object]:
    """Verify a corrupted slice-7 dependency is refused fail-closed.

    Truncates the real ``JsonWire`` dependency of the slice-7 graph
    mid-definition; the frontend batch must exit nonzero with no
    usable ``JsonWire`` document.
    """
    cdir = workdir / "neg-corrupt-dep"
    cdir.mkdir(parents=True, exist_ok=True)
    src_dir = cdir / "src"
    fixture = fixture_slice7_sources()
    fixture["JsonWire.hs"] = fixture["JsonWire.hs"][:400] + "\nbroken = (1 +\n"
    modules = write_closure(src_dir, fixture)
    jstg_dir, obj_dir = cdir / "jstg", cdir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    doc = jstg_dir / "JsonWire.jstg.json"
    usable = False
    if doc.is_file():
        try:
            json.loads(doc.read_text(encoding="utf-8"))
            usable = True
        except ValueError:
            usable = False
    return {"rc": rc, "refused": rc != 0 and not usable,
            "detail": err[-300:]}


#: Slice-8 truncated-stream negative probe: the real slice-8 Stream +
#: Queue/Pipe modules driven by refusal-only inputs. Both runtimes
#: must print the same deterministic refusal lines (fail-closed
#: differential leg: degenerate widths and empty accumulations stay
#: observable, never silently digested).
NEGATIVE8_BADMAIN: str = """module Main (main) where

import Pipe (drainOrDefault)
import Queue (newBQueue)
import Stream (splitChunks, streamDigest, accumulate)

main :: IO ()
main = do
  putStrLn ("bad-zerowidth=" ++ streamDigest [9, 9, 9] 0)
  putStrLn ("bad-negwidth=" ++ streamDigest [9, 9, 9] (-5))
  putStrLn ("bad-empty=" ++ show (accumulate (splitChunks 7 [])))
  q <- newBQueue 1
  d <- drainOrDefault q (-7)
  putStrLn ("bad-drain=" ++ show d)
"""

NEGATIVE8_MARKERS: tuple[str, ...] = (
    "bad-zerowidth=811c9dc5",
    "bad-negwidth=811c9dc5",
    'bad-empty=(0,"811c9dc5")',
    "bad-drain=-7",
)

NEGATIVE8_TRUNC: dict[str, str] = dict(
    fixture_slice8_sources(), **{"Main.hs": NEGATIVE8_BADMAIN})


def run_truncated_chunk_probe(workdir: Path, frontend: Path,
                             ghc: Path | None,
                             build_root: Path, java_bin: str,
                             closure_docs: list[Path] | None = None
                             ) -> dict[str, object]:
    """Verify degenerate chunk widths refuse identically on both runtimes.

    Compiles the slice-8 stream/queue modules with a refusal-only Main
    as a real frontend ``-c`` batch, runs it under the native oracle,
    links it through the real driver lane, and requires JVM stdout
    byte-identical to the native stdout with every marker present.
    """
    tdir = workdir / "neg-truncated-chunk"
    tdir.mkdir(parents=True, exist_ok=True)
    src_dir = tdir / "src"
    modules = write_closure(src_dir, NEGATIVE8_TRUNC)
    jstg_dir, obj_dir = tdir / "jstg", tdir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    ok, bad = validate_docs(jstg_dir, [p.stem for p in modules])
    record: dict[str, object] = {
        "frontend_rc": rc,
        "frontend_emitted": sorted(ok),
        "frontend_missing": sorted(bad),
        "frontend_stderr_tail": err[-300:],
    }
    if rc != 0 or bad or ghc is None:
        record["holds"] = False
        record["detail"] = ("frontend refused valid refusal-only source"
                            " or no oracle")
        return record
    ok_nat, out_nat, detail_nat = compile_native(
        ghc, src_dir, tdir / "oracle")
    record["native_ok"] = ok_nat
    record["native_detail"] = detail_nat
    record["native_stdout"] = out_nat.decode("utf-8", "replace")
    if not ok_nat:
        record["holds"] = False
        return record
    jvm_rec = link_and_run_jvm(
        jstg_dir, sorted(ok), tdir / "jvm-run", build_root, java_bin,
        closure_docs=closure_docs)
    record["jvm"] = jvm_rec
    native_text = record["native_stdout"]
    jvm_text = jvm_rec.get("jvm_stdout")
    identical = (jvm_rec.get("ok") is True
                 and isinstance(jvm_text, str)
                 and jvm_text.encode("utf-8", "replace") == out_nat)
    record["byte_identical_native"] = identical
    record["holds"] = bool(
        identical
        and all(m in native_text for m in NEGATIVE8_MARKERS)
        and all(m in str(jvm_text) for m in NEGATIVE8_MARKERS))
    return record


def run_corrupt_stream_dep_probe(workdir: Path,
                                frontend: Path) -> dict[str, object]:
    """Verify a corrupted slice-8 dependency is refused fail-closed.

    Truncates the real ``Stream`` dependency of the slice-8 graph
    mid-definition; the frontend batch must exit nonzero with no
    usable ``Stream`` document.
    """
    cdir = workdir / "neg-corrupt-stream-dep"
    cdir.mkdir(parents=True, exist_ok=True)
    src_dir = cdir / "src"
    fixture = fixture_slice8_sources()
    fixture["Stream.hs"] = fixture["Stream.hs"][:400] + "\nbroken = (1 +\n"
    modules = write_closure(src_dir, fixture)
    jstg_dir, obj_dir = cdir / "jstg", cdir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    doc = jstg_dir / "Stream.jstg.json"
    usable = False
    if doc.is_file():
        try:
            json.loads(doc.read_text(encoding="utf-8"))
            usable = True
        except ValueError:
            usable = False
    return {"rc": rc, "refused": rc != 0 and not usable,
            "detail": err[-300:]}


def run_live_closure(workdir: Path, frontend: Path | None,
                     ghc: Path | None,
                     build_root: Path | None = None,
                     java_bin: str | None = None,
                     skip_jvm: bool = False,
                     fixture: dict[str, str] | None = None,
                     expected_lines: tuple[str, ...] | None = None,
                     closure_docs: list[Path] | None = None
                     ) -> dict[str, object]:
    """Run the full smoke: ``-c`` batch + link + JVM vs native differential.

    Stages: (1) one frontend ``-c`` batch over the whole closure
    (diamond + mutual ``.hs-boot`` pair, or the slice-4 flagship
    closure when ``fixture`` is given); (2) native oracle compile +
    run; (3) real driver link of the emitted docs + real RTS run, with
    JVM stdout compared byte-for-byte against the native stdout;
    (4) corrupt/cycle refusal probes. Never synthesizes outputs:
    missing toolchain legs are recorded as skipped with their reason
    instead of passing silently.
    """
    workdir = workdir.resolve()
    workdir.mkdir(parents=True, exist_ok=True)
    record: dict[str, object] = {"tool": TOOL,
                                 "tool_version": TOOL_VERSION,
                                 "skip_jvm": skip_jvm}
    if frontend is None or ghc is None:
        record["status"] = "skipped"
        record["reason"] = (
            f"missing toolchain: frontend={frontend} ghc={ghc}")
        return record
    if fixture is None:
        fixture = fixture_sources()
    if expected_lines is None:
        expected_lines = EXPECTED_LINES
    record["closure_docs"] = [Path(d).name for d in closure_docs or []]
    src_dir = workdir / "src"
    modules = write_closure(src_dir, fixture)
    stems = [p.stem for p in modules]
    boots = sorted(n for n in fixture if n.endswith(".hs-boot"))
    record["boot_interface"] = boots[0] if boots else ""
    record["boot_present"] = bool(boots) and all(
        (src_dir / name).is_file() for name in boots)
    jstg_dir, obj_dir = workdir / "jstg", workdir / "obj"
    rc, err = compile_frontend_batch(frontend, src_dir, jstg_dir,
                                     obj_dir, modules)
    ok, bad = validate_docs(jstg_dir, stems)
    record["frontend_rc"] = rc
    record["frontend_emitted"] = sorted(ok)
    record["frontend_missing"] = sorted(bad)
    record["frontend_stderr_tail"] = err[-500:]
    ok_nat, out_nat, detail = compile_native(ghc, src_dir,
                                             workdir / "oracle")
    record["native_ok"] = ok_nat
    record["native_detail"] = detail
    record["native_stdout_sha256"] = hashlib.sha256(out_nat).hexdigest()
    text = out_nat.decode("utf-8", "replace")
    record["native_stdout"] = text
    record["byte_identical_expected"] = all(
        line in text for line in expected_lines)
    jvm_ok = False
    jvm_identical = False
    if skip_jvm:
        record["jvm"] = {"stage": "skipped", "ok": False,
                         "detail": "skipped by --skip-jvm"}
    elif rc != 0 or bad or not ok_nat:
        record["jvm"] = {"stage": "skipped", "ok": False,
                         "detail": "skipped: frontend or oracle leg failed"}
    else:
        if build_root is None:
            build_root = resolve_build_root(None)
        if java_bin is None:
            java_bin = resolve_java()
        record["build_root"] = str(build_root) if build_root else None
        if build_root is None or java_bin is None:
            record["jvm"] = {"stage": "skipped", "ok": False,
                             "detail": "missing JVM toolchain: "
                             f"build_root={build_root} java={java_bin}"}
        else:
            jvm_rec = link_and_run_jvm(jstg_dir, sorted(ok), workdir,
                                       build_root, java_bin,
                                       closure_docs=closure_docs)
            record["jvm"] = jvm_rec
            jvm_ok = bool(jvm_rec.get("ok"))
            jvm_out = jvm_rec.get("jvm_stdout")
            record["jvm_byte_identical_native"] = (
                jvm_ok and isinstance(jvm_out, str)
                and jvm_out.encode("utf-8", "replace") == out_nat)
            jvm_identical = bool(record["jvm_byte_identical_native"])
    record["negatives"] = check_negative_refusals(frontend, workdir)
    neg = record["negatives"]
    assert isinstance(neg, dict)
    refused = all(isinstance(v, dict) and v.get("refused")
                  for v in neg.values())
    green = (rc == 0 and not bad and ok_nat
             and record["byte_identical_expected"] and refused
             and (skip_jvm or (jvm_ok and jvm_identical)))
    record["status"] = "pass" if green else "fail"
    return record


def fixture_for(name: str) -> tuple[
        dict[str, str] | None, tuple[str, ...] | None,
        tuple[str, ...] | None]:
    """Map a ``--fixture`` name to (sources, expected lines, closure docs).

    The closure entry is ``None`` when the lane uses the driver's
    default closure set, otherwise the explicit closure-doc tuple the
    link must be given (slices 5/6/7/8 need the genuine unit-``stm``
    ``TQueue`` document). Returns ``(None, None, None)`` for unknown
    names.
    """
    if name == "slice4":
        return (fixture_slice4_sources(), EXPECTED_SLICE4_LINES, None)
    if name == "slice5":
        return (fixture_slice5_sources(), EXPECTED_SLICE5_LINES,
                SLICE5_CLOSURE_DOCS)
    if name == "slice6":
        return (fixture_slice6_sources(), EXPECTED_SLICE6_LINES,
                SLICE6_CLOSURE_DOCS)
    if name == "slice7":
        return (fixture_slice7_sources(), EXPECTED_SLICE7_LINES,
                SLICE7_CLOSURE_DOCS)
    if name == "slice8":
        return (fixture_slice8_sources(), EXPECTED_SLICE8_LINES,
                SLICE8_CLOSURE_DOCS)
    if name == "closure":
        return (fixture_sources(), EXPECTED_LINES, None)
    return (None, None, None)


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (see module docstring)."""
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--workdir", default=".build/stackage-live-closure")
    ap.add_argument("--frontend", default=None)
    ap.add_argument("--ghc", default=None)
    ap.add_argument("--build-root", default=None)
    ap.add_argument("--skip-jvm", action="store_true")
    ap.add_argument("--fixture", default="closure",
                    choices=("closure", "slice4", "slice5", "slice6",
                             "slice7", "slice8"),
                    help="closure fixture to run live (default: closure)")
    ap.add_argument("--write-report", action="store_true")
    args = ap.parse_args(argv)
    frontend = resolve_frontend(args.frontend)
    ghc = resolve_ghc(args.ghc)
    fixture, expected, closure_names = fixture_for(args.fixture)
    if fixture is None or expected is None:
        fixture, expected = fixture_sources(), EXPECTED_LINES
        closure_names = None
    closure_docs: list[Path] | None = None
    if closure_names is not None:
        closure_docs = closure_doc_paths(closure_names)
        if not closure_docs:
            print(json.dumps({"tool": TOOL, "status": "skipped",
                              "reason": f"missing {args.fixture} closure docs"}),
                  indent=1, sort_keys=True)
            return 2
    record = run_live_closure(Path(args.workdir), frontend, ghc,
                              build_root=(Path(args.build_root)
                                          if args.build_root else None),
                              skip_jvm=args.skip_jvm,
                              fixture=fixture, expected_lines=expected,
                              closure_docs=closure_docs)
    print(json.dumps(record, indent=1, sort_keys=True))
    if args.write_report:
        out = Path(args.workdir) / "live-closure.json"
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(record, indent=1, sort_keys=True) + "\n",
                       encoding="utf-8")
    if record.get("status") == "pass":
        return 0
    if record.get("status") == "skipped":
        return 2
    return 1


if __name__ == "__main__":
    raise SystemExit(main())
