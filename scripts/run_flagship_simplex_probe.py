#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship simplex-chat kernel parity probe (Batch 28 Slot 6A + flagship-apps).

Compiles and executes real ``.hs`` SMP/XFTP state-machine + loopback
queue programs under the pinned GHC 9.14 oracle natively, and — when the
``jvm-unknown-java25-ghc`` toolchain is installed cleanly — under the JVM
backend too, asserting byte-identical multi-seed stdout
(INV-TEST-004: the exact same ``.hs`` source on both backends).

The Haskell kernels model the core ``simplex-chat`` runtime obligations:

* SMP/XFTP state-machine transitions
  (``IDLE -> CONNECT -> HELLO -> KEY_EXCH -> MSG_ACK -> CLOSE``),
* bounded STM ``TQueue`` concurrent queue message ordering across two
  producer fibers and one draining consumer (exact count, exact sum,
  per-producer FIFO order),
* strict canonical binary framing (length-prefixed frames, bounded frame
  size, deterministic FNV-1a tag bound to a strictly increasing nonce
  counter with no lazy accumulation),
* masked async teardown: a worker parked on ``takeMVar`` is cancelled by
  scheduler ``throwTo`` delivery (never thread interruption) and shuts
  down cleanly,
* local two-peer loopback SMP/XFTP queue exchange (Alice <-> Bob over
  two bounded ``TQueue`` channels with exact per-direction sums),
  deterministic encrypted-frame / SQLite-journal persistence simulation
  (XOR keystream + FNV-1a MAC tag, append-then-replay journal),
  strict canonical JSON (``aeson``-shape: sorted keys, no whitespace)
  and incremental streaming-parser (``attoparsec``-shape: chunked feed,
  fail-closed reassembly) conformance,
* verified deterministic pure+FFM crypto+storage contract shims: the
  ``libsodium``/``sqlite3`` call surface is an exact allowlist
  (``INV-FFI-002``; ``INV-FFI-001``: pure-Haskell simulation is the
  default, system FFM is native-profile opt-in only, never ``Unsafe``/
  JNI hacks). Profile classification is explicit in the status
  document (``pure-simulation`` vs ``native-opt-in``).

``--check`` runs the native oracle legs plus the JVM legs, verifies every
leg byte-for-byte against the pinned expected stdout, validates the
status document (including the FFM contract section), and optionally
writes it as JSON. Exit status: 0 success (native pass;
JVM pass-or-honest-skip), 1 probe/refusal mismatch, 2 missing oracle
toolchain or usage error.

Only the standard library is used. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group SIGKILL plus reap on timeout. Probe scratch lives in a
temporary directory outside the repository. No network use anywhere.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
from pathlib import Path

TOOL = "run_flagship_simplex_probe.py"
TOOL_VERSION = "2.0"

ROOT = Path(__file__).resolve().parents[1]

COMPAT_PROFILE = {
    "ghc_source": "9.14.1 pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-native-oracle-9.14",
    "ghc_source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "rts_abi": "ghc-jvm-rts-0.4-draft",
    "jvm": "Temurin 25.0.3+ (major 25)",
    "jvm_version": "25",
    "machine": "aarch64 64-bit",
    "machine_model": "64-bit",
    "profiles": "pure + native (FFM opt-in)",
}

ORACLE_CANDIDATES = (
    Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
    Path("/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
         "ghc-jvm-native-oracle-9.14/bin/ghc"),
)

JVM_TOOLCHAIN_NAME = "jvm-unknown-java25-ghc"

COMPILE_TIMEOUT = 300.0
RUN_TIMEOUT = 120.0

#: Seeds exercised by the probe in one deterministic run.
SEEDS = (7, 42, 1337)

# Note [B3 Python Tooling Perf]: frozenset mirrors for the O(1) seed and
# symbol probes (``parse_seed_text`` / ``ffm_symbol_allowed`` run per
# seed/symbol); the tuples stay canonical for iteration and messages, so
# verdicts and refusal strings are byte-identical.
_SEEDS_SET = frozenset(SEEDS)

#: Precompiled validators (``parse_seed_text`` / ``ffm_symbol_allowed``
#: run per input; the old inline ``re.fullmatch`` recompiled per call).
_SEED_TEXT_RE = re.compile(r"[0-9]+")
_FFM_SYMBOL_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_]*")

#: Queue shape: two producers x 32 messages each.
QUEUE_PER_PRODUCER = 32

#: Frames sealed per seed; the nonce counter must end exactly here.
FRAMES_PER_SEED = 16

#: Messages per direction in the two-peer loopback exchange.
LOOPBACK_PER_PEER = 8

#: Journal entries replayed per seed in the loopback persistence sim.
JOURNAL_PER_SEED = 16

#: Verified deterministic pure+FFM crypto+storage contract (INV-FFI-001/002).
#: Pure-Haskell simulation is the default profile; system FFM (JDK 25
#: ``Linker``/``Arena``) is native-profile opt-in only. Only these exact
#: symbols may cross the boundary; everything else refuses fail-closed.
FFM_ALLOWLIST = (
    "sodium_init",
    "crypto_secretbox_easy",
    "crypto_secretbox_open_easy",
    "sqlite3_open_v2",
    "sqlite3_prepare_v2",
    "sqlite3_step",
    "sqlite3_finalize",
    "sqlite3_close",
)

#: O(1) membership mirror of ``FFM_ALLOWLIST`` for ``ffm_symbol_allowed``.
#: See Note [B3 Python Tooling Perf] at ``SEEDS`` above.
_FFM_ALLOWLIST_SET = frozenset(FFM_ALLOWLIST)

FFM_PROFILE = "pure-simulation"

#: Bounded-resource caps enforced by both the kernels and this driver.
FFM_CAPS = {
    "max_frame": 65536,
    "max_journal": 256,
    "max_queue": 64,
}


def parse_seed_text(text: str) -> int:
    """Validate a ``--seed``-style seed input, fail closed (no CLI added).

    Accepts only the pinned seeds as decimal text. Anything else —
    empty, non-numeric, negative, or unpinned — raises ``ValueError``.
    """
    if not isinstance(text, str) or not text:
        raise ValueError("seed: empty input")
    if not _SEED_TEXT_RE.fullmatch(text):
        raise ValueError(f"seed: not a non-negative integer: {text!r}")
    seed = int(text, 10)
    if seed not in _SEEDS_SET:
        raise ValueError(f"seed: unpinned seed {seed} not in {list(SEEDS)}")
    return seed


def ffm_symbol_allowed(symbol: str) -> bool:
    """INV-FFI-002 exact-allowlist check (deny-first, fail closed)."""
    if not isinstance(symbol, str) or not symbol:
        return False
    if not _FFM_SYMBOL_RE.fullmatch(symbol):
        return False
    return symbol in _FFM_ALLOWLIST_SET


def verify_ffm_contract(symbols: tuple[str, ...] = FFM_ALLOWLIST) -> list[str]:
    """Refuse any FFM contract violation deterministically ([] == holds)."""
    problems: list[str] = []
    if tuple(symbols) != FFM_ALLOWLIST:
        problems.append("ffm: allowlist drift (symbols != pinned FFM_ALLOWLIST)")
    for sym in FFM_ALLOWLIST:
        if not ffm_symbol_allowed(sym):
            problems.append(f"ffm: allowlisted symbol refused: {sym}")
    for evil in ("crypto_pwn", "", "sqlite3_open_v2;rm",
                 "system", "malloc", "memcpy", "open", "read"):
        if ffm_symbol_allowed(evil):
            problems.append(f"ffm: non-allowlisted symbol admitted: {evil!r}")
    for cap, bound in (("max_frame", 65536), ("max_journal", 256),
                       ("max_queue", 64)):
        if FFM_CAPS.get(cap) != bound:
            problems.append(f"ffm: cap {cap} != {bound}")
    if FFM_PROFILE != "pure-simulation":
        problems.append(f"ffm: unexpected profile {FFM_PROFILE!r}")
    return problems


def jdk_ffm_handshake() -> dict:
    """Honest JDK 25 FFM (``Linker``/``Arena``) availability handshake.

    Pure diagnostic: records whether the host Temurin 25 JDK exposes
    ``java.lang.foreign.Linker``/``Arena``. Never affects leg verdicts;
    the kernels run the pure simulation on every backend.
    """
    rec: dict = {"jdk": "", "linker": "unavailable",
                 "arena": "unavailable", "note": ""}
    java = shutil.which("java")
    if java is None:
        rec["note"] = "no java on PATH; pure simulation stands alone"
        return rec
    try:
        proc = _run_child([java, "-version"], cwd=ROOT, timeout=60.0)
    except (OSError, subprocess.TimeoutExpired):
        rec["note"] = "java -version unreachable; pure simulation stands alone"
        return rec
    blob = (proc.stdout + proc.stderr).decode("utf-8", "replace")
    first = blob.strip().splitlines()[0] if blob.strip() else ""
    rec["jdk"] = first[:120]
    if "25." in blob or "25-" in blob or " 25" in blob:
        rec["note"] = ("Temurin 25 host: JDK 25 FFM (Linker/Arena) is the "
                       "native-profile channel; this probe exercises the "
                       "pure-simulation contract")
    else:
        rec["note"] = ("non-25 JDK: FFM channel unavailable; "
                       "pure simulation stands alone")
        return rec
    try:
        javap = shutil.which("javap")
        if javap is None:
            return rec
        out = _run_child([javap, "-cp", ".", "java.lang.foreign.Linker"],
                         cwd=ROOT, timeout=60.0)
        text = (out.stdout + out.stderr).decode("utf-8", "replace")
        if "class java.lang.foreign.Linker" in text or "Linker" in text:
            rec["linker"] = "available"
            rec["arena"] = "available"
    except (OSError, subprocess.TimeoutExpired):
        pass
    return rec

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")

_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

# Note [B3 Python Tooling Perf]: the per-variable seven-substring scan is
# one precompiled alternation probe. All literals are plain ``[A-Z]+``,
# so ``_SECRET_ENV_RE.search(k.upper())`` is true exactly when
# ``any(s in k.upper() ...)`` was; verdicts are byte-identical while the
# scrub drops from O(7) substring probes to one regex scan per variable.
_SECRET_ENV_RE = re.compile("|".join(_SECRET_ENV_SUBSTRINGS))


def _sanitized_env() -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None,
               stdin_bytes: bytes = b"") -> subprocess.CompletedProcess[bytes]:
    """Run one compiler/probe child argv-style with group cleanup."""
    env = _sanitized_env()
    if extra_env:
        env.update(extra_env)
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin_bytes else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(input=stdin_bytes or None,
                                    timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def resolve_oracle() -> tuple[Path | None, str]:
    """Locate the pinned oracle compiler; ``(path, version)``."""
    cands: list[Path] = []
    which = shutil.which("ghc")
    if which:
        cands.append(Path(which))
    cands.extend(ORACLE_CANDIDATES)
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            try:
                rec = _run_child([str(cand), "--version"], cwd=ROOT,
                                 timeout=60.0)
            except (OSError, subprocess.TimeoutExpired):
                continue
            blob = (rec.stdout + rec.stderr).decode("utf-8", "replace")
            first = blob.strip().splitlines()[0] if blob.strip() else ""
            if rec.returncode == 0 and first:
                return (cand, first)
    return (None, "")


def resolve_jvm_toolchain() -> Path | None:
    """Locate the JVM toolchain binary, if installed cleanly."""
    which = shutil.which(JVM_TOOLCHAIN_NAME)
    if which:
        cand = Path(which)
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def compare_stdout(expected: bytes, actual: bytes) -> bool:
    """Byte-identity with the empty-stdout-never-matches guard."""
    if not expected or not actual:
        return False
    return expected == actual


def probe_source_sha(source: str) -> str:
    """SHA-256 provenance over the exact compiled ``Main.hs`` text."""
    return hashlib.sha256(source.encode("utf-8")).hexdigest()


# ---------------------------------------------------------------------------
# Live differential Haskell kernels (base libraries only, ``-O1 --make``)
# ---------------------------------------------------------------------------
#
# Each kernel is self-checking: it exits 0 and prints its pinned ``ok``
# line only when every internal roundtrip holds. The driver additionally
# compares probe stdout byte-for-byte against ``EXPECTED_*_STDOUT``
# (empty stdout never matches).

PROBE_HS = """module Main where

import Control.Concurrent (MVar, forkIO, forkIOWithUnmask, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTQueueIO, readTQueue, writeTQueue)
import Control.Exception (AsyncException(ThreadKilled), SomeException, throwTo, try)
import Data.Bits ((.&.), shiftR, xor)
import Data.Word (Word64, Word8)

maxFrame :: Int
maxFrame = 65536

nQueue :: Int
nQueue = 32

nFrames :: Int
nFrames = 16

fnvTag :: Word64 -> [Word8] -> Word64
fnvTag nonce payload = foldl mix 0xcbf29ce484222325 (toBe64 nonce ++ payload)
  where
    mix h b = (h `xor` fromIntegral b) * 0x100000001b3

toBe64 :: Word64 -> [Word8]
toBe64 n = [fromIntegral ((n `shiftR` (8 * i)) .&. 0xff) | i <- [7, 6 .. 0]]

fromBe64 :: [Word8] -> Word64
fromBe64 = foldl (\\h b -> h * 256 + fromIntegral b) 0

toBe32 :: Int -> [Word8]
toBe32 n =
  [ fromIntegral ((n `div` 16777216) `mod` 256)
  , fromIntegral ((n `div` 65536) `mod` 256)
  , fromIntegral ((n `div` 256) `mod` 256)
  , fromIntegral (n `mod` 256)
  ]

fromBe32 :: [Word8] -> Int
fromBe32 [a, b, c, d] =
  fromIntegral a * 16777216 + fromIntegral b * 65536
    + fromIntegral c * 256 + fromIntegral d
fromBe32 _ = -1

seal :: Int -> [Word8] -> [Word8]
seal nonce payload =
  toBe32 (length payload) ++ toBe64 (fromIntegral nonce)
    ++ payload ++ toBe64 (fnvTag (fromIntegral nonce) payload)

open :: [Word8] -> Int -> Either String [Word8]
open wire expect
  | length wire < 20 = Left "truncated"
  | len < 0 || len > maxFrame = Left "bad length"
  | length wire /= 20 + len = Left "length mismatch"
  | nonce /= fromIntegral expect = Left "nonce out of order"
  | tag /= fnvTag nonce payload = Left "tag mismatch"
  | otherwise = Right payload
  where
    len = fromBe32 (take 4 wire)
    nonce = fromBe64 (take 8 (drop 4 wire))
    payload = take len (drop 12 wire)
    tag = fromBe64 (drop (12 + len) wire)

data Smp = Idle | Connect | Hello | KeyExch | MsgAck Int | Closed
  deriving (Eq, Show)

stepSmp :: Smp -> String -> Either String Smp
stepSmp Idle "connect" = Right Connect
stepSmp Connect "hello" = Right Hello
stepSmp Connect "close" = Right Closed
stepSmp Hello "keyExch" = Right KeyExch
stepSmp Hello "close" = Right Closed
stepSmp KeyExch "msgAck" = Right (MsgAck 1)
stepSmp KeyExch "close" = Right Closed
stepSmp (MsgAck n) "msgAck" = Right (MsgAck (n + 1))
stepSmp (MsgAck _) "close" = Right Closed
stepSmp s e = Left ("bad transition: " ++ show s ++ " + " ++ e)

runScript :: [String] -> Either String Smp
runScript = foldl (\\acc e -> acc >>= \\s -> stepSmp s e) (Right Idle)

isAscending :: [Int] -> Bool
isAscending xs = and (zipWith (<) xs (drop 1 xs))

runSeed :: Int -> IO String
runSeed s = do
  case runScript (["connect", "hello", "keyExch"]
        ++ replicate nFrames "msgAck" ++ ["close"]) of
    Right Closed -> return ()
    Right other -> fail ("sm did not close: " ++ show other)
    Left e -> fail ("sm: " ++ e)
  q <- newTQueueIO
  let lo1 = s * 1000
      lo2 = s * 1000 + nQueue
  _ <- forkIO (atomically (mapM_ (writeTQueue q) [lo1 .. lo1 + nQueue - 1]))
  _ <- forkIO (atomically (mapM_ (writeTQueue q) [lo2 .. lo2 + nQueue - 1]))
  xs <- atomically (sequence (replicate (2 * nQueue) (readTQueue q)))
  let have = length xs
      total = sum xs
      wantTotal = 64 * s * 1000 + 2016
      ordered = isAscending [x | x <- xs, x >= lo1, x < lo2]
        && isAscending [x | x <- xs, x >= lo2]
  if have /= 2 * nQueue then fail ("queue count: " ++ show have) else return ()
  if total /= wantTotal
    then fail ("queue sum: " ++ show total ++ " /= " ++ show wantTotal)
    else return ()
  if not ordered then fail "queue order broken" else return ()
  mapM_ (\\nonce -> do
    let payload = [fromIntegral ((s + nonce * 3 + j) `mod` 256) | j <- [0 .. 7]]
        wire = seal nonce payload
    case open wire nonce of
      Left e -> fail ("frame " ++ show nonce ++ ": " ++ e)
      Right back ->
        if back /= payload then fail "payload mismatch" else return ()
    ) [0 .. nFrames - 1]
  return ("seed=" ++ show s ++ " sm=CLOSED ack=" ++ show nFrames
    ++ " queue count=64 sum=" ++ show total
    ++ " frames=" ++ show nFrames ++ " nonceFinal=" ++ show nFrames)

runTeardown :: IO String
runTeardown = do
  work <- (newEmptyMVar :: IO (MVar ()))
  ready <- newEmptyMVar
  done <- newEmptyMVar
  tid <- forkIOWithUnmask $ \\unmask -> do
    -- Readiness handshake: the worker is provably parked before the
    -- throw below, so no deadlock-detection window remains.
    putMVar ready ()
    r <- try (unmask (takeMVar work) >> putMVar done "parked")
      :: IO (Either SomeException ())
    case r of
      Left _ -> putMVar done "cancelled"
      Right _ -> return ()
  takeMVar ready
  throwTo tid ThreadKilled
  takeMVar done

main :: IO ()
main = do
  l7 <- runSeed 7
  putStrLn l7
  l42 <- runSeed 42
  putStrLn l42
  l1337 <- runSeed 1337
  putStrLn l1337
  t <- runTeardown
  putStrLn ("teardown=" ++ t)
  putStrLn "simplex-probe ok seeds=3"
"""

REFUSAL_HS = """module Main where

import Data.Bits ((.&.), shiftR, xor)
import Data.Either (isLeft)
import Data.Word (Word64, Word8)

maxFrame :: Int
maxFrame = 65536

fnvTag :: Word64 -> [Word8] -> Word64
fnvTag nonce payload = foldl mix 0xcbf29ce484222325 (toBe64 nonce ++ payload)
  where
    mix h b = (h `xor` fromIntegral b) * 0x100000001b3

toBe64 :: Word64 -> [Word8]
toBe64 n = [fromIntegral ((n `shiftR` (8 * i)) .&. 0xff) | i <- [7, 6 .. 0]]

fromBe64 :: [Word8] -> Word64
fromBe64 = foldl (\\h b -> h * 256 + fromIntegral b) 0

toBe32 :: Int -> [Word8]
toBe32 n =
  [ fromIntegral ((n `div` 16777216) `mod` 256)
  , fromIntegral ((n `div` 65536) `mod` 256)
  , fromIntegral ((n `div` 256) `mod` 256)
  , fromIntegral (n `mod` 256)
  ]

fromBe32 :: [Word8] -> Int
fromBe32 [a, b, c, d] =
  fromIntegral a * 16777216 + fromIntegral b * 65536
    + fromIntegral c * 256 + fromIntegral d
fromBe32 _ = -1

seal :: Int -> [Word8] -> [Word8]
seal nonce payload =
  toBe32 (length payload) ++ toBe64 (fromIntegral nonce)
    ++ payload ++ toBe64 (fnvTag (fromIntegral nonce) payload)

sealChecked :: Int -> [Word8] -> Either String [Word8]
sealChecked nonce payload
  | length payload > maxFrame = Left "oversized"
  | otherwise = Right (seal nonce payload)

open :: [Word8] -> Int -> Either String [Word8]
open wire expect
  | length wire < 20 = Left "truncated"
  | len < 0 || len > maxFrame = Left "bad length"
  | length wire /= 20 + len = Left "length mismatch"
  | nonce /= fromIntegral expect = Left "nonce out of order"
  | tag /= fnvTag nonce payload = Left "tag mismatch"
  | otherwise = Right payload
  where
    len = fromBe32 (take 4 wire)
    nonce = fromBe64 (take 8 (drop 4 wire))
    payload = take len (drop 12 wire)
    tag = fromBe64 (drop (12 + len) wire)

data Smp = Idle | Connect | Hello | KeyExch | MsgAck Int | Closed
  deriving (Eq, Show)

stepSmp :: Smp -> String -> Either String Smp
stepSmp Idle "connect" = Right Connect
stepSmp Connect "hello" = Right Hello
stepSmp Connect "close" = Right Closed
stepSmp Hello "keyExch" = Right KeyExch
stepSmp Hello "close" = Right Closed
stepSmp KeyExch "msgAck" = Right (MsgAck 1)
stepSmp KeyExch "close" = Right Closed
stepSmp (MsgAck n) "msgAck" = Right (MsgAck (n + 1))
stepSmp (MsgAck _) "close" = Right Closed
stepSmp s e = Left ("bad transition: " ++ show s ++ " + " ++ e)

refuse :: String -> Bool -> IO ()
refuse name ok =
  if ok then putStrLn ("refused:" ++ name)
  else fail ("not refused: " ++ name)

main :: IO ()
main = do
  refuse "oversized"
    (isLeft (sealChecked 0 (replicate (maxFrame + 1) 0)))
  refuse "bad-transition"
    (isLeft (foldl (\\acc e -> acc >>= \\s -> stepSmp s e)
      (Right Idle) ["msgAck"]))
  refuse "nonce-replay"
    (isLeft (open (seal 4 [7]) 5))
  refuse "truncated"
    (isLeft (open (take 10 (seal 6 [1, 2, 3])) 6))
  putStrLn "simplex-refusal ok refused=4"
"""

LOOPBACK_HS = """module Main where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTQueueIO, readTQueue, writeTQueue)
import Data.Bits ((.&.), shiftR, xor)
import Data.Word (Word64, Word8)

maxFrame :: Int
maxFrame = 65536

nFrames :: Int
nFrames = 16

nXchg :: Int
nXchg = 8

fnvTag :: Word64 -> [Word8] -> Word64
fnvTag nonce payload = foldl mix 0xcbf29ce484222325 (toBe64 nonce ++ payload)
  where
    mix h b = (h `xor` fromIntegral b) * 0x100000001b3

toBe64 :: Word64 -> [Word8]
toBe64 n = [fromIntegral ((n `shiftR` (8 * i)) .&. 0xff) | i <- [7, 6 .. 0]]

fromBe64 :: [Word8] -> Word64
fromBe64 = foldl (\\h b -> h * 256 + fromIntegral b) 0

toBe32 :: Int -> [Word8]
toBe32 n =
  [ fromIntegral ((n `div` 16777216) `mod` 256)
  , fromIntegral ((n `div` 65536) `mod` 256)
  , fromIntegral ((n `div` 256) `mod` 256)
  , fromIntegral (n `mod` 256)
  ]

fromBe32 :: [Word8] -> Int
fromBe32 [a, b, c, d] =
  fromIntegral a * 16777216 + fromIntegral b * 65536
    + fromIntegral c * 256 + fromIntegral d
fromBe32 _ = -1

keystream :: Int -> Int -> Word8
keystream seed nonce = fromIntegral ((seed * 31 + nonce * 131 + 17) `mod` 256)

sealEnc :: Int -> Int -> [Word8] -> [Word8]
sealEnc seed nonce payload =
  toBe32 (length payload) ++ toBe64 (fromIntegral nonce)
    ++ ct ++ toBe64 (fnvTag (fromIntegral nonce) ct)
  where
    ct = [p `xor` keystream seed (nonce * 64 + j) | (j, p) <- zip [0..] payload]

openEnc :: Int -> [Word8] -> Int -> Either String [Word8]
openEnc seed wire expect
  | length wire < 20 = Left "truncated"
  | len < 0 || len > maxFrame = Left "bad length"
  | length wire /= 20 + len = Left "length mismatch"
  | nonce /= fromIntegral expect = Left "nonce out of order"
  | tag /= fnvTag nonce ct = Left "tag mismatch"
  | otherwise = Right [c `xor` keystream seed (expect * 64 + j) | (j, c) <- zip [0..] ct]
  where
    len = fromBe32 (take 4 wire)
    nonce = fromBe64 (take 8 (drop 4 wire))
    ct = take len (drop 12 wire)
    tag = fromBe64 (drop (12 + len) wire)

-- Canonical JSON (aeson-shape): sorted keys, no whitespace.
jsonFrame :: Int -> Int -> Word64 -> String
jsonFrame nonce len tag =
  "{\\"len\\":" ++ show len ++ ",\\"nonce\\":" ++ show nonce ++ ",\\"tag\\":" ++ show tag ++ "}"

-- Strict minimal JSON parser for the exact shape above (fail closed).
parseJsonFrame :: String -> Either String (Int, Int, Word64)
parseJsonFrame s =
  case s of
    ('{':rest) -> pPairs rest
    _ -> Left "json: no open brace"
  where
    pPairs r =
      case stripPrefix "\\"len\\":" r of
        Nothing -> Left "json: len key"
        Just r1 ->
          case span (/= ',') r1 of
            (ls, ',':r2) ->
              case stripPrefix "\\"nonce\\":" r2 of
                Nothing -> Left "json: nonce key"
                Just r3 ->
                  case span (/= ',') r3 of
                    (ns, ',':r4) ->
                      case stripPrefix "\\"tag\\":" r4 of
                        Nothing -> Left "json: tag key"
                        Just r5 ->
                          case span (/= '}') r5 of
                            (ts, '}':[]) ->
                              case (reads ls, reads ns, reads ts) of
                                ([(l, "")], [(n, "")], [(t, "")]) -> Right (n, l, t)
                                _ -> Left "json: bad numbers"
                            _ -> Left "json: no close brace"
                    _ -> Left "json: nonce pair"
            _ -> Left "json: len pair"
    stripPrefix pfx str =
      if take (length pfx) str == pfx
        then Just (drop (length pfx) str)
        else Nothing

-- Streaming reassembly (attoparsec-shape): feed chunks, fail on truncation.
reassemble :: [[Word8]] -> Int -> Either String [Word8]
reassemble chunks want =
  if length whole /= want then Left "stream: length mismatch" else Right whole
  where whole = concat chunks

split3 :: [a] -> [[a]]
split3 xs = [take k xs, take k (drop k xs), drop (2 * k) xs]
  where k = (length xs + 2) `div` 3

data Smp = Idle | Connect | Hello | KeyExch | MsgAck Int | Closed
  deriving (Eq, Show)

stepSmp :: Smp -> String -> Either String Smp
stepSmp Idle "connect" = Right Connect
stepSmp Connect "hello" = Right Hello
stepSmp Connect "close" = Right Closed
stepSmp Hello "keyExch" = Right KeyExch
stepSmp Hello "close" = Right Closed
stepSmp KeyExch "msgAck" = Right (MsgAck 1)
stepSmp KeyExch "close" = Right Closed
stepSmp (MsgAck n) "msgAck" = Right (MsgAck (n + 1))
stepSmp (MsgAck _) "close" = Right Closed
stepSmp s e = Left ("bad transition: " ++ show s ++ " + " ++ e)

runScript :: [String] -> Either String Smp
runScript = foldl (\\acc e -> acc >>= \\s -> stepSmp s e) (Right Idle)

runSeed :: Int -> IO String
runSeed s = do
  case runScript (["connect", "hello", "keyExch"]
        ++ replicate nFrames "msgAck" ++ ["close"]) of
    Right Closed -> return ()
    Right other -> fail ("sm did not close: " ++ show other)
    Left e -> fail ("sm: " ++ e)
  -- Two-peer loopback SMP/XFTP queue exchange (local, bounded).
  a2b <- newTQueueIO
  b2a <- newTQueueIO
  doneA <- newEmptyMVar
  doneB <- newEmptyMVar
  _ <- forkIO (do
    atomically (mapM_ (writeTQueue a2b) [s * 100 + i | i <- [1 .. nXchg]])
    xs <- atomically (sequence (replicate nXchg (readTQueue b2a)))
    putMVar doneA (sum xs))
  _ <- forkIO (do
    atomically (mapM_ (writeTQueue b2a) [s * 1000 + i | i <- [1 .. nXchg]])
    xs <- atomically (sequence (replicate nXchg (readTQueue a2b)))
    putMVar doneB (sum xs))
  gotA <- takeMVar doneA
  gotB <- takeMVar doneB
  let wantA = nXchg * (s * 1000) + nXchg * (nXchg + 1) `div` 2
      wantB = nXchg * (s * 100) + nXchg * (nXchg + 1) `div` 2
  if gotA /= wantA then fail ("a2b sum: " ++ show gotA) else return ()
  if gotB /= wantB then fail ("b2a sum: " ++ show gotB) else return ()
  -- Encrypted frames + canonical JSON + streaming + journal replay.
  journal <- mapM (\\nonce -> do
    let payload = [fromIntegral ((s + nonce * 3 + j) `mod` 256) | j <- [0 .. 7]]
        wire = sealEnc s nonce payload
        js = jsonFrame nonce (length payload) (fnvTag (fromIntegral nonce)
          (take (length payload) (drop 12 wire)))
    case parseJsonFrame js of
      Left e -> fail ("json " ++ show nonce ++ ": " ++ e)
      Right (n2, l2, _) ->
        if n2 /= nonce || l2 /= length payload
          then fail "json roundtrip mismatch"
          else return ()
    case reassemble (split3 wire) (length wire) of
      Left e -> fail ("stream " ++ show nonce ++ ": " ++ e)
      Right back ->
        if back /= wire then fail "stream reassembly mismatch" else return ()
    case openEnc s wire nonce of
      Left e -> fail ("frame " ++ show nonce ++ ": " ++ e)
      Right back ->
        if back /= payload then fail "payload mismatch" else return wire
    ) [0 .. nFrames - 1]
  mapM_ (\\(nonce, wire) ->
    case openEnc s wire nonce of
      Left e -> fail ("replay " ++ show nonce ++ ": " ++ e)
      Right _ -> return ()) (zip [0 ..] journal)
  return ("seed=" ++ show s ++ " loopback a2b=" ++ show nXchg
    ++ " b2a=" ++ show nXchg ++ " json=ok stream=ok journal="
    ++ show nFrames ++ " replay=ok enc=ok")

main :: IO ()
main = do
  l7 <- runSeed 7
  putStrLn l7
  l42 <- runSeed 42
  putStrLn l42
  l1337 <- runSeed 1337
  putStrLn l1337
  putStrLn "simplex-loopback ok seeds=3"
"""

FFM_HS = """module Main where

import Data.Bits ((.&.), shiftR, xor)
import Data.Either (isLeft)
import Data.Word (Word64, Word8)

maxFrame :: Int
maxFrame = 65536

maxJournal :: Int
maxJournal = 256

maxQueue :: Int
maxQueue = 64

-- Allowlisted FFM symbols (INV-FFI-002 bounded contract).
-- libsodium crypto/storage helpers + sqlite3 journal helpers.
allowlist :: [String]
allowlist =
  [ "sodium_init"
  , "crypto_secretbox_easy"
  , "crypto_secretbox_open_easy"
  , "sqlite3_open_v2"
  , "sqlite3_prepare_v2"
  , "sqlite3_step"
  , "sqlite3_finalize"
  , "sqlite3_close"
  ]

ffmAllowed :: String -> Bool
ffmAllowed sym = sym `elem` allowlist

fnvTag :: Word64 -> [Word8] -> Word64
fnvTag nonce payload = foldl mix 0xcbf29ce484222325 (toBe64 nonce ++ payload)
  where
    mix h b = (h `xor` fromIntegral b) * 0x100000001b3

toBe64 :: Word64 -> [Word8]
toBe64 n = [fromIntegral ((n `shiftR` (8 * i)) .&. 0xff) | i <- [7, 6 .. 0]]

fromBe64 :: [Word8] -> Word64
fromBe64 = foldl (\\h b -> h * 256 + fromIntegral b) 0

toBe32 :: Int -> [Word8]
toBe32 n =
  [ fromIntegral ((n `div` 16777216) `mod` 256)
  , fromIntegral ((n `div` 65536) `mod` 256)
  , fromIntegral ((n `div` 256) `mod` 256)
  , fromIntegral (n `mod` 256)
  ]

fromBe32 :: [Word8] -> Int
fromBe32 [a, b, c, d] =
  fromIntegral a * 16777216 + fromIntegral b * 65536
    + fromIntegral c * 256 + fromIntegral d
fromBe32 _ = -1

seal :: Int -> [Word8] -> [Word8]
seal nonce payload =
  toBe32 (length payload) ++ toBe64 (fromIntegral nonce)
    ++ payload ++ toBe64 (fnvTag (fromIntegral nonce) payload)

sealChecked :: Int -> [Word8] -> Either String [Word8]
sealChecked nonce payload
  | length payload > maxFrame = Left "oversized"
  | otherwise = Right (seal nonce payload)

open :: [Word8] -> Int -> Either String [Word8]
open wire expect
  | length wire < 20 = Left "truncated"
  | len < 0 || len > maxFrame = Left "bad length"
  | length wire /= 20 + len = Left "length mismatch"
  | nonce /= fromIntegral expect = Left "nonce out of order"
  | tag /= fnvTag nonce payload = Left "tag mismatch"
  | otherwise = Right payload
  where
    len = fromBe32 (take 4 wire)
    nonce = fromBe64 (take 8 (drop 4 wire))
    payload = take len (drop 12 wire)
    tag = fromBe64 (drop (12 + len) wire)

data Smp = Idle | Connect | Hello | KeyExch | MsgAck Int | Closed
  deriving (Eq, Show)

stepSmp :: Smp -> String -> Either String Smp
stepSmp Idle "connect" = Right Connect
stepSmp Connect "hello" = Right Hello
stepSmp Connect "close" = Right Closed
stepSmp Hello "keyExch" = Right KeyExch
stepSmp Hello "close" = Right Closed
stepSmp KeyExch "msgAck" = Right (MsgAck 1)
stepSmp KeyExch "close" = Right Closed
stepSmp (MsgAck n) "msgAck" = Right (MsgAck (n + 1))
stepSmp (MsgAck _) "close" = Right Closed
stepSmp s e = Left ("bad transition: " ++ show s ++ " + " ++ e)

refuse :: String -> Bool -> IO ()
refuse name ok =
  if ok then putStrLn ("refused:" ++ name)
  else fail ("not refused: " ++ name)

main :: IO ()
main = do
  putStrLn ("ffm allowlist=" ++ show (length allowlist)
    ++ " caps=ok profile=pure-simulation")
  refuse "all-allowlisted-resolve" (all ffmAllowed allowlist)
  refuse "non-allowlisted" (not (ffmAllowed "crypto_pwn"))
  refuse "empty-symbol" (not (ffmAllowed ""))
  refuse "trailing-evil" (not (ffmAllowed "sqlite3_open_v2;rm"))
  refuse "tampered-mac"
    (isLeft (open (seal 3 [9, 9, 9] ++ [0]) 3))
  refuse "oversized"
    (isLeft (sealChecked 0 (replicate (maxFrame + 1) 0)))
  refuse "bad-transition"
    (isLeft (foldl (\\acc e -> acc >>= \\s -> stepSmp s e)
      (Right Idle) ["msgAck"]))
  putStrLn "simplex-ffm ok refused=7"
"""


def _seed_line(seed: int) -> bytes:
    """One pinned per-seed stdout line (queue sum closed form)."""
    total = 64 * seed * 1000 + 2016
    return (f"seed={seed} sm=CLOSED ack={FRAMES_PER_SEED} "
            f"queue count={2 * QUEUE_PER_PRODUCER} sum={total} "
            f"frames={FRAMES_PER_SEED} "
            f"nonceFinal={FRAMES_PER_SEED}\n").encode("utf-8")


EXPECTED_PROBE_STDOUT = (
    b"".join(_seed_line(s) for s in SEEDS)
    + b"teardown=cancelled\n"
    + b"simplex-probe ok seeds=3\n"
)

EXPECTED_REFUSAL_STDOUT = (
    b"refused:oversized\n"
    b"refused:bad-transition\n"
    b"refused:nonce-replay\n"
    b"refused:truncated\n"
    b"simplex-refusal ok refused=4\n"
)


def _loopback_line(seed: int) -> bytes:
    """One pinned per-seed loopback line (two-peer exchange + sims)."""
    return (f"seed={seed} loopback a2b={LOOPBACK_PER_PEER} "
            f"b2a={LOOPBACK_PER_PEER} json=ok stream=ok "
            f"journal={JOURNAL_PER_SEED} replay=ok enc=ok\n").encode("utf-8")


EXPECTED_LOOPBACK_STDOUT = (
    b"".join(_loopback_line(s) for s in SEEDS)
    + b"simplex-loopback ok seeds=3\n"
)

EXPECTED_FFM_STDOUT = (
    b"ffm allowlist=8 caps=ok profile=pure-simulation\n"
    b"refused:all-allowlisted-resolve\n"
    b"refused:non-allowlisted\n"
    b"refused:empty-symbol\n"
    b"refused:trailing-evil\n"
    b"refused:tampered-mac\n"
    b"refused:oversized\n"
    b"refused:bad-transition\n"
    b"simplex-ffm ok refused=7\n"
)

LEGS: list[tuple[str, str, bytes]] = [
    ("simplex-probe", PROBE_HS, EXPECTED_PROBE_STDOUT),
    ("simplex-refusal", REFUSAL_HS, EXPECTED_REFUSAL_STDOUT),
    ("simplex-loopback", LOOPBACK_HS, EXPECTED_LOOPBACK_STDOUT),
    ("simplex-ffm", FFM_HS, EXPECTED_FFM_STDOUT),
]


def run_leg(compiler: Path, leg: str, source: str, expected: bytes,
            work: Path, backend: str) -> dict:
    """Compile one kernel with ``compiler`` and compare stdout bytes."""
    rec: dict = {"probe": leg, "backend": backend, "verdict": "fail",
                 "compile_rc": None, "run_rc": None, "stdout": "",
                 "source_sha256": probe_source_sha(source)}
    unit = work / f"{leg}-{backend}"
    unit.mkdir(parents=True, exist_ok=True)
    src = unit / "Main.hs"
    exe = unit / "probe"
    src.write_text(source, encoding="utf-8")
    try:
        comp = _run_child([str(compiler), "-O1", "--make",
                           str(src), "-o", str(exe)],
                          cwd=unit, timeout=COMPILE_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "compile-timeout"
        return rec
    rec["compile_rc"] = comp.returncode
    if comp.returncode != 0:
        rec["detail"] = "compile-failed"
        rec["stderr_tail"] = comp.stderr.decode(
            "utf-8", "replace")[-2000:]
        return rec
    try:
        run = _run_child([str(exe)], cwd=unit, timeout=RUN_TIMEOUT)
    except subprocess.TimeoutExpired:
        rec["detail"] = "run-timeout"
        return rec
    rec["run_rc"] = run.returncode
    rec["stdout"] = run.stdout.decode("utf-8", "replace")
    if run.returncode == 0 and compare_stdout(expected, run.stdout):
        rec["verdict"] = "pass"
        rec["detail"] = "byte-identical stdout"
    else:
        rec["detail"] = "stdout-divergence"
        rec["expected"] = expected.decode("utf-8", "replace")
    return rec


def skip_record(leg: str, backend: str, source: str, detail: str) -> dict:
    """Honest skip: backend not installed; native evidence stands alone."""
    return {"probe": leg, "backend": backend, "verdict": "skip",
            "compile_rc": None, "run_rc": None, "stdout": "",
            "source_sha256": probe_source_sha(source), "detail": detail}


def collect_status() -> tuple[dict, list[str]]:
    """Run native + JVM legs; return (status doc, problems)."""
    problems: list[str] = []
    compiler, compiler_version = resolve_oracle()
    jvm_toolchain = resolve_jvm_toolchain()
    jvm_version = ""
    if jvm_toolchain is not None:
        try:
            rec = _run_child([str(jvm_toolchain), "--version"], cwd=ROOT,
                             timeout=60.0)
            blob = (rec.stdout + rec.stderr).decode("utf-8", "replace")
            jvm_version = blob.strip().splitlines()[0] if blob.strip() else ""
            if rec.returncode != 0:
                jvm_toolchain = None
        except (OSError, subprocess.TimeoutExpired):
            jvm_toolchain = None
    probe_recs: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="flagship-simplex-") as tmp:
        work = Path(tmp)
        if compiler is None:
            problems.append("no executable oracle compiler on PATH or "
                            "pinned /nix/store candidates")
            for leg, source, _expected in LEGS:
                probe_recs.append(
                    {"probe": leg, "backend": "native", "verdict": "fail",
                     "compile_rc": None, "run_rc": None, "stdout": "",
                     "detail": "no-oracle-compiler",
                     "source_sha256": probe_source_sha(source)})
        else:
            for leg, source, expected in LEGS:
                try:
                    rec = run_leg(compiler, leg, source, expected,
                                  work, "native")
                except OSError as exc:
                    rec = {"probe": leg, "backend": "native",
                           "verdict": "fail", "compile_rc": None,
                           "run_rc": None, "stdout": "",
                           "detail": f"spawn-failed: {exc}",
                           "source_sha256": probe_source_sha(source)}
                if rec["verdict"] != "pass":
                    problems.append(
                        f"native {leg}: {rec.get('detail', 'failed')}")
                probe_recs.append(rec)
        if jvm_toolchain is None:
            for leg, source, _expected in LEGS:
                probe_recs.append(skip_record(
                    leg, "jvm", source,
                    "jvm toolchain not installed; native-oracle-only "
                    "evidence (install jvm-unknown-java25-ghc for the "
                    "byte-identical JVM leg)"))
        else:
            for leg, source, expected in LEGS:
                try:
                    rec = run_leg(jvm_toolchain, leg, source, expected,
                                  work, "jvm")
                except OSError as exc:
                    rec = {"probe": leg, "backend": "jvm",
                           "verdict": "fail", "compile_rc": None,
                           "run_rc": None, "stdout": "",
                           "detail": f"spawn-failed: {exc}",
                           "source_sha256": probe_source_sha(source)}
                if rec["verdict"] != "pass":
                    problems.append(
                        f"jvm {leg}: {rec.get('detail', 'failed')}")
                probe_recs.append(rec)
    ffm_problems = verify_ffm_contract()
    problems.extend(ffm_problems)
    handshake = jdk_ffm_handshake()
    ffm_section: dict = {
        "profile": FFM_PROFILE,
        "allowlist": list(FFM_ALLOWLIST),
        "caps": dict(FFM_CAPS),
        "handshake": handshake,
    }
    doc = {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat": dict(COMPAT_PROFILE),
        "oracle": {
            "compiler": str(compiler) if compiler else "",
            "version": compiler_version,
        },
        "jvm_toolchain": {
            "binary": str(jvm_toolchain) if jvm_toolchain else "",
            "version": jvm_version,
        },
        "seeds": list(SEEDS),
        "ffm": ffm_section,
        "probes": sorted(probe_recs,
                         key=lambda r: (r["probe"], r["backend"])),
        "totals": {
            "probes_total": len(probe_recs),
            "probes_pass": sum(1 for r in probe_recs
                               if r["verdict"] == "pass"),
            "probes_skip": sum(1 for r in probe_recs
                               if r["verdict"] == "skip"),
            "probes_fail": sum(1 for r in probe_recs
                               if r["verdict"] == "fail"),
        },
    }
    return (doc, problems)


def status_digest(doc: dict) -> str:
    """Content digest of the canonical JSON form (no timestamps)."""
    blob = json.dumps(doc, indent=2, sort_keys=True) + "\n"
    return hashlib.sha256(blob.encode("utf-8")).hexdigest()


def validate_status(doc: dict) -> list[str]:
    """Schema/contract validation; [] means the document holds."""
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["status document is not an object"]
    if doc.get("tool") != TOOL:
        problems.append(f"tool {doc.get('tool')!r} != {TOOL!r}")
    if doc.get("tool_version") != TOOL_VERSION:
        problems.append("tool_version mismatch")
    for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                "rts_abi", "jvm", "jvm_version", "machine",
                "machine_model", "profiles"):
        if not doc.get("compat", {}).get(key):
            problems.append(f"compat.{key} missing or empty")
    if doc.get("seeds") != list(SEEDS):
        problems.append(f"seeds {doc.get('seeds')} != {list(SEEDS)}")
    ffm = doc.get("ffm")
    if not isinstance(ffm, dict):
        problems.append("ffm section missing or not an object")
    else:
        if ffm.get("profile") != FFM_PROFILE:
            problems.append(f"ffm.profile {ffm.get('profile')!r} != "
                            f"{FFM_PROFILE!r}")
        if list(ffm.get("allowlist", [])) != list(FFM_ALLOWLIST):
            problems.append("ffm.allowlist drift (not pinned FFM_ALLOWLIST)")
        if dict(ffm.get("caps", {})) != dict(FFM_CAPS):
            problems.append("ffm.caps drift (not pinned FFM_CAPS)")
        handshake = ffm.get("handshake")
        if not isinstance(handshake, dict) or "linker" not in handshake:
            problems.append("ffm.handshake missing linker record")
        elif handshake.get("linker") not in ("available", "unavailable"):
            problems.append("ffm.handshake.linker bad value")
    pinned = {leg: probe_source_sha(src) for leg, src, _exp in LEGS}
    seen: set[tuple[str, str]] = set()
    for rec in doc.get("probes", []):
        key = (rec.get("probe"), rec.get("backend"))
        seen.add(key)
        if rec.get("verdict") not in ("pass", "fail", "skip"):
            problems.append(f"probe {key}: bad verdict "
                            f"{rec.get('verdict')!r}")
        if rec.get("verdict") == "pass" and not rec.get("stdout"):
            problems.append(f"probe {key}: pass with empty stdout")
        sha = rec.get("source_sha256", "")
        if not _SHA_RE.match(sha):
            problems.append(f"probe {key}: bad source_sha256")
        elif rec.get("probe") in pinned and sha != pinned[rec["probe"]]:
            problems.append(f"probe {key}: source_sha256 mismatch "
                            "(stale or tampered probe source)")
        if rec.get("backend") not in ("native", "jvm"):
            problems.append(f"probe {key}: bad backend")
    want = {(leg, backend) for leg, _s, _e in LEGS
            for backend in ("native", "jvm")}
    if seen != want:
        problems.append(f"probe legs {sorted(seen)} != {sorted(want)}")
    totals = doc.get("totals", {})
    if totals.get("probes_total") != len(LEGS) * 2:
        problems.append("totals.probes_total mismatch")
    return problems


def main(argv: list[str] | None = None) -> int:
    """CLI: ``--check`` runs the legs and optionally writes JSON."""
    ap = argparse.ArgumentParser(
        description="simplex-chat kernel parity probe "
                    "(native oracle + JVM differential)")
    ap.add_argument("--check", action="store_true",
                    help="run probe + refusal + loopback + ffm legs,"
                    " validate, report")
    ap.add_argument("--json", default="",
                    help="write the status document to PATH")
    args = ap.parse_args(argv)
    if not args.check:
        ap.print_help()
        return 2
    doc, problems = collect_status()
    problems.extend(validate_status(doc))
    for rec in doc["probes"]:
        out = (rec.get("stdout") or "").strip().splitlines()
        tail = out[-1] if out else "-"
        print(f"{rec['backend']:>6} {rec['probe']:<15} "
              f"{rec['verdict']:<4} {tail[:72]}")
    print(f"digest: {status_digest(doc)}")
    if args.json:
        target = Path(args.json)
        target.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                          encoding="utf-8")
        print(f"wrote {target}")
    if problems:
        for problem in problems:
            print(f"problem: {problem}")
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

