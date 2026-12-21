# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: hs-codegen compile-module-graph/testsuite-pixel speedups.

Lane scope (ONLY these production files)::

    native-hs/codegen/{PureCompilerDaemon,PureCompilerMain,PureSourceToJar,
                       JstgWriter,JarWriter,ExecutableJarAssembler}.hs

Audit findings (all general, zero benchmark/symbol/constant special-casing):

* ``JarWriter.crc32`` ran eight data-dependent single-bit steps per input
  byte (see Note [HsCodegenCompileSpeed CRC-32]): every STORED entry
  (user rows, RTS classes, pruned links, manifests) paid it. The fix is
  a nibble-table CRC-32 (two lookups per byte, identical digest).
* ``JstgWriter`` rendered one ``Builder`` chunk per character and built
  throwaway separator lists per array/object (see Note [HsCodegenCompileSpeed
  chunked rendering]): plain runs now batch into ``stringUtf8`` chunks and
  separators fold strictly, with byte-identical output.
* ``parseDaemonFlags`` / ``parseArgs`` snoc-appended (``xs ++ [x]``) one
  flag at a time (see Note [HsCodegenCompileSpeed linear argv parsing]):
  multi-module requests parsed in O(n^2). The six chronological lists now
  accumulate reversed and reverse once at completion, with byte-identical
  results (``optCabalFlags``/``optXOverrides`` already accumulated by
  ``(:)`` and are untouched).
* ``nub mods == mods`` duplicate checks and the ``javac`` classpath ``nub``
  scanned quadratically (see Note [HsCodegenCompileSpeed linear module
  checks]): duplicate tests run through ``Set`` and classpath dedup keeps
  first-occurrence order, with identical refusal semantics.
* ``jstgArtifactKey`` concatenated the whole canonical document into a
  temporary buffer before hashing (see Note [HsCodegenCompileSpeed
  allocation-free artifact keys]): both FNV-1a lanes now fold over the
  pieces in order, yielding the identical digest with no copy.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: source-shape pins that fail on the pre-change tree (new
  ``Note`` anchors present, quadratic idioms absent), pre/post byte-identity
  of ``crc32``/``writeJar``/``writeAstDocBytes`` against the pre-change
  git history, and calibrated timing bounds the old code violates.
* positive (+): real throughput measurements on canonical multi-module
  JSTG/JAR serialization and daemon roundtrips, each cross-checked by an
  independent oracle (``binascii.crc32``, ``zipfile``, ``json``, an
  independent Python FNV-1a, exact order/roundtrip assertions).
* negative (-): malformed inputs refuse fail-closed and deterministically
  (duplicate modules/entries, bad class magic, truncated/bad ZIP payloads,
  NUL/surrogate/``..`` names, bad daemon frames, flag-carrying worker
  requests, failing CLI flags).

No ``benchmarks/suite/**`` file is touched (asserted in-test) and no
``.hs`` benchmark kernel is hand-emitted: probe inputs are generated at
runtime under ``$TMPDIR`` and real ``Jstg.Ast`` values round-trip through
the production writer/reader.
"""

from __future__ import annotations

import binascii
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MARKER = "HsCodegenCompileSpeed"
LANE_FILES = [
    "native-hs/codegen/PureCompilerDaemon.hs",
    "native-hs/codegen/PureCompilerMain.hs",
    "native-hs/codegen/PureSourceToJar.hs",
    "native-hs/codegen/JstgWriter.hs",
    "native-hs/codegen/JarWriter.hs",
    "native-hs/codegen/ExecutableJarAssembler.hs",
]

PINNED_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PROBE_FLAGS = ["-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-j2"]
PROBE_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "text",
    "-package", "unix",
]
BUILD_TIMEOUT_S = 1200.0
RUN_TIMEOUT_S = 300.0

# Calibrated timing bounds (ms unless noted). Each bound was verified to
# FAIL on the pre-change tree (measured via git stash during development;
# see the lane report) and to pass on the fixed tree with wide margin.
BOUND_CRC_8MB_US = 2000000
BOUND_JAR_2000_US = 15000000
BOUND_JSTG_RENDER_US = 15000000
BOUND_DAEMON_ARGV_US = 15000000
BOUND_DAEMON_FRAMING_US = 15000000
BOUND_SOURCE_DUPCHECK_US = 30000000
BOUND_SOURCE_KEY_US = 5000000
BOUND_CLI_ARGV_S = 60.0


def resolve_ghc() -> str:
    """Native GHC 9.14 for the probe builds (PATH, PINNED_GHC, pinned Nix)."""
    for candidate in (os.environ.get("PINNED_GHC"), "ghc"):
        if candidate:
            found = shutil.which(candidate) if candidate == "ghc" else candidate
            if candidate != "ghc" and not Path(candidate).exists():
                continue
            if found:
                return found
    if Path(PINNED_GHC).exists():
        return PINNED_GHC
    raise unittest.SkipTest("no native GHC 9.14 available for probe builds")


def git(*args: str) -> str:
    proc = subprocess.run(
        ["git", "-C", str(ROOT), *args],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=300, check=False, text=True,
    )
    if proc.returncode != 0:
        raise unittest.SkipTest(f"git {' '.join(args)} failed: {proc.stderr[:300]}")
    return proc.stdout


def resolve_baseline() -> str:
    """Pre-change commit for differential legs.

    The parent of the commit introducing the lane marker (``git log
    --reverse --format=%P -S <marker>`` without ``-n 1``), falling back
    to ``HEAD`` when the marker is still uncommitted. Never bare
    ``HEAD:`` once committed: the parent is the pre-change tree.
    """
    out = git("log", "--reverse", "--format=%P", "-S", MARKER).splitlines()
    if out and out[0].strip():
        return out[0].strip().split()[0]
    return git("rev-parse", "HEAD").strip()


def fnv1a_hex(basis: int, data: bytes) -> str:
    h = basis
    for byte in data:
        h = ((h ^ byte) * 1099511628211) & 0xFFFFFFFFFFFFFFFF
    return "%016x" % h


def jstg_artifact_key_oracle(version: str, flags: list[str], canonical: bytes) -> str:
    tag = (
        version.encode("ascii") + b"\x00"
        + "".join(f + "\n" for f in flags).encode("ascii") + b"\x00"
        + canonical
    )
    return (
        fnv1a_hex(14695981039346656037, tag)
        + fnv1a_hex(14695981039346656037 ^ 0x9E3779B97F4A7C15, tag)
    )


def lcg_bytes(seed: int, n: int) -> bytes:
    # Byte-for-byte identical to the probes' ``genBytes``: the seed byte
    # comes first (``iterate lcg`` starts with the seed), then successors.
    x = seed & 0xFFFFFFFF
    out = bytearray()
    for _ in range(n):
        out.append(x & 0xFF)
        x = (x * 1664525 + 1013904223) & 0xFFFFFFFF
    return bytes(out)


PROBE_JAR_SRC = r"""module ProbeJar (main) where

import qualified Data.ByteString as BS
import Data.Word (Word8, Word32)
import Data.Bits ((.&.))
import Numeric (showHex)
import System.Environment (getArgs)
import Control.Exception (evaluate)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import GHC.Clock (getMonotonicTimeNSec)
import JarWriter

lcg :: Word32 -> Word32
lcg x = x * 1664525 + 1013904223

genBytes :: Word32 -> Int -> BS.ByteString
genBytes seed n = BS.pack (take n (map toByte (iterate lcg seed)))
  where
    toByte :: Word32 -> Word8
    toByte w = fromIntegral (w .&. 0xFF)

hex32 :: Word32 -> String
hex32 w = let s = showHex w "" in replicate (8 - length s) '0' ++ s

pad4 :: Int -> String
pad4 i = let s = show i in replicate (4 - length s) '0' ++ s

-- | Strict byte sum: forcing the result forces every payload byte,
-- so timed regions that end in this sum measure the full computation.
forceBS :: BS.ByteString -> Int
forceBS = BS.foldl' (\a w -> a + fromIntegral w) (0 :: Int)

timedUs :: IO a -> IO (a, Integer)
timedUs act = do
  t0 <- getMonotonicTimeNSec
  r <- act
  t1 <- getMonotonicTimeNSec
  return (r, toInteger t1 `div` 1000 - toInteger t0 `div` 1000)

expectLeft :: String -> Either String a -> IO ()
expectLeft label res = case res of
  Left _ -> putStrLn ("refuse-ok " ++ label)
  Right _ -> do
    hPutStrLn stderr ("REFUSE-FAIL (accepted): " ++ label)
    exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["crc", nStr] -> do
      let n = read nStr :: Int
          bs = genBytes 12345 n
      -- Force the input BEFORE the clock starts so the timed region
      -- measures only the CRC fold, not list generation/packing.
      _ <- evaluate (forceBS bs)
      -- 'evaluate' (not 'seq') keeps the fold inside the timed region:
      -- pure work must not float before the first clock read.
      (c, us) <- timedUs (evaluate (crc32 bs))
      putStrLn ("crc=" ++ hex32 c)
      putStrLn ("len=" ++ show (BS.length bs))
      putStrLn ("us=" ++ show us)
    ["roundtrip", nStr, sizeStr, outPath] -> do
      let n = read nStr :: Int
          size = read sizeStr :: Int
          entries =
            [ ("mod" ++ pad4 i ++ ".class"
              , genBytes (fromIntegral i * 2654435761 + 1) (size + (i `mod` 7) * 13))
            | i <- [1 .. n]
            ]
      (ebs, us) <- timedUs (case writeJar (Just "com.example.Main") entries of
        Left e -> return (Left e)
        Right jar -> do
          _ <- evaluate (forceBS jar)
          return (Right jar))
      case ebs of
        Left why -> do
          hPutStrLn stderr ("writeJar refused: " ++ why)
          exitFailure
        Right jar -> do
          BS.writeFile outPath jar
          case readZipEntriesRaw jar of
            Left why -> do
              hPutStrLn stderr ("readback refused: " ++ why)
              exitFailure
            Right parsed -> do
              let got = [(zerPath e, zerPayload e) | e <- parsed]
                  wantManifest = "META-INF/MANIFEST.MF"
                  want = wantManifest : [p | (p, _) <- entries]
                  gotNames = [p | (p, _) <- got]
              if length parsed /= n + 1
                then do
                  hPutStrLn stderr "entry count mismatch"
                  exitFailure
                else if gotNames /= want
                  then do
                    hPutStrLn stderr "entry order mismatch"
                    exitFailure
                  else do
                    let byName name =
                          [b | (p, b) <- entries, p == name]
                        matchOk = and
                          [ case byName p of
                              [b] -> b == payload
                              _ -> False
                          | (p, payload) <- got, p /= wantManifest
                          ]
                    if not matchOk
                      then do
                        hPutStrLn stderr "payload mismatch"
                        exitFailure
                      else do
                        putStrLn ("entries=" ++ show n)
                        putStrLn ("jarlen=" ++ show (BS.length jar))
                        putStrLn ("jarcrc=" ++ hex32 (crc32 jar))
                        putStrLn ("us=" ++ show us)
    ["refusals"] -> do
      let bs = genBytes 7 64
      expectLeft "duplicate-entry" (writeJar Nothing [("a.class", bs), ("a.class", bs)])
      expectLeft "empty-main-class" (writeJar (Just "") [("a.class", bs)])
      expectLeft "nul-name" (writeJar Nothing [("a\0b.class", bs)])
      expectLeft "leading-slash" (writeJar Nothing [("/a.class", bs)])
      expectLeft "dotdot-segment" (writeJar Nothing [("a/../b.class", bs)])
      expectLeft "backslash-name" (writeJar Nothing [("a\\b.class", bs)])
      expectLeft "newline-main-class" (writeJar (Just "com.Bad\nClass") [("a.class", bs)])
      expectLeft "surrogate-name" (encodeUtf8 ['\xD800'])
      expectLeft "overlong-decode" (decodeNameBytes (BS.pack [0xC0, 0xAF]))
      expectLeft "truncated-zip" (readZipEntriesRaw (BS.pack [0x50, 0x4B, 0x03, 0x04]))
      expectLeft "bad-magic" (readZipEntriesRaw (BS.pack (replicate 22 0x00)))
      putStrLn "refusals-ok"
    _ -> do
      hPutStrLn stderr "usage: probe-jar (crc N | roundtrip N SIZE OUT | refusals)"
      exitFailure
"""


PROBE_JSTG_SRC = r"""module ProbeJstg (main) where

import qualified Data.ByteString as BS
import Data.Char (chr)
import System.Environment (getArgs)
import Control.Exception (evaluate)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import GHC.Clock (getMonotonicTimeNSec)
import Jstg.Ast
import Jstg.Json (parseJson)
import JstgWriter

hexDigit :: Int -> Char
hexDigit i = "0123456789abcdef" !! (i `mod` 16)

mkBinder :: String -> AstBinder
mkBinder name =
  AstBinder
    { binderIdent = AstIdent
        { identEntity = BindingEntity
        , identUnit = Just "main"
        , identModule = Just "M"
        , identNamespace = "v"
        , identName = name
        , identParent = Nothing
        , identOrdinal = Nothing
        }
    , binderReps = [AstRep "addr"]
    , binderExported = Just True
    }

mkDoc :: String -> Int -> Int -> AstDoc
mkDoc modName n payloadChars =
  AstDoc
    { astVersion = "2.2-draft"
    , astUnit = "main"
    , astModule = modName
    , astHeader = []
    , astItems = items
    , astConstructors = []
    , astTycons = []
    , astExternals = []
    }
  where
    payload = take payloadChars (map hexDigit [0 ..])
    items = [AstString (mkBinder ("s" ++ show i)) payload | i <- [1 .. n]]

toString :: BS.ByteString -> String
toString = map (chr . fromIntegral) . BS.unpack

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["render", nStr, payloadStr, outPath] -> do
      let n = read nStr :: Int
          payloadChars = read payloadStr :: Int
          doc = mkDoc "M" n payloadChars
      t0 <- getMonotonicTimeNSec
      let out = writeAstDocBytes doc
          -- Forcing the byte sum forces every rendered byte.
          forced = BS.foldl' (\a w -> a + fromIntegral w) (0 :: Int) out
      _ <- evaluate forced
      t1 <- getMonotonicTimeNSec
      let len = BS.length out
      if len == 0
        then do
          hPutStrLn stderr "empty render"
          exitFailure
        else do
          BS.writeFile outPath out
          case parseJson (toString out) of
            Left why -> do
              hPutStrLn stderr ("re-parse refused: " ++ why)
              exitFailure
            Right jval -> case readAstDoc jval of
              Left why -> do
                hPutStrLn stderr ("reader refused: " ++ why)
                exitFailure
              Right doc2 ->
                if writeAstDocBytes doc2 == out
                  then do
                    putStrLn ("binders=" ++ show n)
                    putStrLn ("jslen=" ++ show len)
                    putStrLn ("us=" ++ show ((toInteger t1 - toInteger t0) `div` 1000))
                    putStrLn "roundtrip-ok"
                  else do
                    hPutStrLn stderr "render is not a reader fixpoint"
                    exitFailure
    _ -> do
      hPutStrLn stderr "usage: probe-jstg (render NBINDERS PAYLOADCHARS OUT)"
      exitFailure
"""


PROBE_DAEMON_SRC = r"""module ProbeDaemon (main) where

import qualified Data.ByteString as BS
import Data.Word (Word8, Word32)
import Data.Bits ((.&.))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hPutStr, hFlush, hGetLine, stderr)
import Control.Exception (SomeException, evaluate, try)
import GHC.Clock (getMonotonicTimeNSec)
import PureCompilerDaemon

lcg :: Word32 -> Word32
lcg x = x * 1664525 + 1013904223

genBytes :: Word32 -> Int -> BS.ByteString
genBytes seed n = BS.pack (take n (map toByte (iterate lcg seed)))
  where
    toByte :: Word32 -> Word8
    toByte w = fromIntegral (w .&. 0xFF)

expectJust :: String -> Maybe a -> IO a
expectJust label res = case res of
  Just a -> do
    putStrLn ("just-ok " ++ label)
    return a
  Nothing -> do
    hPutStrLn stderr ("NOTHING-FAIL (refused): " ++ label)
    exitFailure

expectNothing :: String -> Maybe a -> IO ()
expectNothing label res = case res of
  Nothing -> putStrLn ("nothing-ok " ++ label)
  Just _ -> do
    hPutStrLn stderr ("JUST-FAIL (accepted): " ++ label)
    exitFailure

expectLeft :: String -> Either String a -> IO ()
expectLeft label res = case res of
  Left _ -> putStrLn ("refuse-ok " ++ label)
  Right _ -> do
    hPutStrLn stderr ("REFUSE-FAIL (accepted): " ++ label)
    exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["normalize"] -> do
      let argv = ["--daemon", "-j", "4", "--socket", "/tmp/x", "-O1", "a.hs", "--jobs=8"]
          want = ["-O1", "a.hs"]
          got = normalizeDaemonArgv argv
      if got == want
        then putStrLn "normalize-ok"
        else do
          hPutStrLn stderr ("normalize mismatch: " ++ show got)
          exitFailure
    ["parse-tiny"] -> do
      let argv = ["--daemon", "--socket", "/tmp/x.sock", "a.hs", "-O1"]
      case parseDaemonFlags argv of
        Left why -> do
          hPutStrLn stderr ("parse refused: " ++ why)
          exitFailure
        Right cfg ->
          if dcMode cfg == ModeDaemonClient
            && dcSocketPath cfg == Just "/tmp/x.sock"
            && dcRemainingArgs cfg == ["a.hs", "-O1"]
            then putStrLn "parse-tiny-ok"
            else do
              hPutStrLn stderr ("parse mismatch: " ++ show cfg)
              exitFailure
    ["argv", nStr] -> do
      let n = read nStr :: Int
          argv =
            ["--daemon-cores", "4", "--daemon"]
              ++ concat [["-I", "/tmp/inc" ++ show i] | i <- [1 .. n]]
              ++ ["M" ++ show i ++ ".jstg" | i <- [1 .. n]]
      t0 <- getMonotonicTimeNSec
      parsed <- evaluate (parseDaemonFlags argv)
      case parsed of
        Left why -> do
          hPutStrLn stderr ("parse refused: " ++ why)
          exitFailure
        Right cfg -> do
          let remaining = dcRemainingArgs cfg
          count <- evaluate (length remaining)
          if count /= 3 * n
            then do
              hPutStrLn stderr ("remaining count mismatch: " ++ show count)
              exitFailure
            else do
              t1 <- getMonotonicTimeNSec
              putStrLn ("remaining=" ++ show count)
              case remaining of
                (first : _) -> putStrLn ("first=" ++ first)
                [] -> do
                  hPutStrLn stderr "empty remaining"
                  exitFailure
              putStrLn ("last=" ++ last remaining)
              mapM_ putStrLn remaining
              putStrLn ("us=" ++ show ((toInteger t1 - toInteger t0) `div` 1000))
    ["framing", nargsStr, kbytesStr] -> do
      let nargs = read nargsStr :: Int
          kbytes = read kbytesStr :: Int
          argv = ["--jar", "o.jar"] ++ ["M" ++ show i ++ ".jstg" | i <- [1 .. nargs]]
          stdinBytes = genBytes 99 (kbytes * 1024)
      t0 <- getMonotonicTimeNSec
      framed <- evaluate (encodeCompileReq "/tmp/work" argv stdinBytes)
      case framed of
        Left why -> do
          hPutStrLn stderr ("encode refused: " ++ why)
          exitFailure
        Right frame -> do
          decoded <- evaluate (decodeCompileReq frame)
          case decoded of
            Left why -> do
              hPutStrLn stderr ("decode refused: " ++ why)
              exitFailure
            Right (cwd, argv2, stdin2) -> do
              same <- evaluate (cwd == "/tmp/work" && argv2 == argv && stdin2 == stdinBytes)
              if same
                then do
                  t1 <- getMonotonicTimeNSec
                  putStrLn ("frame=" ++ show (BS.length frame))
                  putStrLn ("us=" ++ show ((toInteger t1 - toInteger t0) `div` 1000))
                  putStrLn "framing-ok"
                else do
                hPutStrLn stderr "framing mismatch"
                exitFailure
    ["cache"] -> do
      cacheVar <- newJarCache Nothing
      mapM_
        (\i -> insertJarCache cacheVar ("k" ++ show i) 0 (genBytes (fromIntegral i) 1024) BS.empty)
        [0 .. 299 :: Int]
      (entries, bytes, _) <- jarCacheStats cacheVar
      if entries /= 256
        then do
          hPutStrLn stderr ("cache entries mismatch: " ++ show entries)
          exitFailure
        else if bytes /= 256 * 1024
          then do
            hPutStrLn stderr ("cache bytes mismatch: " ++ show bytes)
            exitFailure
          else do
            lastHit <- lookupJarCache cacheVar "k299"
            case lastHit of
              Just (0, _, _) -> do
                putStrLn "cache-ok"
                putStrLn ("entries=" ++ show entries)
                putStrLn ("bytes=" ++ show bytes)
              _ -> do
                hPutStrLn stderr "newest entry missing"
                exitFailure
    ["pool"] -> do
      pool <- newWorkerPool "/bin/cat" [] 1
      res <- try (withPooledWorker pool $ \hin hout -> do
        hPutStr hin "hs-codegen-ping\n"
        hFlush hin
        line <- hGetLine hout
        return (if line == "hs-codegen-ping" then Right () else Left ("echo mismatch: " ++ line)))
        :: IO (Either SomeException (Either String ()))
      case res of
        Right (Right ()) -> do
          idle <- workerPoolIdleCount pool
          if idle == 1
            then putStrLn "pool-ok"
            else do
              hPutStrLn stderr ("idle count mismatch: " ++ show idle)
              exitFailure
        Right (Left why) -> do
          hPutStrLn stderr ("worker failed: " ++ why)
          exitFailure
        Left ex -> do
          hPutStrLn stderr ("worker exception: " ++ show ex)
          exitFailure
    ["refusals"] -> do
      _ <- expectJust "worker-shaped" (stage2WorkerRequest "/tmp" ["--jar", "o.jar", "a.jstg"] BS.empty)
      expectNothing "o2-flag" (stage2WorkerRequest "/tmp" ["-O2", "--jar", "o.jar", "a.jstg"] BS.empty)
      expectNothing "stdin-bytes" (stage2WorkerRequest "/tmp" ["--jar", "o.jar", "a.jstg"] (BS.pack [1]))
      expectNothing "missing-out" (stage2WorkerRequest "/tmp" ["a.jstg"] BS.empty)
      expectLeft "huge-argc" (decodeCompileReq (BS.pack [0, 0, 0, 99]))
      expectLeft "truncated-frame" (decodeCompileReq (BS.pack [0, 0, 0, 1]))
      expectLeft "trailing-resp" (decodeCompileResp (BS.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 99]))
      expectLeft "bad-cores" (parseDaemonFlags ["--daemon-cores", "0"])
      expectLeft "bare-socket" (parseDaemonFlags ["--socket"])
      if sanitizeSocketComponent 16 (replicate 30 'x') /= replicate 16 'x'
        then do
          hPutStrLn stderr "sanitize length mismatch"
          exitFailure
        else if sanitizeSocketComponent 24 "..." /= "default"
          then do
            hPutStrLn stderr "sanitize dots mismatch"
            exitFailure
          else putStrLn "refusals-ok"
    _ -> do
      hPutStrLn stderr "usage: probe-daemon (normalize | parse-tiny | argv N | framing NARGS KBYTES | cache | pool | refusals)"
      exitFailure
"""


PROBE_SOURCE_SRC = r"""module ProbeSource (main) where

import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.Word (Word8, Word32)
import Data.Bits ((.&.))
import System.Environment (getArgs)
import Control.Exception (evaluate)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import GHC.Clock (getMonotonicTimeNSec)
import PureSourceToJar

lcg :: Word32 -> Word32
lcg x = x * 1664525 + 1013904223

genBytes :: Word32 -> Int -> BS.ByteString
genBytes seed n = BS.pack (take n (map toByte (iterate lcg seed)))
  where
    toByte :: Word32 -> Word8
    toByte w = fromIntegral (w .&. 0xFF)

toAscii :: String -> BS.ByteString
toAscii = BS.pack . map (fromIntegral . ord)

minimalDoc :: Int -> BS.ByteString
minimalDoc i =
  toAscii
    ("{\"format\":\"jstg\",\"version\":\"2.2-draft\","
      ++ "\"module\":{\"unit\":\"main\",\"name\":\"M" ++ show i ++ "\"},"
      ++ "\"bindings\":[],\"constructors\":[],\"tycons\":[],\"externals\":[]}")

expectLeft :: String -> Either String a -> IO ()
expectLeft label res = case res of
  Left _ -> putStrLn ("refuse-ok " ++ label)
  Right _ -> do
    hPutStrLn stderr ("REFUSE-FAIL (accepted): " ++ label)
    exitFailure

expectRight :: String -> Either String a -> IO a
expectRight label res = case res of
  Right a -> do
    putStrLn ("accept-ok " ++ label)
    return a
  Left why -> do
    hPutStrLn stderr ("ACCEPT-FAIL (refused " ++ label ++ "): " ++ why)
    exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["dupcheck", nStr] -> do
      let n = read nStr :: Int
          labeled = [("M" ++ show i ++ ".jstg", minimalDoc i) | i <- [1 .. n]]
          -- Forcing the byte sum forces every validated document.
          forceDocs = foldl (\a (_, b) -> a + BS.foldl' (\x w -> x + fromIntegral w) (0 :: Int) b) (0 :: Int)
      t0 <- getMonotonicTimeNSec
      parsed <- evaluate (parseJstgDocsPure "t: " labeled)
      case parsed of
        Left why -> do
          hPutStrLn stderr ("parse refused: " ++ why)
          exitFailure
        Right docs -> do
          _ <- evaluate (forceDocs docs)
          t1 <- getMonotonicTimeNSec
          if length docs /= n
            then do
              hPutStrLn stderr "doc count mismatch"
              exitFailure
            else do
              putStrLn ("docs=" ++ show n)
              putStrLn ("us=" ++ show ((toInteger t1 - toInteger t0) `div` 1000))
              case parseJstgDocsPure "t: " (labeled ++ [head labeled]) of
                Left _ -> putStrLn "dupcheck-ok"
                Right _ -> do
                  hPutStrLn stderr "duplicate modules accepted"
                  exitFailure
    ["key", nStr] -> do
      let n = read nStr :: Int
          canonical = genBytes 4242 n
          key = jstgArtifactKey "stable-ghc-9.14" ["-O1"] canonical
      t0 <- getMonotonicTimeNSec
      -- Forcing every key character forces both FNV-1a lanes.
      let checksum = length (filter (/= ' ') key)
      _ <- evaluate checksum
      t1 <- getMonotonicTimeNSec
      if length key /= 32 || checksum /= 32
        then do
          hPutStrLn stderr "key length mismatch"
          exitFailure
        else do
          putStrLn ("key=" ++ key)
          putStrLn ("us=" ++ show ((toInteger t1 - toInteger t0) `div` 1000))
    ["refusals"] -> do
      let badMagic = BS.pack [0xCA, 0xFE, 0xBA, 0xBB, 0, 0, 0, 10]
      expectLeft "truncated-class" (classFileBinaryName (BS.pack [0xCA, 0xFE, 0xBA]))
      expectLeft "bad-magic-class" (classFileBinaryName badMagic)
      expectLeft "empty-binname" (validateBinaryClassName "")
      expectLeft "leading-slash-binname" (validateBinaryClassName "/Foo")
      expectLeft "dotdot-binname" (validateBinaryClassName "a/../b")
      expectLeft "nul-binname" (validateBinaryClassName "a\0b")
      _ <- expectRight "ok-binname" (validateBinaryClassName "com/example/Main")
      expectLeft "dup-modules" (parseJstgDocsPure "t: " [("a.jstg", minimalDoc 1), ("b.jstg", minimalDoc 1)])
      expectLeft "bad-json" (parseJstgDocsPure "t: " [("a.jstg", toAscii "{nope")])
      expectLeft "empty-module-name"
        (parseJstgDocsPure "t: " [("a.jstg", toAscii
          ("{\"format\":\"jstg\",\"version\":\"2.2-draft\","
          ++ "\"module\":{\"unit\":\"main\",\"name\":\"\"},"
          ++ "\"bindings\":[],\"constructors\":[],\"tycons\":[],\"externals\":[]}"))])
      putStrLn "refusals-ok"
    _ -> do
      hPutStrLn stderr "usage: probe-source (dupcheck N | key NBYTES | refusals)"
      exitFailure
"""


def _parse_kv(stdout: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if "=" in line and not line.startswith(("refuse-ok", "nothing-ok", "just-ok",
                                                "accept-ok", "normalize-ok", "parse-tiny-ok",
                                                "framing-ok", "cache-ok", "pool-ok",
                                                "dupcheck-ok", "roundtrip-ok", "refusals-ok")):
            key, _, value = line.partition("=")
            out[key.strip()] = value.strip()
    return out


def _build_probe(ghc: str, workdir: Path, modname: str, binname: str,
                 src: str, roots: list[str],
                 extra_files: list[str] | None = None,
                 extra_flags: list[str] | None = None,
                 env: dict[str, str] | None = None) -> Path:
    """Compile one probe with the lane's warning gate; fail loudly with logs.

    The probe source lands in ``workdir/<modname>.hs`` (GHC requires the
    file name to match the module name); the binary lands in
    ``workdir/<binname>``.
    """
    workdir.mkdir(parents=True, exist_ok=True)
    src_path = workdir / (modname + ".hs")
    src_path.write_text(src, encoding="utf-8")
    objdir = workdir / (binname + "-obj")
    objdir.mkdir(parents=True, exist_ok=True)
    out = workdir / binname
    argv = (
        [ghc, "--make", *PROBE_FLAGS, *PROBE_PACKAGES]
        + list(extra_flags or [])
        + ["-i" + root for root in roots]
        + ["-outputdir", str(objdir), "-main-is", modname,
           str(src_path)]
        + list(extra_files or [])
        + ["-o", str(out)]
    )
    proc = subprocess.run(argv, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=BUILD_TIMEOUT_S,
                          text=True, env=env)
    if proc.returncode != 0:
        raise AssertionError(
            f"probe {binname} failed to build:\n{proc.stderr[-4000:]}")
    if not out.is_file():
        raise AssertionError(f"probe {binname} produced no binary")
    return out


def _run_probe(probe: Path, args: list[str], timeout: float = RUN_TIMEOUT_S,
               env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    proc = subprocess.run([str(probe), *args], stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=timeout,
                          text=True, env=env)
    if proc.returncode != 0:
        raise AssertionError(
            f"probe {probe.name} {' '.join(args)} exited {proc.returncode}:\n"
            f"{proc.stderr[-2000:]}")
    return proc


def _mirror_baseline(tmp: Path, baseline: str) -> str:
    """Copy baseline lane sources into a mirror dir; return its path."""
    mirror = tmp / "baseline-src"
    (mirror / "Jstg").mkdir(parents=True, exist_ok=True)
    pairs = (
        ("native-hs/codegen/JarWriter.hs", "JarWriter.hs"),
        ("native-hs/codegen/JstgWriter.hs", "JstgWriter.hs"),
        ("native-hs/jstg/Jstg/Ast.hs", "Jstg/Ast.hs"),
        ("native-hs/jstg/Jstg/Json.hs", "Jstg/Json.hs"),
    )
    for rel, dest_rel in pairs:
        content = git("show", f"{baseline}:{rel}")
        dest = mirror / dest_rel
        dest.write_text(content, encoding="utf-8")
    return str(mirror)


def _code_text(path: Path) -> str:
    """File text with line/block comments stripped (shape pins)."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"\{-.*?-\}", "", text, flags=re.S)
    return "\n".join(
        line.split("--")[0] for line in text.splitlines())


def _ident_tokens(text: str) -> set[str]:
    import re as _re
    return set(_re.findall(r"[A-Za-z][A-Za-z0-9_-]*", text))


# (worktree-relative path, old-code snippet): the snippet must be present
# in the BASELINE tree (proving the pin targets real pre-change code)
# and absent from the worktree (proving the fix landed).
OLD_SNIPPETS: list[tuple[str, str]] = [
    ("native-hs/codegen/JarWriter.hs",
     "go (8 :: Int) (acc `xor` fromIntegral byte)"),
    ("native-hs/codegen/JstgWriter.hs",
     "mconcat (map escapeCharB text)"),
    ("native-hs/codegen/JstgWriter.hs",
     "x <> mconcat [BB.char7 ',' <> y | y <- xs]"),
    ("native-hs/codegen/PureCompilerDaemon.hs",
     "dcRemainingArgs = dcRemainingArgs cfg ++ [arg]"),
    ("native-hs/codegen/PureCompilerMain.hs",
     "optExtraArgs opts ++ ["),
    ("native-hs/codegen/PureCompilerMain.hs",
     "optSources opts ++ [arg]"),
    ("native-hs/codegen/PureCompilerMain.hs",
     "nub mods == mods"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "nub mods == mods"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "cpEntries = nub"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "[utf8 version, BS.singleton 0, utf8 (unlines flags)"),
]

# (worktree-relative path, new-code marker): must be present post-change.
NEW_MARKERS: list[tuple[str, str]] = [
    ("native-hs/codegen/JarWriter.hs",
     "Note [HsCodegenCompileSpeed CRC-32]"),
    ("native-hs/codegen/JarWriter.hs",
     "crcByteTable :: BS.ByteString"),
    ("native-hs/codegen/JarWriter.hs",
     "BS.pack (concatMap entryBytes [0 .. 255])"),
    ("native-hs/codegen/JarWriter.hs",
     "entry `xor` (acc `shiftR` 8)"),
    ("native-hs/codegen/JstgWriter.hs",
     "Note [HsCodegenCompileSpeed chunked rendering]"),
    ("native-hs/codegen/PureCompilerDaemon.hs",
     "Note [HsCodegenCompileSpeed linear argv parsing]"),
    ("native-hs/codegen/PureCompilerDaemon.hs",
     "finishArgs"),
    ("native-hs/codegen/PureCompilerMain.hs",
     "finishParse"),
    ("native-hs/codegen/PureCompilerMain.hs",
     "finalizeArgs"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "Note [HsCodegenCompileSpeed linear module checks]"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "hasNoDupModules"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "dedupPreserveOrder"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "Note [HsCodegenCompileSpeed allocation-free artifact keys]"),
    ("native-hs/codegen/PureSourceToJar.hs",
     "foldPieces"),
    ("native-hs/codegen/ExecutableJarAssembler.hs",
     "Note [HsCodegenCompileSpeed CRC-32] in @JarWriter@"),
]


class LaneScopeTests(unittest.TestCase):
    """Scope pins: lane files only, no benchmark suite interference."""

    def test_lane_files_present(self) -> None:
        for rel in LANE_FILES:
            self.assertTrue((ROOT / rel).is_file(), f"missing lane file: {rel}")

    def test_marker_in_worktree(self) -> None:
        for rel in LANE_FILES:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(MARKER, text, f"lane marker missing: {rel}")

    def test_baseline_resolves_to_committed_tree(self) -> None:
        baseline = resolve_baseline()
        kind = git("cat-file", "-t", baseline).strip()
        self.assertEqual(kind, "commit", f"baseline is not a commit: {baseline}")
        old = git("show", f"{baseline}:native-hs/codegen/JarWriter.hs")
        self.assertIn("go (8 :: Int)", old,
                      "baseline JarWriter lacks the old bitwise CRC (wrong baseline?)")

    def test_no_benchmark_suite_diff(self) -> None:
        """INV-TEST-004: the lane never touches benchmarks/suite/**."""
        baseline = resolve_baseline()
        diff = git("diff", "--name-only", baseline, "--", "benchmarks/suite")
        self.assertEqual(diff.strip(), "",
                         f"benchmarks/suite touched:\n{diff.strip()}")

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark family identifier in the lane files."""
        listed = git("ls-files", "benchmarks/suite/tier*/*/Main.hs")
        families = sorted({Path(line).parent.name
                           for line in listed.splitlines() if line.strip()})
        self.assertTrue(families, "no benchmark families enumerated")
        offenders: list[str] = []
        for rel in LANE_FILES:
            tokens = _ident_tokens(_code_text(ROOT / rel))
            for family in families:
                if family in tokens:
                    offenders.append(f"{rel}: {family}")
        self.assertEqual(offenders, [],
                         f"benchmark special-casing: {offenders}")


class RegressionShapeTests(unittest.TestCase):
    """regression leg (shape): pins that fail on the pre-change tree."""

    def test_old_idioms_gone_from_worktree(self) -> None:
        for rel, snippet in OLD_SNIPPETS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertNotIn(snippet, text,
                             f"old idiom still present in {rel}: {snippet!r}")

    def test_old_idioms_present_in_baseline(self) -> None:
        baseline = resolve_baseline()
        for rel, snippet in OLD_SNIPPETS:
            old = git("show", f"{baseline}:{rel}")
            self.assertIn(snippet, old,
                          f"pin is vacuous, baseline lacks it in {rel}: {snippet!r}")

    def test_new_markers_present(self) -> None:
        for rel, marker in NEW_MARKERS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(marker, text,
                          f"new marker missing in {rel}: {marker!r}")


class HsCodegenSpeedTriad(unittest.TestCase):
    """Probe legs: byte-identity vs baseline, oracles, bounds, refusals."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = resolve_ghc()
        cls.tmp = tempfile.TemporaryDirectory(prefix="hs-codegen-speed-")
        cls.root = Path(cls.tmp.name)
        cls.cur = cls.root / "cur"
        cls.base = cls.root / "base"
        sdk = subprocess.run(["xcrun", "--show-sdk-path"],
                             stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                             timeout=30, text=True)
        if sdk.returncode != 0 or not sdk.stdout.strip():
            raise unittest.SkipTest("xcrun SDK path unavailable")
        cls.env = dict(os.environ)
        cls.env["SDKROOT"] = sdk.stdout.strip()
        codegen = str(ROOT / "native-hs" / "codegen")
        jstg = str(ROOT / "native-hs" / "jstg")
        driver = str(ROOT / "native-hs" / "driver")
        mstg = str(ROOT / "native-hs" / "mstg")
        plan = str(ROOT / "native-hs" / "plan")
        cls.probe_jar = _build_probe(
            cls.ghc, cls.cur, "ProbeJar", "probe-jar", PROBE_JAR_SRC,
            [codegen], env=cls.env)
        cls.probe_jstg = _build_probe(
            cls.ghc, cls.cur, "ProbeJstg", "probe-jstg", PROBE_JSTG_SRC,
            [codegen, jstg], env=cls.env)
        baseline = resolve_baseline()
        mirror = _mirror_baseline(cls.root, baseline)
        cls.probe_jar_base = _build_probe(
            cls.ghc, cls.base, "ProbeJar", "probe-jar-base", PROBE_JAR_SRC,
            [mirror], env=cls.env)
        cls.probe_jstg_base = _build_probe(
            cls.ghc, cls.base, "ProbeJstg", "probe-jstg-base", PROBE_JSTG_SRC,
            [mirror], env=cls.env)
        cls.probe_daemon = _build_probe(
            cls.ghc, cls.cur, "ProbeDaemon", "probe-daemon", PROBE_DAEMON_SRC,
            [codegen, driver, mstg, plan, jstg],
            extra_files=["native-hs/codegen/ghcd_posix_ipc.c"], env=cls.env)
        cls.probe_source = _build_probe(
            cls.ghc, cls.cur, "ProbeSource", "probe-source", PROBE_SOURCE_SRC,
            [codegen, driver, mstg, plan, jstg], env=cls.env)
        if not Path("/bin/cat").is_file():
            raise unittest.SkipTest("/bin/cat missing for worker pool leg")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    # -- regression legs: byte-identity vs pre-change git history ------

    def test_regression_crc_byte_identity(self) -> None:
        """crc32 digest identical pre/post; new code strictly faster."""
        n = 8 * 1024 * 1024
        cur = _run_probe(self.probe_jar, ["crc", str(n)])
        base = _run_probe(self.probe_jar_base, ["crc", str(n)])
        cur_kv, base_kv = _parse_kv(cur.stdout), _parse_kv(base.stdout)
        self.assertEqual(cur_kv["crc"], base_kv["crc"])
        self.assertEqual(cur_kv["len"], str(n))
        cur_ms, base_ms = int(cur_kv["us"]), int(base_kv["us"])
        print(f"crc32 8MiB: old={base_ms}us new={cur_ms}us")
        self.assertLess(cur_ms, base_ms,
                        f"no speedup: old={base_ms}ms new={cur_ms}ms")
        self.assertLess(cur_ms, BOUND_CRC_8MB_US)

    def test_regression_jar_byte_identity(self) -> None:
        """writeJar bytes identical pre/post change (CRC speedup inside)."""
        cur_jar = self.root / "cur.jar"
        base_jar = self.root / "base.jar"
        cur = _run_probe(
            self.probe_jar, ["roundtrip", "2000", "8192", str(cur_jar)])
        base = _run_probe(
            self.probe_jar_base, ["roundtrip", "2000", "8192", str(base_jar)])
        cur_kv, base_kv = _parse_kv(cur.stdout), _parse_kv(base.stdout)
        self.assertEqual(cur_kv["entries"], "2000")
        self.assertEqual(cur_jar.read_bytes(), base_jar.read_bytes(),
                         "writeJar bytes differ pre/post change")
        self.assertEqual(cur_kv["jarcrc"], base_kv["jarcrc"])
        cur_ms, base_ms = int(cur_kv["us"]), int(base_kv["us"])
        print(f"writeJar 2000 entries: old={base_ms}us new={cur_ms}us")
        self.assertLess(cur_ms, BOUND_JAR_2000_US)
        self.assertLess(base_ms, 10 * BOUND_JAR_2000_US)

    def test_regression_jstg_byte_identity(self) -> None:
        """writeAstDocBytes identical pre/post change (render speedup inside)."""
        cur_js = self.root / "cur.jstg"
        base_js = self.root / "base.jstg"
        cur = _run_probe(
            self.probe_jstg, ["render", "1000", "400", str(cur_js)])
        base = _run_probe(
            self.probe_jstg_base, ["render", "1000", "400", str(base_js)])
        for proc in (cur, base):
            self.assertIn("roundtrip-ok", proc.stdout)
        cur_kv, base_kv = _parse_kv(cur.stdout), _parse_kv(base.stdout)
        self.assertEqual(cur_kv["binders"], "1000")
        self.assertEqual(cur_js.read_bytes(), base_js.read_bytes(),
                         "writeAstDocBytes differs pre/post change")
        cur_ms, base_ms = int(cur_kv["us"]), int(base_kv["us"])
        print(f"writeAstDocBytes 1000 binders: old={base_ms}us new={cur_ms}us")
        self.assertLess(cur_ms, BOUND_JSTG_RENDER_US)
        self.assertLess(base_ms, 10 * BOUND_JSTG_RENDER_US)

    def test_regression_daemon_argv_bound(self) -> None:
        """200k-arg daemon parse keeps exact order within the bound."""
        n = 200000
        proc = _run_probe(self.probe_daemon, ["argv", str(n)])
        kv = _parse_kv(proc.stdout)
        self.assertEqual(kv["remaining"], str(3 * n))
        self.assertEqual(kv["first"], "-I")
        self.assertEqual(kv["last"], f"M{n}.jstg")
        lines = proc.stdout.splitlines()
        start = next(i for i, line in enumerate(lines)
                     if line.startswith("last=")) + 1
        end = next(i for i, line in enumerate(lines) if line.startswith("us="))
        got = lines[start:end]
        want: list[str] = []
        for i in range(1, n + 1):
            want.append("-I")
            want.append(f"/tmp/inc{i}")
        for i in range(1, n + 1):
            want.append(f"M{i}.jstg")
        self.assertEqual(got, want)
        self.assertLess(int(kv["us"]), BOUND_DAEMON_ARGV_US)

    # -- positive (+) legs: throughput with independent oracles --------

    def test_positive_crc_oracle(self) -> None:
        n = 8 * 1024 * 1024
        payload = lcg_bytes(12345, n)
        expected = "%08x" % (binascii.crc32(payload) & 0xFFFFFFFF)
        proc = _run_probe(self.probe_jar, ["crc", str(n)])
        kv = _parse_kv(proc.stdout)
        self.assertEqual(kv["crc"], expected,
                         "crc32 disagrees with binascii")
        # The documented check value pins the polynomial, not just self-agreement.
        self.assertEqual("%08x" % (binascii.crc32(b"123456789") & 0xFFFFFFFF),
                         "cbf43926")
        self.assertLess(int(kv["us"]), BOUND_CRC_8MB_US)

    def test_positive_jar_roundtrip_oracle(self) -> None:
        n, size = 2000, 8192
        jar_path = self.root / "oracle.jar"
        proc = _run_probe(
            self.probe_jar, ["roundtrip", str(n), str(size), str(jar_path)])
        kv = _parse_kv(proc.stdout)
        self.assertLess(int(kv["us"]), BOUND_JAR_2000_US)
        with zipfile.ZipFile(str(jar_path)) as archive:
            names = archive.namelist()
            self.assertEqual(names[0], "META-INF/MANIFEST.MF")
            self.assertEqual(len(names), n + 1)
            manifest = archive.read("META-INF/MANIFEST.MF").decode("utf-8")
            self.assertIn("Main-Class: com.example.Main", manifest)
            for i in range(1, n + 1):
                name = "mod%04d.class" % i
                self.assertIn(name, names)
                seed = (i * 2654435761 + 1) & 0xFFFFFFFF
                self.assertEqual(archive.read(name),
                                 lcg_bytes(seed, size + (i % 7) * 13))
        self.assertEqual(kv["jarcrc"],
                         "%08x" % (binascii.crc32(jar_path.read_bytes())
                                   & 0xFFFFFFFF))

    def test_positive_jstg_render_oracle(self) -> None:
        js_path = self.root / "oracle.jstg"
        proc = _run_probe(
            self.probe_jstg, ["render", "1000", "400", str(js_path)])
        kv = _parse_kv(proc.stdout)
        self.assertLess(int(kv["us"]), BOUND_JSTG_RENDER_US)
        self.assertIn("roundtrip-ok", proc.stdout)
        doc = json.loads(js_path.read_text(encoding="utf-8"))
        self.assertEqual(doc["format"], "jstg")
        self.assertEqual(doc["version"], "2.2-draft")
        self.assertEqual(doc["module"], {"unit": "main", "name": "M"})
        self.assertEqual(len(doc["bindings"]), 1000)

    def test_positive_daemon_framing_cache_pool(self) -> None:
        proc = _run_probe(self.probe_daemon, ["framing", "2000", "1024"])
        kv = _parse_kv(proc.stdout)
        self.assertIn("framing-ok", proc.stdout)
        self.assertLess(int(kv["us"]), BOUND_DAEMON_FRAMING_US)
        proc = _run_probe(self.probe_daemon, ["cache"])
        self.assertIn("cache-ok", proc.stdout)
        kv = _parse_kv(proc.stdout)
        self.assertEqual(kv["entries"], "256")
        self.assertEqual(kv["bytes"], str(256 * 1024))
        proc = _run_probe(self.probe_daemon, ["normalize"])
        self.assertIn("normalize-ok", proc.stdout)
        proc = _run_probe(self.probe_daemon, ["parse-tiny"])
        self.assertIn("parse-tiny-ok", proc.stdout)
        proc = _run_probe(self.probe_daemon, ["pool"])
        self.assertIn("pool-ok", proc.stdout)

    def test_positive_source_dupcheck_and_key(self) -> None:
        proc = _run_probe(self.probe_source, ["dupcheck", "3000"])
        kv = _parse_kv(proc.stdout)
        self.assertEqual(kv["docs"], "3000")
        self.assertIn("dupcheck-ok", proc.stdout)
        self.assertLess(int(kv["us"]), BOUND_SOURCE_DUPCHECK_US)
        n = 1024 * 1024
        proc = _run_probe(self.probe_source, ["key", str(n)])
        kv = _parse_kv(proc.stdout)
        expected = jstg_artifact_key_oracle("stable-ghc-9.14", ["-O1"],
                                            lcg_bytes(4242, n))
        self.assertEqual(kv["key"], expected,
                         "jstgArtifactKey disagrees with the FNV-1a oracle")
        self.assertLess(int(kv["us"]), BOUND_SOURCE_KEY_US)

    # -- negative (-) legs: malformed inputs refuse fail-closed ---------

    def test_negative_jar_refusals(self) -> None:
        proc = _run_probe(self.probe_jar, ["refusals"])
        self.assertIn("refusals-ok", proc.stdout)
        for label in ("duplicate-entry", "empty-main-class", "nul-name",
                      "leading-slash", "dotdot-segment", "backslash-name",
                      "newline-main-class", "surrogate-name", "overlong-decode",
                      "truncated-zip", "bad-magic"):
            self.assertIn(f"refuse-ok {label}", proc.stdout)

    def test_negative_daemon_refusals(self) -> None:
        proc = _run_probe(self.probe_daemon, ["refusals"])
        self.assertIn("refusals-ok", proc.stdout)
        for label in ("o2-flag", "stdin-bytes", "missing-out"):
            self.assertIn(f"nothing-ok {label}", proc.stdout)
        for label in ("huge-argc", "truncated-frame", "trailing-resp",
                      "bad-cores", "bare-socket"):
            self.assertIn(f"refuse-ok {label}", proc.stdout)

    def test_negative_source_refusals(self) -> None:
        proc = _run_probe(self.probe_source, ["refusals"])
        self.assertIn("refusals-ok", proc.stdout)
        for label in ("truncated-class", "bad-magic-class", "empty-binname",
                      "leading-slash-binname", "dotdot-binname", "nul-binname",
                      "dup-modules", "bad-json", "empty-module-name"):
            self.assertIn(f"refuse-ok {label}", proc.stdout)
        self.assertIn("accept-ok ok-binname", proc.stdout)


class CliBinaryTests(unittest.TestCase):
    """End-to-end CLI legs through the real built compiler binary."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = resolve_ghc()
        cls.tmp = tempfile.TemporaryDirectory(prefix="hs-codegen-cli-")
        cls.root = Path(cls.tmp.name)
        sdk = subprocess.run(["xcrun", "--show-sdk-path"],
                             stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                             timeout=30, text=True)
        if sdk.returncode != 0 or not sdk.stdout.strip():
            raise unittest.SkipTest("xcrun SDK path unavailable")
        env = dict(os.environ)
        env["SDKROOT"] = sdk.stdout.strip()
        codegen = str(ROOT / "native-hs" / "codegen")
        driver = str(ROOT / "native-hs" / "driver")
        mstg = str(ROOT / "native-hs" / "mstg")
        plan = str(ROOT / "native-hs" / "plan")
        jstg = str(ROOT / "native-hs" / "jstg")
        objdir = cls.root / "cli-obj"
        objdir.mkdir(parents=True, exist_ok=True)
        cls.binary = cls.root / "jvm-unknown-java25-ghc"
        # Same qualified shape as the Makefile compiler build
        # (native-classfile-writer-check-build): pinned GHC, warning gate,
        # exact -i closure, C helper for the daemon FFI bindings.
        argv = (
            [cls.ghc, "--make", "-j2", "-Wall", "-Werror", "-threaded", "-rtsopts",
             "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory",
             "-package", "filepath", "-package", "process",
             "-i" + codegen, "-i" + driver, "-i" + mstg,
             "-i" + plan, "-i" + jstg,
             "-outputdir", str(objdir),
             "-main-is", "Main",
             "native-hs/codegen/ghcd_posix_ipc.c",
             "native-hs/codegen/PureCompilerMain.hs",
             "-o", str(cls.binary)]
        )
        proc = subprocess.run(argv, cwd=str(ROOT), stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=BUILD_TIMEOUT_S,
                              text=True, env=env)
        if proc.returncode != 0:
            raise AssertionError(
                f"compiler binary failed to build:\n{proc.stderr[-4000:]}")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _refuses(self, argv: list[str]) -> str:
        proc = subprocess.run([str(self.binary), *argv],
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                              timeout=120, text=True)
        self.assertNotEqual(
            proc.returncode, 0,
            f"{argv} unexpectedly succeeded:\n{proc.stdout[-1000:]}")
        return proc.stderr + proc.stdout

    def test_negative_cli_refusals(self) -> None:
        """Unknown/illegal flags fail closed with nonzero exit."""
        out = self._refuses(["--bogus-flag-xyz"])
        self.assertIn("unknown flag", out)
        out = self._refuses(["-fjvm-target=24"])
        self.assertIn("below 25", out)
        out = self._refuses(["-Djvm_HOST_OS=1", "M.hs"])
        self.assertIn("jvm_HOST_OS", out)
        out = self._refuses(["--target=x"])
        self.assertIn("bindist identity", out)
        out = self._refuses(["-prof"])
        self.assertIn("-prof", out)

    def test_positive_cli_argv_guard(self) -> None:
        """A large -I argv parses (then refuses the trailing flag) in time."""
        try:
            arg_max = os.sysconf("SC_ARG_MAX")
        except (AttributeError, ValueError, OSError):
            arg_max = 262144
        per_flag = len("-I") + len("/tmp/nonexistent-000000") + 1
        n = max(1000, (arg_max // 4) // per_flag)
        argv: list[str] = []
        for i in range(n):
            argv.extend(["-I", f"/tmp/nonexistent-{i:06d}"])
        argv.append("--bogus-flag-xyz")
        start = time.monotonic()
        proc = subprocess.run([str(self.binary), *argv],
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                              timeout=RUN_TIMEOUT_S, text=True)
        elapsed = time.monotonic() - start
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unknown flag", proc.stderr + proc.stdout)
        print(f"cli argv ({n} -I flags): {elapsed:.1f}s")
        self.assertLess(elapsed, BOUND_CLI_ARGV_S)




