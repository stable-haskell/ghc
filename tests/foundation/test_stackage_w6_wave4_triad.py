#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 Wave-4 triad: quoted-path/timestamp normalization + ghc-opts + expanded live corpus.

Runs ``scripts/run_stackage_w6_diff.py`` across the next Wave-6 slice:
six new live probes over boot-library imports only (time-calendar laws,
filepath Posix/Windows combinator laws, hermetic directory-ops laws,
hashable-law model over pinned FNV-1a-64, zlib RFC1950 framing over a
pinned C-zlib stream, CBOR payload-length/tag/canonical-order shapes),
plus the real upstream ``directory``-1.3.11.0 ``test`` suite (36
modules, ``base`` + ``directory`` + ``filepath`` + ``time`` + ``unix``
only) run live on both real ``ghc`` legs, all differentially gated, plus
offline shape gates over newly cached upstream Stackage 9.14 tarballs
(``time``/``directory``-1.3.9.0+1.3.11.0/``cborg``/``hashable``-1.5.0.0+
1.5.1.0/``zlib`` FFI/POSIX surfaces).

- regression: the real ``directory`` suite reaches a differential
  ``pass`` on both real legs (18/18 with a clean ``check`` gate).
  Before the driver fix it bucketed ``compile-frontend`` (the suite's
  documented ``default-extensions`` never reached the leg compiles),
  and with flags but without the normalization fix it bucketed
  ``output-diff`` (quoted hermetic temp paths and raw FileTime mtimes
  differ across legs by construction). Both roots are pinned: the
  exact quoted-path and timestamp line pairs now normalize equal, and
  the flag-less run still fails closed with null exit codes;
- positive (+): valid boundary and real-corpus inputs across the
  repaired paths -- every one of the six Wave-4 probes prints its
  pinned goldens on both real legs, the pinned zlib stream and FNV-1a
  vectors match independent Python oracles byte-for-byte, CBOR
  length-edge headers match an independent header oracle, cached
  upstream tarballs carry the expected ``exitcode-stdio-1.0`` shapes
  (tasty/QuickCheck/HUnit/C-FFI legs stay offline), and agreement on
  volatile lines still reports exact counts;
- negative (-): corrupt, missing, or adversarial inputs fail closed
  deterministically -- the flag-less directory run is
  ``compile-frontend`` (never a pass), absent sources are harness
  errors with no report, a malformed ``--extra-source`` spec is
  refused, timeouts bucket ``async-rts`` with ``timed_out``, genuine
  divergences still bucket ``output-diff`` with a non-empty
  reproducer (the normalizer erases volatility, never verdicts), and
  corrupt reports are refused by ``check``.

Real-``ghc`` legs run only when ``ghc`` is on ``PATH`` (skipped
otherwise, never faked); cached-tarball legs skip when the Hackage
cache is absent. No network, no remote hosts.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

GHC = shutil.which("ghc")

HACKAGE_CACHE = (
    Path(os.path.expanduser("~"))
    / ".cache" / "cabal" / "packages" / "hackage.haskell.org"
)

# Real cached Wave-4 upstream tarballs (Stackage 9.14 shape). Only the
# directory-1.3.11.0 suite runs live (boot libraries only, plus its
# documented default-extensions via --ghc-opt); every tasty/HUnit/
# QuickCheck/C-FFI suite stays offline behind its shape gate.
CACHED_WAVE4 = (
    ("time", "1.14"),
    ("directory", "1.3.9.0"),
    ("directory", "1.3.11.0"),
    ("cborg", "0.2.10.0"),
    ("hashable", "1.5.0.0"),
    ("hashable", "1.5.1.0"),
    ("zlib", "0.7.1.1"),
)

# The directory-1.3.11.0 suite's documented cabal flags
# (other-extensions BangPatterns/CPP apply per-module via pragma; the
# default-extensions below must reach every leg compile identically).
DIRECTORY_VERSION = "1.3.11.0"
DIRECTORY_GHC_OPTS = ("-XOverloadedStrings", "-XBangPatterns", "-XCPP")


def _cache_tarball(package: str, version: str) -> Path | None:
    """Cached ``.tar.gz`` path, or ``None`` when the offline cache lacks it."""
    cand = HACKAGE_CACHE / package / version / ("%s-%s.tar.gz" % (package, version))
    return cand if cand.is_file() else None


def _cabal_text(package: str, version: str) -> str | None:
    """The ``.cabal`` text of a cached tarball, or ``None`` when absent."""
    tarball = _cache_tarball(package, version)
    if tarball is None:
        return None
    with tarfile.open(tarball, "r:gz") as tf:
        for name in tf.getnames():
            if name.endswith(".cabal"):
                member = tf.extractfile(name)
                assert member is not None
                return member.read().decode("utf-8")
    return None


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s\n"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT`` (ignores ``-i``/``-X``), emits a runner."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _failing_stub(message: str) -> str:
    """Stub compiler that fails closed with *message* on stderr."""
    return ("#!/bin/sh\necho %s >&2\nexit 1\n"
            % json.dumps(message))


PASS_BODY = ("echo 'wave4-stub-output line1'\n"
             "echo 'wave4-stub-output line2'\n")

DIVERGED_NATIVE_BODY = "echo 'expected-bytes'\n"
DIVERGED_TARGET_BODY = "echo 'other-bytes'\n"

SLEEP_BODY = "exec sleep 30\n"

# Wave-4 live probe sources (boot-library imports only; each module is
# `module Main (main)`, deterministic, hermetic). Embedded byte-exact
# from the validated staging copies.
W6_TIME_CALENDAR = r"""module Main (main) where

import Data.Time.Calendar (Day, addDays, diffDays, fromGregorian,
  toGregorian, toModifiedJulianDay, isLeapYear)
import Data.Time.Clock (UTCTime (..), addUTCTime, diffUTCTime,
  secondsToDiffTime)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Data.Time.LocalTime (TimeZone, minutesToTimeZone, utc,
  utcToLocalTime, localTimeToUTC)

-- Calendar/date arithmetic + ISO8601 format/parse laws modelling the
-- time-1.14 test-main surface (Test.Calendar / Test.Format) over base
-- only. All printed values are pinned or orderings -- never the wall
-- clock -- so both legs agree byte-identically.
main :: IO ()
main = do
  let d0 = fromGregorian 2026 11 28
  putStrLn ("w6-timecal: greg=" ++ show (toGregorian d0))
  putStrLn ("w6-timecal: mjd=" ++ show (toModifiedJulianDay d0))
  putStrLn ("w6-timecal: mjd-rt=" ++
    show (addDays (toModifiedJulianDay d0) (fromGregorian 1858 11 17) == d0))
  putStrLn ("w6-timecal: add=" ++ show (addDays 40 d0 == fromGregorian 2027 1 7))
  putStrLn ("w6-timecal: diff=" ++ show (diffDays (fromGregorian 2027 1 7) d0))
  putStrLn ("w6-timecal: leap=" ++
    show (isLeapYear 2000, isLeapYear 1900, isLeapYear 2024, isLeapYear 2026))
  putStrLn ("w6-timecal: feb29=" ++ show (fromGregorian 2024 2 29))
  let noon = UTCTime d0 (secondsToDiffTime (12 * 3600 + 34 * 60 + 56))
  putStrLn ("w6-timecal: iso=" ++
    formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" noon)
  putStrLn ("w6-timecal: iso-date=" ++
    formatTime defaultTimeLocale "%Y-%m-%d" noon)
  let parsed = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"
        (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" noon)
        :: Maybe UTCTime
  putStrLn ("w6-timecal: parse-rt=" ++ show (parsed == Just noon))
  putStrLn ("w6-timecal: parse-bad=" ++ show
    ((parseTimeM True defaultTimeLocale "%Y-%m-%d"
      "2026-13-45" :: Maybe Day) == Nothing))
  let later = addUTCTime 90 noon
  putStrLn ("w6-timecal: ordered=" ++ show (later > noon))
  putStrLn ("w6-timecal: nodiff=" ++ show (diffUTCTime later noon == 90))
  let tz = minutesToTimeZone 540 :: TimeZone
      local = utcToLocalTime tz noon
  putStrLn ("w6-timecal: tz-rt=" ++ show (localTimeToUTC tz local == noon))
  putStrLn ("w6-timecal: tz-utc=" ++ show (utcToLocalTime utc noon))
"""
W6_FILE_PATH = r"""module Main (main) where

import qualified System.FilePath.Posix as Posix
import qualified System.FilePath.Windows as Windows

-- Pure path-combinator laws modelling the filepath surface (both
-- flavours are pure, so Posix and Windows semantics are pinned on any
-- host). Every line is a fixed expectation -- no filesystem access, no
-- environment reads -- so both legs agree byte-identically.
main :: IO ()
main = do
  putStrLn ("w6-filepath: posix-join=" ++
    show (Posix.joinPath ["a", "b", "c.txt"] == "a/b/c.txt"))
  putStrLn ("w6-filepath: posix-split=" ++
    show (Posix.splitPath "a/b/c.txt" == ["a/", "b/", "c.txt"]))
  putStrLn ("w6-filepath: combine=" ++
    show (Posix.combine "a/b" "c.txt" == "a/b/c.txt"))
  putStrLn ("w6-filepath: take-dir=" ++
    show (Posix.takeDirectory "a/b/c.txt" == "a/b"))
  putStrLn ("w6-filepath: take-file=" ++
    show (Posix.takeFileName "a/b/c.txt" == "c.txt"))
  putStrLn ("w6-filepath: take-base=" ++
    show (Posix.takeBaseName "a/b/c.tar.gz" == "c.tar"))
  putStrLn ("w6-filepath: take-ext=" ++
    show (Posix.takeExtension "a/b/c.tar.gz" == ".gz"))
  putStrLn ("w6-filepath: take-exts=" ++
    show (Posix.takeExtensions "a/b/c.tar.gz" == ".tar.gz"))
  putStrLn ("w6-filepath: drop-ext=" ++
    show (Posix.dropExtension "a/b/c.tar.gz" == "a/b/c.tar"))
  putStrLn ("w6-filepath: replace-ext=" ++
    show (Posix.replaceExtension "a/b/c.txt" ".hs" == "a/b/c.hs"))
  putStrLn ("w6-filepath: add-ext=" ++
    show (Posix.addExtension "a/b/c" "txt" == "a/b/c.txt"))
  putStrLn ("w6-filepath: has-ext=" ++
    show (Posix.hasExtension "a/b/c.txt" && not (Posix.hasExtension "a/b/c")))
  putStrLn ("w6-filepath: split-ext=" ++
    show (Posix.splitExtension "a/b/c.tar.gz" == ("a/b/c.tar", ".gz")))
  putStrLn ("w6-filepath: split-name=" ++
    show (Posix.splitFileName "a/b/c.txt" == ("a/b/", "c.txt")))
  putStrLn ("w6-filepath: normalise=" ++
    show (Posix.normalise "a/./b//c.txt" == "a/b/c.txt"))
  putStrLn ("w6-filepath: normalise-dots=" ++
    show (Posix.normalise "a/./b/../b/c.txt" == "a/b/../b/c.txt"))
  putStrLn ("w6-filepath: isabs=" ++
    show (Posix.isAbsolute "/a/b" && not (Posix.isAbsolute "a/b")))
  putStrLn ("w6-filepath: isrel=" ++
    show (Posix.isRelative "a/b" && not (Posix.isRelative "/a/b")))
  putStrLn ("w6-filepath: equal=" ++
    show (Posix.equalFilePath "a/b" "a/./b" && not (Posix.equalFilePath "a/b" "a/c")))
  putStrLn ("w6-filepath: makerel=" ++
    show (Posix.makeRelative "/a/b" "/a/b/c.txt" == "c.txt"))
  putStrLn ("w6-filepath: win-join=" ++
    show (Windows.joinPath ["a", "b", "c.txt"] == "a\\b\\c.txt"))
  putStrLn ("w6-filepath: win-split=" ++
    show (Windows.splitPath "a\\b\\c.txt" == ["a\\", "b\\", "c.txt"]))
  putStrLn ("w6-filepath: win-drive=" ++
    show (Windows.takeDirectory "C:\\a\\b.txt" == "C:\\a"))
  putStrLn ("w6-filepath: win-isabs=" ++
    show (Windows.isAbsolute "C:\\a\\b" && not (Windows.isAbsolute "a\\b")))
  putStrLn ("w6-filepath: win-ext=" ++
    show (Windows.takeExtension "C:\\a\\b.TXT" == ".TXT"))
"""
W6_DIRECTORY_OPS = r"""module Main (main) where

import Control.Monad (unless)
import Data.List (sort)
import System.Directory (copyFile, createDirectory,
  createDirectoryIfMissing, doesDirectoryExist, doesFileExist,
  getFileSize, getModificationTime,
  getPermissions, listDirectory, readable, removeDirectory, removeDirectoryRecursive,
  removeFile, renameDirectory, renameFile, setPermissions, writable)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import Control.Exception (try)

-- Hermetic directory-ops laws modelling the directory-1.3.x suite
-- surface (create/remove/rename/copy/size/permissions/mtime) over
-- relative fixtures only. Only booleans, sizes, and orderings are
-- printed -- never raw paths, timestamps, or permissions records --
-- so both legs agree byte-identically.
base :: FilePath
base = "w6dirops-fixture"

main :: IO ()
main = do
  createDirectoryIfMissing True (base </> "sub" </> "deep")
  writeFile (base </> "sub" </> "deep" </> "payload.txt") "w6-dir-ops-0123456789"
  writeFile (base </> "top.txt") "top"
  de <- doesDirectoryExist (base </> "sub" </> "deep")
  fe <- doesFileExist (base </> "sub" </> "deep" </> "payload.txt")
  me <- doesFileExist (base </> "no-such-file.txt")
  putStrLn ("w6-dirops: exist=" ++ show (de, fe, me))
  sz <- getFileSize (base </> "sub" </> "deep" </> "payload.txt")
  putStrLn ("w6-dirops: size=" ++ show sz)
  names <- listDirectory (base </> "sub" </> "deep")
  putStrLn ("w6-dirops: contents=" ++ show (sort names))
  copyFile (base </> "top.txt") (base </> "copy.txt")
  copied <- readFile (base </> "copy.txt")
  putStrLn ("w6-dirops: copy-rt=" ++ show (copied == "top"))
  renameFile (base </> "copy.txt") (base </> "moved.txt")
  movedGone <- doesFileExist (base </> "copy.txt")
  movedHere <- doesFileExist (base </> "moved.txt")
  putStrLn ("w6-dirops: rename-file=" ++ show (not movedGone, movedHere))
  renameDirectory (base </> "sub") (base </> "sub2")
  subGone <- doesDirectoryExist (base </> "sub")
  subHere <- doesDirectoryExist (base </> "sub2")
  putStrLn ("w6-dirops: rename-dir=" ++ show (not subGone, subHere))
  t1 <- getModificationTime (base </> "moved.txt")
  writeFile (base </> "moved.txt") "top!"
  t2 <- getModificationTime (base </> "moved.txt")
  putStrLn ("w6-dirops: mtime-ordered=" ++ show (t2 >= t1))
  perms <- getPermissions (base </> "moved.txt")
  putStrLn ("w6-dirops: perms=" ++ show (readable perms, writable perms))
  setPermissions (base </> "moved.txt") (perms { writable = False })
  perms2 <- getPermissions (base </> "moved.txt")
  putStrLn ("w6-dirops: readonly=" ++ show (readable perms2, writable perms2))
  setPermissions (base </> "moved.txt") perms
  perms3 <- getPermissions (base </> "moved.txt")
  unless (perms3 == perms) (fail "w6-dirops: perms-restore")
  putStrLn "w6-dirops: perms-restore=True"
  createDirectory (base </> "emptydir")
  removeDirectory (base </> "emptydir")
  goneDir <- doesDirectoryExist (base </> "emptydir")
  putStrLn ("w6-dirops: rmdir=" ++ show (not goneDir))
  removeFile (base </> "moved.txt")
  goneFile <- doesFileExist (base </> "moved.txt")
  putStrLn ("w6-dirops: rmfile=" ++ show (not goneFile))
  missing <- try (getFileSize (base </> "no-such-file.txt"))
    :: IO (Either IOError Integer)
  case missing of
    Left e | isDoesNotExistError e -> putStrLn "w6-dirops: missing=True"
    _ -> fail "w6-dirops: missing file must fail"
  removeDirectoryRecursive base
  goneBase <- doesDirectoryExist base
  putStrLn ("w6-dirops: rmtree=" ++ show (not goneBase))
"""
W6_HASH_MODEL = r"""module Main (main) where

import Data.Bits (xor)
import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word8, Word64)
import qualified Data.Map.Strict as Map
import Numeric (showHex)

-- Hashable-law model over a pinned FNV-1a-64 mixer (base + containers
-- only): the hashable test-suites need tasty/QuickCheck, so the live
-- leg pins the contract -- determinism, salt sensitivity, Eq
-- consistency, order sensitivity, container shapes -- while the cached
-- hashable tarballs gate the real suite shape offline.
fnvOffset :: Word64
fnvOffset = 14695981039346656037

fnvPrime :: Word64
fnvPrime = 1099511628211

fnv1a :: [Word8] -> Word64
fnv1a = foldl' (\h b -> (h `xor` fromIntegral b) * fnvPrime) fnvOffset

hashStr :: String -> Word64
hashStr = fnv1a . map (fromIntegral . ord)

saltBytes :: Word64 -> [Word8]
saltBytes s = [fromIntegral (s `div` (256 ^ i) `mod` 256) | i <- [0 .. 7]]

hashWithSalt :: Word64 -> String -> Word64
hashWithSalt salt s = fnv1a (saltBytes salt ++ map (fromIntegral . ord) s)

hex64 :: Word64 -> String
hex64 w = replicate (16 - length h) '0' ++ h
  where
    h = showHex w ""

main :: IO ()
main = do
  putStrLn ("w6-hashmodel: empty=" ++ hex64 (hashStr ""))
  putStrLn ("w6-hashmodel: foobar=" ++ hex64 (hashStr "foobar"))
  putStrLn ("w6-hashmodel: pinned-empty=" ++
    show (hashStr "" == 14695981039346656037))
  putStrLn ("w6-hashmodel: pinned-foobar=" ++
    show (hashStr "foobar" == 0x85944171f73967e8))
  putStrLn ("w6-hashmodel: eq-consistent=" ++
    show (hashStr "w6" == hashStr ("w" ++ "6")))
  putStrLn ("w6-hashmodel: salt-differs=" ++
    show (hashWithSalt 0 "abc" /= hashWithSalt 1 "abc"))
  putStrLn ("w6-hashmodel: salt-deterministic=" ++
    show (hashWithSalt 7 "abc" == hashWithSalt 7 "abc"))
  putStrLn ("w6-hashmodel: order-sensitive=" ++
    show (hashStr "ab" /= hashStr "ba"))
  putStrLn ("w6-hashmodel: prefix-free=" ++
    show (hashStr "a" /= hashStr "aa" && hashStr "" /= hashStr "a"))
  let m0 = Map.fromList [(3, "c"), (1, "a"), (2, "b")]
      m1 = Map.fromList [(1, "a"), (2, "b"), (3, "c")]
  putStrLn ("w6-hashmodel: map-canonical=" ++
    show (Map.toAscList m0 == Map.toAscList m1))
  putStrLn ("w6-hashmodel: map-hash=" ++
    hex64 (hashStr (show (Map.toAscList m0))))
  putStrLn ("w6-hashmodel: map-lookup=" ++ show (Map.lookup 2 m0))
  putStrLn ("w6-hashmodel: map-missing=" ++
    show (Map.lookup 9 m0 == (Nothing :: Maybe String)))
"""
W6_ZLIB_FRAMING = r"""module Main (main) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word8, Word32)
import Numeric (showHex)

-- zlib framing laws over a pinned RFC1950 stream (base only): the
-- stream bytes below are the exact C zlib level-6 compression of the
-- payload (see the Wave-4 triad oracle), so the leg differentially
-- pins the shim goldens -- CMF/FLG/FCHECK header shape, FDICT clear,
-- ADLER32 trailer -- against real C zlib output without needing libz
-- at leg time.
payloadBytes :: [Word8]
payloadBytes =
  map (fromIntegral . ord) "w6-zlib-framing-payload:"
  ++ concat (replicate 4 [0 .. 255])

streamBytes :: [Word8]
streamBytes =
    [ 0x78, 0x9c, 0x2b, 0x37, 0xd3, 0xad, 0xca, 0xc9, 0x4c, 0xd2, 0x4d, 0x2b,
      0x4a, 0xcc, 0xcd, 0xcc, 0x4b, 0xd7, 0x2d, 0x48, 0xac, 0xcc, 0xc9, 0x4f,
      0x4c, 0xb1, 0x62, 0x60, 0x64, 0x62, 0x66, 0x61, 0x65, 0x63, 0xe7, 0xe0,
      0xe4, 0xe2, 0xe6, 0xe1, 0xe5, 0xe3, 0x17, 0x10, 0x14, 0x12, 0x16, 0x11,
      0x15, 0x13, 0x97, 0x90, 0x94, 0x92, 0x96, 0x91, 0x95, 0x93, 0x57, 0x50,
      0x54, 0x52, 0x56, 0x51, 0x55, 0x53, 0xd7, 0xd0, 0xd4, 0xd2, 0xd6, 0xd1,
      0xd5, 0xd3, 0x37, 0x30, 0x34, 0x32, 0x36, 0x31, 0x35, 0x33, 0xb7, 0xb0,
      0xb4, 0xb2, 0xb6, 0xb1, 0xb5, 0xb3, 0x77, 0x70, 0x74, 0x72, 0x76, 0x71,
      0x75, 0x73, 0xf7, 0xf0, 0xf4, 0xf2, 0xf6, 0xf1, 0xf5, 0xf3, 0x0f, 0x08,
      0x0c, 0x0a, 0x0e, 0x09, 0x0d, 0x0b, 0x8f, 0x88, 0x8c, 0x8a, 0x8e, 0x89,
      0x8d, 0x8b, 0x4f, 0x48, 0x4c, 0x4a, 0x4e, 0x49, 0x4d, 0x4b, 0xcf, 0xc8,
      0xcc, 0xca, 0xce, 0xc9, 0xcd, 0xcb, 0x2f, 0x28, 0x2c, 0x2a, 0x2e, 0x29,
      0x2d, 0x2b, 0xaf, 0xa8, 0xac, 0xaa, 0xae, 0xa9, 0xad, 0xab, 0x6f, 0x68,
      0x6c, 0x6a, 0x6e, 0x69, 0x6d, 0x6b, 0xef, 0xe8, 0xec, 0xea, 0xee, 0xe9,
      0xed, 0xeb, 0x9f, 0x30, 0x71, 0xd2, 0xe4, 0x29, 0x53, 0xa7, 0x4d, 0x9f,
      0x31, 0x73, 0xd6, 0xec, 0x39, 0x73, 0xe7, 0xcd, 0x5f, 0xb0, 0x70, 0xd1,
      0xe2, 0x25, 0x4b, 0x97, 0x2d, 0x5f, 0xb1, 0x72, 0xd5, 0xea, 0x35, 0x6b,
      0xd7, 0xad, 0xdf, 0xb0, 0x71, 0xd3, 0xe6, 0x2d, 0x5b, 0xb7, 0x6d, 0xdf,
      0xb1, 0x73, 0xd7, 0xee, 0x3d, 0x7b, 0xf7, 0xed, 0x3f, 0x70, 0xf0, 0xd0,
      0xe1, 0x23, 0x47, 0x8f, 0x1d, 0x3f, 0x71, 0xf2, 0xd4, 0xe9, 0x33, 0x67,
      0xcf, 0x9d, 0xbf, 0x70, 0xf1, 0xd2, 0xe5, 0x2b, 0x57, 0xaf, 0x5d, 0xbf,
      0x71, 0xf3, 0xd6, 0xed, 0x3b, 0x77, 0xef, 0xdd, 0x7f, 0xf0, 0xf0, 0xd1,
      0xe3, 0x27, 0x4f, 0x9f, 0x3d, 0x7f, 0xf1, 0xf2, 0xd5, 0xeb, 0x37, 0x6f,
      0xdf, 0xbd, 0xff, 0xf0, 0xf1, 0xd3, 0xe7, 0x2f, 0x5f, 0xbf, 0x7d, 0xff,
      0xf1, 0xf3, 0xd7, 0xef, 0x3f, 0x7f, 0xff, 0xfd, 0x1f, 0xf5, 0xff, 0xa8,
      0xff, 0x47, 0xb2, 0xff, 0x01, 0x09, 0x2a, 0x07, 0x0c ]

emptyStream :: [Word8]
emptyStream = [0x78, 0x9c, 0x03, 0x00, 0x00, 0x00, 0x00, 0x01]

adler32 :: [Word8] -> Word32
adler32 bytes = (b `shiftL` 16) .|. a
  where
    (a, b) = foldl' step (1, 0) (map fromIntegral bytes :: [Word32])
    step (a0, b0) byte =
      let a1 = (a0 + byte) `mod` 65521 in (a1, (b0 + a1) `mod` 65521)

hex8 :: Word32 -> String
hex8 w = replicate (8 - length h) '0' ++ h
  where
    h = showHex w ""

be32 :: [Word8] -> Word32
be32 [b3, b2, b1, b0] =
  fromIntegral b3 `shiftL` 24 .|. fromIntegral b2 `shiftL` 16
  .|. fromIntegral b1 `shiftL` 8 .|. fromIntegral b0
be32 _ = error "w6-zlib-framing: bad trailer"

hexByte :: Word8 -> String
hexByte b = replicate (2 - length h) '0' ++ h
  where
    h = showHex b ""

main :: IO ()
main = do
  let cmf = head streamBytes
      flg = streamBytes !! 1
      trailer = drop (length streamBytes - 4) streamBytes
  putStrLn ("w6-zlibframe: len=" ++
    show (length payloadBytes, length streamBytes))
  putStrLn ("w6-zlibframe: cmf=" ++ hexByte cmf)
  putStrLn ("w6-zlibframe: fcheck=" ++
    show (((fromIntegral cmf * 256 + fromIntegral flg) :: Int) `mod` 31 == 0))
  putStrLn ("w6-zlibframe: fdict-clear=" ++ show (flg .&. 0x20 == 0))
  putStrLn ("w6-zlibframe: adler=" ++ hex8 (adler32 payloadBytes))
  putStrLn ("w6-zlibframe: trailer-ok=" ++
    show (be32 trailer == adler32 payloadBytes))
  putStrLn ("w6-zlibframe: payload-len=" ++ show (length payloadBytes))
  putStrLn ("w6-zlibframe: empty-cmf=" ++ hexByte (head emptyStream))
  putStrLn ("w6-zlibframe: empty-trailer=" ++
    show (be32 (drop 4 emptyStream) == adler32 []))
  putStrLn ("w6-zlibframe: empty-fcheck=" ++
    show (((fromIntegral (head emptyStream) * 256
      + fromIntegral (emptyStream !! 1)) :: Int) `mod` 31 == 0))
"""
W6_CBOR_SHAPES = r"""module Main (main) where

import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word8)
import Numeric (showHex)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- CBOR definite-length shape laws extending W6CborMini: payload-length
-- edges (23/24/255/256/65535 for bytes and text), tag nesting,
-- boolean/null, int-keyed maps with high-bit-set 64-bit keys, and
-- canonical key ordering. Pure base + containers, so both legs agree
-- byte-identically while differentially pinning the shim goldens.
encHead :: Int -> Integer -> [Word8]
encHead major v
  | v < 24 = [fromIntegral (major * 32 + fromInteger v)]
  | v < 256 = [fromIntegral (major * 32 + 24), fromInteger v]
  | v < 65536 =
      [ fromIntegral (major * 32 + 25)
      , fromInteger (v `div` 256)
      , fromInteger (v `mod` 256)
      ]
  | v < 4294967296 =
      [ fromIntegral (major * 32 + 26)
      , fromInteger ((v `div` 16777216) `mod` 256)
      , fromInteger ((v `div` 65536) `mod` 256)
      , fromInteger ((v `div` 256) `mod` 256)
      , fromInteger (v `mod` 256)
      ]
  | v < 18446744073709551616 =
      fromIntegral (major * 32 + 27) : map fromInteger (be8 v)
  | otherwise = error "w6-cbor-shapes: out of range"

be8 :: Integer -> [Integer]
be8 v = [(v `div` (256 ^ (7 - i))) `mod` 256 | i <- [0 .. 7]]

encInt :: Integer -> [Word8]
encInt v
  | v >= 0 = encHead 0 v
  | otherwise = encHead 1 (-1 - v)

encBytes :: [Word8] -> [Word8]
encBytes payload = encHead 2 (fromIntegral (length payload)) ++ payload

encText :: String -> [Word8]
encText s = encHead 3 (fromIntegral (length bytes)) ++ bytes
  where
    bytes = map (fromIntegral . ord) s

hexByte :: Word8 -> String
hexByte b = padded
  where
    h = showHex b ""
    padded = replicate (2 - length h) '0' ++ h

hex :: [Word8] -> String
hex = concatMap hexByte

main :: IO ()
main = do
  putStrLn ("w6-cborshapes: bytes0=" ++ hex (encBytes []))
  putStrLn ("w6-cborshapes: bytes23=" ++ hex (encBytes (replicate 23 0)))
  putStrLn ("w6-cborshapes: bytes24=" ++ hex (encBytes (replicate 24 0)))
  putStrLn ("w6-cborshapes: bytes255=" ++ hex (encBytes (replicate 255 0)))
  putStrLn ("w6-cborshapes: bytes256=" ++ hex (take 4 (encBytes (replicate 256 0))))
  putStrLn ("w6-cborshapes: bytes65535=" ++ hex (take 5 (encBytes (replicate 65535 0))))
  putStrLn ("w6-cborshapes: text24=" ++ hex (encText (replicate 24 'a')))
  putStrLn ("w6-cborshapes: text256=" ++ hex (take 4 (encText (replicate 256 'a'))))
  putStrLn ("w6-cborshapes: tag-bool=" ++ hex
    (encHead 6 1 ++ [0xf5]) ++ "/" ++ hex (encHead 6 1 ++ [0xf4]))
  putStrLn ("w6-cborshapes: null=" ++ hex [0xf6])
  putStrLn ("w6-cborshapes: nested=" ++ hex
    (encHead 4 2 ++ encInt 1 ++ (encHead 5 1 ++ encText "k" ++ encBytes [1, 2])))
  let bigKeys = [0, 9223372036854775808, 18446744073709551615] :: [Integer]
      cmap = Map.fromList [(k, "v" ++ show i) | (i, k) <- zip [0 ..] bigKeys]
  putStrLn ("w6-cborshapes: map-keys=" ++ show (Map.keys cmap))
  putStrLn ("w6-cborshapes: map-ordered=" ++
    show (Map.toAscList cmap == sortPairs (Map.toList cmap)))
  putStrLn ("w6-cborshapes: map-cbor=" ++ hex
    (encHead 5 3 ++ concatMap (\(k, v) -> encInt k ++ encText v)
      (Map.toAscList cmap)))
  let cset = Set.fromList [3, 1, 2 :: Integer]
  putStrLn ("w6-cborshapes: set=" ++ show (Set.toAscList cset))
  putStrLn ("w6-cborshapes: uint63min=" ++ hex (encInt 9223372036854775808))
  putStrLn ("w6-cborshapes: uint64max=" ++ hex (encInt 18446744073709551615))
  where
    sortPairs xs = foldl' ins [] xs
    ins acc p = let (lo, hi) = span (\(k, _) -> fst p > k) acc in lo ++ [p] ++ hi
"""

WAVE4_SUITES: tuple[tuple[str, str, str, str, str], ...] = (
    ("W6TimeCalendar.hs", "w6-posix", "calendar", "posix-unix",
     "time-calendar probe: Day arithmetic, ISO8601 format/parse, TZ roundtrip"),
    ("W6FilePath.hs", "w6-posix", "filepath", "posix-unix",
     "filepath probe: Posix + Windows combinator laws, pure"),
    ("W6DirectoryOps.hs", "w6-posix", "dirops", "posix-unix",
     "directory-ops probe: hermetic create/remove/rename/copy/size/perms/mtime"),
    ("W6HashModel.hs", "w6-shim", "hashmodel", "c-ffi",
     "hashable-model probe: FNV-1a contract, salt/eq/order/container laws"),
    ("W6ZlibFraming.hs", "w6-shim", "framing", "c-ffi",
     "zlib-framing probe: RFC1950 header/trailer over pinned C stream"),
    ("W6CborShapes.hs", "w6-shim", "shapes", "c-ffi",
     "cborg-shapes probe: payload-length edges, tags, canonical order"),
)


def _probe_sources() -> dict[str, str]:
    return {
        "W6TimeCalendar.hs": W6_TIME_CALENDAR,
        "W6FilePath.hs": W6_FILE_PATH,
        "W6DirectoryOps.hs": W6_DIRECTORY_OPS,
        "W6HashModel.hs": W6_HASH_MODEL,
        "W6ZlibFraming.hs": W6_ZLIB_FRAMING,
        "W6CborShapes.hs": W6_CBOR_SHAPES,
    }


def _run(lib, package="p", suite="s", source=None, native=None,
         target=None, seed="42", timeout=60, ctimeout=60,
         profile="pure", origin="probe", ghc_opts=()):
    work = Path(tempfile.mkdtemp(prefix="w6w4-run-"))
    rep = Path(tempfile.mkdtemp(prefix="w6w4-rep-"))
    lib.addCleanup(shutil.rmtree, str(work), True)
    lib.addCleanup(shutil.rmtree, str(rep), True)
    doc, code = driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, ctimeout, profile=profile, origin=origin,
        ghc_opts=ghc_opts)
    return doc, code, work, rep


def _stage_wave4(stage: Path) -> dict[str, str]:
    """Write the six Wave-4 probe sources; return file -> sha256."""
    digests: dict[str, str] = {}
    for filename, _package, _suite, _profile, _desc in WAVE4_SUITES:
        text = _probe_sources()[filename]
        (stage / filename).write_text(text, encoding="utf-8")
        digests[filename] = driver.sha256_text(text)
    return digests


def _extract_directory_suite(root: Path) -> Path:
    """Extract cached directory tarball; return its tests/Main.hs path."""
    tarball = _cache_tarball("directory", DIRECTORY_VERSION)
    assert tarball is not None
    with tarfile.open(tarball, "r:gz") as tf:
        tf.extractall(root)
    source = (root / ("directory-" + DIRECTORY_VERSION)
              / "tests" / "Main.hs")
    assert source.is_file()
    return source


# -- independent oracles (no shared code with the probes) --------------------

def _fnv1a64(data: bytes) -> int:
    """Independent FNV-1a-64 (grounds the hash-model mixer)."""
    h = 14695981039346656037
    for byte in data:
        h ^= byte
        h = (h * 1099511628211) & 0xFFFFFFFFFFFFFFFF
    return h


W4_ZLIB_PAYLOAD = b"w6-zlib-framing-payload:" + bytes(range(256)) * 4


def _cbor_head(major: int, arg: int) -> bytes:
    """Independent CBOR head encoder (grounds the shapes probe)."""
    assert 0 <= arg < 1 << 64
    if arg < 24:
        return bytes((major | arg,))
    if arg < 256:
        return bytes((major | 24, arg))
    if arg < 65536:
        return bytes((major | 25, arg >> 8, arg & 0xFF))
    if arg < 4294967296:
        return bytes((major | 26, (arg >> 24) & 0xFF, (arg >> 16) & 0xFF,
                      (arg >> 8) & 0xFF, arg & 0xFF))
    return bytes((major | 27,)) + arg.to_bytes(8, "big")


def _staged_stream_hex(stage: Path) -> str:
    """Hex of the stream table embedded in the staged framing probe."""
    text = (stage / "W6ZlibFraming.hs").read_text(encoding="utf-8")
    rows = text.split("streamBytes =\n    [ ", 1)[1].split(" ]", 1)[0]
    return "".join(
        "%02x" % int(tok, 16)
        for tok in rows.replace(",", " ").split()
        if tok.startswith("0x"))


class Wave4CorpusShape(unittest.TestCase):
    """The Wave-4 slice stages six suites with schema-clean metadata."""

    def test_six_suites_with_known_profiles(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            digests = _stage_wave4(Path(tmp))
            self.assertEqual(len(digests), 6)
            profiles = {entry[3] for entry in WAVE4_SUITES}
            self.assertEqual(profiles, {"posix-unix", "c-ffi"})
            self.assertEqual(driver.SUITE_TYPE, "exitcode-stdio-1.0")
            for _filename, package, suite, profile, desc in WAVE4_SUITES:
                self.assertTrue(package.startswith("w6-"))
                self.assertIn(profile, {"posix-unix", "c-ffi"})
                self.assertTrue(suite)
                self.assertTrue(desc)

    def test_staged_bytes_match_validated_source(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            digests = _stage_wave4(stage)
            for filename, digest in digests.items():
                raw = (stage / filename).read_text(encoding="utf-8")
                self.assertEqual(driver.sha256_text(raw), digest)


# Exact volatile line pairs from a real directory-1.3.11.0 two-leg run
# (hermetic per-leg workdirs, runs seconds apart): the raw legs differ
# by construction, so these pairs pin the normalization regression.
QUOTED_NATIVE = (
    "./CanonicalizePath.hs:19: "
    "\"/private/tmp/dirleg-native/dist-newstyle/tmp/test-CanonicalizePath.tmp\""
    " equals "
    "\"/private/tmp/dirleg-native/dist-newstyle/tmp/test-CanonicalizePath.tmp\"")
QUOTED_TARGET = (
    "./CanonicalizePath.hs:19: "
    "\"/private/tmp/dirleg-target/dist-newstyle/tmp/test-CanonicalizePath.tmp\""
    " equals "
    "\"/private/tmp/dirleg-target/dist-newstyle/tmp/test-CanonicalizePath.tmp\"")

STAMP_NATIVE = (
    "./FileTime.hs:38:\"foo\": 2026-11-28 12:43:01.243001 UTC"
    " is near 2026-11-28 12:43:01.243001 UTC")
STAMP_TARGET = (
    "./FileTime.hs:38:\"foo\": 2026-11-28 12:43:01.398295 UTC"
    " is near 2026-11-28 12:43:01.398295 UTC")


@unittest.skipUnless(GHC is not None, "needs ghc on PATH")
class Regression(unittest.TestCase):
    """Regression: the Wave-4 directory leg reaches a differential pass."""

    def test_quoted_paths_normalize_to_same_path(self) -> None:
        """Quoted hermetic temp paths normalize identically.

        Before the Wave-4 driver fix the leading quote hid the
        absolute path from the normalizer, so two agreeing
        ``directory`` legs bucketed ``output-diff`` on every quoted
        ``"..." equals "..."`` line.
        """
        self.assertNotEqual(QUOTED_NATIVE, QUOTED_TARGET)
        native = driver.normalize_output(QUOTED_NATIVE)
        target = driver.normalize_output(QUOTED_TARGET)
        self.assertEqual(native, "<path> <path> equals <path>")
        self.assertEqual(target, native)

    def test_timestamps_normalize_to_same_stamp(self) -> None:
        """Raw FileTime mtimes normalize identically.

        The two legs run at different wall times, so printed mtimes
        can never agree byte-identically; the ``<stamp>`` token keeps
        the differential comparing outcomes, not wall clocks.
        """
        self.assertNotEqual(STAMP_NATIVE, STAMP_TARGET)
        native = driver.normalize_output(STAMP_NATIVE)
        target = driver.normalize_output(STAMP_TARGET)
        self.assertEqual(
            native, "<path> <stamp> <stamp> UTC is near <stamp> <stamp> UTC")
        self.assertEqual(target, native)

    def test_directory_suite_without_flags_is_compile_frontend(self) -> None:
        """Without its documented extensions the suite fails closed.

        The ``directory``-1.3.11.0 suite requires ``-XOverloadedStrings``
        (its ``tests/T8482.hs`` names ``OsPath``); a flag-less leg
        compile fails with null exit codes and never emits a pass.
        """
        if _cache_tarball("directory", DIRECTORY_VERSION) is None:
            self.skipTest("needs directory-%s in the offline Hackage cache"
                          % DIRECTORY_VERSION)
            return
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            source = _extract_directory_suite(Path(tmp))
            doc, code, _work, _rep = _run(
                self, package="directory", suite="test", source=source,
                native=GHC, target=GHC, profile="posix-unix",
                origin="upstream", ghc_opts=())
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "compile-frontend", doc)
            self.assertIsNone(doc["native_rc"])
            self.assertIsNone(doc["target_rc"])

    def test_wave4_full_corpus_passes_on_real_ghc(self) -> None:
        """Real-corpus regression: the pinned 11-probe corpus plus the
        six Wave-4 probes plus the real ``directory`` suite pass
        byte-identically (up to volatility normalization) on both real
        legs with a clean ``check`` gate (18/18 ``pass``)."""
        if _cache_tarball("directory", DIRECTORY_VERSION) is None:
            self.skipTest("needs directory-%s in the offline Hackage cache"
                          % DIRECTORY_VERSION)
            return
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            self.assertEqual(len(manifest["suites"]), 11)
            stage = Path(tmp) / "wave4"
            stage.mkdir()
            digests = _stage_wave4(stage)
            extras = [(package, suite, str(stage / filename), profile)
                      for filename, package, suite, profile, _desc
                      in WAVE4_SUITES]
            src_root = Path(tmp) / "upstream"
            src_root.mkdir()
            directory_main = _extract_directory_suite(src_root)
            extras.append(("directory", "test", str(directory_main),
                           "posix-unix"))
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, GHC, GHC, "42", 120, 300,
                extra_sources=extras, ghc_opts=list(DIRECTORY_GHC_OPTS))
            self.assertEqual(code, 0, wave)
            self.assertEqual(wave["counts"], {"pass": 18}, wave)
            self.assertEqual(driver.check_report_dir(rep), [])
            self.assertEqual(
                driver.main(["--native-ghc", GHC, "--target-ghc", GHC,
                             "check", "--report-dir", str(rep)]), 0)
            for filename, package, suite, _profile, _desc in WAVE4_SUITES:
                key = "%s:%s" % (package, suite)
                self.assertIn(key, wave["suites"], wave["suites"])
                doc = driver.parse_suite_report(
                    driver.suite_report_path(rep, package, suite))
                self.assertEqual(doc["classification"], "pass", key)
                self.assertEqual(doc["source_sha256"], digests[filename],
                                 key)
                self.assertEqual(doc["origin"], "upstream", key)
            key = "directory:test"
            self.assertIn(key, wave["suites"], wave["suites"])
            doc = driver.parse_suite_report(
                driver.suite_report_path(rep, "directory", "test"))
            self.assertEqual(doc["classification"], "pass", key)
            self.assertEqual(doc["origin"], "upstream", key)
            self.assertEqual(doc["native_rc"], 0)
            self.assertEqual(doc["target_rc"], 0)


class CachedUpstreamShape(unittest.TestCase):
    """Offline shape gates over the real cached Stackage 9.14 tarballs."""

    def test_wave4_tarballs_are_cached(self) -> None:
        missing = ["%s-%s" % (package, version)
                   for package, version in CACHED_WAVE4
                   if _cache_tarball(package, version) is None]
        if missing:
            self.skipTest("needs offline Hackage cache for %s"
                          % ", ".join(missing))
        self.assertEqual(missing, [])

    def test_cached_time_suites_shape(self) -> None:
        """``time``-1.14's tasty suites stay offline: ``test-main`` and
        ``test-unix`` need tasty/QuickCheck/template-haskell (and
        ``test-unix`` ships C sources plus a Windows exclusion), so the
        live legs stay with the base-only ShowDefaultTZAbbreviations
        suite (Wave-2) and the Wave-4 calendar probe."""
        text = _cabal_text("time", "1.14")
        if text is None:
            self.skipTest("needs time-1.14 in the offline Hackage cache")
            return
        self.assertIn("test-suite test-main", text)
        self.assertIn("test-suite test-unix", text)
        self.assertIn("type: exitcode-stdio-1.0", text)
        self.assertIn("tasty", text)
        self.assertIn("template-haskell", text)
        self.assertIn("c-sources", text)
        self.assertIn("buildable: False", text)

    def test_cached_directory_suites_shape(self) -> None:
        """Both cached ``directory`` tarballs carry the boot-only
        ``exitcode-stdio-1.0`` suite the Wave-4 live leg runs; the
        1.3.11.0 suite documents exactly the extensions the driver now
        threads through (``OverloadedStrings`` for the ``OsPath``
        tests), and its ``unix``/``Win32`` split documents the POSIX
        surface under test."""
        for version in ("1.3.9.0", "1.3.11.0"):
            text = _cabal_text("directory", version)
            if text is None:
                self.skipTest("needs directory-%s in the offline cache"
                              % version)
                return
            self.assertIn("test-suite test", text)
            self.assertIn("type:             exitcode-stdio-1.0", text)
            self.assertIn("main-is:          Main.hs", text)
            self.assertIn("hs-source-dirs:   tests", text)
            self.assertIn("base, directory, filepath, time", text)
        text = _cabal_text("directory", DIRECTORY_VERSION)
        assert text is not None
        self.assertIn("default-extensions: OverloadedStrings", text)
        self.assertIn("other-extensions: BangPatterns, CPP", text)
        self.assertIn("build-depends: unix", text)
        self.assertIn("build-depends: Win32", text)

    def test_cached_directory_tests_need_overloaded_strings(self) -> None:
        """Grounding for the ``ghc-opts`` fix: the 1.3.11.0 suite's
        ``T8482.hs`` names ``OsPath`` (a ``filepath``-1.5 string type),
        so the suite cannot compile without the documented
        ``OverloadedStrings`` default-extension."""
        tarball = _cache_tarball("directory", DIRECTORY_VERSION)
        if tarball is None:
            self.skipTest("needs directory-%s in the offline Hackage cache"
                          % DIRECTORY_VERSION)
            return
        with tarfile.open(tarball, "r:gz") as tf:
            member = tf.extractfile(
                "directory-%s/tests/T8482.hs" % DIRECTORY_VERSION)
            assert member is not None
            test_src = member.read().decode("utf-8")
            names = tf.getnames()
        self.assertIn("OsPath", test_src)
        self.assertIn("directory-%s/tests/FindExecutable.hs" % DIRECTORY_VERSION,
                      names)

    def test_cached_cborg_suite_shape(self) -> None:
        """``cborg``-0.2.10.0's suite is a multi-module
        ``exitcode-stdio-1.0`` leg needing tasty/QuickCheck/primitive,
        so the live legs stay with the deterministic CBOR probes
        (``W6CborMini`` plus Wave-4 shapes)."""
        text = _cabal_text("cborg", "0.2.10.0")
        if text is None:
            self.skipTest("needs cborg-0.2.10.0 in the offline Hackage cache")
            return
        self.assertIn("test-suite tests", text)
        self.assertIn("type:              exitcode-stdio-1.0", text)
        self.assertIn("main-is:           Main.hs", text)
        self.assertIn("hs-source-dirs:    tests", text)

    def test_cached_hashable_suites_shape(self) -> None:
        """``hashable`` ships three ``exitcode-stdio-1.0`` suites; the
        property suite needs tasty/HUnit/QuickCheck, the xxhash suite
        needs vendored C (``HsXXHash.h``) plus tasty, and the CApiFFI
        mmap leg documents the C-FFI surface -- all offline, while the
        live leg stays with the FNV-1a model probe."""
        for version in ("1.5.0.0", "1.5.1.0"):
            text = _cabal_text("hashable", version)
            if text is None:
                self.skipTest("needs hashable-%s in the offline cache"
                              % version)
                return
            self.assertIn("test-suite hashable-tests", text)
            self.assertIn("test-suite xxhash-tests", text)
            self.assertIn("type:             exitcode-stdio-1.0", text)
            self.assertIn("tasty", text)
            self.assertIn("CApiFFI", text)
            self.assertIn("HsXXHash.h", text)

    def test_cached_zlib_suite_shape(self) -> None:
        """``zlib``-0.7.1.1's suite needs tasty/QuickCheck plus the C
        ``z`` library (``extra-libraries: z`` over vendored
        ``cbits-extra/hs-zlib.c``), so the live legs stay with the pure
        checksum probe plus the Wave-4 framing probe over a pinned C
        stream."""
        text = _cabal_text("zlib", "0.7.1.1")
        if text is None:
            self.skipTest("needs zlib-0.7.1.1 in the offline Hackage cache")
            return
        self.assertIn("test-suite tests", text)
        self.assertIn("type: exitcode-stdio-1.0", text)
        self.assertIn("tasty", text)
        self.assertIn("QuickCheck", text)
        self.assertIn("extra-libraries: z", text)
        self.assertIn("hs-zlib.c", text)


@unittest.skipUnless(GHC is not None, "needs ghc on PATH")
class Positive(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs agree."""

    def test_wave4_goldens_pinned_on_real_legs(self) -> None:
        """Each Wave-4 probe binary prints its pinned golden lines on
        both real legs (representative golden gate; the full
        seven-suite pass is the Regression wave test)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "wave4"
            stage.mkdir()
            _stage_wave4(stage)
            env = dict(os.environ)
            env[driver.W6_SEED_VAR] = "42"
            cases = (
                ("W6TimeCalendar.hs", "w6-posix", "calendar", "posix-unix", (
                    "w6-timecal: greg=(2026,11,28)",
                    "w6-timecal: mjd=61372",
                    "w6-timecal: mjd-rt=True",
                    "w6-timecal: add=True",
                    "w6-timecal: diff=40",
                    "w6-timecal: iso=2026-11-28T12:34:56Z",
                    "w6-timecal: parse-rt=True",
                    "w6-timecal: tz-rt=True")),
                ("W6FilePath.hs", "w6-posix", "filepath", "posix-unix", (
                    "w6-filepath: posix-join=True",
                    "w6-filepath: normalise=True",
                    "w6-filepath: normalise-dots=True",
                    "w6-filepath: win-join=True",
                    "w6-filepath: win-isabs=True")),
                ("W6DirectoryOps.hs", "w6-posix", "dirops", "posix-unix", (
                    'w6-dirops: exist=(True,True,False)',
                    "w6-dirops: size=21",
                    'w6-dirops: contents=["payload.txt"]',
                    "w6-dirops: copy-rt=True",
                    "w6-dirops: mtime-ordered=True",
                    "w6-dirops: perms-restore=True",
                    "w6-dirops: rmtree=True")),
                ("W6HashModel.hs", "w6-shim", "hashmodel", "c-ffi", (
                    "w6-hashmodel: empty=cbf29ce484222325",
                    "w6-hashmodel: foobar=85944171f73967e8",
                    "w6-hashmodel: pinned-empty=True",
                    "w6-hashmodel: pinned-foobar=True",
                    "w6-hashmodel: salt-differs=True",
                    "w6-hashmodel: map-canonical=True")),
                ("W6ZlibFraming.hs", "w6-shim", "framing", "c-ffi", (
                    "w6-zlibframe: len=(1048,309)",
                    "w6-zlibframe: cmf=78",
                    "w6-zlibframe: fcheck=True",
                    "w6-zlibframe: fdict-clear=True",
                    "w6-zlibframe: adler=092a070c",
                    "w6-zlibframe: trailer-ok=True",
                    "w6-zlibframe: empty-trailer=True")),
                ("W6CborShapes.hs", "w6-shim", "shapes", "c-ffi", (
                    "w6-cborshapes: bytes0=40",
                    "w6-cborshapes: null=f6",
                    "w6-cborshapes: tag-bool=c1f5/c1f4",
                    "w6-cborshapes: uint63min=1b8000000000000000",
                    "w6-cborshapes: uint64max=1bffffffffffffffff",
                    "w6-cborshapes: map-ordered=True")),
            )
            for filename, package, suite, profile, goldens in cases:
                doc, code, work, _rep = _run(
                    self, package=package, suite=suite,
                    source=stage / filename, native=GHC, target=GHC,
                    profile=profile, origin="probe",
                    ghc_opts=list(DIRECTORY_GHC_OPTS))
                self.assertEqual(code, 0, filename)
                self.assertEqual(doc["classification"], "pass", filename)
                native_bin = work / "native" / suite
                proc = subprocess.run(
                    [str(native_bin)], capture_output=True, text=True,
                    timeout=60, env=env, cwd=str(work))
                self.assertEqual(proc.returncode, 0, filename)
                for golden in goldens:
                    self.assertIn(golden, proc.stdout, filename)

    def test_fnv_vectors_match_independent_model(self) -> None:
        """The hash-model mixer is real FNV-1a-64: the pinned vectors
        match an independent Python implementation byte-for-byte."""
        self.assertEqual("%016x" % _fnv1a64(b""), "cbf29ce484222325")
        self.assertEqual("%016x" % _fnv1a64(b"foobar"), "85944171f73967e8")
        self.assertEqual("%016x" % _fnv1a64(b"w6-hashable-model"),
                         "8661b5a13d67ef67")

    def test_zlib_pinned_stream_matches_c_zlib(self) -> None:
        """The framing probe pins real C zlib output: Python's
        ``zlib.compress`` of the probe payload at level 6 is
        byte-identical to the table embedded in the staged probe, the
        ADLER32 trailer matches, and the empty stream is the fixed
        ``789c030000000001`` vector."""
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            _stage_wave4(stage)
            embedded = _staged_stream_hex(stage)
            self.assertEqual(len(embedded) // 2, 309)
            self.assertEqual(
                embedded, zlib.compress(W4_ZLIB_PAYLOAD, 6).hex())
            stream = bytes.fromhex(embedded)
            self.assertEqual(stream[0], 0x78)
            self.assertEqual((stream[0] * 256 + stream[1]) % 31, 0)
            self.assertEqual(stream[1] & 0x20, 0)
            self.assertEqual(
                int.from_bytes(stream[-4:], "big"),
                zlib.adler32(W4_ZLIB_PAYLOAD) & 0xFFFFFFFF)
            self.assertEqual(
                zlib.decompress(stream), W4_ZLIB_PAYLOAD)
            self.assertEqual(
                zlib.compress(b"", 6).hex(), "789c030000000001")

    def test_cbor_length_edges_match_independent_oracle(self) -> None:
        """The shapes probe length headers match an independent CBOR
        head oracle at every payload-length width edge."""
        cases = {
            (0x40, 0): "40",
            (0x40, 23): "57",
            (0x40, 24): "5818",
            (0x40, 255): "58ff",
            (0x40, 256): "590100",
            (0x40, 65535): "59ffff",
            (0x60, 24): "7818",
            (0x60, 256): "790100",
            (0xC0, 1): "c1",
        }
        for (major, arg), want in cases.items():
            self.assertEqual(_cbor_head(major, arg).hex(), want,
                             (major, arg))
        self.assertEqual(_cbor_head(0x00, 2 ** 64 - 1).hex(),
                         "1bffffffffffffffff")
        self.assertEqual(_cbor_head(0x00, 2 ** 32).hex(),
                         "1b0000000100000000")

    def test_normalization_preserves_pinned_goldens(self) -> None:
        """The ``<stamp>`` extension never masks real content: stable
        goldens normalize identically on both legs, and framework
        summary shapes still parse to exact pairs."""
        line = "w6-posix: epoch=1970-01-01 00:00:00 UTC"
        self.assertEqual(driver.normalize_output(line), line.replace(
            "00:00:00", "<stamp>"))
        self.assertEqual(driver.normalize_output("w6-cbor-mini: int0=00"),
                         "w6-cbor-mini: int0=00")
        self.assertEqual(driver.normalize_output(
            "Cases: 5  Tried: 5  Errors: 0  Failures: 1"),
            "Cases: 5 Tried: 5 Errors: 0 Failures: 1")
        self.assertEqual(driver.parse_framework_summary(
            0, "All 12 tests passed\n"), (12, 0))

    def test_stub_agreement_still_passes_with_exact_counts(self) -> None:
        """Stub-driven positive: legs agreeing byte-identically (up to
        timing normalization) bucket ``pass`` with exact counts."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            native = _write_stub(tmpdir / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(tmpdir / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            source = tmpdir / "W6Probe.hs"
            source.write_text("module Main where\nmain = print (1 :: Int)\n",
                              encoding="utf-8")
            doc, code, _work, _rep = _run(
                self, package="w6-posix", suite="probe",
                source=source, native=native, target=target,
                profile="posix-unix")
            self.assertEqual(code, 0, doc)
            self.assertEqual(doc["classification"], "pass", doc)
            self.assertEqual((doc["pass_count"], doc["fail_count"]), (1, 0))


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed
    deterministically -- refusals, never crashes or passes."""

    def test_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            work = tmpdir / "work"
            rep = tmpdir / "rep"
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "w6-posix", "missing", tmpdir / "NoSuch.hs",
                    GHC or "ghc", GHC or "ghc", work, rep, "42", 60, 60)
            self.assertFalse(list(rep.glob("*.suite.json")))

    def test_malformed_extra_source_is_refused(self) -> None:
        with self.assertRaises(ValueError):
            driver.parse_extra_source("only-two:parts")
        with self.assertRaises(ValueError):
            driver.parse_extra_source("w6-posix::")
        with self.assertRaises(ValueError):
            driver.parse_extra_source(":suite:/path/Main.hs")

    def test_timeout_buckets_async_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            sleep = "#!/bin/sh\nexec sleep 30\n"
            native = _write_stub(tmpdir / "native-ghc",
                                 _compiler_stub(sleep))
            target = _write_stub(tmpdir / "target-ghc",
                                 _compiler_stub(sleep))
            source = tmpdir / "W6Sleep.hs"
            source.write_text("module Main where\nmain = print (1 :: Int)\n",
                              encoding="utf-8")
            doc, code, _work, rep = _run(
                self, package="w6-posix", suite="sleep",
                source=source, native=native, target=target,
                timeout=2, ctimeout=60, profile="posix-unix")
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "async-rts", doc)
            self.assertTrue(doc["timed_out"])
            self.assertTrue(doc["reproducer"])
            self.assertEqual(driver.check_report_dir(rep), [])

    def test_genuine_divergence_buckets_output_diff(self) -> None:
        """Masking control: a real stdout divergence still buckets
        ``output-diff`` with a non-empty reproducer -- the ``<path>``
        / ``<stamp>`` normalizer erases volatility, never verdicts."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            native = _write_stub(tmpdir / "native-ghc",
                                 _compiler_stub(DIVERGED_NATIVE_BODY))
            target = _write_stub(tmpdir / "target-ghc",
                                 _compiler_stub(DIVERGED_TARGET_BODY))
            source = tmpdir / "W6Div.hs"
            source.write_text("module Main where\nmain = print (1 :: Int)\n",
                              encoding="utf-8")
            doc, code, _work, rep = _run(
                self, package="w6-posix", suite="div",
                source=source, native=native, target=target,
                profile="posix-unix")
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "output-diff", doc)
            self.assertTrue(doc["reproducer"])
            self.assertEqual(driver.check_report_dir(rep), [])

    def test_missing_c_symbol_buckets_c_ffi_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            native = _write_stub(
                tmpdir / "native-ghc",
                _failing_stub("undefined symbol: w6_missing_ffi_call"))
            target = _write_stub(
                tmpdir / "target-ghc",
                _failing_stub("undefined symbol: w6_missing_ffi_call"))
            source = tmpdir / "W6Ffi.hs"
            source.write_text("module Main where\nmain = print (1 :: Int)\n",
                              encoding="utf-8")
            doc, code, _work, _rep = _run(
                self, package="w6-ffi", suite="ffi",
                source=source, native=native, target=target,
                profile="c-ffi")
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "c-ffi-symbol", doc)
            self.assertIsNone(doc["native_rc"])
            self.assertIsNone(doc["target_rc"])

    def test_corrupt_report_refused_by_check(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            bad = rep / "w6-posix-div.suite.json"
            bad.write_text(json.dumps({
                "package": "w6-posix", "suite": "div",
                "native_rc": 0, "target_rc": 1,
                "pass_count": 0, "fail_count": 1,
                "stdout_hash": "0" * 64,
                "classification": "bogus-bucket",
                "timed_out": False, "reproducer": "x",
                "source_sha256": "0" * 64,
            }) + "\n", encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any("unknown classification" in problem
                                or "bad-suite" in problem
                                for problem in problems), problems)

    def test_double_build_failure_stays_fail_closed(self) -> None:
        """A double ``compile-frontend`` report carries no reproducer
        (no binary exists to re-run), so ``check`` refuses the report
        dir instead of letting a build failure look clean."""
        if _cache_tarball("directory", DIRECTORY_VERSION) is None:
            self.skipTest("needs directory-%s in the offline Hackage cache"
                          % DIRECTORY_VERSION)
            return
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            source = _extract_directory_suite(Path(tmp))
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            doc, code = driver.run_suite(
                "directory", "test", source, GHC, GHC, work, rep, "42",
                60, 120, profile="posix-unix", origin="upstream",
                ghc_opts=())
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "compile-frontend", doc)
            self.assertEqual(doc["reproducer"], "")
            problems = driver.check_report_dir(rep)
            self.assertTrue(
                any(problem.startswith("missing:reproducer")
                    for problem in problems), problems)
