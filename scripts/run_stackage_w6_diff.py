#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 differential package test-suite runner (Stackage 9.14).

Compiles and executes representative Stackage 9.14 ``test-suite``
stanzas on BOTH the native GHC oracle and ``jvm-unknown-java25-ghc``,
then compares the seeded legs for byte-identical stdout parity.

Coverage: ``exitcode-stdio-1.0`` suites across the ``pure`` profile
(``bytestring`` / ``text`` roundtrips), the C-FFI surface (``foreign
import ccall`` downcalls into libc, pure-Haskell CRC-32/Adler-32 and
deterministic CBOR vectors covering the ``zlib`` / ``cborg`` shim
goldens, plus the ``sqlite-simple`` leg bridged by
``StackageFfiShims``), and POSIX parity (environment via
``System.Posix.Env`` / ``System.Environment`` against the ``getenv``
shim bridge; time/clock via ``time``; stat/directory via ``unix`` /
``directory`` / ``filepath``; process-free pid queries via ``unix``
with no spawn).

Same-source enforcement: every suite compiles ONE ``--source`` file
with both compilers (no per-leg copies); the file's SHA-256 is recorded
as ``source_sha256`` in the report. Any source mismatch is a harness
error (fail closed, exit 2, no pass emitted).

Fail-closed rules (never silent, never a faked pass):

- a leg that does not compile (missing module, missing C symbol,
  missing ``-l`` library, TH rejection) records ``native_rc``/``target_rc``
  ``null`` for the unbuilt leg and buckets ``compile-frontend``,
  ``c-ffi-symbol``, or ``th-impurity`` by marker scan -- never ``pass``;
- diverged legs always capture a non-empty ``reproducer`` line;
- timeouts record ``timed_out: true`` and bucket ``async-rts``;
- ``check`` recomputes every aggregate from the suite records and
  refuses corrupt reports deterministically.

Report schema: each suite JSON carries the exact Wave-4
``diff-triage.json`` keys (``package``, ``suite``, ``native_rc``,
``target_rc``, ``pass_count``, ``fail_count``, ``stdout_hash``,
``classification``, ``timed_out``, ``reproducer``) so existing
dashboards keep parsing, plus ``source_sha256``, ``origin``
(``upstream`` for real ``--source`` suites, ``probe`` for the built-in
corpus), ``profile``, ``suite_type``, and ``skip_count`` (skipped-test
evidence lines, never folded into ``pass_count``; ``pass`` receipts
additionally require both legs at exit 0 with ``fail_count == 0``).

Only ``exitcode-stdio-1.0`` suites run differentially (mirroring
``StackageDiffTriage.pruneUnsupported``); anything else is refused by
``run-suite`` with exit 2.

Subcommands: ``emit-probes`` (write the built-in corpus + manifest),
``run-suite`` (one suite, both legs), ``run-wave`` (whole corpus with
optional real upstream ``--extra-source`` suites), ``check`` (validate
a report dir). All fixtures are local; heavy builds and JVM legs run
wherever the two compilers exist.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# Wave 4 differential test-suite taxonomy. The Haskell runner
# (``StackageDiffTriage``) and every dashboard match on these exact
# labels; adding or renaming a bucket requires a coordinated change.
TRIAGE_CLASSES = frozenset({
    "pass",
    "compile-frontend",
    "th-impurity",
    "c-ffi-symbol",
    "primop-semantics",
    "async-rts",
    "output-diff",
})

# Canonical per-suite keys (Wave-4 compatible).
REQUIRED_SUITE_KEYS = frozenset({
    "package",
    "suite",
    "native_rc",
    "target_rc",
    "pass_count",
    "fail_count",
    "stdout_hash",
    "classification",
    "timed_out",
    "reproducer",
    "source_sha256",
})

# Marker scans, ported in order from
# ``StackageDiffTriage.{th,ffi,primop,async}Markers``. The target leg's
# combined output is scanned before the native leg's so target-specific
# failures (undefined symbols, splice rejections) bucket against the
# leg that produced them.
TH_MARKERS = (
    "template haskell",
    "templatehaskell",
    "splice",
    "reify",
    "quasiquot",
    "runio",
    "qadddependentfile",
    "qaddforeignfilepath",
)

FFI_MARKERS = (
    "undefined symbol",
    "undefined reference",
    "dlopen",
    "dlsym",
    "hsc2hs",
    "c-sources",
    "extra-libraries",
    "pkgconfig-depends",
    "foreign import",
    "capi-ffi",
    "cannot find -l",
)

PRIMOP_MARKERS = (
    "primop",
    "unlifted",
    "bytearray",
    "addr#",
    "primitive operation",
    "alignment",
    "endianness",
)

ASYNC_MARKERS = (
    "blocked indefinitely",
    "deadlock",
    "async exception",
    "throwto",
    "mvar",
    "tvar",
    "thread killed",
    "timeout",
    "timed out",
)

SEED_ENV_NAMES = (
    "QUICKCHECK_SEED",
    "TASTY_QUICKCHECK_SEED",
    "HSPEC_SEED",
    "HUNIT_SEED",
    "GHC_RTS_SEED",
)

# Note [Wave-6 skip accounting]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Framework skip evidence must be surfaced, never swallowed: a suite
# that skips platform-specific tests on both legs still agrees, but
# the receipt must say so via ``skip_count`` instead of folding the
# skipped tests into ``pass_count``. Only whole-token evidence counts
# (``skip`` / ``skipped`` / ``skips`` / ``pending``, case-insensitive,
# surrounding punctuation stripped), so incidentals such as
# ``skipping`` or ``depending`` never inflate the count. Digest lines
# (``w6-...``) carry no such token and hash to ``skip_count == 0``.
SKIP_COUNT_TOKENS = frozenset({
    "skip",
    "skipped",
    "skips",
    "pending",
})

# ``runLeg`` appends these argv flags to every suite binary (mirrors
# ``StackageTestRunner.runLeg``); the seeded probe var pins the
# C-FFI/POSIX legs to one deterministic value on both legs.
W6_SEED_VAR = "W6_SEED_VALUE"


def sha256_file(path: Path) -> str:
    """SHA-256 hex digest of a file, streamed."""
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_text(text: str) -> str:
    """SHA-256 hex digest of a Unicode string (UTF-8)."""
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


# Note [Wave-4 normalization]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The Wave-4 ``directory``-1.3.11.0 live leg echoes hermetic per-leg
# temp dirs (quoted: ``"..." equals "..."``) and raw file mtimes
# (``FileTime``: ``YYYY-MM-DD HH:MM:SS.frac UTC is near ...``). Both
# are wall-clock incidentals that can never agree byte-identically
# across legs run at different times in different workdirs, so the
# differential compares them modulo normalization: leading
# quote/paren wrappers are stripped before the absolute-path check,
# and bare ISO calendar dates / wall-clock times map to ``<stamp>``.
# The matchers are deliberately narrow (full-token date/time shapes
# only, so CRC hex and ``w6-`` tags never match): the pinned
# ``1970-01-01 00:00:00 UTC`` epoch line normalizes identically on
# both legs, preserving agreement, and ``<stamp>`` still
# distinguishes dates from paths from timings.
def _strip_probe_prefix(word: str) -> str:
    """Word without leading quote/paren wrappers.

    Real upstream suites echo paths wrapped in quotes (the
    ``directory`` ``Util`` reporter prints ``"..." equals "..."``);
    the wrapper is incidental while the path underneath is volatile.
    """
    return word.lstrip("\"'(")


def _is_iso_date(token: str) -> bool:
    """True for a bare ``YYYY-MM-DD`` calendar-date token."""
    core = token.strip("\"',().;:")
    if len(core) != 10 or core[4] != "-" or core[7] != "-":
        return False
    digits = core[:4] + core[5:7] + core[8:]
    return len(digits) == 8 and all(ch.isdigit() for ch in digits)


def _is_clock_time(token: str) -> bool:
    """True for a bare ``HH:MM:SS[.frac]`` wall-clock token."""
    core = token.strip("\"',().;:")
    head, dot, frac = core.partition(".")
    if dot and (not frac or not all(ch.isdigit() for ch in frac)):
        return False
    parts = head.split(":")
    if len(parts) != 3:
        return False
    if len(parts[0]) not in (1, 2) or len(parts[1]) != 2 or len(parts[2]) != 2:
        return False
    return all(part.isdigit() for part in parts)


def normalize_output(text: str) -> str:
    """Normalize volatile tokens (timings, paths, seeds, dates, clocks).

    Port of ``StackageTestRunner.normalizeOutput`` with two deliberate,
    fail-closed extensions the Wave-4 ``directory`` leg requires (see
    Note [Wave-4 normalization] above): quoted/parenthesized absolute
    paths (the upstream ``Util`` reporter echoes ``"..." equals
    "..."`` with per-leg hermetic temp dirs) and bare ISO calendar
    dates / wall-clock times (``FileTime`` prints raw mtimes that can
    never agree across legs run at different wall times). Equivalent
    runs compare equal after normalization; stable outputs compare
    equal to themselves. Single-line inputs stay single-line.
    """
    out: list[str] = []
    for line in text.split("\n"):
        toks: list[str] = []
        for word in line.split():
            lowered = word.lower()
            if any(ch.isdigit() for ch in word) and any(
                    tag in lowered for tag in ("ms", "sec", "s)", "ms,", "s,")):
                toks.append("<time>")
            elif _is_iso_date(word) or _is_clock_time(word):
                toks.append("<stamp>")
            elif _strip_probe_prefix(word).startswith(
                    ("/", "./")):
                toks.append("<path>")
            elif "seed" in lowered and any(ch.isdigit() for ch in word):
                toks.append("<seed>")
            else:
                toks.append(word)
        out.append(" ".join(toks))
    return "\n".join(out)


def _first_int(text: str) -> int:
    nums = _all_ints(text)
    return nums[0] if nums else 0


def _all_ints(text: str) -> list[int]:
    """Integers as standalone tokens (surrounding punctuation stripped).

    Digit runs inside words are never counts (mirrors the ``allInts``
    Note in ``StackageTestRunner``).
    """
    nums: list[int] = []
    for word in text.split():
        core = word.strip("().,;:")
        if core.startswith("-"):
            core = core[1:]
        if core and all(ch.isdigit() for ch in core):
            nums.append(int(core))
    return nums


def parse_framework_summary(exit_code: int, output: str) -> tuple[int, int]:
    """Parse (passed, failed) from framework output, else exit-only.

    Port of ``StackageTestRunner.parseFrameworkSummary``: QuickCheck
    ``+++ OK``, tasty ``All N tests passed`` / ``F out of N tests
    failed``, hspec ``examples, failures``, HUnit ``Cases:``; bare
    ``exitcode-stdio-1.0`` binaries count one pseudo-test so a passing
    leg reports ``(1, 0)``.
    """
    # Note [B3 w6 single-pass summary scan]: the five framework shapes
    # previously each re-split the whole output (five full scans with
    # first-match-per-shape priority); one split feeds one loop that
    # records the first valid hit per shape independently, then applies
    # the same shape priority. Returned pairs are unchanged, including
    # the fail-closed fall-through on contradictory counts.
    tasty_pass: tuple[int, int] | None = None
    tasty_fail: tuple[int, int] | None = None
    hspec: tuple[int, int] | None = None
    hunit: tuple[int, int] | None = None
    for line in output.splitlines():
        if "+++ OK, passed" in line:
            # Top-priority shape decides immediately, as before: no
            # lower-priority shape can override a QuickCheck hit.
            return (max(_first_int(line), 0), 0)
        if tasty_pass is None and line.startswith("All ") and "tests passed" in line:
            tasty_pass = (max(_first_int(line), 0), 0)
        if tasty_fail is None and " out of " in line and "tests failed" in line:
            # Real tasty failure shape (``Test.Tasty.Runners`` /
            # ``ConsoleReporter.reportStatistics``: ``"%d out of %d
            # tests failed"`` with the failure count first, then the
            # total, plus a ``(0.01s)`` timing word that ``_all_ints``
            # skips as a non-standalone number). Passed is the
            # difference; contradictory counts (zero failures, failures
            # above the total, fewer than two integers) fall through to
            # the exit-only shape fail-closed instead of emitting a
            # bogus pair.
            nums = _all_ints(line)
            if len(nums) >= 2:
                failed, total = nums[0], nums[1]
                if 0 < failed <= total:
                    tasty_fail = (total - failed, failed)
        if hspec is None and "examples," in line and "failure" in line:
            nums = _all_ints(line)
            if len(nums) >= 2:
                total, fails = nums[0], nums[1]
                hspec = (max(total - fails, 0), max(fails, 0))
        if hunit is None and "Cases:" in line:
            nums = _all_ints(line)
            if len(nums) >= 3:
                # HUnit ``Counts`` prints ``Cases tried errors failures``;
                # a failing case increments both ``tried`` and
                # ``failures``, so passing cases exclude both error and
                # failure counts (a ``Failures: 1`` line must not report
                # ``(tried, 0)``).
                _cases, tried, errs = nums[0], nums[1], nums[2]
                fails = nums[3] if len(nums) >= 4 else 0
                hunit = (max(tried - errs - fails, 0),
                         max(errs + fails, 0))
    if tasty_pass is not None:
        return tasty_pass
    if tasty_fail is not None:
        return tasty_fail
    if hspec is not None:
        return hspec
    if hunit is not None:
        return hunit
    if exit_code == 0:
        return (1, 0)
    return (0, 1)


def parse_skip_count(output: str) -> int:
    """Count skipped-test evidence lines (never folded into passes).

    One per result line carrying a whole-token skip marker (see Note
    [Wave-6 skip accounting]): tasty ``OK (skipped: reason)`` lines,
    hspec ``# PENDING`` lines, and ``N skipped`` / ``N pending``
    summary words. Summary totals (``All 12 tests passed``) keep their
    parsed ``pass_count``; the skipped tests are reported separately
    via ``skip_count`` so a fully-skipped suite can never masquerade
    as ``(N, 0)`` passes.
    """
    count = 0
    for line in output.splitlines():
        for word in line.split():
            core = word.strip("().,;:[]\"'").lower()
            if core in SKIP_COUNT_TOKENS:
                count += 1
                break
    return count


def _has_any(markers: tuple[str, ...], text: str) -> bool:
    lowered = text.lower()
    return any(marker in lowered for marker in markers)


def classify_legs(native: dict | None, target: dict | None) -> str:
    """Bucket a leg pair into the Wave-4 triage taxonomy.

    A leg counts as built only when it carries an ``rc`` key (executed
    legs always do; unbuilt compile legs carry ``compile_stdout`` /
    ``compile_stderr`` instead). Mirrors
    ``StackageDiffTriage.classifyLegs`` with one deliberate,
    fail-closed difference: a timed-out leg is ``async-rts`` even when
    the other leg agrees byte-for-byte, so a timeout can never report
    agreement. Missing (unbuilt) legs scan the compiler output for TH /
    C-FFI markers first -- a missing C symbol must bucket
    ``c-ffi-symbol``, never ``pass`` -- and fall back to
    ``compile-frontend``.
    """
    native_built = native is not None and "rc" in native
    target_built = target is not None and "rc" in target
    if native_built and target_built:
        assert native is not None and target is not None
        if native["timed_out"] or target["timed_out"]:
            return "async-rts"
        if (native["rc"] == 0 and target["rc"] == 0
                and native["stdout"] == target["stdout"]):
            return "pass"
        if (native["rc"] != 0 and native["rc"] == target["rc"]
                and normalize_output(native["stdout"])
                == normalize_output(target["stdout"])):
            return "pass"
        if (native["rc"] == 0 and target["rc"] == 0
                and normalize_output(native["stdout"])
                == normalize_output(target["stdout"])):
            return "pass"
        target_text = target["stdout"] + "\n" + target["stderr"]
        native_text = native["stdout"] + "\n" + native["stderr"]
        if _has_any(TH_MARKERS, target_text) or _has_any(
                TH_MARKERS, native_text):
            return "th-impurity"
        if _has_any(FFI_MARKERS, target_text) or _has_any(
                FFI_MARKERS, native_text):
            return "c-ffi-symbol"
        if _has_any(PRIMOP_MARKERS, target_text) or _has_any(
                PRIMOP_MARKERS, native_text):
            return "primop-semantics"
        if _has_any(ASYNC_MARKERS, target_text) or _has_any(
                ASYNC_MARKERS, native_text):
            return "async-rts"
        return "output-diff"
    failed = native if not native_built else target
    text = ""
    if isinstance(failed, dict):
        text = failed.get("compile_stdout", "") + "\n" + failed.get(
            "compile_stderr", "")
    if _has_any(TH_MARKERS, text):
        return "th-impurity"
    if _has_any(FFI_MARKERS, text):
        return "c-ffi-symbol"
    return "compile-frontend"


# -- Built-in Wave-6 representative corpus ---------------------------------
#
# Hermetic ``exitcode-stdio-1.0`` probes (boot-library imports only, so
# they compile with a plain ``ghc`` and with ``jvm-unknown-java25-ghc``)
# modelling the Wave-6 legs: pure suites (including ``bytestring`` /
# ``text`` boundary shapes), the C-FFI downcall surface (libc downcalls
# plus pure-Haskell CRC-32/Adler-32 and full-64-bit deterministic CBOR
# vectors covering the ``zlib`` / ``cborg`` shim goldens, including the
# high-bit-set 8-byte uint range and ``containers`` map/set shapes; the
# ``sqlite-simple`` leg itself runs through the ``StackageFfiShims``
# differential gate), POSIX
# environment parity (``System.Posix.Env`` / ``System.Environment``
# against the ``getenv`` shim bridge), POSIX time/clock/stat/directory
# parity (``time`` / ``unix`` / ``directory`` / ``filepath`` against the
# Wave-6 POSIX bridge), and process-free pid queries (``unix``,
# no spawn). Probes print only orderings, booleans, sizes, and fixed
# goldens -- never raw timestamps, pids, or absolute paths -- so both
# legs agree byte-identically. Pinned content: ``emit-probes``
# writes these bytes verbatim and records their SHA-256 in the manifest.

PROBE_PURE_HELLO = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "w6-pure-hello: 6 * 7 = 42"
  putStrLn "w6-pure-hello: exitcode-stdio-1.0"
"""

PROBE_FFI_GETENV = """\
{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where

import Foreign.C.String (CString, peekCString, withCString)
import Foreign.Ptr (nullPtr)
import System.Exit (ExitCode (..), exitWith)

foreign import ccall unsafe "getenv" c_getenv :: CString -> IO CString

main :: IO ()
main = withCString "W6_SEED_VALUE" $ \\name -> do
  val <- c_getenv name
  if val == nullPtr
    then do
      putStrLn "w6-ffi-getenv: REFUSED unset W6_SEED_VALUE"
      exitWith (ExitFailure 3)
    else do
      str <- peekCString val
      putStrLn ("w6-ffi-getenv: " ++ str)
"""

PROBE_FFI_STRLEN = """\
{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where

import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CSize (..))

foreign import ccall unsafe "strlen" c_strlen :: CString -> IO CSize

main :: IO ()
main = withCString "ghc-jvm-wave6" $ \\s -> do
  n <- c_strlen s
  putStrLn ("w6-ffi-strlen: " ++ show (fromIntegral n :: Int))
"""

PROBE_POSIX_ENV = """\
module Main (main) where

import Data.List (lookup)
import System.Environment (getEnvironment, lookupEnv)

main :: IO ()
main = do
  val <- lookupEnv "W6_SEED_VALUE"
  env <- getEnvironment
  putStrLn ("w6-posix-env: " ++ show val)
  putStrLn ("w6-posix-env: consistent=" ++ show (lookup "W6_SEED_VALUE" env == val))
"""

PROBE_POSIX_TIME = """\
module Main (main) where

import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime)

main :: IO ()
main = do
  t1 <- getCurrentTime
  t2 <- getCurrentTime
  p1 <- getPOSIXTime
  p2 <- getPOSIXTime
  let epoch = posixSecondsToUTCTime 0
  putStrLn ("w6-posix-time: ordered=" ++ show (t2 >= t1))
  putStrLn ("w6-posix-time: nodiff=" ++ show (diffUTCTime t2 t1 >= 0))
  putStrLn ("w6-posix-time: posix-ordered=" ++ show (p2 >= p1))
  putStrLn ("w6-posix-time: epoch=" ++ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S %Z" epoch)
  putStrLn ("w6-posix-time: roundtrip=" ++ show (posixSecondsToUTCTime (utcTimeToPOSIXSeconds t1) >= epoch))
"""

PROBE_POSIX_STAT = """\
module Main (main) where

import Control.Exception (try)
import System.Posix.Files (FileStatus, fileSize, getFileStatus, isDirectory, isRegularFile)

main :: IO ()
main = do
  writeFile "w6stat-fixture.txt" "w6-stat-fixture-0123456789abcdef"
  st <- getFileStatus "w6stat-fixture.txt"
  dot <- getFileStatus "."
  putStrLn ("w6-posix-stat: size=" ++ show (fileSize st))
  putStrLn ("w6-posix-stat: regular=" ++ show (isRegularFile st))
  putStrLn ("w6-posix-stat: dir=" ++ show (isDirectory st))
  putStrLn ("w6-posix-stat: dotdir=" ++ show (isDirectory dot))
  missing <- try (getFileStatus "w6-no-such-file-xyz") :: IO (Either IOError FileStatus)
  case missing of
    Left _ -> putStrLn "w6-posix-stat: missing=True"
    Right _ -> putStrLn "w6-posix-stat: missing=False"
"""

PROBE_DIRECTORY = """\
module Main (main) where

import Data.List (sort)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath ((</>))

main :: IO ()
main = do
  let d = "w6dir-fixture"
  createDirectoryIfMissing True d
  writeFile (d </> "b.txt") "b"
  writeFile (d </> "a.txt") "a"
  writeFile (d </> "c.txt") "c"
  names <- listDirectory d
  putStrLn ("w6-directory: " ++ show (sort names))
"""

PROBE_PROCESS_FREE = """\
module Main (main) where

import System.Environment (getProgName)
import System.Posix.Process (getParentProcessID, getProcessID)

main :: IO ()
main = do
  pid <- getProcessID
  ppid <- getParentProcessID
  prog <- getProgName
  putStrLn ("w6-procid: pid-positive=" ++ show (pid > 0))
  putStrLn ("w6-procid: ppid-positive=" ++ show (ppid > 0))
  putStrLn ("w6-procid: prog-nonempty=" ++ show (not (null prog)))
"""

PROBE_BYTESTRING_TEXT = """\
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

main :: IO ()
main = do
  let raw = "w6-bytes-text-0123456789"
      bytes = BSC.pack raw
      uni = T.pack "h\\233llo w\\246rld \\10003"
      rt = TE.decodeUtf8 (TE.encodeUtf8 uni) == uni
  putStrLn ("w6-bytes-text: len=" ++ show (BS.length bytes))
  putStrLn ("w6-bytes-text: unpack=" ++ show (BSC.unpack bytes == raw))
  putStrLn ("w6-bytes-text: text-len=" ++ show (T.length uni))
  putStrLn ("w6-bytes-text: text-rt=" ++ show rt)
  putStrLn ("w6-bytes-text: utf8-len=" ++ show (BS.length (TE.encodeUtf8 uni)))
  let bound n = BSC.pack (replicate n 'x')
  putStrLn ("w6-bytes-text: bounds=" ++ show (map (BS.length . bound) [0, 1, 255, 256, 1024]))
  let (pre, post) = BS.splitAt 7 bytes
  putStrLn ("w6-bytes-text: split-rt=" ++ show (BS.concat [pre, post] == bytes))
  putStrLn ("w6-bytes-text: take-drop=" ++ show (BS.take 3 bytes `BS.append` BS.drop 3 bytes == bytes))
  let astral = T.pack "h\\233llo w\\246rld \\10003 \\128512"
  putStrLn ("w6-bytes-text: astral-rt=" ++ show (TE.decodeUtf8 (TE.encodeUtf8 astral) == astral))
  putStrLn ("w6-bytes-text: text-words=" ++ show (T.words uni))
"""

PROBE_CHECKSUM = """\
module Main (main) where

import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word32)
import Numeric (showHex)

crcStep :: Word32 -> Word32 -> Word32
crcStep crc byte = foldl' bit (crc `xor` byte) [1 .. 8 :: Int]
  where
    bit c _ = if c .&. 1 == 1 then (c `shiftR` 1) `xor` 0xEDB88320 else c `shiftR` 1

crc32 :: String -> Word32
crc32 = complement . foldl' (\\c ch -> crcStep c (fromIntegral (ord ch))) 0xFFFFFFFF

adler32 :: String -> Word32
adler32 s = (b `shiftL` 16) .|. a
  where
    (a, b) = foldl' step (1, 0) (map (fromIntegral . ord) s :: [Word32])
    step (a0, b0) byte = let a1 = (a0 + byte) `mod` 65521 in (a1, (b0 + a1) `mod` 65521)

hex8 :: Word32 -> String
hex8 w = replicate (8 - length h) '0' ++ h
  where
    h = showHex w ""

main :: IO ()
main = do
  let s = "123456789"
  putStrLn ("w6-checksum: crc32=" ++ hex8 (crc32 s))
  putStrLn ("w6-checksum: adler32=" ++ hex8 (adler32 s))
  putStrLn ("w6-checksum: crc32-ok=" ++ show (crc32 s == 0xCBF43926))
  putStrLn ("w6-checksum: adler32-ok=" ++ show (adler32 s == 0x091E01DE))
"""

PROBE_CBOR_MINI = """\
module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Char (ord)
import Data.Word (Word8)
import Numeric (showHex)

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
  | otherwise = error "w6-cbor-mini: out of range"

be8 :: Integer -> [Integer]
be8 v = [(v `div` (256 ^ (7 - i))) `mod` 256 | i <- [0 .. 7]]

encInt :: Integer -> [Word8]
encInt v
  | v >= 0 = encHead 0 v
  | otherwise = encHead 1 (-1 - v)

encText :: String -> [Word8]
encText s = encHead 3 (fromIntegral (length bytes)) ++ bytes
  where
    bytes = map (fromIntegral . ord) s

decBE :: [Word8] -> Integer
decBE = foldl (\\acc b -> acc * 256 + fromIntegral b) 0

hexByte :: Word8 -> String
hexByte b = padded
  where
    h = showHex b ""
    padded = replicate (2 - length h) '0' ++ h

hex :: [Word8] -> String
hex = concatMap hexByte

main :: IO ()
main = do
  putStrLn ("w6-cbor-mini: int0=" ++ hex (encInt 0))
  putStrLn ("w6-cbor-mini: int23=" ++ hex (encInt 23))
  putStrLn ("w6-cbor-mini: int24=" ++ hex (encInt 24))
  putStrLn ("w6-cbor-mini: int1000=" ++ hex (encInt 1000))
  putStrLn ("w6-cbor-mini: int-1=" ++ hex (encInt (-1)))
  putStrLn ("w6-cbor-mini: int-25=" ++ hex (encInt (-25)))
  putStrLn ("w6-cbor-mini: text-ietf=" ++ hex (encText "IETF"))
  putStrLn ("w6-cbor-mini: array123=" ++ hex (encHead 4 3 ++ encInt 1 ++ encInt 2 ++ encInt 3))
  putStrLn ("w6-cbor-uint64: max32=" ++ hex (encInt 4294967295))
  putStrLn ("w6-cbor-uint64: first64=" ++ hex (encInt 4294967296))
  putStrLn ("w6-cbor-uint64: int63max=" ++ hex (encInt 9223372036854775807))
  putStrLn ("w6-cbor-uint64: uint63min=" ++ hex (encInt 9223372036854775808))
  putStrLn ("w6-cbor-uint64: uint64max=" ++ hex (encInt 18446744073709551615))
  putStrLn ("w6-cbor-uint64: nint64min=" ++ hex (encInt (-9223372036854775808)))
  putStrLn ("w6-cbor-uint64: roundtrip=" ++ show
    ( decBE (drop 1 (encInt 18446744073709551615)) == 18446744073709551615
    && decBE (drop 1 (encInt 9223372036854775808)) == 9223372036854775808
    && decBE (drop 1 (encInt 4294967296)) == 4294967296
    && (-1 - decBE (drop 1 (encInt (-9223372036854775808)))) == (-9223372036854775808)))
  let cmap = Map.fromList
        [(0, "zero"), (9223372036854775808, "hibit"), (18446744073709551615, "maxbound")]
  putStrLn ("w6-containers: map-size=" ++ show (Map.size cmap))
  putStrLn ("w6-containers: map-keys=" ++ show (Map.keys cmap))
  putStrLn ("w6-containers: map-lookup-hibit=" ++ show (Map.lookup 9223372036854775808 cmap))
  let cset = Set.fromList [1 :: Integer, 2, 2, 3, 3, 3]
  putStrLn ("w6-containers: set-size=" ++ show (Set.size cset))
  putStrLn ("w6-containers: set-elems=" ++ show (Set.toAscList cset))
  putStrLn ("w6-containers: cbor-map=" ++ hex
    (encHead 5 2 ++ encInt 9223372036854775808 ++ encText "hibit" ++ encInt 0 ++ encText "zero"))
"""

# (probe file, package, suite, profile, description)
W6_CORPUS: tuple[tuple[str, str, str, str, str], ...] = (
    ("W6Pure.hs", "w6-pure", "hello", "pure",
     "pure exitcode-stdio-1.0 suite: exit code + stdout parity"),
    ("W6FfiGetenv.hs", "w6-ffi", "getenv", "c-ffi",
     "C-FFI getenv downcall against the seeded probe var"),
    ("W6FfiStrlen.hs", "w6-ffi", "strlen", "c-ffi",
     "C-FFI strlen marshalling over a pinned CString"),
    ("W6PosixEnv.hs", "w6-posix", "env", "posix-unix",
     "POSIX environment parity: lookupEnv vs getEnvironment"),
    ("W6PosixTime.hs", "w6-posix", "clock", "posix-unix",
     "POSIX time/clock parity: ordering, epoch, roundtrip (time)"),
    ("W6PosixStat.hs", "w6-posix", "stat", "posix-unix",
     "POSIX stat parity: size/regular/dir over a pinned fixture (unix)"),
    ("W6Directory.hs", "w6-posix", "dir", "posix-unix",
     "directory parity: sorted listing over pinned files (directory)"),
    ("W6ProcessFree.hs", "w6-posix", "procid", "posix-unix",
     "process-free pid queries: positivity only, no spawn (unix)"),
    ("W6BytestringText.hs", "w6-bytes", "text", "pure",
     "bytestring/text parity: boundary lengths, split/concat, astral UTF-8 roundtrip"),
    ("W6Checksum.hs", "w6-shim", "checksums", "c-ffi",
     "C-compression shim vectors: CRC-32/Adler-32 vs C zlib values"),
    ("W6CborMini.hs", "w6-shim", "cbor", "c-ffi",
     "CBOR shim vectors: full 64-bit deterministic encoding vs RFC 8949 goldens + containers shapes"),
)

SUITE_TYPE = "exitcode-stdio-1.0"


def probe_sources() -> dict[str, str]:
    """Map probe file name to its pinned ``.hs`` bytes."""
    return {
        "W6Pure.hs": PROBE_PURE_HELLO,
        "W6FfiGetenv.hs": PROBE_FFI_GETENV,
        "W6FfiStrlen.hs": PROBE_FFI_STRLEN,
        "W6PosixEnv.hs": PROBE_POSIX_ENV,
        "W6PosixTime.hs": PROBE_POSIX_TIME,
        "W6PosixStat.hs": PROBE_POSIX_STAT,
        "W6Directory.hs": PROBE_DIRECTORY,
        "W6ProcessFree.hs": PROBE_PROCESS_FREE,
        "W6BytestringText.hs": PROBE_BYTESTRING_TEXT,
        "W6Checksum.hs": PROBE_CHECKSUM,
        "W6CborMini.hs": PROBE_CBOR_MINI,
    }


def emit_probes(out_dir: Path) -> dict:
    """Write the pinned corpus plus a SHA-256 manifest; return it."""
    sources = probe_sources()
    out_dir.mkdir(parents=True, exist_ok=True)
    manifest_suites: list[dict] = []
    for filename, package, suite, profile, _desc in W6_CORPUS:
        text = sources[filename]
        (out_dir / filename).write_text(text, encoding="utf-8")
        manifest_suites.append({
            "file": filename,
            "package": package,
            "suite": suite,
            "profile": profile,
            "suite_type": SUITE_TYPE,
            "origin": "probe",
            "sha256": sha256_text(text),
        })
    manifest = {"version": 1, "suites": manifest_suites}
    (out_dir / "probes.json").write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")
    return manifest


# Note [B3 w6 single-pass report path]: the sanitize pattern was
# recompiled on every ``suite_report_path`` call (once per suite per
# wave); hoisting it keeps every emitted path byte-identical.
_SUITE_SAFE_RE = re.compile(r"[^A-Za-z0-9_.-]")


def suite_report_path(report_dir: Path, package: str, suite: str) -> Path:
    """Per-suite JSON path inside a report dir."""
    safe = _SUITE_SAFE_RE.sub("_", "%s-%s" % (package, suite))
    return report_dir / ("%s.suite.json" % safe)


def compile_leg(compiler: str, source: Path, out_bin: Path,
                timeout_secs: int,
                ghc_opts: tuple[str, ...] | list[str] = ()) -> dict:
    """Compile one leg; never raises on compiler failure (fail closed).

    Real Stackage suites are multi-module (``hs-source-dirs`` layouts):
    the suite source's own directory is added to the import search path
    so sibling modules resolve no matter which directory the driver runs
    from. Single-file probes are unaffected (no sibling imports); a
    genuinely missing module still fails closed via the compiler error.

    ``ghc_opts`` carries a real suite's own documented build flags
    (``default-extensions``, ``ghc-options``) identically to both legs,
    so same-source/same-flags differential integrity holds; suites that
    need no flags compile exactly as before.
    """
    cmd = [compiler, *ghc_opts, "-i" + str(source.parent),
           "-o", str(out_bin), str(source)]
    try:
        proc = subprocess.run(cmd, capture_output=True, text=True,
                              timeout=timeout_secs)
        return {"ok": proc.returncode == 0, "rc": proc.returncode,
                "stdout": proc.stdout, "stderr": proc.stderr,
                "timed_out": False}
    except FileNotFoundError as exc:
        return {"ok": False, "rc": None, "stdout": "",
                "stderr": "harness: compiler not found: %s" % exc,
                "timed_out": False}
    except subprocess.TimeoutExpired as exc:
        partial = exc.stdout or ""
        if isinstance(partial, bytes):
            partial = partial.decode("utf-8", "replace")
        partial_err = exc.stderr or ""
        if isinstance(partial_err, bytes):
            partial_err = partial_err.decode("utf-8", "replace")
        return {"ok": False, "rc": None, "stdout": partial,
                "stderr": partial_err, "timed_out": True}


def run_leg(exe: Path, seed: str, workdir: Path, timeout_secs: int,
            extra_env: dict[str, str] | None = None) -> dict:
    """Run one suite binary hermetically (owned cwd/TMPDIR, fixed seeds)."""
    tmpd = workdir / "tmp"
    tmpd.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ)
    for name in SEED_ENV_NAMES:
        env[name] = seed
    env[W6_SEED_VAR] = seed
    env["TMPDIR"] = str(tmpd)
    if extra_env:
        env.update(extra_env)
    cmd = [str(exe), "--quickcheck-seed=" + seed, "--seed=" + seed]
    try:
        proc = subprocess.run(cmd, capture_output=True, text=True,
                              timeout=timeout_secs, cwd=str(workdir), env=env)
        return {"rc": proc.returncode, "timed_out": False,
                "stdout": proc.stdout, "stderr": proc.stderr}
    except FileNotFoundError as exc:
        return {"rc": 127, "timed_out": False, "stdout": "",
                "stderr": "harness: binary not found: %s" % exc}
    except subprocess.TimeoutExpired as exc:
        partial = exc.stdout or ""
        if isinstance(partial, bytes):
            partial = partial.decode("utf-8", "replace")
        partial_err = exc.stderr or ""
        if isinstance(partial_err, bytes):
            partial_err = partial_err.decode("utf-8", "replace")
        return {"rc": 124, "timed_out": True, "stdout": partial,
                "stderr": partial_err}


def reproducer_for(native_bin: Path | None, target_bin: Path | None,
                   seed: str) -> str:
    """Minimal re-run line for a diverged comparison (empty on pass)."""
    parts: list[str] = []
    if native_bin is not None:
        parts.append("native %s --quickcheck-seed=%s --seed=%s"
                     % (native_bin, seed, seed))
    if target_bin is not None:
        parts.append("target %s --quickcheck-seed=%s --seed=%s"
                     % (target_bin, seed, seed))
    return "; ".join(parts)


def run_suite(package: str, suite: str, source: Path, native_ghc: str,
              target_ghc: str, work: Path, report_dir: Path, seed: str,
              timeout_secs: int, compile_timeout_secs: int,
              profile: str = "pure", origin: str = "upstream",
              ghc_opts: tuple[str, ...] | list[str] = ()) -> tuple[dict, int]:
    """Compile + execute one suite on both legs; write its JSON report.

    Returns ``(doc, exit_code)``: 0 when the legs agree byte-identically
    (``pass``), 1 when they diverge or a leg fails to build (report
    still written, fail closed). Raises ``FileNotFoundError`` when the
    source is missing -- a harness error with no report and no pass --
    and ``ValueError`` when ``seed`` is empty: an unseeded run must
    never claim seeded stdout/exit parity. ``ghc_opts`` (a real suite's
    documented ``default-extensions`` / ``ghc-options``) is passed
    identically to both leg compiles.

    Pass integrity (zero fabricated passes): ``pass`` additionally
    requires both legs at exit code 0 and ``fail_count == 0`` on the
    counted leg, so identically-failing legs bucket ``output-diff``
    with a reproducer instead of a pass. Skipped tests are surfaced
    via ``skip_count`` (see Note [Wave-6 skip accounting]), never
    folded into ``pass_count``.
    """
    if not seed:
        raise ValueError("refusing unseeded differential run for %s:%s"
                         % (package, suite))
    if not source.is_file():
        raise FileNotFoundError("suite source missing: %s" % source)
    digest = sha256_file(source)
    work.mkdir(parents=True, exist_ok=True)
    report_dir.mkdir(parents=True, exist_ok=True)
    native_bin = work / "native" / suite
    target_bin = work / "target" / suite
    native_bin.parent.mkdir(parents=True, exist_ok=True)
    target_bin.parent.mkdir(parents=True, exist_ok=True)

    native_cc = compile_leg(native_ghc, source, native_bin,
                            compile_timeout_secs, ghc_opts)
    target_cc = compile_leg(target_ghc, source, target_bin,
                            compile_timeout_secs, ghc_opts)

    native_leg: dict | None = None
    target_leg: dict | None = None
    native_summary: tuple[int, int] = (0, 0)
    target_summary: tuple[int, int] = (0, 0)
    if native_cc["ok"]:
        native_leg = run_leg(native_bin, seed, work / "run-native",
                             timeout_secs)
        native_summary = parse_framework_summary(
            native_leg["rc"] if native_leg["rc"] is not None else 1,
            native_leg["stdout"] + "\n" + native_leg["stderr"])
    else:
        native_leg = {"compile_stdout": native_cc["stdout"],
                      "compile_stderr": native_cc["stderr"],
                      "timed_out": native_cc["timed_out"]}
    if target_cc["ok"]:
        target_leg = run_leg(target_bin, seed, work / "run-target",
                             timeout_secs)
        target_summary = parse_framework_summary(
            target_leg["rc"] if target_leg["rc"] is not None else 1,
            target_leg["stdout"] + "\n" + target_leg["stderr"])
    else:
        target_leg = {"compile_stdout": target_cc["stdout"],
                      "compile_stderr": target_cc["stderr"],
                      "timed_out": target_cc["timed_out"]}

    native_rc = native_leg.get("rc")
    target_rc = target_leg.get("rc")
    classification = classify_legs(native_leg, target_leg)
    timed_out = bool(native_leg.get("timed_out")
                     or target_leg.get("timed_out"))
    if native_cc["ok"] and not target_cc["ok"]:
        counts = native_summary
        count_input = (native_leg["stdout"] + "\n"
                       + native_leg["stderr"])
        hash_input = native_leg["stdout"]
    elif target_cc["ok"]:
        counts = target_summary
        count_input = (target_leg["stdout"] + "\n"
                       + target_leg["stderr"])
        hash_input = target_leg["stdout"]
    else:
        counts = (0, 0)
        count_input = ""
        hash_input = ""
    skip_count = parse_skip_count(count_input)
    if (classification == "pass"
            and (native_rc != 0 or target_rc != 0 or counts[1] > 0)):
        classification = "output-diff"
    doc = {
        "package": package,
        "suite": suite,
        "native_rc": native_rc,
        "target_rc": target_rc,
        "pass_count": counts[0],
        "fail_count": counts[1],
        "skip_count": skip_count,
        "stdout_hash": sha256_text(normalize_output(hash_input)),
        "classification": classification,
        "timed_out": timed_out,
        "reproducer": "",
        "source_sha256": digest,
        "origin": origin,
        "profile": profile,
        "suite_type": SUITE_TYPE,
    }
    # The seeded re-run line is always recorded (auditability); the
    # gate demands a non-empty one on every divergence.
    doc["reproducer"] = reproducer_for(
        native_bin if native_cc["ok"] else None,
        target_bin if target_cc["ok"] else None, seed)
    suite_report_path(report_dir, package, suite).write_text(
        json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    if classification != "pass":
        (report_dir / "reproducer.sh").write_text(
            "#!/bin/sh\n# Wave-6 reproducer for %s:%s (%s)\n%s\n"
            % (package, suite, classification, doc["reproducer"]),
            encoding="utf-8")
    return doc, 0 if classification == "pass" else 1


def parse_suite_report(path: Path) -> dict:
    """Load and validate one suite JSON; raise ``ValueError`` if invalid."""
    doc = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(doc, dict):
        raise ValueError("suite report must be a JSON object")
    missing = sorted(REQUIRED_SUITE_KEYS - set(doc))
    if missing:
        raise ValueError("suite report missing keys: " + ",".join(missing))
    if doc["classification"] not in TRIAGE_CLASSES:
        raise ValueError("unknown classification: "
                         + repr(doc["classification"]))
    return doc


def check_report_dir(report_dir: Path) -> list[str]:
    """Validate a Wave-6 report dir (empty means the gate passes).

    Every ``*.suite.json`` must be schema-valid with taxonomy-clean
    labels; a diverged (non-``pass``) suite must capture a non-empty
    reproducer line; ``w6-wave.json``, when present, must name exactly
    the suites on disk with matching counts.
    """
    problems: list[str] = []
    suites: dict[str, dict] = {}
    found = sorted(report_dir.glob("*.suite.json"))
    for path in found:
        try:
            doc = parse_suite_report(path)
        except (ValueError, OSError, json.JSONDecodeError) as exc:
            problems.append("bad-suite:%s:%s" % (path.name, exc))
            continue
        key = "%s:%s" % (doc["package"], doc["suite"])
        suites[key] = doc
        if doc["classification"] != "pass" and not doc["reproducer"]:
            problems.append("missing:reproducer:%s" % key)
        if "skip_count" in doc and (
                isinstance(doc["skip_count"], bool)
                or not isinstance(doc["skip_count"], int)
                or doc["skip_count"] < 0):
            problems.append("bad-suite:%s:skip_count-not-nonneg-int"
                            % path.name)
        # Zero fabricated passes: a receipt claiming ``pass`` must
        # carry both legs at exit 0, zero failures, and no timeout.
        if doc["classification"] == "pass" and (
                doc["native_rc"] != 0 or doc["target_rc"] != 0
                or doc["fail_count"] != 0 or doc["timed_out"]):
            problems.append("bad-suite:%s:fabricated-pass" % path.name)
    if not found:
        return problems + ["missing:suites"]
    wave_path = report_dir / "w6-wave.json"
    if wave_path.is_file():
        try:
            wave = json.loads(wave_path.read_text(encoding="utf-8"))
        except (OSError, json.JSONDecodeError) as exc:
            return problems + ["bad-json:w6-wave.json:%s" % exc]
        if not isinstance(wave, dict):
            return problems + ["bad-json:w6-wave.json:not-object"]
        wave_suites = wave.get("suites")
        if not isinstance(wave_suites, list):
            problems.append("missing:w6-wave.json:suites")
        elif sorted(wave_suites) != sorted(suites):
            problems.append("count:wave-suites-mismatch")
        counts: dict[str, int] = {}
        for doc in suites.values():
            bucket = doc["classification"]
            counts[bucket] = counts.get(bucket, 0) + 1
        if not isinstance(wave.get("counts"), dict) or dict(
                wave["counts"]) != counts:
            problems.append("count:wave-counts-mismatch")
    return problems


def run_wave(probe_dir: Path, work: Path, report_dir: Path, native_ghc: str,
             target_ghc: str, seed: str, timeout_secs: int,
             compile_timeout_secs: int,
             extra_sources: list[tuple[str, str, str, str]] | None = None,
             ghc_opts: tuple[str, ...] | list[str] = ()
             ) -> tuple[dict, int]:
    """Run the full Wave-6 corpus; write per-suite JSON + ``w6-wave.json``.

    ``extra_sources`` carries real upstream suites as
    ``(package, suite, source_path, profile)`` tuples; they run through
    the identical ``run_suite`` path with ``origin=upstream``.
    ``ghc_opts`` (a real suite's documented ``default-extensions`` /
    ``ghc-options``) is passed identically to both leg compiles of
    every suite in the wave, probes included (the pinned probes build
    cleanly with or without them). Returns ``(wave_doc, exit_code)``: 0
    when every suite passes.
    """
    sources = probe_sources()
    entries: list[tuple[str, str, Path, str, str]] = []
    for filename, package, suite, profile, _desc in W6_CORPUS:
        path = probe_dir / filename
        if not path.is_file():
            path.write_text(sources[filename], encoding="utf-8")
        entries.append((package, suite, path, profile, "probe"))
    for package, suite, src, profile in extra_sources or []:
        entries.append((package, suite, Path(src), profile, "upstream"))
    report_dir.mkdir(parents=True, exist_ok=True)
    worst = 0
    for package, suite, src, profile, origin in entries:
        try:
            _doc, code = run_suite(
                package, suite, src, native_ghc, target_ghc,
                work / ("%s-%s" % (package, suite)), report_dir, seed,
                timeout_secs, compile_timeout_secs, profile=profile,
                origin=origin, ghc_opts=ghc_opts)
        except (FileNotFoundError, ValueError) as exc:
            return ({"error": str(exc)}, 2)
        worst = max(worst, code)
    docs: dict[str, dict] = {}
    for path in sorted(report_dir.glob("*.suite.json")):
        # Note [B3 w6 single-pass wave read]: each suite report was
        # read and JSON-parsed three times (two key probes plus the
        # stored value); one parse feeds all three with identical keys.
        doc = parse_suite_report(path)
        docs["%s:%s" % (doc["package"], doc["suite"])] = doc
    counts: dict[str, int] = {}
    for doc in docs.values():
        counts[doc["classification"]] = counts.get(
            doc["classification"], 0) + 1
    wave = {
        "snapshot": "stackage-914",
        "wave": 6,
        "seed": seed,
        "suites": sorted(docs),
        "counts": counts,
        "problems": check_report_dir(report_dir),
    }
    (report_dir / "w6-wave.json").write_text(
        json.dumps(wave, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    wave["problems"] = check_report_dir(report_dir)
    (report_dir / "w6-wave.json").write_text(
        json.dumps(wave, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    if wave["problems"]:
        return wave, 1
    return wave, worst


def build_parser() -> argparse.ArgumentParser:
    """CLI parser for the Wave-6 differential driver."""
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--native-ghc", default="ghc")
    ap.add_argument("--target-ghc", default="jvm-unknown-java25-ghc")
    ap.add_argument("--seed", default="42")
    ap.add_argument("--timeout", type=int, default=60)
    ap.add_argument("--compile-timeout", type=int, default=300)
    sub = ap.add_subparsers(dest="command", required=True)

    e = sub.add_parser("emit-probes", help="write the pinned corpus")
    e.add_argument("--out", type=Path, required=True)

    r = sub.add_parser("run-suite", help="run one suite on both legs")
    r.add_argument("--package", required=True)
    r.add_argument("--suite", required=True)
    r.add_argument("--source", type=Path, required=True)
    r.add_argument("--profile", default="pure")
    r.add_argument("--origin", default="upstream")
    r.add_argument("--work", type=Path, required=True)
    r.add_argument("--report-dir", type=Path, required=True)
    r.add_argument("--ghc-opt", action="append", default=None,
                   help="extra GHC flag for both leg compiles "
                   "(repeatable as --ghc-opt=FLAG; e.g. "
                   "--ghc-opt=-XOverloadedStrings)")

    w = sub.add_parser("run-wave", help="run the Wave-6 corpus")
    w.add_argument("--probe-dir", type=Path, required=True)
    w.add_argument("--work", type=Path, required=True)
    w.add_argument("--report-dir", type=Path, required=True)
    w.add_argument("--extra-source", action="append", default=[],
                   help="real upstream suite as "
                   "package:suite:/path/to/Main.hs[:profile]")
    w.add_argument("--ghc-opt", action="append", default=None,
                   help="extra GHC flag for both leg compiles of every "
                   "suite (repeatable as --ghc-opt=FLAG; a real suite's "
                   "documented default-extensions / ghc-options)")

    c = sub.add_parser("check", help="validate a report dir")
    c.add_argument("--report-dir", type=Path, required=True)
    return ap


def parse_extra_source(spec: str) -> tuple[str, str, str, str]:
    """Parse an ``--extra-source`` spec (fail closed on malformed input)."""
    parts = spec.split(":")
    if len(parts) < 3:
        raise ValueError("bad --extra-source (want "
                         "package:suite:/path/to/Main.hs[:profile]): %s" % spec)
    package, suite = parts[0], parts[1]
    profile = parts[-1] if len(parts) > 3 else "pure"
    src = ":".join(parts[2:] if len(parts) == 3 else parts[2:-1])
    if not package or not suite or not src:
        raise ValueError("bad --extra-source (empty field): %s" % spec)
    return package, suite, src, profile


def main(argv: list[str] | None = None) -> int:
    """Entry point: dispatch emit-probes / run-suite / run-wave / check."""
    args = build_parser().parse_args(argv)
    if args.command == "emit-probes":
        manifest = emit_probes(args.out)
        print("emit-probes: wrote %d suites to %s"
              % (len(manifest["suites"]), args.out))
        return 0
    if args.command == "run-suite":
        try:
            _doc, code = run_suite(
                args.package, args.suite, args.source, args.native_ghc,
                args.target_ghc, args.work, args.report_dir, args.seed,
                args.timeout, args.compile_timeout,
                profile=args.profile, origin=args.origin,
                ghc_opts=args.ghc_opt or ())
        except (FileNotFoundError, ValueError) as exc:
            print("harness-error: %s" % exc)
            return 2
        for problem in check_report_dir(args.report_dir):
            print(problem)
        return code
    if args.command == "run-wave":
        try:
            extras = [parse_extra_source(spec)
                      for spec in args.extra_source]
        except ValueError as exc:
            print("harness-error: %s" % exc)
            return 2
        wave, code = run_wave(
            args.probe_dir, args.work, args.report_dir, args.native_ghc,
            args.target_ghc, args.seed, args.timeout, args.compile_timeout,
            extra_sources=extras, ghc_opts=args.ghc_opt or ())
        if "error" in wave:
            print("harness-error: %s" % wave["error"])
            return 2
        print("run-wave: suites=%d counts=%s problems=%s"
              % (len(wave["suites"]), json.dumps(wave["counts"], sort_keys=True),
                 wave["problems"]))
        return code
    if args.command == "check":
        problems = check_report_dir(args.report_dir)
        for problem in problems:
            print(problem)
        return 1 if problems else 0
    return 2


if __name__ == "__main__":
    sys.exit(main())
