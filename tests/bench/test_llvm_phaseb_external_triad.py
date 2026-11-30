# SPDX-License-Identifier: Apache-2.0
"""LLVM Phase-B external/FFI/boxing triad (slot6).

Covers the Batch-81 slot6 slice of ``native-hs/llvm/MstgToLlvmBitcode.hs``
plus the C-companion target link in
``scripts/run_canonical_multibackend.py``: out-of-line external calls
(``cycle1``/``head1`` error closures, ``Num Int`` dictionary methods,
unboxed ``Integer`` comparisons), general C downcalls (``ForeignStatic``
``ccall``), the tier-3 FFI suite helpers (``StablePtr#`` identity,
``keepAlive#``, ``atomicSwapMutVar#``, ``ForeignPtr`` finalizers), the
fixed-width word primop spellings, ``copyAddrToByteArray#``, list
``(++)``, and ``Double#``/``Float#`` boxing with widened box-family
unboxing.

INV-QUAL-007 triad: (+) probes pair byte-identical native/target
stdout on two canary seeds through the real pipeline (``opt
-passes=verify`` + ``clang`` link, zero Python at compile time);
(-) probes refuse or fail closed loudly and deterministically
(``createAdjustor`` wrapper traps, unknown C symbols fail the link,
``capi``/``dynamic``/prototype-drift refuse at ``emit-target``
(the pinned frontend has no ``interruptible`` spelling, so ``capi``
is the exercised unsupported-convention refusal, carried to the
backend through a system header), corrupt ``.bc``
never links); the regression probes
below failed before this slice at ``emit-target`` on llvm-pb
(``unknown callee (external calls unsupported)`` for ``cycle1``,
``$fNumInt_$c+``, ``integerNe#``; ``unsupported primop`` for
``makeStablePtr#``, ``plusWord32#``, ``copyAddrToByteArray#``;
``cannot infer result type`` for the ``++``-built ``$wlvl_sat``)
and pass after it.

Kept files: ``native-hs/mstg/MstgOptGeneral.hs`` and
``tests/bench/test_llvm_phaseb_35_next_triad.py`` are untouched by
this slice (slot7 owns the oracle path there).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb
LLVM_BACKEND = (REPO / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs")
RUNNER = REPO / "scripts" / "run_canonical_multibackend.py"
HARNESS_DIR = REPO / "benchmarks" / "harness"
SUITE_DIR = REPO / "benchmarks" / "suite"

COMPILE_TIMEOUT = 900
PROBE_TIMEOUT = 600
RUN_TIMEOUT = 300
LINK_TIMEOUT = 300

BC_MAGIC = b"BC\xc0\xde"

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"


def find_pinned_ghc() -> str:
    """The oracle must be the pinned GHC 9.14 (slot7 owns this path).

    Resolution order: ``PINNED_GHC`` env, the pinned Nix oracle path,
    then bare ``PATH`` (slot7 hardens the fallback there; this file
    only asserts the resolved oracle reports 9.14).
    """
    candidates = []
    env = os.environ.get("PINNED_GHC")
    if env:
        candidates.append(env)
    import glob as _glob
    candidates.extend(
        sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        candidates.append(which)
    if not candidates:
        raise AssertionError("no GHC found for the oracle leg")
    return candidates[0]


def find_clang() -> str:
    clang = shutil.which("clang")
    if clang is None:
        raise AssertionError("clang not on PATH (target link leg)")
    return clang


def llvm_tool(name: str) -> str:
    """Absolute path of an LLVM tool via ``LLVM_BIN``, or None."""
    bindir = Path(os.environ.get("LLVM_BIN", DEFAULT_LLVM_BIN))
    cand = bindir / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    found = shutil.which(name)
    if found is not None:
        return found
    raise AssertionError(f"missing LLVM tool {name}: no {cand} on disk "
                         f"plus opt via LLVM_BIN")


def run_capture(argv: list[str], timeout: int) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"command timed out after {timeout}s: {argv[0]}") from exc


def assert_pinned_ghc(test: unittest.TestCase, ghc: str) -> None:
    """The oracle must be the pinned GHC 9.14."""
    proc = run_capture([ghc, "--version"], 60)
    test.assertIn("9.14",
                  (proc.stdout or b"").decode("utf-8", "replace"),
                  msg="oracle is not the pinned GHC 9.14")


def build_native(ghc: str, source: Path, harness: Path, src_inc: Path,
                 work: Path, tag: str,
                 extra: tuple[Path, ...] = ()) -> tuple[Path,
                                                        subprocess.CompletedProcess]:
    """Compile one probe natively (``extra`` C sources link in)."""
    work.mkdir(parents=True, exist_ok=True)
    exe = work / tag
    argv = ([ghc, "-O2", str(source)]
            + [str(p) for p in extra]
            + ["-i" + str(harness), "-i" + str(src_inc),
               "-I" + str(src_inc), "-o", str(exe)])
    return exe, run_capture(argv, COMPILE_TIMEOUT)


def compile_target(compiler: str, target: str, source: Path, work: Path,
                   tag: str) -> tuple[Path, subprocess.CompletedProcess]:
    work.mkdir(parents=True, exist_ok=True)
    artifact = work / tag
    argv = [compiler, "--target", target, "--source", str(source),
            "--harness-dir", str(HARNESS_DIR), "--out", str(artifact),
            "--workdir", str(work / (tag + ".work"))]
    return artifact, run_capture(argv, COMPILE_TIMEOUT)


def link_target(test: unittest.TestCase, clang: str, artifact: Path,
                work: Path, tag: str,
                extra: tuple[Path, ...] = (),
                inc: Path | None = None) -> Path:
    """Link one target ``.bc`` (+ C companions, mirroring the runner)."""
    exe = work / tag
    argv = ([clang, str(artifact)] + [str(p) for p in extra]
            + ([f"-I{inc}"] if inc is not None else [])
            + ["-o", str(exe)])
    proc = run_capture(argv, LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="clang link of target .bc failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    return exe


def run_live_parity(test: unittest.TestCase, compiler: str, ghc: str,
                    clang: str, opt: str, source: Path, src_inc: Path,
                    work: Path, params: dict[str, int], exe_tag: str,
                    extra: tuple[Path, ...] = ()) -> None:
    """Compile one source natively and to llvm-pb, verify the ``.bc``,
    link (+ C companions), and prove byte-identical stdout on both
    canary seeds (INV-TEST-004)."""
    src_hash = cmb.sha256_file(source)
    test.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
    assert_pinned_ghc(test, ghc)
    native_exe, proc = build_native(ghc, source, HARNESS_DIR, src_inc,
                                    work, f"native-{exe_tag}", extra)
    test.assertEqual(proc.returncode, 0,
                     msg="pinned ghc -O2 failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    artifact, proc = compile_target(compiler, "llvm-pb", source,
                                    work, f"{exe_tag}.bc")
    test.assertEqual(proc.returncode, 0,
                     msg="target compile failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    test.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
    proc = run_capture([opt, "-passes=verify", str(artifact),
                        "-o", str(work / f"{exe_tag}.verified.bc")],
                       LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="opt -passes=verify failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    target_exe = link_target(test, clang, artifact, work,
                             f"target-{exe_tag}", extra, src_inc)
    seed2 = cmb.canary_seed(1)
    test.assertNotEqual(1, seed2)
    native_out: dict[int, bytes] = {}
    target_out: dict[int, bytes] = {}
    for seed in (1, seed2):
        argv = (cmb.build_argv(params, 3, 1, seed)
                + [f"--metrics-out={work / f'n-{exe_tag}-{seed}.txt'}"])
        got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
        test.assertEqual(got.returncode, 0,
                         msg=f"native execution failed seed={seed}")
        native_out[seed] = got.stdout or b""
        argv = (cmb.build_argv(params, 3, 1, seed)
                + [f"--metrics-out={work / f't-{exe_tag}-{seed}.txt'}"])
        got = run_capture([str(target_exe)] + argv, RUN_TIMEOUT)
        test.assertEqual(got.returncode, 0,
                         msg="target execution failed "
                         f"seed={seed} (rc={got.returncode})")
        target_out[seed] = got.stdout or b""
        test.assertEqual(target_out[seed], native_out[seed],
                         msg=f"stdout differs seed={seed}: "
                         f"native {len(native_out[seed])}B vs "
                         f"target {len(target_out[seed])}B; "
                         "no ratio may be paired")
        test.assertNotEqual(target_out[seed], b"",
                            msg="empty target stdout")
        test.assertNotEqual(native_out[seed], b"",
                            msg="empty native stdout")
    test.assertNotEqual(native_out[1], native_out[seed2],
                        msg="oracle stdout constant across seeds: "
                        "seeded canary is required")


class PhaseBExternalContractTests(unittest.TestCase):
    """Source contract: the new lowerings exist and stay general.

    Failing-first history: the pre-fix tree refused the regression
    probes at ``emit-target`` on llvm-pb (``unknown callee (external
    calls unsupported)`` naming ``cycle1``/``head1``,
    ``$fNumInt_$c+``, ``integerNe#``; ``unsupported primop`` naming
    ``makeStablePtr#``, ``plusWord32#``, ``copyAddrToByteArray#``;
    ``cannot infer result type (type_reps missing)`` for the
    ``++``-built ``$wlvl_sat``). The symbol/Note checks below fail
    there and pass here.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_external_notes_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        for note in ("Note [Empty-List Error Closures]",
                     "Note [Num Int Methods]",
                     "Note [Fixed-Width Word Arithmetic]",
                     "Note [General C Foreign Calls]",
                     "Note [Stable Pointers Without a Collector]",
                     "Note [ForeignPtr Finalizers]",
                     "Note [List Append]",
                     "Note [Box Family Unboxing]"):
            self.assertIn(note, src, msg=f"missing {note}")
        for stem in ('"cycle1"', '"head1"',
                     '"$fNumInt_$c+"', '"$fNumInt_$cfromInteger"',
                     '"integerNe#"', '"integerGe#"',
                     '"plusWord32#"', '"timesWord32#"',
                     '"uncheckedShiftL64#"',
                     '"copyAddrToByteArray#"',
                     '"makeStablePtr#"', '"deRefStablePtr#"',
                     '"keepAlive#"', '"atomicSwapMutVar#"',
                     '"finalizeWeak#"',
                     '"$waddForeignPtrConcFinalizer"',
                     '"addForeignPtrConcFinalizer2"',
                     '"createAdjustor"',
                     '"noteForeignDecl"', '"foreignDecl"'):
            self.assertIn(stem, src,
                          msg=f"missing external stem: {stem}")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name/symbol special-casing (INV-QUAL-006): no
        # benchmark id or bench-local C symbol may appear as a code
        # literal on the canonical path. The general FFI labels are
        # defined by role (``createAdjustor`` is the GHC RTS wrapper
        # entry point, refused by shape), never by benchmark.
        quoted = re.compile(
            r'"(?:mvar-pingpong|exception-catch-unwind|thread-ring|'
            r'ffi-downcall-upcall|stm-contended-bank|bernoulli|'
            r'bignum-arith-show|fib|tak|collatz|nqueens|wheel-sieve1|'
            r'integer-divmod|bytestring-builder-binary|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'incremental-ast-transform|lsm-sorted-run-merge|'
            r'bench_transform|bench_call_cb|ffi_helper)"')
        for path in (LLVM_BACKEND, RUNNER):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")

    def test_notes_cross_referenced(self) -> None:
        # Every new Note the contract names must have its ``See Note``
        # back-link (mechanical Note discipline, INV-QUAL-004).
        src = self._read(LLVM_BACKEND)
        for title in ("Empty-List Error Closures", "Num Int Methods",
                      "Fixed-Width Word Arithmetic",
                      "General C Foreign Calls",
                      "Stable Pointers Without a Collector",
                      "ForeignPtr Finalizers", "List Append",
                      "Box Family Unboxing"):
            self.assertIn(f"Note [{title}]", src)
            self.assertIn(f"See Note [{title}]", src,
                          msg=f"dangling Note [{title}]")


PROBE_INT_CMP = r"""{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import GHC.Exts (Int (..))
-- Regression: unboxed Integer comparisons (the integer-divmod
-- shape). Reconstruction and sign\/bound guards over computed
-- Integers route through unboxed (#) comparisons; the pre-fix
-- tree refused ``integerNe#``/``integerGe#`` as unknown external
-- callees.
kernel :: Integer -> Int -> IO Int
kernel n seed = go n (fromIntegral (1 + (seed `mod` 251))) 0
  where
    -- The counter is the sample seed modulo 251 (1..251 iterations):
    -- raw sample seeds are ~500K, and a lazy half-million-deep
    -- accumulator chain overflows the fixed native stack long before
    -- any lowering is at fault (the suite cells use strict folds for
    -- the same reason). The bound keeps every lowering below
    -- (quotRem/divMod pairs, unboxed (#) guards, fromIntegral) while
    -- samples stay seeded (k differs per seed).
    go :: Integer -> Integer -> Int -> IO Int
    go m k acc
      | k <= 0 = pure acc
      | otherwise =
          let (q, r) = m `quotRem` k
              (q2, mo) = m `divMod` k
          in if q * k + r /= m || q2 * k + mo /= m
             then go (q + r) (k - 1) (acc + 1)
             else if abs mo >= abs k || (mo /= 0 && signum mo /= signum k)
                  then go q (k - 1) acc
                  else go (q + q2) (k - 1) (acc + fromIntegral (r `mod` 7))
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel (fromIntegral n ^ (2 :: Int)) seed
main :: IO ()
main = runBenchmark "ext-intcmp" prepare
"""

PROBE_PARTIAL_WORKERS = r"""{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
-- Regression: ``cycle``/``head`` over opaque lists keep the
-- unexported empty-list workers (``cycle1``/``head1``) as
-- out-of-line calls; the pre-fix tree refused them as unknown
-- external callees.
{-# NOINLINE seeds #-}
seeds :: Int -> [Int]
seeds s = [s, s + 1]
kernel :: Int -> Int -> IO Int
kernel n seed =
  pure (sum (take n (cycle (seeds seed))) + head (seeds n))
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-partial" prepare
"""

PROBE_NUMINT_DICT = r"""{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
-- Regression: the seed-carrying accumulator stays a boxed-Int
-- ``$fNumInt_$c+`` call under -O2 (the wheel-sieve1 shape); the
-- pre-fix tree refused it as an unknown external callee.
spin :: [Int] -> Int -> [Int]
spin [] _ = []
spin (x : xs) n = n : spin xs (n + x)
kernel :: Int -> Int -> IO Int
kernel n seed = pure (sum (take n (spin (cycle [1, 2, 3]) seed)))
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-numint" prepare
"""

PROBE_COPY_ADDR = r"""{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import GHC.Exts (Int (..), MutableByteArray#, copyAddrToByteArray#,
                 newByteArray#, unsafeFreezeByteArray#, indexWord8Array#,
                 word2Int#, word8ToWord#, ByteArray#)
import GHC.Types (IO (..))
-- Regression: small-BigNat literal decoding copies from a static
-- string address (the bignum-arith-show shape); the pre-fix tree
-- refused ``copyAddrToByteArray#`` as an unsupported primop.
kernel :: Int -> Int -> IO Int
kernel n seed = IO $ \s -> case newByteArray# 8# s of
  (# s1, mba #) -> case copyAddrToByteArray# "litmus01"# mba 0# 8# s1 of
    s2 -> case unsafeFreezeByteArray# mba s2 of
      (# s3, arr #) -> (# s3, decode arr n seed #)
  where
    decode :: ByteArray# -> Int -> Int -> Int
    decode arr m k = go 0 0
      where
        go :: Int -> Int -> Int
        go i acc
          | i >= 8 = acc + m + k
          | otherwise = case indexWord8Array# arr i# of
              w -> go (i + 1) (acc + I# (word2Int# (word8ToWord# w)))
          where (I# i#) = i
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-copyaddr" prepare
"""

PROBE_WORD32 = r"""{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import GHC.Exts (plusWord32#, timesWord32#)
import GHC.Word (Word32 (..))
-- Regression: the fixed-width Word32# arithmetic spellings (the
-- FFI haskellFn shape); the pre-fix tree refused ``plusWord32#``
-- and ``timesWord32#`` as unsupported primops. The NOINLINE
-- barrier keeps the out-of-line call (which lowers generically)
-- while the body keeps the primop spellings.
{-# NOINLINE haskellFn #-}
haskellFn :: Word32 -> Word32 -> Word32
haskellFn (W32# a) (W32# b) =
  W32# (plusWord32# (timesWord32# a b) (plusWord32# a b))
kernel :: Int -> Int -> IO Int
kernel n seed = pure (fromIntegral (go (fromIntegral seed) n))
  where
    go :: Word32 -> Int -> Word32
    go acc 0 = acc
    go acc k = go (haskellFn acc (fromIntegral (n + k))) (k - 1)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-word32" prepare
"""

PROBE_STABLEPTR = r"""{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import GHC.Exts (StablePtr#, makeStablePtr#, deRefStablePtr#)
import GHC.Types (IO (..))
-- Regression: stable-pointer round-trips (the wrapper-argument
-- shape minus the RTS trampoline); the pre-fix tree refused
-- ``makeStablePtr#`` as an unsupported primop.
kernel :: Int -> Int -> IO Int
kernel n seed = IO $ \s -> case makeStablePtr# (seed + n) s of
  (# s1, sp #) -> case deRefStablePtr# sp s1 of
    (# s2, v #) -> (# s2, v + n #)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-stableptr" prepare
"""

PROBE_APPEND = r"""{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
-- Regression: general [Char] append surviving -O2 (the
-- bytestring error-message shape); the pre-fix tree could not
-- infer the result type of the ``++``-built floated closure. The
-- NOINLINE consumer keeps list fusion from rewriting the ``++``
-- away (verified on the pinned GHC STG); the checksum is explicit
-- tail recursion, never the ``length`` wrapper (which would route
-- through a different entry point than the ``++`` under test).
{-# NOINLINE checksumStr #-}
checksumStr :: String -> Int
checksumStr = checksumGo 0
checksumGo :: Int -> String -> Int
checksumGo acc [] = acc
checksumGo acc (_ : xs) = checksumGo (acc + 1) xs
build :: Int -> Int -> String
build n seed = case show (seed * 1000003 + n) of s -> s ++ s
kernel :: Int -> Int -> IO Int
kernel n seed = pure (checksumStr (build n seed) + seed)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 30
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-append" prepare
"""

PROBE_FOREIGNPTR = r"""{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.IORef (newIORef, modifyIORef', readIORef)
import Foreign.Concurrent (newForeignPtr)
import Foreign.ForeignPtr (finalizeForeignPtr, touchForeignPtr,
                           withForeignPtr)
import Foreign.Ptr (nullPtr)
-- Regression: ForeignPtr with a Haskell finalizer run
-- synchronously through finalizeForeignPtr (the FFI finalize
-- shape); the pre-fix tree refused the finalizer workers and
-- StablePtr#. The withForeignPtr body result is threaded into the
-- kernel value: the state-erased @(# s, x #)@ continuation must
-- return @x@, never a heap pair object whose word lane reads 0
-- (observed live through @keepAlive#@).
kernel :: Int -> Int -> IO Int
kernel n seed = do
  count <- newIORef (0 :: Int)
  fp <- newForeignPtr nullPtr (modifyIORef' count (+ 1))
  total <- withForeignPtr fp (\_ -> pure (n + seed))
  finalizeForeignPtr fp
  touchForeignPtr fp
  k <- readIORef count
  pure (total + k * 1000000 + seed)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-foreignptr" prepare
"""

PROBE_BOXFAMILY = r"""{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import GHC.Exts (Double (..), Word (..), Int (..))
import Data.Word (Word32, Word64)
-- Regression: multi-word box families (W64#/D# unboxing and
-- arithmetic); the pre-fix tree accepted only I#/W# boxes when
-- unboxing to first order.
kernel :: Int -> Int -> IO Int
kernel n seed =
  let w = fromIntegral (seed + 1) :: Word64
      d = fromIntegral (n + seed) :: Double
      w' = w * 6364136223846793005 + 1442695040888963407
      d' = d * 1.5 + 0.25
  in pure (fromIntegral w' + round d' + n)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-boxfamily" prepare
"""

PROBE_FFI_C = r"""/* SPDX-License-Identifier: Apache-2.0 */
#include "ext-ffi_helper.h"
#include <stdint.h>
uint32_t ext_double_add(uint32_t x) {
  return (x * 3u + 7u) & 0xFFFFFFFFu;
}
uint32_t ext_combine(uint32_t a, uint32_t b) {
  return (a + 2u * b + 1u) & 0xFFFFFFFFu;
}
"""

PROBE_FFI_H = r"""/* SPDX-License-Identifier: Apache-2.0 */
#ifndef EXT_FFI_HELPER_H
#define EXT_FFI_HELPER_H
#include <stdint.h>
uint32_t ext_double_add(uint32_t x);
uint32_t ext_combine(uint32_t a, uint32_t b);
#endif
"""

PROBE_FFI_HS = r"""{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word32)
-- Regression: general C downcalls (unsafe and safe) against an
-- allowlisted companion (the FFI downcall shape); the pre-fix tree
-- refused every ForeignStatic label but the clock.
foreign import ccall unsafe "ext_double_add" c_double_add
  :: Word32 -> IO Word32
foreign import ccall safe "ext_combine" c_combine
  :: Word32 -> Word32 -> IO Word32
kernel :: Int -> Int -> IO Int
kernel n seed = do
  let loop acc 0 = pure acc
      loop acc k = do
        a <- c_double_add (fromIntegral (seed + k))
        b <- c_combine a (fromIntegral (n + k))
        loop (acc + fromIntegral b) (k - 1)
  loop 0 8
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-ffi" prepare
"""


def _write_probe(work: Path, name: str, hs: str,
                 c_src: str | None = None,
                 h_src: str | None = None) -> tuple[Path, tuple[Path, ...]]:
    work.mkdir(parents=True, exist_ok=True)
    src = work / f"{name}.hs"
    src.write_text(hs, encoding="utf-8")
    extra: list[Path] = []
    if c_src is not None:
        c = work / f"{name}_helper.c"
        c.write_text(c_src, encoding="utf-8")
        extra.append(c)
    if h_src is not None:
        h = work / f"{name}_helper.h"
        h.write_text(h_src, encoding="utf-8")
    return src, tuple(extra)


class PhaseBExternalLiveParityTests(unittest.TestCase):
    """(+) live legs: each regression probe pairs byte-identical
    native/target stdout on both canary seeds through the real
    pipeline (``opt -passes=verify`` + ``clang`` link)."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="ext-triad-"))
        self.compiler = str(REPO / ".build" / "native-cli" / "bin"
                            / "canonical-multibackend-compile")
        if not Path(self.compiler).is_file():
            self.skipTest("canonical-multibackend-compile not built")
        self.ghc = find_pinned_ghc()
        self.clang = find_clang()
        self.opt = llvm_tool("opt")

    def _parity(self, name: str, hs: str, params: dict[str, int],
                c_src: str | None = None,
                h_src: str | None = None) -> None:
        work = self.tmp / name
        src, extra = _write_probe(work, name, hs, c_src, h_src)
        run_live_parity(self, self.compiler, self.ghc, self.clang,
                        self.opt, src, work, work / "run",
                        params, name, extra)

    def test_live_int_cmp(self) -> None:
        self._parity("ext-intcmp", PROBE_INT_CMP, {"n": 120})

    def test_live_partial_workers(self) -> None:
        self._parity("ext-partial", PROBE_PARTIAL_WORKERS, {"n": 120})

    def test_live_numint_dict(self) -> None:
        self._parity("ext-numint", PROBE_NUMINT_DICT, {"n": 120})

    def test_live_copy_addr(self) -> None:
        self._parity("ext-copyaddr", PROBE_COPY_ADDR, {"n": 120})

    def test_live_word32(self) -> None:
        self._parity("ext-word32", PROBE_WORD32, {"n": 120})

    def test_live_stableptr(self) -> None:
        self._parity("ext-stableptr", PROBE_STABLEPTR, {"n": 120})

    def test_live_append(self) -> None:
        self._parity("ext-append", PROBE_APPEND, {"n": 12})

    def test_live_foreignptr(self) -> None:
        self._parity("ext-foreignptr", PROBE_FOREIGNPTR, {"n": 120})

    def test_live_boxfamily(self) -> None:
        self._parity("ext-boxfamily", PROBE_BOXFAMILY, {"n": 120})

    def test_live_ffi_downcalls(self) -> None:
        self._parity("ext-ffi", PROBE_FFI_HS, {"n": 120},
                     PROBE_FFI_C, PROBE_FFI_H)


class PhaseBExternalGuardTests(unittest.TestCase):
    """(+) canonical guards: the unblocked suite cells pair through
    the real multibackend runner (single seed, smoke iterations).
    The ``callback`` variant has no RTS trampoline support and must
    fail loudly (nonzero, empty stdout), never pair.
    """

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="ext-guard-"))
        self.compiler = str(REPO / ".build" / "native-cli" / "bin"
                            / "canonical-multibackend-compile")
        if not Path(self.compiler).is_file():
            self.skipTest("canonical-multibackend-compile not built")
        self.ghc = find_pinned_ghc()

    def _run_cells(self, benchmarks: list[str]) -> dict:
        out = self.tmp / "receipt.json"
        argv = [sys.executable,
                str(REPO / "scripts" / "run_canonical_multibackend.py"),
                "--suite", str(SUITE_DIR),
                "--harness-dir", str(HARNESS_DIR),
                "--compiler", self.compiler, "--ghc", self.ghc,
                "--targets", "llvm-pb",
                "--benchmarks", ",".join(benchmarks),
                "--tiers", "tier1,tier2,tier3",
                "--iterations", "1", "--warmup", "0", "--seed", "1",
                "--timeout", "600",
                "--out", str(out)]
        proc = run_capture(argv, COMPILE_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         msg="runner failed: "
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:2000])
        import json as _json
        return _json.loads(out.read_text(encoding="utf-8"))

    def test_guards_pair(self) -> None:
        receipt = self._run_cells(["nqueens", "integer-divmod",
                                   "wheel-sieve1", "bignum-arith-show",
                                   "bytestring-builder-binary"])
        records = receipt.get("cells", [])
        by_variant = {(r.get("benchmark"), r.get("variant")): r
                      for r in records
                      if r.get("target") == "llvm-pb"}
        expected = [("nqueens", "default"),
                    ("integer-divmod", "default"),
                    ("wheel-sieve1", "default"),
                    ("bignum-arith-show", "arith"),
                    ("bignum-arith-show", "show"),
                    ("bignum-arith-show", "sentinel-t22671"),
                    ("bytestring-builder-binary", "default")]
        for key in expected:
            self.assertIn(key, by_variant, msg=f"missing cell {key}")
            rec = by_variant[key]
            self.assertEqual(rec.get("status"), "paired",
                             msg=f"cell {key} not ok: "
                             f"{rec.get('status')} "
                             f"{str(rec.get('note'))[:500]}")

    def test_ffi_downcall_cells_pair_callback_fails_loud(self) -> None:
        receipt = self._run_cells(["ffi-downcall-upcall"])
        records = receipt.get("cells", [])
        by_variant = {(r.get("benchmark"), r.get("variant")): r
                      for r in records
                      if r.get("target") == "llvm-pb"}
        for variant in ("unsafe-downcall", "safe-downcall",
                        "foreignptr-finalize"):
            key = ("ffi-downcall-upcall", variant)
            self.assertIn(key, by_variant, msg=f"missing cell {key}")
            rec = by_variant[key]
            self.assertEqual(rec.get("status"), "paired",
                             msg=f"cell {key} not ok: "
                             f"{rec.get('status')} "
                             f"{str(rec.get('note'))[:500]}")
        key = ("ffi-downcall-upcall", "callback")
        self.assertIn(key, by_variant, msg="missing callback cell")
        rec = by_variant[key]
        self.assertNotEqual(rec.get("status"), "ok",
                            msg="callback variant paired without an "
                            "RTS trampoline: silent miscompile")
        self.assertEqual(rec.get("status"), "target-execute-failed",
                      msg=f"callback failure is not a loud closed "
                      f"state: {rec.get('status')}")


class PhaseBExternalNegativeTests(unittest.TestCase):
    """(-) closed-failure legs: gaps refuse loudly and deterministically."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="ext-neg-"))
        self.compiler = str(REPO / ".build" / "native-cli" / "bin"
                            / "canonical-multibackend-compile")
        if not Path(self.compiler).is_file():
            self.skipTest("canonical-multibackend-compile not built")
        self.ghc = find_pinned_ghc()
        self.clang = find_clang()
        self.opt = llvm_tool("opt")

    def _compile_only(self, name: str, hs: str) -> tuple[
            Path, subprocess.CompletedProcess]:
        work = self.tmp / name
        src, _ = _write_probe(work, name, hs)
        return compile_target(self.compiler, "llvm-pb", src,
                              work / "run", f"{name}.bc")

    def test_negative_wrapper_traps(self) -> None:
        # ``wrapper`` imports need an RTS trampoline: the call site
        # traps (no ``createAdjustor`` symbol is ever referenced, so
        # the link succeeds) and the executed program aborts
        # nonzero with empty stdout.
        hs = r"""{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word32)
import Foreign.Ptr (FunPtr)
foreign import ccall "wrapper" mkCb :: (Word32 -> IO Word32)
  -> IO (FunPtr (Word32 -> IO Word32))
foreign import ccall safe "ext_missing_cb" runCb
  :: FunPtr (Word32 -> IO Word32) -> Word32 -> IO Word32
kernel :: Int -> Int -> IO Int
kernel _ seed = do
  cb <- mkCb (pure . (+ 1))
  r <- runCb cb (fromIntegral seed)
  pure (fromIntegral r)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-wrapneg" prepare
"""
        work = self.tmp / "wrapneg"
        src, extra = _write_probe(
            work, "wrapneg", hs,
            r"""/* SPDX-License-Identifier: Apache-2.0 */
#include <stdint.h>
#include <stdlib.h>
/* Unreachable if the wrapper call site traps first (asserted
   below): calling a Haskell closure from C needs an RTS
   trampoline this backend cannot synthesize. */
uint32_t ext_missing_cb(void *f, uint32_t x) {
  (void) f;
  (void) x;
  abort();
  return 0;
}
""")
        artifact, proc = compile_target(self.compiler, "llvm-pb", src,
                                        work / "run", "wrapneg.bc")
        self.assertEqual(proc.returncode, 0,
                         msg="wrapper probe should compile (trap at "
                         "the call site): "
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1500])
        proc = run_capture([self.opt, "-passes=verify", str(artifact),
                            "-o", str(work / "wrapneg.verified.bc")],
                           LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         msg="trapped wrapper .bc must still verify")
        exe = link_target(self, self.clang, artifact, work / "run",
                          "target-wrapneg", extra)
        got = run_capture([str(exe), "--seed", "1",
                           f"--metrics-out={work / 'm.txt'}"], RUN_TIMEOUT)
        self.assertNotEqual(got.returncode, 0,
                            msg="executed wrapper import must abort")
        self.assertEqual(got.stdout or b"", b"",
                         msg="aborted run must emit no stdout")

    def test_negative_unknown_ffi_label_link_fails(self) -> None:
        # The backend cannot know which C symbols exist: it emits a
        # well-formed declaration + call, and the C toolchain fails
        # the link loudly (undefined symbol), never a fabricated run.
        hs = r"""{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word32)
foreign import ccall unsafe "ext_symbol_that_does_not_exist_xyz" c_missing
  :: Word32 -> IO Word32
kernel :: Int -> Int -> IO Int
kernel n seed = do
  r <- c_missing (fromIntegral (seed + n))
  pure (fromIntegral r)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-missing" prepare
"""
        work = self.tmp / "missing"
        src, _ = _write_probe(work, "missing", hs)
        artifact, proc = compile_target(self.compiler, "llvm-pb", src,
                                        work / "run", "missing.bc")
        self.assertEqual(proc.returncode, 0,
                         msg="unknown-label probe should compile: "
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1500])
        proc = run_capture([self.opt, "-passes=verify", str(artifact),
                            "-o", str(work / "missing.verified.bc")],
                           LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         msg="well-formed unknown-label .bc verifies")
        proc = run_capture([self.clang, str(artifact), "-o",
                            str(work / "target-missing")], LINK_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            msg="link must fail on the undefined "
                            "C symbol")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn("ext_symbol_that_does_not_exist_xyz", err,
                      msg="link failure must name the missing symbol")

    def test_negative_capi_refused(self) -> None:
        # The pinned frontend has no ``interruptible`` spelling (it is
        # a parse error there), so ``capi`` is the exercised
        # unsupported-convention refusal at ``emit-target``. The
        # spelling must clear GHC's own phases first: a project-local
        # header dies in GHC's C phase (``ext.h file not found``)
        # before the backend ever sees the import, so the probe names
        # a system header (``stdlib.h abs``), which compiles through
        # GHC and refuses loudly at ``emit-target`` instead.
        hs = r"""{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE CApiFFI #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Int (Int32)
foreign import capi unsafe "stdlib.h abs" c_capi
  :: Int32 -> IO Int32
kernel :: Int -> Int -> IO Int
kernel n seed = do
  r <- c_capi (fromIntegral (seed + n))
  pure (fromIntegral r + n)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-conv" prepare
"""
        _, proc = self._compile_only("conv", hs)
        self.assertNotEqual(proc.returncode, 0,
                            msg="capi FFI must refuse")
        err = (proc.stdout or b"").decode("utf-8", "replace") \
            + (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn("foreign static calls unsupported", err)

    def test_negative_dynamic_refused(self) -> None:
        hs = r"""{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word32)
import Foreign.Ptr (FunPtr, nullFunPtr)
foreign import ccall "dynamic" c_dyn
  :: FunPtr (Word32 -> IO Word32) -> Word32 -> IO Word32
kernel :: Int -> Int -> IO Int
kernel n seed = do
  r <- c_dyn nullFunPtr (fromIntegral (seed + n))
  pure (fromIntegral r + n)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-dyn" prepare
"""
        _, proc = self._compile_only("dyn", hs)
        self.assertNotEqual(proc.returncode, 0,
                            msg="dynamic FFI must refuse")
        err = (proc.stdout or b"").decode("utf-8", "replace") \
            + (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn("foreign dynamic calls unsupported", err)

    def test_negative_prototype_drift_refused(self) -> None:
        # One C label with two different prototypes in one module is
        # a drift failure at emit-target, never a silent merge.
        hs = r"""{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word32)
import Data.Word (Word32, Word64)
foreign import ccall unsafe "ext_drift_sym" c_drift32
  :: Word32 -> IO Word32
foreign import ccall unsafe "ext_drift_sym" c_drift64
  :: Word64 -> IO Word64
kernel :: Int -> Int -> IO Int
kernel n seed = do
  a <- c_drift32 (fromIntegral (seed + n))
  b <- c_drift64 (fromIntegral (seed + n))
  pure (fromIntegral a + fromIntegral b)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-drift" prepare
"""
        _, proc = self._compile_only("drift", hs)
        self.assertNotEqual(proc.returncode, 0,
                            msg="prototype drift must refuse")
        err = (proc.stdout or b"").decode("utf-8", "replace") \
            + (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn("prototype drift", err)

    def test_negative_corrupt_bc_never_links(self) -> None:
        work = self.tmp / "corrupt"
        src, _ = _write_probe(work, "corrupt", PROBE_STABLEPTR)
        artifact, proc = compile_target(self.compiler, "llvm-pb", src,
                                        work / "run", "corrupt.bc")
        self.assertEqual(proc.returncode, 0,
                         msg="stableptr probe should compile: "
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1500])
        raw = bytearray(artifact.read_bytes())
        self.assertGreater(len(raw), 64)
        raw[32] ^= 0xFF
        bad = work / "corrupt-flipped.bc"
        bad.write_bytes(bytes(raw))
        proc = run_capture([self.opt, "-passes=verify", str(bad),
                            "-o", str(work / "corrupt.verified.bc")],
                           LINK_TIMEOUT)
        if proc.returncode == 0:
            proc = run_capture([self.clang, str(bad), "-o",
                                str(work / "target-corrupt")],
                               LINK_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                msg="corrupt .bc linked: the gate "
                                "must fail closed")

