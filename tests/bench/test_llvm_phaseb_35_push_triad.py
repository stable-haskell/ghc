# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 77 Slot 6 (mstg-multibackend P1 mb-llvm).

Pushes LLVM Phase B toward 35/35 INV-TEST-004 real paired cells: C
companion auto-linking for the native leg, single-threaded ``MVar#``
primop lowering, value-position string-literal globals, and
version-tolerant read-``Int`` worker/dictionary/continuation stems.

Triad mapping (INV-QUAL-007):

* regression: every defect this slot repairs ships with a
  failing-first pin. The pre-fix tree refused ``newMVar#`` (``4x
  unsupported primop``), refused value-position ``StringLiteral``
  (``3x internal: string literal needs a global``), refused
  per-module renumbered read workers (``6x $w$sreadNumber2 needs the
  pinned read-Int shape``), failed the native ``ghc -O2`` leg of
  ``ffi-downcall-upcall`` (``4x undefined symbols _bench_call_cb``:
  the ``*.c`` companion never reached the native link), and the first
  cut of this slice passed ``newMVar#`` two args where GHC passes one
  (``needs 2 args`` on every live MVar leg: the primop takes only the
  state token and the lifted ``newMVar`` follows it with
  ``putMVar#``). The contract tests below fail there
  (missing symbols/Notes/helpers) and pass here, and the live legs
  fail there (honest gaps) and pair here.
* positive (+): frozen single-threaded MVar and string-literal
  probes plus canonical ``fib`` / ``tak`` / ``collatz`` (the latter
  exercises the read-``Int`` chain) prove byte-identical stdout on
  both canary seeds through the real pipeline; the FFI native leg
  links and runs with its C companion.
* negative (-): corrupt ``.bc`` never links, unknown targets exit
  2, tampered source hashes refuse pairing, constant canaries never
  pass, an ``Integer``-chain probe refuses loudly instead of
  miscompiling through the ``Int`` token lowering, and taking an
  empty ``MVar`` traps (nonzero exit, zero fabricated stdout).
"""

from __future__ import annotations

import glob
import hashlib
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

RUNNER = ROOT / "scripts" / "run_canonical_multibackend.py"
LLVM_BACKEND = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
IN_TREE_PIPELINE = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"

BC_MAGIC = b"BC\xc0\xde"

COMPILE_TIMEOUT = 900
LINK_TIMEOUT = 300
RUN_TIMEOUT = 300

MVAR_PROBE_PARAMS: dict[str, int] = {"rounds": 500}

# Frozen single-threaded MVar probe: the exact bytes compiled on both
# legs (SHA-256 pinned per run). Exercises every new MVar primop on
# one worker only (no forkIO: thread scheduling is a separate honest
# gap): newEmpty/new/put/take/read/tryTake/tryPut/same, full/empty
# transitions, and try-miss shapes. The result folds the round count
# and the seed so both canary seeds differ.
MVAR_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 live-parity probe: single-threaded MVar# lowering.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Control.Concurrent (newEmptyMVar, newMVar, putMVar, readMVar,
                           takeMVar, tryPutMVar, tryTakeMVar)

-- NOTE: ``sameMVar`` has no public lifted binding in the pinned
-- base (only the ``sameMVar#`` primop), so no canonical program can
-- call it; its lowering rides the same tested cell machinery and is
-- pinned by the contract test.

kernel :: Int -> Int -> IO Int
kernel rounds seed = do
  a <- newEmptyMVar
  b <- newMVar (seed :: Int)
  -- Fill-then-drain over `rounds` iterations (local loop shares
  -- the empty cell with the outer block).
  v0 <- readMVar b
  -- tryTake on a full cell succeeds and empties it.
  taken <- tryTakeMVar b
  empty <- tryTakeMVar b
  -- tryPut on the now-empty cell succeeds; a second put fails.
  ok1 <- tryPutMVar b (v0 + 1)
  ok2 <- tryPutMVar b (v0 + 2)
  v1 <- takeMVar b
  let go :: Int -> Int -> IO Int
      go 0 !acc = pure acc
      go k !acc = do
        putMVar a (acc + k)
        !v <- takeMVar a
        go (k - 1) (v + 1)
  total <- go rounds 0
  putMVar a (total + v1 + seed)
  final <- takeMVar a
  pure $! final + maybe 0 id taken + maybe 0 id empty + fromEnum ok1
    + fromEnum ok2

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let rounds = parseParam params "rounds" 500
  pure $ \\seed -> kernel rounds seed

main :: IO ()
main = runBenchmark "mb6mvarprobe" prepare
"""

STRLIT_PROBE_PARAMS: dict[str, int] = {"n": 1000}

# Frozen value-position string-literal probe: the ``Addr#`` literal
# is let-bound and used twice (a nested expression-level literal,
# not an argument), forcing the ``lowerVal`` interned-global path
# the pre-fix tree refused with ``internal: string literal needs a
# global``. Output folds ``n`` and the seed.
STRLIT_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 live-parity probe: value-position string literal global.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import GHC.Exts (Addr#, unpackCString#)

kernel :: Int -> Int -> Int
kernel n seed = go 0 0
  where
    a :: Addr#
    a = "mb6-shared-literal"#
    s1 = unpackCString# a
    s2 = unpackCString# a
    go !acc i
      | i >= n = acc + seed + length s1 + length s2
      | otherwise = go (acc + i + length s1 + length s2) (i + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 1000
  pure $ \\seed -> pure $! kernel n seed

main :: IO ()
main = runBenchmark "mb6strlitprobe" prepare
"""

# Frozen Integer-chain probe: ``read :: String -> Integer`` lowers
# through a different worker/dictionary stem and must refuse loudly,
# never miscompile through the ``Int`` token lowering.
INTREAD_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 negative probe: non-Int read chain stays an honest gap.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

kernel :: Int -> Int -> Int
kernel n seed = fromIntegral (r + fromIntegral seed :: Integer)
  where
    r = go 0 1
    go !acc i
      | i > n = acc
      | otherwise = go (acc + (read (show i) :: Integer)) (i + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 100
  pure $ \\seed -> pure $! kernel n seed

main :: IO ()
main = runBenchmark "mb6intreadprobe" prepare
"""

# Frozen empty-take probe: taking an empty MVar traps on the target
# (native GHC would block forever, which never produces a value
# either). Target-only leg: nonzero exit, zero fabricated stdout.
# The probe rides the harness entry shape (``runBenchmark``): the
# backend entry (``runMainIO1``) only accepts a known-function action,
# and the harness prints result lines only after the timed region, so
# the trap still leaves stdout empty.
EMPTYTAKE_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 negative probe: takeMVar# on an empty cell traps.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Control.Concurrent (newEmptyMVar, takeMVar)

kernel :: Int -> Int -> IO Int
kernel rounds seed = do
  m <- newEmptyMVar
  _ <- takeMVar m
  pure $! seed + rounds

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let rounds = parseParam params "rounds" 500
  pure $ \\seed -> kernel rounds seed

main :: IO ()
main = runBenchmark "mb6emptytakeprobe" prepare
"""

# Canonical benches re-proven live on llvm-pb in this slice
# (regression guard: the shared lowering edits must not disturb
# them). ``collatz`` exercises the read-``Int`` chain end to end;
# modest parameters keep the suite fast while both canary seeds
# differ.
BENCH_LIVE: dict[str, dict[str, object]] = {
    "fib": {"tier": "tier1", "params": {"n": 26}},
    "tak": {"tier": "tier1", "params": {"x": 18, "y": 12, "z": 6}},
    "collatz": {"tier": "tier1", "params": {"limit": 20000}},
}


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


# Pinned-oracle discovery (INV-TEST-001): ``PINNED_GHC`` (explicit)
# and the ``ghc-jvm-native-oracle-9.14`` store path win over bare
# ``PATH`` so an outer ``ghc-9.8.4`` never becomes the oracle.
PINNED_GHC_STORE_GLOB = "/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"


def find_pinned_ghc() -> str | None:
    """Pinned GHC 9.14 oracle: env, then store, then ``PATH``."""
    env = os.environ.get("PINNED_GHC")
    if env and Path(env).is_file() and os.access(env, os.X_OK):
        return env
    for cand in sorted(glob.glob(PINNED_GHC_STORE_GLOB)):
        if os.access(cand, os.X_OK):
            return cand
    return shutil.which("ghc")


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def require_live_toolchain(test: unittest.TestCase) -> tuple[str, str, str]:
    """Skip unless the llvm-pb live leg can run; else return tool paths."""
    test.assertTrue(COMPILER.is_file(),
                    msg=f"missing compiler binary: {COMPILER} "
                    "(run `make canonical-multibackend-build` first)")
    ghc, clang = find_pinned_ghc(), which("clang")
    if ghc is None or clang is None:
        test.skipTest("live llvm-pb leg needs ghc and clang on PATH")
    assert ghc is not None and clang is not None
    return str(COMPILER), ghc, clang


def write_source(work: Path, name: str, source: str) -> Path:
    """Write one frozen source; return its path."""
    path = work / name
    path.write_text(source, encoding="utf-8")
    return path


def compile_target(compiler: str, target: str, source: Path,
                   work: Path, out_name: str) -> tuple[Path, subprocess.CompletedProcess]:
    artifact = work / out_name
    proc = run_capture(
        [compiler, "--target", target,
         "--source", str(source),
         "--harness-dir", str(HARNESS_DIR),
         "--out", str(artifact),
         "--workdir", str(work / "target-work")],
        COMPILE_TIMEOUT)
    return artifact, proc


def build_native(ghc: str, source: Path, harness_inc: Path, src_inc: Path,
                 work: Path, exe_name: str,
                 extra: list[str] | None = None) -> tuple[Path, subprocess.CompletedProcess]:
    objdir = work / "native-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    exe = work / exe_name
    proc = run_capture(
        [ghc, "-O2", str(source),
         *[str(p) for p in (extra or [])],
         "-i" + str(harness_inc),
         "-i" + str(src_inc),
         "-odir", str(objdir), "-hidir", str(objdir),
         "-o", str(exe)],
        COMPILE_TIMEOUT)
    return exe, proc


def assert_pinned_ghc(test: unittest.TestCase, ghc: str) -> None:
    proc = run_capture([ghc, "--version"], 60)
    test.assertIn("9.14",
                  (proc.stdout or b"").decode("utf-8", "replace"),
                  msg="oracle is not the pinned GHC 9.14")


class OraclePinTests(unittest.TestCase):
    """INV-QUAL-007 triad for the oracle pin itself (INV-TEST-001).

    Regression history: ``find_ghc`` used bare ``shutil.which`` so an
    outer ``ghc-9.8.4`` first on ``PATH`` became the oracle even
    inside ``nix develop`` (``assert_pinned_ghc: '9.14' not found in
    ... 9.8.4``). ``PINNED_GHC`` / store discovery must win.
    Hermetic: frozen ``--version`` shims, no real GHC needed.
    """

    @staticmethod
    def _fake_ghc(work: Path, name: str, version: str) -> str:
        script = work / name
        script.write_text(
            "#!/bin/sh\n"
            'echo "The Glorious Glasgow Haskell Compilation System, '
            f'version {version}"\n',
            encoding="utf-8")
        script.chmod(0o755)
        return str(script)

    def test_env_pinned_ghc_beats_path_ghc(self) -> None:
        # Regression: ``PINNED_GHC`` wins even with a ``9.8.4`` first
        # on ``PATH``.
        with tempfile.TemporaryDirectory(prefix="canon-mb6-pin-") as tmp:
            work = Path(tmp)
            outer = work / "outer"
            outer.mkdir()
            self._fake_ghc(outer, "ghc", "9.8.4")
            pinned = self._fake_ghc(work, "pinned-ghc", "9.14")
            old_path = os.environ.get("PATH", "")
            old_pinned = os.environ.get("PINNED_GHC")
            try:
                os.environ["PATH"] = (str(outer) + os.pathsep + old_path)
                os.environ["PINNED_GHC"] = pinned
                self.assertEqual(find_pinned_ghc(), pinned)
            finally:
                os.environ["PATH"] = old_path
                if old_pinned is None:
                    os.environ.pop("PINNED_GHC", None)
                else:
                    os.environ["PINNED_GHC"] = old_pinned

    def test_pinned_ghc_version_accepted(self) -> None:
        # Positive (+): a ``9.14`` oracle passes the pin gate.
        with tempfile.TemporaryDirectory(prefix="canon-mb6-pinok-") as tmp:
            fake = self._fake_ghc(Path(tmp), "ghc", "9.14")
            assert_pinned_ghc(self, fake)

    def test_unpinned_ghc_version_refused(self) -> None:
        # Negative (-): a ``9.8.4`` oracle fails closed, never paired.
        with tempfile.TemporaryDirectory(prefix="canon-mb6-pinneg-") as tmp:
            fake = self._fake_ghc(Path(tmp), "ghc", "9.8.4")
            with self.assertRaises(AssertionError):
                assert_pinned_ghc(self, fake)


class PhaseB35ContractTests(unittest.TestCase):
    """Regression (source contract): the Slot 6 lowering rules exist.

    Failing-first history: the pre-fix tree refused ``newMVar#`` at
    ``emit-target`` on llvm-pb (``unsupported primop``), refused
    value-position ``StringLiteral`` (``internal: string literal
    needs a global``), refused per-module renumbered read workers
    (``$w$sreadNumber2 needs the pinned read-Int shape``), and failed
    the native ``ghc -O2`` leg of ``ffi-downcall-upcall``
    (``undefined symbols _bench_call_cb``: the ``*.c`` companion never
    reached the native link). The symbol/Note/helper checks below
    fail there and pass here.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_mvar_primop_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [MVar Cells]", src)
        for symbol in ("newMVar#", "newEmptyMVar#", "takeMVar#",
                       "putMVar#", "readMVar#", "tryTakeMVar#",
                       "tryPutMVar#", "sameMVar#",
                       "newMVar", "newEmptyMVar", "takeMVar",
                       "putMVar", "readMVar", "tryTakeMVar",
                       "tryPutMVar", "sameMVar",
                       "newEmptyCell", "allocTagCon",
                       "mvarFlag", "mvarSlot", "mvarAlloc",
                       "mvarRequireFull", "mvarRequireEmpty"):
            self.assertIn(symbol, src,
                          msg=f"missing MVar lowering symbol: {symbol}")
        # GHC's ``newMVar#`` takes only the state token (the lifted
        # ``newMVar`` follows it with ``putMVar#``): a 2-arg shape
        # fails every live MVar leg with ``needs 2 args``.
        self.assertIn("newMVar# needs 1 arg", src)
        self.assertIn("sameMVar# needs 2 args and result_tycon", src)

    def test_mvar_primops_are_effectful(self) -> None:
        # MVar traffic takes '%cap' like every other stateful primop;
        # a missing entry would misthread the capability.
        src = self._read(LLVM_BACKEND)
        for prim in ("newMVar#", "takeMVar#", "putMVar#",
                     "readMVar#", "tryTakeMVar#", "tryPutMVar#"):
            self.assertIn(f'"{prim}"', src,
                          msg=f"MVar primop missing from registry: {prim}")

    def test_string_literal_value_position(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("AstLit (StringLiteral bytes) -> internString bytes",
                      src)

    def test_version_tolerant_read_chain(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("isVersionedBaseFn", src)
        self.assertIn("isSuffixedBaseFn", src)
        for stem in ('"$w$sreadNumber"', '"$fReadInt"', '"readEither"'):
            self.assertIn(stem, src,
                          msg=f"missing read-chain stem: {stem}")

    def test_c_companion_linking(self) -> None:
        src = self._read(RUNNER)
        self.assertIn("def c_companion_sources", src)
        self.assertIn('"c_companions"', src)
        self.assertIn("c_companion_sha256", src)

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name/symbol special-casing (INV-QUAL-006): no
        # benchmark id may appear as a code literal on the canonical
        # path (harness names in comments/strings of the runner's
        # help text are outside this gate; only code literals count).
        quoted = re.compile(
            r'"(?:mvar-pingpong|exception-catch-unwind|thread-ring|'
            r'ffi-downcall-upcall|stm-contended-bank|bernoulli|'
            r'bignum-arith-show|fib|tak|collatz)"')
        for path in (LLVM_BACKEND, IN_TREE_PIPELINE):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


def run_live_parity(test: unittest.TestCase, compiler: str, ghc: str,
                    clang: str, source: Path, src_inc: Path, work: Path,
                    params: dict[str, int], exe_tag: str) -> None:
    """Compile one source natively and to llvm-pb, link, and prove
    byte-identical stdout on both canary seeds (INV-TEST-004)."""
    src_hash = cmb.sha256_file(source)
    test.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
    assert_pinned_ghc(test, ghc)
    native_exe, proc = build_native(ghc, source, HARNESS_DIR, src_inc,
                                    work, f"native-{exe_tag}")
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
    target_exe = work / f"target-{exe_tag}"
    proc = run_capture([clang, str(artifact), "-o", str(target_exe)],
                       LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="clang link of target .bc failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    seed2 = cmb.canary_seed(1)
    test.assertNotEqual(1, seed2)
    native_out: dict[int, bytes] = {}
    target_out: dict[int, bytes] = {}
    for seed in (1, seed2):
        argv = (cmb.build_argv(params, 3, 1, seed)
                + [f"--metrics-out={work / f'n-{seed}.txt'}"])
        got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
        test.assertEqual(got.returncode, 0,
                         msg=f"native execution failed seed={seed}")
        native_out[seed] = got.stdout or b""
        argv = (cmb.build_argv(params, 3, 1, seed)
                + [f"--metrics-out={work / f't-{seed}.txt'}"])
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
    test.assertNotEqual(native_out[1], native_out[seed2],
                        msg="oracle stdout constant across seeds: "
                        "the workload ignores its seed")
    test.assertTrue(cmb.parse_metrics_sidecar(work / "n-1.txt"),
                    msg="empty native metrics sidecar")
    test.assertTrue(cmb.parse_metrics_sidecar(work / "t-1.txt"),
                    msg="empty target metrics sidecar")
    passed, reason = cmb.verify_seeded_canary(native_out, target_out)
    test.assertTrue(passed, msg=reason)


class PhaseB35LiveParityTests(unittest.TestCase):
    """Positive (+): same-source 2-seed live parity on llvm-pb."""

    def test_canonical_bench_live_parity(self) -> None:
        # Regression guard for the shared lowering edits: fib / tak
        # / collatz compile and run byte-identically (they did
        # pre-fix; the new dispatch arms and helpers must not disturb
        # them). collatz additionally covers the read-Int chain live.
        compiler, ghc, clang = require_live_toolchain(self)
        for bench, spec in BENCH_LIVE.items():
            with self.subTest(bench=bench):
                with tempfile.TemporaryDirectory(
                        prefix=f"canon-mb6-{bench}-live-") as tmp:
                    work = Path(tmp)
                    tier = spec["tier"]
                    assert isinstance(tier, str)
                    source = SUITE_DIR / tier / bench / "Main.hs"
                    self.assertTrue(source.is_file(),
                                    msg=f"missing canonical source: {source}")
                    params = spec["params"]
                    assert isinstance(params, dict)
                    run_live_parity(self, compiler, ghc, clang, source,
                                    source.parent, work,
                                    params, bench)

    def test_mvar_probe_two_seed_live_parity(self) -> None:
        # The shared gap, proven live: every new MVar primop through
        # the real pipeline, byte-identical on both canary seeds.
        compiler, ghc, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6-mvar-live-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", MVAR_PROBE_SOURCE)
            src_hash = cmb.sha256_file(source)
            self.assertEqual(hashlib.sha256(
                MVAR_PROBE_SOURCE.encode("utf-8")).hexdigest(), src_hash)
            run_live_parity(self, compiler, ghc, clang, source, work,
                            work, MVAR_PROBE_PARAMS, "mvarprobe")

    def test_strlit_probe_two_seed_live_parity(self) -> None:
        # The value-position string-literal global, proven live.
        compiler, ghc, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6-strlit-live-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", STRLIT_PROBE_SOURCE)
            src_hash = cmb.sha256_file(source)
            self.assertEqual(hashlib.sha256(
                STRLIT_PROBE_SOURCE.encode("utf-8")).hexdigest(), src_hash)
            run_live_parity(self, compiler, ghc, clang, source, work,
                            work, STRLIT_PROBE_PARAMS, "strlitprobe")

    def test_ffi_native_companion_link(self) -> None:
        # The native leg links the C companion (pre-fix: ``undefined
        # symbols _bench_call_cb``). Data-driven: companions come
        # from ``c_companion_sources``, never a benchmark name.
        compiler, ghc, clang = require_live_toolchain(self)
        _ = compiler
        _ = clang
        assert_pinned_ghc(self, ghc)
        source = SUITE_DIR / "tier3" / "ffi-downcall-upcall" / "Main.hs"
        self.assertTrue(source.is_file(), msg="missing FFI bench source")
        cell = {"benchmark": "ffi-downcall-upcall",
                "source": str(source),
                "c_sources": []}
        companions = cmb.c_companion_sources(cell)
        self.assertEqual([p.name for p in companions], ["ffi_helper.c"])
        with tempfile.TemporaryDirectory(prefix="canon-mb6-ffi-native-") as tmp:
            work = Path(tmp)
            native_exe, proc = build_native(
                ghc, source, HARNESS_DIR, source.parent, work,
                "native-ffi", extra=[str(p) for p in companions])
            self.assertEqual(proc.returncode, 0,
                             msg="native ghc -O2 with C companion failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            got = run_capture([str(native_exe), "--warmup=0",
                               "--iterations=1", "--seed=1",
                               "--calls=100", "--variant=unsafe-downcall"],
                              RUN_TIMEOUT)
            self.assertEqual(got.returncode, 0,
                             msg="native FFI execution failed")
            self.assertNotEqual(got.stdout or b"", b"",
                                msg="empty native FFI stdout")


class PhaseB35NegativeTests(unittest.TestCase):
    """Negative (-): remaining gaps and misuse fail closed, never paired."""

    def test_integer_read_chain_refuses(self) -> None:
        # ``read :: String -> Integer`` rides a different worker stem
        # and must refuse loudly, never miscompile through the Int
        # token lowering.
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-mb6-negint-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", INTREAD_PROBE_SOURCE)
            artifact = work / "neg.bc"
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--source", str(source),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 3,
                             msg=f"non-Int read chain must refuse: {stdout[:500]}")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn("$w$sreadNumber", stdout)
            self.assertFalse(artifact.is_file(),
                             msg="refused leg must leave zero artifacts")

    def test_empty_take_traps_without_stdout(self) -> None:
        # Taking an empty MVar traps on the target (native GHC would
        # block forever, which never produces a value either):
        # nonzero exit, zero fabricated stdout.
        compiler, ghc, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6-emptytake-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", EMPTYTAKE_PROBE_SOURCE)
            artifact, proc = compile_target(compiler, "llvm-pb", source,
                                            work, "emptytake.bc")
            self.assertEqual(proc.returncode, 0,
                             msg="empty-take probe must compile: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            target_exe = work / "target-emptytake"
            proc = run_capture([clang, str(artifact), "-o", str(target_exe)],
                               LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="clang link of empty-take .bc failed")
            argv = cmb.build_argv({"rounds": 500}, 1, 0, 1)
            got = run_capture([str(target_exe)] + argv, 60)
            self.assertNotEqual(got.returncode, 0,
                                msg="empty takeMVar must trap, not return")
            self.assertEqual(got.stdout or b"", b"",
                             msg="trapped leg must emit zero stdout")

    def test_corrupt_bc_never_links(self) -> None:
        compiler, ghc, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6-corrupt-") as tmp:
            work = Path(tmp)
            source = SUITE_DIR / "tier1" / "fib" / "Main.hs"
            artifact, proc = compile_target(compiler, "llvm-pb", source,
                                            work, "fib.bc")
            self.assertEqual(proc.returncode, 0)
            raw = bytearray(artifact.read_bytes())
            self.assertGreater(len(raw), 64)
            raw[len(raw) // 2:] = b"\x00" * (len(raw) - len(raw) // 2)
            artifact.write_bytes(bytes(raw))
            proc = run_capture([clang, str(artifact), "-o",
                                str(work / "target-corrupt")],
                               LINK_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                msg="corrupt .bc must never link")

    def test_unknown_runner_target_exits_2(self) -> None:
        proc = run_capture(
            [sys.executable, str(RUNNER),
             "--suite", str(SUITE_DIR),
             "--harness-dir", str(HARNESS_DIR),
             "--compiler", str(COMPILER),
             "--targets", "bogus",
             "--tiers", "tier1",
             "--out", "/dev/null"],
            120)
        self.assertEqual(proc.returncode, 2,
                         msg="unknown target must refuse with exit 2")

    def test_tampered_source_refuses_pairing(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing("a" * 64, "b" * 64)

    def test_constant_canary_never_passes(self) -> None:
        same = {1: b"result 42\n", 999983: b"result 42\n"}
        passed, _reason = cmb.verify_seeded_canary(same, dict(same))
        self.assertFalse(passed,
                         msg="constant stdout must never prove compilation")


if __name__ == "__main__":
    unittest.main()

