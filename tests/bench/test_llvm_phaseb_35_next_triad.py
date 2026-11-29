# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 80 Slot 6 (mstg-multibackend P1 mb-llvm).

Pushes LLVM Phase B past the next suite35 emit-target cluster: the
``reads``-list continuation of ``$w$sreadNumber<N>``. Six suite35
cells (binary-protocol-codec, huffman-codec-roundtrip,
incremental-ast-transform x2, lsm-sorted-run-merge x2) refuse with::

    MstgToLlvmBitcode: $w$sreadNumber2 needs the pinned read-Int shape

because their ``reads :: String -> [(Int, String)]`` chain passes the
``ReadP`` ``Applicative`` ``pure`` method (``$fApplicativeP_$cpure``)
where the ``read`` chain passes ``readEither<N>``. The worker,
dictionary and precision shapes are identical; only the discarded
pure continuation differs, so the minted token and the ``ReadP.run``
interpretation are unchanged.

Triad mapping (INV-QUAL-007):

* regression: the exact failing-first shape (``reads``-based
  ``readInt`` through ``$w$sreadNumber2`` + ``$fReadInt2`` +
  home-unit ``minPrec`` + ``$fApplicativeP_$cpure``) refused
  pre-fix at ``emit-target`` and compiles post-fix; the contract
  tests pin the new ``isReadPureCont`` matcher, its stems and its
  Note. The ``Integer`` chain still refuses (different dictionary
  stem), pinning the generality boundary.
* positive (+): frozen ``reads``-based probes (accumulator loop plus
  a spelling table covering sign/whitespace/0x/0o/0b/leading-zero
  forms) prove byte-identical stdout on both canary seeds through
  the real pipeline (``opt -passes=verify`` + ``clang`` link), as
  does the ``collatz`` guard bench, which exercises the ``read``
  chain the shared edit must not disturb.
* negative (-): corrupt ``.bc`` never links, unknown targets exit
  2, tampered source hashes refuse pairing, constant canaries never
  pass, an ``Integer``-chain probe refuses loudly instead of
  miscompiling through the ``Int`` token lowering, and an invalid
  ``reads`` input fails closed on both sides (native raises, target
  aborts; both nonzero with empty stdout, never a fabricated value).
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

READS_PROBE_PARAMS: dict[str, int] = {"n": 500}

# Frozen ``reads``-list probe: the exact tier5 ``Tier5Util.readInt``
# shape (``reads s :: [(Int, String)]`` with a first-pair projection
# and an ``error`` fallthrough), which pre-fix refused at
# ``emit-target`` with ``$w$sreadNumber2 needs the pinned read-Int
# shape``. Output folds the round count and the seed so both canary
# seeds differ.
READS_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 next-cluster probe: reads-list pure-continuation lowering.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

readInt :: String -> Int
readInt s =
  case reads s of
    ((n, _) : _) -> n
    [] -> error ("slot6next: bad integer parameter: " ++ s)

kernel :: Int -> Int -> Int
kernel n seed = go 0 1
  where
    go !acc i
      | i > n = acc + seed
      | otherwise = go (acc + readInt (show i)) (i + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 500
  pure $ \\seed -> pure $! kernel n seed

main :: IO ()
main = runBenchmark "mb6nextreadsprobe" prepare
"""

SPELL_PROBE_PARAMS: dict[str, int] = {"rounds": 200}

# Frozen spelling-table probe: every ``read @Int`` lexical form the
# token interpreter implements (plain, negative, explicit plus-free,
# 0x/0o/0b prefixes, surrounding whitespace, leading zeros), all
# through the ``reads`` chain. Both sides must agree byte-identically.
SPELL_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 next-cluster probe: reads-list spelling coverage.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

spellings :: [String]
spellings =
  [ "42", "-7", "0x1F", "0Xff", "0o17", "0O77", "0b101", "0B11"
  , "  12  ", "\\t-13\\n", "003", "123456789012345"
  ]

readInt :: String -> Int
readInt s =
  case reads s of
    ((n, _) : _) -> n
    [] -> error ("slot6next: bad spelling: " ++ s)

kernel :: Int -> Int -> Int
kernel rounds seed = go 0 rounds
  where
    go !acc k
      | k <= 0 = acc + seed
      | otherwise =
          let s = spellings !! (k `mod` length spellings)
          in go (acc + readInt s + k) (k - 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let rounds = parseParam params "rounds" 200
  pure $ \\seed -> pure $! kernel rounds seed

main :: IO ()
main = runBenchmark "mb6nextspellprobe" prepare
"""

# Frozen invalid-input probe: ``reads "abc"`` is ``[]`` on both
# sides, so the ``error`` fallthrough runs natively and the abort
# runs on the target. Both legs must exit nonzero with empty stdout
# (stderr text may differ; stdout must not carry a fabricated
# value).
READS_INVALID_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 next-cluster negative probe: invalid reads input fails closed.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

readInt :: String -> Int
readInt s =
  case reads s of
    ((n, _) : _) -> n
    [] -> error ("slot6next: bad integer parameter: " ++ s)

kernel :: Int -> Int -> Int
kernel _ seed = readInt "abc" + seed

prepare :: Params -> IO (Int -> IO Int)
prepare _ = pure $ \\seed -> pure $! kernel 0 seed

main :: IO ()
main = runBenchmark "mb6nextinvalidprobe" prepare
"""

# Frozen Integer-chain probe: ``reads :: String -> [(Integer,
# String)]`` rides a different dictionary stem and must refuse
# loudly, never miscompile through the ``Int`` token lowering.
INTREAD_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 6 next-cluster negative probe: non-Int reads chain stays a gap.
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
main = runBenchmark "mb6nextintreadprobe" prepare
"""

# Canonical guard re-proven live in this slice: ``collatz``
# exercises the ``read``-chain worker the shared edit touches.
BENCH_LIVE: dict[str, dict[str, object]] = {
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
    """Run a command, capturing both streams."""
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


# Repository convention for LLVM tools (mirrors
# ``BitcodePipeCheck``): ``LLVM_BIN`` (defaulting to the pinned
# ``llvm-21.1.8`` store path) provides ``opt``/``llvm-dis``. ``PATH``
# is deliberately left untouched: the pinned GHC drives its native
# link through ``clang`` from ``PATH``, and prefixing a nix
# ``clang-wrapper`` breaks that link (``library not found for
# -liconv``).
DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"


def llvm_tool(name: str) -> str | None:
    """Absolute path of an LLVM tool via ``LLVM_BIN``, or None."""
    bindir = Path(os.environ.get("LLVM_BIN", DEFAULT_LLVM_BIN))
    candidate = bindir / name
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return str(candidate)
    return None


def require_live_toolchain(test: unittest.TestCase) -> tuple[str, str, str, str]:
    """Skip unless the llvm-pb live leg can run; else tool paths."""
    test.assertTrue(COMPILER.is_file(),
                    msg=f"missing compiler binary: {COMPILER} "
                    "(run `make canonical-multibackend-build` first)")
    ghc, clang, opt = find_pinned_ghc(), which("clang"), llvm_tool("opt")
    if ghc is None or clang is None or opt is None:
        test.skipTest("live llvm-pb leg needs ghc and clang on PATH "
                      "plus opt via LLVM_BIN")
    assert ghc is not None and clang is not None and opt is not None
    return str(COMPILER), ghc, clang, opt


def write_source(work: Path, name: str, source: str) -> Path:
    """Write one frozen source; return its path."""
    path = work / name
    path.write_text(source, encoding="utf-8")
    return path


def compile_target(compiler: str, target: str, source: Path,
                   work: Path, out_name: str) -> tuple[Path, subprocess.CompletedProcess]:
    """Compile one source to one target artifact."""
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
    """Build one source with the pinned native oracle."""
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
    """The oracle must be the pinned GHC 9.14."""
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
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-pin-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-pinok-") as tmp:
            fake = self._fake_ghc(Path(tmp), "ghc", "9.14")
            assert_pinned_ghc(self, fake)

    def test_unpinned_ghc_version_refused(self) -> None:
        # Negative (-): a ``9.8.4`` oracle fails closed, never paired.
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-pinneg-") as tmp:
            fake = self._fake_ghc(Path(tmp), "ghc", "9.8.4")
            with self.assertRaises(AssertionError):
                assert_pinned_ghc(self, fake)


class PhaseB35NextContractTests(unittest.TestCase):
    """Regression (source contract): the reads-continuation rule exists.

    Failing-first history: the pre-fix tree refused the ``reads``
    chain at ``emit-target`` on llvm-pb (``$w$sreadNumber2 needs the
    pinned read-Int shape`` with ``$fApplicativeP_$cpure`` as the
    third argument). The symbol/stem/Note checks below fail there
    and pass here.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_reads_continuation_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Read-Int Token Lowering]", src)
        self.assertIn("isReadPureCont", src)
        self.assertIn("isReadMinPrec", src)
        self.assertIn("isVersionedBaseFn", src)
        for stem in ('"$w$sreadNumber"', '"$fReadInt"', '"readEither"',
                     '"$fApplicativeP"', '"_$cpure"'):
            self.assertIn(stem, src,
                          msg=f"missing read-chain stem: {stem}")
        self.assertIn("reads :: String -> [(Int, String)]", src)

    def test_reads_continuation_guards_stay_narrow(self) -> None:
        # The new arm accepts exactly the ``ReadP`` ``pure`` method of
        # the ``Int`` chain: ghc-internal unit, ``ReadP`` module, no
        # parent/ordinal, ``$fApplicativeP`` + digits + ``_$cpure``.
        # Anything else (notably ``Integer``/``Double`` workers, which
        # carry a different dictionary stem) still refuses.
        src = self._read(LLVM_BACKEND)
        self.assertIn('"ghc-internal"', src)
        self.assertIn('"GHC.Internal.Text.ParserCombinators.ReadP"', src)
        self.assertIn("GHC.Internal.Read", src)

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name/symbol special-casing (INV-QUAL-006): no
        # benchmark id may appear as a code literal on the canonical
        # path (harness names in comments/strings of the runner's
        # help text are outside this gate; only code literals count).
        quoted = re.compile(
            r'"(?:mvar-pingpong|exception-catch-unwind|thread-ring|'
            r'ffi-downcall-upcall|stm-contended-bank|bernoulli|'
            r'bignum-arith-show|fib|tak|collatz|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'incremental-ast-transform|lsm-sorted-run-merge)"')
        for path in (LLVM_BACKEND, IN_TREE_PIPELINE):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


def run_live_parity(test: unittest.TestCase, compiler: str, ghc: str,
                    clang: str, opt: str, source: Path, src_inc: Path,
                    work: Path, params: dict[str, int], exe_tag: str) -> None:
    """Compile one source natively and to llvm-pb, verify the ``.bc``,
    link, and prove byte-identical stdout on both canary seeds
    (INV-TEST-004)."""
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
    proc = run_capture([opt, "-passes=verify", str(artifact),
                        "-o", str(work / f"{exe_tag}.verified.bc")],
                       LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="opt -passes=verify failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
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
        test.assertNotEqual(native_out[seed], b"",
                            msg="empty native stdout")
    test.assertNotEqual(native_out[1], native_out[seed2],
                        msg="oracle stdout constant across seeds: "
                        "the workload ignores its seed")
    test.assertTrue(cmb.parse_metrics_sidecar(work / "n-1.txt"),
                    msg="empty native metrics sidecar")
    test.assertTrue(cmb.parse_metrics_sidecar(work / "t-1.txt"),
                    msg="empty target metrics sidecar")
    passed, reason = cmb.verify_seeded_canary(native_out, target_out)
    test.assertTrue(passed, msg=reason)


class PhaseB35NextLiveParityTests(unittest.TestCase):
    """Positive (+): same-source 2-seed live parity on llvm-pb."""

    def test_collatz_guard_live_parity(self) -> None:
        # Regression guard for the shared lowering edit: collatz
        # exercises the ``read`` chain and must keep pairing.
        compiler, ghc, clang, opt = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-collatz-") as tmp:
            work = Path(tmp)
            bench, spec = "collatz", BENCH_LIVE["collatz"]
            tier = spec["tier"]
            assert isinstance(tier, str)
            source = SUITE_DIR / tier / bench / "Main.hs"
            self.assertTrue(source.is_file(),
                            msg=f"missing canonical source: {source}")
            params = spec["params"]
            assert isinstance(params, dict)
            run_live_parity(self, compiler, ghc, clang, opt, source,
                            source.parent, work, params, bench)

    def test_reads_probe_two_seed_live_parity(self) -> None:
        # The shared gap, proven live: the ``reads``-list chain
        # through the real pipeline, byte-identical on both seeds.
        compiler, ghc, clang, opt = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-reads-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", READS_PROBE_SOURCE)
            src_hash = cmb.sha256_file(source)
            self.assertEqual(hashlib.sha256(
                READS_PROBE_SOURCE.encode("utf-8")).hexdigest(), src_hash)
            run_live_parity(self, compiler, ghc, clang, opt, source,
                            work, work, READS_PROBE_PARAMS, "readsprobe")

    def test_reads_spellings_two_seed_live_parity(self) -> None:
        # Every ``read @Int`` lexical form through the ``reads``
        # chain, byte-identical on both seeds.
        compiler, ghc, clang, opt = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-spell-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", SPELL_PROBE_SOURCE)
            src_hash = cmb.sha256_file(source)
            self.assertEqual(hashlib.sha256(
                SPELL_PROBE_SOURCE.encode("utf-8")).hexdigest(), src_hash)
            run_live_parity(self, compiler, ghc, clang, opt, source,
                            work, work, SPELL_PROBE_PARAMS, "spellprobe")


class PhaseB35NextNegativeTests(unittest.TestCase):
    """Negative (-): remaining gaps and misuse fail closed, never paired."""

    def test_integer_reads_chain_still_refuses(self) -> None:
        # ``reads :: String -> [(Integer, String)]`` rides a different
        # dictionary stem and must refuse loudly, never miscompile
        # through the ``Int`` token lowering.
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-negint-") as tmp:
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
                             msg=f"non-Int reads chain must refuse: {stdout[:500]}")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn("$w$sreadNumber", stdout)
            self.assertFalse(artifact.is_file(),
                             msg="refused leg must leave zero artifacts")

    def test_reads_invalid_input_fails_closed_both_sides(self) -> None:
        # ``reads "abc"`` is ``[]`` everywhere: native raises via
        # ``error``, the target aborts. Both legs exit nonzero with
        # empty stdout (no fabricated value on either side).
        compiler, ghc, clang, opt = require_live_toolchain(self)
        _ = (compiler, clang, opt)
        assert_pinned_ghc(self, ghc)
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-invalid-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs",
                                  READS_INVALID_PROBE_SOURCE)
            native_exe, proc = build_native(ghc, source, HARNESS_DIR,
                                            work, work, "native-invalid")
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            argv = (cmb.build_argv({}, 1, 0, 1)
                    + [f"--metrics-out={work / 'n-invalid.txt'}"])
            got = run_capture([str(native_exe)] + argv, 60)
            self.assertNotEqual(got.returncode, 0,
                                msg="native invalid reads must raise")
            self.assertEqual(got.stdout or b"", b"",
                             msg="native failure must emit zero stdout")
            artifact, proc = compile_target(compiler, "llvm-pb", source,
                                            work, "invalid.bc")
            self.assertEqual(proc.returncode, 0,
                             msg="invalid-input probe must compile: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            target_exe = work / "target-invalid"
            proc = run_capture([clang, str(artifact), "-o", str(target_exe)],
                               LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="clang link of invalid-input .bc failed")
            argv = (cmb.build_argv({}, 1, 0, 1)
                    + [f"--metrics-out={work / 't-invalid.txt'}"])
            got = run_capture([str(target_exe)] + argv, 60)
            self.assertNotEqual(got.returncode, 0,
                                msg="target invalid reads must abort, "
                                "not return a value")
            self.assertEqual(got.stdout or b"", b"",
                             msg="aborted leg must emit zero stdout")

    def test_corrupt_bc_never_links(self) -> None:
        compiler, ghc, clang, opt = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-mb6n-corrupt-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", READS_PROBE_SOURCE)
            artifact, proc = compile_target(compiler, "llvm-pb", source,
                                            work, "reads.bc")
            self.assertEqual(proc.returncode, 0)
            raw = bytearray(artifact.read_bytes())
            self.assertGreater(len(raw), 64)
            raw[len(raw) // 2:] = b"\x00" * (len(raw) - len(raw) // 2)
            artifact.write_bytes(bytes(raw))
            proc = run_capture([opt, "-passes=verify", str(artifact),
                                "-o", str(work / "corrupt.verified.bc")],
                               LINK_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                msg="corrupt .bc must never verify")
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
