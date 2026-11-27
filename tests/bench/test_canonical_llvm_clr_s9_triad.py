# SPDX-License-Identifier: Apache-2.0
"""Canonical LLVM S9 / CLR S9 triad: Integer-bitwise lowering slice.

Batch 35 Slot 4B expands pure/numeric/tail coverage (``fib`` /
``tak`` / ``rfib`` / ``wheel-sieve1``) for the LLVM Phase B and CLR
backends under INV-TEST-004 (same canonical ``.hs -> StgToMstg ->
MstgOpt -> Target`` sources plus a 2-seed canary; zero hand-coded
benchmark kernels) and INV-QUAL-001..007. Edits live in
``native-hs/llvm/`` and ``native-hs/clr/`` only (plus this test).

Gap survey (``canonical-multibackend-compile``, pinned GHC 9.14,
pre-fix tree, exact outcomes recorded 2026-11-27):

* ``fib`` / ``tak`` / ``rfib``: ``CANONICAL_COMPILE_OK`` on both
  ``llvm-pb`` and ``clr`` (compile-level already unlocked).
* ``tail-sum``: ``CANONICAL_COMPILE_UNSUPPORTED`` on both backends --
  the shared gap. LLVM refused
  ``GHC.Internal.Bignum.Integer.integerXor`` (the ``integer-tail``
  variant threads ``Integer`` ``xor``/``(.&.)`` through those entry
  points); CLR refused
  ``GHC.Internal.Bignum.Integer.integerAnd`` (no boxed-``Integer``
  function lowering existed at all).
* ``wheel-sieve1``: per-backend gaps, not shared. LLVM refuses a
  free ``ds1`` case-binder (``MstgToLlvmBitcode: free variable not in
  scope``); CLR refuses the list append used by ``cycle``
  (``CilDllWriter: unknown method``
  ``ext_ghc-internal.GHC.Internal.Base._x43__x43_``). Both stay
  honest gaps after this slice (negative legs below pin the exact
  refusal strings).
* ``mandelbrot``: no canonical cell exists anywhere under
  ``benchmarks/suite`` (only corpus-filter regex mentions); coverage
  claims must not name it.

The fix (highest-impact shared gap, zero benchmark-name
special-casing): the boxed-``Integer`` bitwise family closes on both
backends. LLVM lowers ``integerAnd`` / ``integerOr`` /
``integerXor`` through one shared two's-complement core
(``mstg.integerBitwise`` over sign-extended limbs with
``intDecode``/``intEncode`` normalization; see Note [Canonical
Integer Bignum Lowering]). CLR unboxes ``IS``/``IP``/``IN``
``ConData`` cells to signed ``GhcBigNat`` carriers, applies the
existing ``BigNatAdd``/``BigNatAnd``/``BigNatOr``/``BigNatXor`` RTS
methods (whose oracle semantics match GHC's two's-complement
specification exactly), and reboxes to normalized cells sharing
generic constructor layout by construction, plus the
``integerToInt#`` family truncation through the same lane (see Note
[Canonical Integer Bitwise and Addition]). ``tail-sum`` compiles to
both targets after the fix (regression legs below); ``fib`` /
``tak`` / ``rfib`` keep compiling and running.

Live evidence and honest limits:

* ``fib`` / ``tak`` / ``rfib`` run live on ``llvm-pb`` with
  byte-identical stdout to the pinned native oracle on both canary
  seeds (positive legs below, modest parameters for suite speed).
* The new Integer core runs live on ``llvm-pb`` through a frozen
  synthetic probe (same-source, SHA-256 pinned, ``xor``/``and``/
  mask/``2^100`` multi-limb/``+``/truncation composition) with
  byte-identical stdout on both canary seeds.
* The CLR legs emit verified ``.dll`` images (``MZ`` magic, ``PE``
  signature, AnyCPU, ``Main`` entry, ``.runtimeconfig.json``);
  ``dotnet`` is absent on this host, so live CLR execution skips as
  in S7/S8.
* ``tail-sum`` live on ``llvm-pb`` is BLOCKED by a pre-existing
  ``read @Int`` regression unrelated to this slice: ``primes`` (S6
  live-proven), ``collatz`` and ``tail-sum`` trap with SIGTRAP via
  ``mstg.abort``/``forceThunk`` while ``fib``/``tak``/``rfib``
  (``parseParam`` path) pass. The S6 suite reproduces it on the
  current tree (15/17 pass; ``test_primes_two_seed_live_parity``
  and ``test_valid_spellings_byte_identical`` fail with ``rc=-5``),
  and the new Integer helpers are provably absent from the
  trapping binaries. No live ``tail-sum`` claim is made here.

Test triad (INV-QUAL-007) for the Slot 4B defects:

* Regression: on the pre-fix tree ``tail-sum`` refused at
  ``emit-target`` with the two quoted callee/method gaps; both
  compile legs below fail there and pass here. The source-contract
  tests pin the new Notes, helpers and dispatch entries.
* Positive (+): frozen Integer probe plus canonical ``fib`` /
  ``tak`` / ``rfib`` run live on ``llvm-pb`` on both canary seeds
  with byte-identical (never prebaked) stdout, source-hash proofs,
  metrics sidecars and a passing seeded canary; the same sources
  emit verified CLR ``.dll`` images.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- ``wheel-sieve1`` still refuses honestly at
  ``emit-target`` (exit 3, exact gap strings, zero artifacts) on
  both backends; unknown targets refuse (exit 2); no ``mandelbrot``
  canonical cell may appear silently. No ratio is claimed for any
  leg (INV-TEST-004).
"""
from __future__ import annotations

import hashlib
import json
import re
import shutil
import struct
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

LLVM_BACKEND = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
CLR_BACKEND = ROOT / "native-hs" / "clr" / "JstgToCil.hs"
DRIVER = ROOT / "native-hs" / "driver" / "CanonicalMultibackendCompile.hs"
IN_TREE_PIPELINE = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"

BC_MAGIC = b"BC\xc0\xde"

COMPILE_TIMEOUT = 900
LINK_TIMEOUT = 300
RUN_TIMEOUT = 300

INT_PROBE_PARAMS: dict[str, int] = {"n": 1000}

# Frozen Slot 4B Integer-bitwise probe: the exact bytes compiled on
# both legs (SHA-256 pinned per run). Exercises the shared gap end
# to end on small and multi-limb magnitudes: Integer ``xor``,
# ``(.&.)``, ``+`` over tail loops, multi-limb xor/and over 2^100
# built by doubling with ``(+)``, and ``fromIntegral`` truncation.
# Int counters only (no Integer comparisons, no read-machine path)
# so the probe isolates exactly the new lowering. Neither a large
# literal (a string-literal static both backends refuse) nor ``(^)``
# (the ``$w$spowImpl1`` worker is a separate honest CLR gap) is
# used: doubling keeps the probe on the lowered lane.
INT_PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slot 4B live-parity probe: boxed-Integer bitwise lowering.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Bits (xor, (.&.))

kernel :: Int -> Int -> (Int, Int, Int, Int)
kernel n seed = (fromIntegral r1, fromIntegral r2, fromIntegral r3, fromIntegral r4)
  where
    s = fromIntegral seed :: Integer
    -- 2^100 built by doubling with (+) only: a literal that large
    -- would ride a string-literal static (a separate gap on both
    -- backends), and (^) needs the $w$spowImpl1 worker (a separate
    -- CLR gap). Doubling keeps the probe on the lowered lane while
    -- still exercising multi-limb magnitudes end to end.
    big = dbl 100 1
    dbl :: Int -> Integer -> Integer
    dbl 0 acc = acc
    dbl k acc = dbl (k - 1) (acc + acc)
    r1 = goXor 0 1
    r2 = goAnd 0 1
    r3 = goMix 0 1
    r4 = (big `xor` s) + (big .&. fromIntegral n)
    goXor !acc i
      | i > n = acc
      | otherwise = goXor (acc + (fromIntegral i `xor` s)) (i + 1)
    goAnd !acc i
      | i > n = acc
      | otherwise = goAnd (acc + (fromIntegral i .&. s)) (i + 1)
    goMix !acc i
      | i > n = acc .&. 0x7fffffff
      | otherwise = goMix (acc + (fromIntegral i `xor` s)) (i + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 1000
  pure $ \\seed -> do
    let (a, b, c, d) = kernel n seed
    pure $! a + b + c + d

main :: IO ()
main = runBenchmark "s9intprobe" prepare
"""

# Canonical benchmarks re-proven live on llvm-pb in this slice
# (regression guard: the shared lowering edits must not disturb
# them). Modest parameters keep the suite fast; every leg still
# does real work and differs across canary seeds.
BENCH_LIVE: dict[str, dict[str, object]] = {
    "fib": {"tier": "tier1", "params": {"n": 26}},
    "tak": {"tier": "tier1", "params": {"x": 18, "y": 12, "z": 6}},
    "rfib": {"tier": "tier2", "params": {"n": 20000}},
}

# Canonical sources whose CLR emission this slice proves (plus the
# Integer probe). ``tail-sum`` is the unlock: it refused pre-fix on
# both backends.
CLR_EMIT_BENCHES: tuple[tuple[str, str], ...] = (
    ("tier1/fib", "Main.hs"),
    ("tier1/tak", "Main.hs"),
    ("tier2/rfib", "Main.hs"),
    ("tier1/tail-sum", "Main.hs"),
)


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def require_live_toolchain(test: unittest.TestCase) -> tuple[str, str, str]:
    """Skip unless the llvm-pb live leg can run; else return tool paths."""
    test.assertTrue(COMPILER.is_file(),
                    msg=f"missing compiler binary: {COMPILER} "
                    "(run `make canonical-multibackend-build` first)")
    ghc, clang = which("ghc"), which("clang")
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
                 work: Path, exe_name: str) -> tuple[Path, subprocess.CompletedProcess]:
    objdir = work / "native-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    exe = work / exe_name
    proc = run_capture(
        [ghc, "-O2", str(source),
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


class S9ContractTests(unittest.TestCase):
    """Regression (source contract): the Slot 4B lowering rules exist.

    Failing-first history: on the pre-fix tree ``tail-sum``
    refused at ``emit-target`` -- LLVM with
    ``GHC.Internal.Bignum.Integer integerXor`` (``unknown callee``)
    and CLR with ``GHC.Internal.Bignum.Integer integerAnd``
    (``unknown method``). The symbol/Note checks below fail there
    and pass here.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_llvm_integer_bitwise_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Canonical Integer Bignum Lowering]", src)
        for symbol in ("mstg.integerBitwise", "mstg.integerBitwiseLoop",
                       "mstg.integerNegateBuf", "integerBitwiseBuiltin",
                       "emitIntegerBitwise", "emitIntegerBitwiseLoop",
                       "emitIntegerNegateBuf",
                       '"integerAnd"', '"integerOr"', '"integerXor"'):
            self.assertIn(symbol, src,
                          msg=f"missing Integer-bitwise symbol: {symbol}")

    def test_clr_integer_lane_note_and_symbols(self) -> None:
        src = self._read(CLR_BACKEND)
        self.assertIn("Note [Canonical Integer Bitwise and Addition]", src)
        for symbol in ("CanonIntegerAdd", "CanonIntegerAnd",
                       "CanonIntegerOr", "CanonIntegerXor",
                       "CanonIntegerTruncate", "unboxInteger",
                       "reboxInteger", "lowerIntegerBinOp",
                       "lowerIntegerTruncate", "intConTag",
                       "bigNatAdd", "bigNatAnd", "bigNatOr", "bigNatXor"):
            self.assertIn(symbol, src,
                          msg=f"missing Integer-lane symbol: {symbol}")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no
        # benchmark id may appear as a code literal on the canonical
        # path. Comment cross-references in Notes are outside this gate.
        quoted = re.compile(
            r'"(?:primes|fib|tak|rfib|bernoulli|collatz|nqueens|'
            r'higher-order-pap|thunk-sieve|tail-sum|rb-tree-map|'
            r'mandelbrot|fannkuch|spectral|digits-of|wheel-sieve)"')
        for path in (LLVM_BACKEND, CLR_BACKEND, DRIVER, IN_TREE_PIPELINE):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")


def pe_facts(dll: bytes) -> dict[str, object]:
    """Minimal structural PE facts (not a verifier; the verifier is
    the emission-time ``verifyDll`` gate the CLR test observes)."""
    facts: dict[str, object] = {}
    facts["mz"] = dll[:2] == b"MZ"
    e_lfanew = struct.unpack_from("<I", dll, 0x3C)[0]
    facts["pe_sig"] = dll[e_lfanew:e_lfanew + 4] == b"PE\x00\x00"
    machine = struct.unpack_from("<H", dll, e_lfanew + 4)[0]
    facts["machine"] = machine
    facts["anycpu"] = machine == 0x014C
    facts["has_main"] = b"Main" in dll
    return facts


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


class S9LiveParityTests(unittest.TestCase):
    """Positive (+): same-source 2-seed live parity on llvm-pb."""

    def test_canonical_bench_live_parity(self) -> None:
        # Regression guard for the shared lowering edits: fib / tak
        # / rfib compile and run byte-identically (they did pre-fix;
        # the new dispatch arms and helpers must not disturb them).
        compiler, ghc, clang = require_live_toolchain(self)
        for bench, spec in BENCH_LIVE.items():
            with self.subTest(bench=bench):
                with tempfile.TemporaryDirectory(
                        prefix=f"canon-s9-{bench}-live-") as tmp:
                    work = Path(tmp)
                    tier = spec["tier"]
                    source = SUITE_DIR / tier / bench / "Main.hs"
                    self.assertTrue(source.is_file(),
                                    msg=f"missing canonical source: {source}")
                    run_live_parity(self, compiler, ghc, clang, source,
                                    source.parent, work,
                                    spec["params"], bench)

    def test_integer_probe_two_seed_live_parity(self) -> None:
        # The shared gap, proven live: boxed-Integer xor / and /
        # mask / 2^100 multi-limb / + / truncation through the new
        # lowering, byte-identical on both canary seeds.
        compiler, ghc, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-s9-int-live-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", INT_PROBE_SOURCE)
            src_hash = cmb.sha256_file(source)
            self.assertEqual(hashlib.sha256(
                INT_PROBE_SOURCE.encode("utf-8")).hexdigest(), src_hash)
            run_live_parity(self, compiler, ghc, clang, source, work,
                            work, INT_PROBE_PARAMS, "intprobe")


class S9RegressionCompileTests(unittest.TestCase):
    """Regression: the tail-sum emit-target gap is gone on both."""

    def _compile_ok(self, target: str, stem: str) -> None:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        with tempfile.TemporaryDirectory(
                prefix=f"canon-s9-{stem}-{target}-") as tmp:
            work = Path(tmp)
            source = SUITE_DIR / "tier1" / "tail-sum" / "Main.hs"
            artifact, proc = compile_target(str(COMPILER), target,
                                            source, work,
                                            f"tail-sum.{stem}")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg=f"tail-sum {target} compile failed: "
                             + stdout[:1000]
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            # The pre-fix gap markers must be gone, not just silent.
            self.assertNotIn("integerXor", stdout)
            self.assertNotIn("integerAnd", stdout)
            self.assertTrue(artifact.is_file())
            self.assertGreater(artifact.stat().st_size, 0,
                               msg="emitted empty artifact")

    def test_tail_sum_compiles_llvm_pb(self) -> None:
        # Pre-fix: CANONICAL_COMPILE_UNSUPPORTED naming
        # GHC.Internal.Bignum.Integer integerXor.
        self._compile_ok("llvm-pb", "bc")

    def test_tail_sum_compiles_clr(self) -> None:
        # Pre-fix: CANONICAL_COMPILE_UNSUPPORTED naming
        # GHC.Internal.Bignum.Integer integerAnd.
        self._compile_ok("clr", "dll")


class S9ClrEmissionTests(unittest.TestCase):
    """Positive (+): canonical sources emit verified CLR images."""

    def test_benches_emit_verified_dll(self) -> None:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        for rel, _name in CLR_EMIT_BENCHES:
            with self.subTest(bench=rel):
                with tempfile.TemporaryDirectory(
                        prefix="canon-s9-clr-") as tmp:
                    work = Path(tmp)
                    source = SUITE_DIR / rel / "Main.hs"
                    self.assertTrue(source.is_file(),
                                    msg=f"missing canonical source: {source}")
                    tag = rel.replace("/", "-")
                    artifact, proc = compile_target(
                        str(COMPILER), "clr", source, work, f"{tag}.dll")
                    stdout = (proc.stdout or b"").decode("utf-8", "replace")
                    self.assertEqual(proc.returncode, 0,
                                     msg=f"{rel} clr emission failed: "
                                     + stdout[:1000]
                                     + (proc.stderr or b"").decode(
                                         "utf-8", "replace")[:1000])
                    self.assertIn("CANONICAL_COMPILE_OK", stdout)
                    dll = artifact.read_bytes()
                    self.assertGreater(len(dll), 0,
                                       msg="emitted empty artifact")
                    facts = pe_facts(dll)
                    self.assertTrue(facts["mz"], msg="missing MZ magic")
                    self.assertTrue(facts["pe_sig"],
                                    msg="missing PE signature")
                    self.assertTrue(facts["anycpu"],
                                    msg=f"not an AnyCPU image: {facts}")
                    self.assertTrue(facts["has_main"],
                                    msg="no Main entry in image")
                    sidecar = artifact.with_suffix(".runtimeconfig.json")
                    self.assertTrue(sidecar.is_file(),
                                    msg=f"missing framework sidecar: {sidecar}")
                    config = json.loads(sidecar.read_text(encoding="utf-8"))
                    self.assertEqual(config["runtimeOptions"]["tfm"],
                                     "net10.0")
                    self.assertEqual(
                        config["runtimeOptions"]["framework"]["name"],
                        "Microsoft.NETCore.App")

    def test_integer_probe_emits_verified_dll(self) -> None:
        # The same Integer-probe bytes proven live on llvm-pb emit a
        # verified CLR image (dotnet absent: structural leg only).
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        with tempfile.TemporaryDirectory(prefix="canon-s9-int-clr-") as tmp:
            work = Path(tmp)
            source = write_source(work, "Probe.hs", INT_PROBE_SOURCE)
            artifact, proc = compile_target(str(COMPILER), "clr",
                                            source, work, "intprobe.dll")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg="int probe clr emission failed: "
                             + stdout[:1000]
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            facts = pe_facts(artifact.read_bytes())
            self.assertTrue(facts["mz"] and facts["pe_sig"]
                            and facts["anycpu"] and facts["has_main"],
                            msg=f"structurally invalid image: {facts}")


class S9NegativeTests(unittest.TestCase):
    """Negative (-): remaining gaps and misuse fail closed, never paired."""

    def _refuses(self, target: str, source: Path, *markers: str) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s9-neg-") as tmp:
            work = Path(tmp)
            artifact = work / "neg.out"
            proc = run_capture(
                [str(COMPILER), "--target", target,
                 "--source", str(source),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 3,
                             msg=f"gap must refuse with exit 3: {stdout[:500]}")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            for marker in markers:
                self.assertIn(marker, stdout,
                              msg=f"missing gap marker {marker!r}")
            self.assertFalse(artifact.is_file(),
                             msg="refused leg must leave zero artifacts")

    def test_wheel_sieve1_fails_closed_llvm_pb(self) -> None:
        # Not shared with tail-sum: recursive-list case-binder
        # capture stays an honest gap (no silent miscompile).
        self._refuses("llvm-pb",
                      SUITE_DIR / "tier2" / "wheel-sieve1" / "Main.hs",
                      "free variable not in scope", "ds1")

    def test_wheel_sieve1_fails_closed_clr(self) -> None:
        # The list append used by ``cycle`` stays an honest gap.
        self._refuses("clr",
                      SUITE_DIR / "tier2" / "wheel-sieve1" / "Main.hs",
                      "unknown method", "_x43__x43_")

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s9-negtgt-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "bogus",
                 "--source", str(SUITE_DIR / "tier1" / "fib" / "Main.hs"),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "neg.out"),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 2,
                             msg="unknown target must refuse with exit 2")

    def test_mandelbrot_has_no_canonical_cell(self) -> None:
        # Scope boundary: no mandelbrot canonical source exists, so
        # no coverage claim may name it. If one lands later, this
        # reminds its author to cover it explicitly.
        hits = [p for p in SUITE_DIR.rglob("*mandelbrot*")]
        self.assertEqual(hits, [],
                         msg=f"mandelbrot cell appeared: {hits[:3]}")
