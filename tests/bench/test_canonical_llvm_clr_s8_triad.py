# SPDX-License-Identifier: Apache-2.0
"""Canonical LLVM S9 / CLR S8 triad, tail-call + float + update slice.

End-to-end proof for the Slice 8/9 capabilities: tail-call
continuation lowering (``musttail``/``tail`` fastcc jumps, phi-backedge
loops, spilling-call demotion), IEEE-754 ``Double#``/``Float#``
arithmetic, ordered comparisons, conversions and NaN semantics, and
thunk blackholing with update-on-first-force on the LLVM leg; and the
pinned-GHC-9.14 symbolic float spellings (``+##``/``-##``/``*##``/
``/##``, ``int2Float#``/``float2Int#``/``float2Double#``/``double2Float#``)
on the CLR leg.

The positive live leg compiles one frozen lowering probe through the
real in-tree pipeline (``GHC -> StgToMstg -> MstgLint -> MstgOpt ->
llvm-pb``) to ``.bc``, links it with ``clang``, and runs it live with
byte-identical stdout to the pinned native GHC 9.14 oracle on two
distinct canary seeds (the anti-prebaking canary, INV-TEST-004). The
probe is synthetic but same-source: the exact bytes under test are
written once, compiled both ways, SHA-256 verified, and no ratio is
claimed anywhere. The CLR leg emits the same probe source to a
verified ``.dll`` image (``dotnet`` is absent on this host, so live
CLR execution skips as in S7).

Test triad (INV-QUAL-007) for the Slice 8/9 defects:

* Regression: on the pre-fix tree the probe's kernel (float
  comparisons plus mutual tail recursion plus shared thunks)
  miscompiled to nondeterministic ~2**32-scale garbage with exit 0:
  spilling tail calls carried ``musttail``/``tail`` across a
  caller-stack ``alloca`` overflow struct, and the backend reused the
  frame, so the callee read its own spills. The fix demotes spilling
  tail calls to plain calls (``tailKindFor``). Both live legs below
  fail there (wrong stdout) and pass here.
* Positive (+): the frozen probe compiles natively (pinned GHC 9.14
  ``-O2``) and to ``llvm-pb``, links with ``clang``, and runs live on
  both canary seeds with byte-identical (never prebaked) stdout, a
  64-hex source-hash proof, metrics sidecars on both legs, and a
  passing seeded canary; the same probe source emits a verified CLR
  ``.dll`` (``MZ`` magic, ``PE`` signature, AnyCPU, ``Main`` entry,
  valid ``.runtimeconfig.json`` sidecar); every leg carries external
  ``opt -passes=verify`` / ``llvm-bcanalyzer`` verification when
  installed.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated runs -- the self-referential thunk aborts fast on both
  sides (native ``<<loop>>``, target ``SIGTRAP`` via the black-hole
  update protocol) with nonzero exit; the ``sqrtDouble#`` transcendental
  refuses honestly at ``emit-target`` (exit 3,
  ``CANONICAL_COMPILE_UNSUPPORTED``, zero artifacts); unknown targets,
  missing sources, tampered source hashes, and prebaked (constant)
  stdout never pair. No ratio is claimed for any leg (INV-TEST-004).

Zero benchmark-name special-casing is used anywhere: the probe names
no benchmark, and every leg compiles the exact frozen probe bytes
(SHA-256 verified), never ``ClrLiveKernelsTier*`` corpora.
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

PROBE_PARAMS: dict[str, int] = {"n": 2000}

# Frozen Slice 8/9 lowering probe: the exact bytes compiled on both
# legs (SHA-256 pinned per run). Covers the deep self-tail-recursive
# loop, mutual tail recursion, Double#/Float# arithmetic, ordered
# comparisons, conversions, NaN semantics, and shared-thunk update.
PROBE_SOURCE = """{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Slice 8/9 live-parity probe: tail-call continuation lowering,
-- IEEE-754 Double#/Float# ops, and closure-update lowering.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word)

-- Deep self-tail-recursive loop (tail-call continuation lowering).
tailSum :: Int -> Int -> Int
tailSum !acc 0 = acc
tailSum !acc n = tailSum (acc + n) (n - 1)

-- Mutual tail recursion (direct mutual tail jumps).
isEvenT :: Int -> Bool
isEvenT 0 = True
isEvenT n = isOddT (n - 1)

isOddT :: Int -> Bool
isOddT 0 = False
isOddT n = isEvenT (n - 1)

-- Double# arithmetic (GHC 9.14 STG spells these +## / *## / int2Double#).
doubleSum :: Int -> Double
doubleSum n = go 0 0.0
  where
    go i acc
      | i >= n = acc
      | otherwise = go (i + 1) (acc + 1.5 * fromIntegral i)

-- Float# arithmetic (plusFloat# / timesFloat# / int2Float#) with a
-- double2Float# narrowing and float2Double# widening round trip.
floatSum :: Int -> Double
floatSum n = realToFrac (go 0 0.0 :: Float)
  where
    go i acc
      | i >= n = acc
      | otherwise = go (i + 1) (acc + 0.5 * fromIntegral i)

-- Ordered Double# comparisons (==## / <## / <=##) plus conversions
-- (double2Int#, word2Double#).
cmpConv :: Int -> Int
cmpConv n =
  let d = fromIntegral n :: Double
      w = fromIntegral n :: Word
      c1 = if d == fromIntegral n then 1 else 0
      c2 = if d < fromIntegral (n + 1) then 2 else 0
      c3 = if d <= fromIntegral n then 4 else 0
      wd = fromIntegral w :: Double
      back = floor wd :: Int
  in c1 + c2 * 3 + c3 * 5 + (floor d - n) * 7 + (back - n) * 11

-- Ordered NaN semantics: NaN /= NaN is True, NaN == NaN is False,
-- NaN < x is False (ordered predicates, matching GHC).
nanCheck :: Int -> Int
nanCheck seed =
  let z = fromIntegral seed - fromIntegral seed :: Double
      nan = z / z
  in (if nan /= nan then 1 else 0)
     + (if nan == nan then 2 else 0)
     + (if nan < 1.0 then 4 else 0)

-- Shared thunk evaluated once then updated (NO_UPD/update protocol):
-- the memoized value is reused, never recomputed.
sharedThunk :: Int -> Int
sharedThunk n =
  let !x = tailSum 0 n
  in x + x

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 2000
  pure $ \\seed ->
    -- Seed perturbs the workload by a bounded amount: stdout differs
    -- per seed while the loop trip counts stay small on every backend.
    let m = n + seed `mod` 256
        acc = tailSum 0 m
              + floor (doubleSum m)
              + floor (floatSum m)
              + cmpConv m
              + nanCheck seed
              + sharedThunk (m `mod` 500)
              + (if isEvenT m then 1 else 0)
              + (if isOddT m then 8 else 0)
    in pure $! acc

main :: IO ()
main = runBenchmark "s8probe" prepare
"""

# Self-referential thunk: must fail closed on both sides (native
# <<loop>>, target black-hole abort), never hang, never exit 0.
BLACKHOLE_SOURCE = """module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

loop :: Int
loop = let x = x in x

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 2000
  pure $ \\seed -> pure $! (loop + n + seed `mod` 256)

main :: IO ()
main = runBenchmark "negblackhole" prepare
"""

# Transcendental probe: sqrtDouble# is unsupported, never approximated.
SQRT_SOURCE = """module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

rootSum :: Int -> Double
rootSum n = go 0 0.0
  where
    go i acc
      | i >= n = acc
      | otherwise = go (i + 1) (acc + sqrt (fromIntegral i))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 2000
  pure $ \\seed -> pure $! floor (rootSum (n + seed `mod` 256))

main :: IO ()
main = runBenchmark "negsqrt" prepare
"""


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


def write_probe(work: Path, name: str, source: str) -> Path:
    """Write one frozen probe source; return its path."""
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


class Slice8ContractTests(unittest.TestCase):
    """Regression (source contract): the Slice 8/9 lowering rules exist.

    Failing-first history: on the pre-fix tree the tail-call,
    float-symbolic and blackholing lowerings were present but every
    spilling tail call carried ``musttail``/``tail`` across a
    caller-stack ``alloca`` overflow struct, so the probe kernel below
    miscompiled to nondeterministic ~2**32-scale garbage with exit 0.
    The ``tailKindFor`` demotion below fails there and passes here.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_tail_call_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Tail-Call Fastcc Continuation Jumps]", src)
        for symbol in ("tailKindFor", "TailMustTail", "TailCall",
                       "lowerDirectTail", "dispatchApply",
                       "emitApplyTramp", "buildOverflowStruct"):
            self.assertIn(symbol, src,
                          msg=f"missing tail-call symbol: {symbol}")

    def test_spilling_tail_demotion_rule(self) -> None:
        # The exact regression fix: spilling tail calls demote to
        # plain calls because the overflow struct dangles across
        # frame reuse; only register-only shapes keep their marker.
        src = self._read(LLVM_BACKEND)
        self.assertIn("tailKindFor :: Sig -> TailKind -> TailKind", src)
        self.assertIn("Spilling tail calls therefore demote", src)
        self.assertIn("no caller-stack address may", src)

    def test_float_symbolic_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Canonical Float Symbolic Primops]", src)
        for symbol in ("+##", "-##", "*##", "/##",
                       "==##", "/=##", "<##", "<=##", ">##", ">=##",
                       "int2Double#", "word2Double#", "double2Int#",
                       "double2Float#", "int2Float#", "word2Float#",
                       "float2Int#", "float2Double#"):
            self.assertIn(f'"{symbol}"', src,
                          msg=f"missing float symbolic primop: {symbol}")

    def test_blackhole_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Thunk Blackholing and Update Frames]", src)
        for symbol in ("bhTag", "mstgForce", "blackhole"):
            self.assertIn(symbol, src,
                          msg=f"missing update-protocol symbol: {symbol}")

    def test_clr_float_symbolic_spellings(self) -> None:
        src = self._read(CLR_BACKEND)
        for symbol in ("+##", "-##", "*##", "/##",
                       "==##", "/=##", "<##", "<=##", ">##", ">=##",
                       "int2Float#", "word2Float#", "float2Int#",
                       "float2Double#", "int2Double#", "word2Double#",
                       "double2Int#", "double2Float#"):
            self.assertIn(symbol, src,
                          msg=f"missing CLR float spelling: {symbol}")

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


class S8LiveParityTests(unittest.TestCase):
    """Positive (+): same-source 2-seed live parity, probe llvm-pb."""

    def test_probe_two_seed_live_parity(self) -> None:
        compiler, ghc, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-s8-probe-live-") as tmp:
            work = Path(tmp)
            source = write_probe(work, "Probe.hs", PROBE_SOURCE)
            src_hash = cmb.sha256_file(source)
            self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
            self.assertEqual(hashlib.sha256(
                PROBE_SOURCE.encode("utf-8")).hexdigest(), src_hash)
            proc = run_capture([ghc, "--version"], 60)
            self.assertIn("9.14",
                          (proc.stdout or b"").decode("utf-8", "replace"),
                          msg="oracle is not the pinned GHC 9.14")
            objdir = work / "native-obj"
            objdir.mkdir(parents=True, exist_ok=True)
            native_exe = work / "native-exe"
            proc = run_capture(
                [ghc, "-O2", str(source),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(work),
                 "-odir", str(objdir), "-hidir", str(objdir),
                 "-o", str(native_exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed on probe: "
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:2000])
            artifact, proc = compile_target(compiler, "llvm-pb", source,
                                            work, "probe.bc")
            self.assertEqual(proc.returncode, 0,
                             msg="target compile failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:2000])
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
            # External verification where installed (never fabricated).
            opt = which("opt")
            if opt is not None:
                proc = run_capture([opt, "-passes=verify", str(artifact)],
                                   LINK_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="opt -passes=verify failed: "
                                 + (proc.stderr or b"").decode("utf-8",
                                                              "replace")[:1000])
            else:
                print("verifier opt: unavailable; verify pass skipped")
            bca = which("llvm-bcanalyzer")
            if bca is not None:
                proc = run_capture([bca, str(artifact)], LINK_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="llvm-bcanalyzer failed")
            else:
                print("verifier llvm-bcanalyzer: unavailable; skipped")
            target_exe = work / "target-exe"
            proc = run_capture([clang, str(artifact), "-o",
                                str(target_exe)], LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="clang link of target .bc failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:2000])
            seed2 = cmb.canary_seed(1)
            self.assertNotEqual(1, seed2)
            native_out: dict[int, bytes] = {}
            target_out: dict[int, bytes] = {}
            for seed in (1, seed2):
                argv = (cmb.build_argv(PROBE_PARAMS, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"native execution failed seed={seed}")
                native_out[seed] = got.stdout or b""
                argv = (cmb.build_argv(PROBE_PARAMS, 3, 1, seed)
                        + [f"--metrics-out={work / f't-{seed}.txt'}"])
                got = run_capture([str(target_exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg="target execution failed "
                                 f"seed={seed} (rc={got.returncode})")
                target_out[seed] = got.stdout or b""
                self.assertEqual(target_out[seed], native_out[seed],
                                 msg=f"stdout differs seed={seed}: "
                                 f"native {len(native_out[seed])}B vs "
                                 f"target {len(target_out[seed])}B; "
                                 "no ratio may be paired")
                self.assertNotEqual(target_out[seed], b"",
                                    msg="empty target stdout")
            self.assertNotEqual(native_out[1], native_out[seed2],
                                msg="probe oracle stdout constant across "
                                "seeds: the probe ignores its seed")
            native_samples = cmb.parse_metrics_sidecar(work / "n-1.txt")
            target_samples = cmb.parse_metrics_sidecar(work / "t-1.txt")
            self.assertTrue(native_samples,
                            msg="empty native metrics sidecar")
            self.assertTrue(target_samples,
                            msg="empty target metrics sidecar")
            # 2-seed anti-prebaking canary (INV-TEST-004).
            passed, reason = cmb.verify_seeded_canary(native_out,
                                                      target_out)
            self.assertTrue(passed, msg=reason)


class S8ClrEmissionTests(unittest.TestCase):
    """Positive (+): the same probe source emits a verified CLR image."""

    def test_probe_emits_verified_dll(self) -> None:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        with tempfile.TemporaryDirectory(prefix="canon-s8-clr-") as tmp:
            work = Path(tmp)
            source = write_probe(work, "Probe.hs", PROBE_SOURCE)
            src_hash = cmb.sha256_file(source)
            self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
            artifact, proc = compile_target(str(COMPILER), "clr",
                                            source, work, "probe.dll")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg="probe clr emission failed: "
                             + stdout[:1000]
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertTrue(artifact.is_file())
            dll = artifact.read_bytes()
            self.assertGreater(len(dll), 0, msg="emitted empty artifact")
            facts = pe_facts(dll)
            self.assertTrue(facts["mz"], msg="missing MZ magic")
            self.assertTrue(facts["pe_sig"], msg="missing PE signature")
            self.assertTrue(facts["anycpu"],
                            msg=f"not an AnyCPU image: {facts}")
            self.assertTrue(facts["has_main"],
                            msg="no Main entry in image")
            sidecar = artifact.with_suffix(".runtimeconfig.json")
            self.assertTrue(sidecar.is_file(),
                            msg=f"missing framework sidecar: {sidecar}")
            config = json.loads(sidecar.read_text(encoding="utf-8"))
            self.assertEqual(config["runtimeOptions"]["tfm"], "net10.0")
            self.assertEqual(config["runtimeOptions"]["framework"]["name"],
                             "Microsoft.NETCore.App")


class S8NegativeTests(unittest.TestCase):
    """Negative (-): refusals and closed loops fail closed, no pairing."""

    def test_blackhole_loop_fails_closed_both_sides(self) -> None:
        # The self-referential thunk aborts fast on both sides: the
        # native oracle raises <<loop>> (exit 1) and the target traps
        # via the black-hole update protocol (SIGTRAP); neither hangs
        # and neither exits 0, so no stdout ever pairs.
        compiler, ghc, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-s8-blackhole-") as tmp:
            work = Path(tmp)
            source = write_probe(work, "Blackhole.hs", BLACKHOLE_SOURCE)
            objdir = work / "native-obj"
            objdir.mkdir(parents=True, exist_ok=True)
            native_exe = work / "native-exe"
            proc = run_capture(
                [ghc, "-O2", str(source),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(work),
                 "-odir", str(objdir), "-hidir", str(objdir),
                 "-o", str(native_exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed on blackhole probe")
            artifact, proc = compile_target(compiler, "llvm-pb", source,
                                            work, "black.bc")
            self.assertEqual(proc.returncode, 0,
                             msg="blackhole probe must compile: "
                             + (proc.stderr or b"").decode("utf-8",
                                                          "replace")[:1000])
            target_exe = work / "target-exe"
            proc = run_capture([clang, str(artifact), "-o",
                                str(target_exe)], LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="clang link of blackhole .bc failed")
            argv = (cmb.build_argv({"n": 10}, 1, 0, 1)
                    + [f"--metrics-out={work / 'n.txt'}"])
            got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
            self.assertNotEqual(got.returncode, 0,
                                msg="native <<loop>> must fail nonzero")
            self.assertIn("loop",
                          (got.stderr or b"").decode("utf-8",
                                                   "replace").lower())
            got = run_capture([str(target_exe)] + argv, RUN_TIMEOUT)
            self.assertNotEqual(got.returncode, 0,
                                msg="target black-hole abort must fail "
                                f"nonzero (rc={got.returncode})")
            self.assertNotIn(b"checksum", got.stdout or b"",
                             msg="aborted target must not emit a checksum")

    def test_sqrt_transcendental_refused_no_artifact(self) -> None:
        # Transcendentals are unsupported, never approximated: honest
        # exit-3 gap at emit-target with zero artifacts.
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s8-sqrt-") as tmp:
            work = Path(tmp)
            source = write_probe(work, "Sqrt.hs", SQRT_SOURCE)
            artifact, proc = compile_target(str(COMPILER), "llvm-pb",
                                            source, work, "sqrt.bc")
            self.assertEqual(proc.returncode, 3,
                             msg="sqrt leg must exit 3, got "
                             f"rc={proc.returncode}")
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn("sqrtDouble#", stdout)
            self.assertNotIn("CANONICAL_COMPILE_OK", stdout)
            self.assertFalse(artifact.exists(),
                             msg="honest gap must emit no artifact")

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s8-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "bogus",
                 "--source", str(SUITE_DIR / "tier2" / "primes"
                                 / "Main.hs"),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "x.out"),
                 "--workdir", str(work / "w")],
                RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 2)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_missing_source_flag_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s8-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "x.out"),
                 "--workdir", str(work / "w")],
                RUN_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 216041088\n",
                seed2: b"checksum 216041088\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)

    def test_tampered_source_hash_never_pairs(self) -> None:
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(
                cmb.sha256_file(SUITE_DIR / "tier2" / "primes"
                                / "Main.hs"), None)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(
                cmb.sha256_file(SUITE_DIR / "tier2" / "primes"
                                / "Main.hs"), "")


class S8ToolchainReportTests(unittest.TestCase):
    """Execution honesty: toolchain availability recorded per leg."""

    def test_toolchain_report_and_requirements(self) -> None:
        versions = {
            "ghc": which("ghc") or "unavailable",
            "clang": which("clang") or "unavailable",
            "opt": which("opt") or "unavailable",
            "llvm-as": which("llvm-as") or "unavailable",
            "llvm-bcanalyzer": which("llvm-bcanalyzer") or "unavailable",
            "dotnet": which("dotnet") or "unavailable",
            "ilverify": which("ilverify") or "unavailable",
        }
        for tool, state in sorted(versions.items()):
            print(f"s8 toolchain {tool}: {state}")
        ghc = which("ghc")
        self.assertIsNotNone(ghc, msg="s8 oracle leg needs ghc on PATH")
        assert ghc is not None
        proc = run_capture([ghc, "--version"], 60)
        self.assertIn("9.14", (proc.stdout or b"").decode("utf-8",
                                                           "replace"),
                      msg="oracle is not the pinned GHC 9.14")
        self.assertIsNotNone(which("clang"),
                             msg="s8 live leg needs clang on PATH")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")


if __name__ == "__main__":
    unittest.main()

