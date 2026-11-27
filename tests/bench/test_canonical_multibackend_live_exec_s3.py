# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend LIVE execution parity, slice 3 (Track F).

End-to-end proof for Slice 3, the LLVM bignum/apply slice: the exact
same canonical ``benchmarks/suite/tier2/bernoulli/Main.hs`` source
compiles through the real in-tree pipeline
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> Target``) to ``llvm-pb``
bitcode and executes live with byte-identical stdout to the pinned
native GHC 9.14 oracle on two distinct canary seeds (the
anti-prebaking canary, INV-TEST-004).

Test triad (INV-QUAL-007) for the Slice 3 defects:

* Regression: ``bernoulli`` via ``llvm-pb`` previously refused at
  ``emit-target`` with the still-unsupported ``integerMul`` bignum
  callee (exit 3, ``CANONICAL_COMPILE_UNSUPPORTED``, zero emitted
  artifacts). Slice 3 lowers the canonical ``Integer`` bignum family
  (see Note [Canonical Integer Bignum Lowering] in
  ``native-hs/llvm/MstgToLlvmBitcode.hs``), applies unknown closures
  at their independently pinned expected type (see Note
  [Expected-Type Higher-Order Apply]), returns unboxed pairs through
  anonymous structs (see Note [Unboxed Tuple Returns]), and keeps
  multi-lane pair-result closures local when their body applies a
  captured local (see Note [Lifted Higher-Order Pair Results] in
  ``native-hs/mstg/MstgOptGeneral.hs``). The ``integerMul``
  emit-target refusal is gone; the program compiles and runs.
  Both legs fail on the pre-fix tree.
* Positive (+): the identical canonical bytes compile natively
  (pinned GHC 9.14 ``-O2``) and to ``llvm-pb``, link with ``clang``,
  and run live on both canary seeds with byte-identical
  (never prebaked) stdout, a 64-hex source-hash proof, metrics
  sidecars on both legs, and a passing seeded canary.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated ratios -- unknown targets, missing sources, ill-typed
  sources, tampered source hashes, and constant (prebaked) stdout
  never verify and never pair. Absent host verifiers
  (``opt``/``llvm-bcanalyzer``) skip dynamically after recording
  their unavailability.

``fib``/``tak``/``rfib`` live parity stays covered by
``test_canonical_multibackend_live_exec.py``; this slice adds the
``bernoulli`` executable leg and the Slice 3 source contract.
"""
from __future__ import annotations

import hashlib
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
BERNOULLI = ROOT / "benchmarks" / "suite" / "tier2" / "bernoulli" / "Main.hs"
BERNOULLI_PARAMS: dict[str, int] = {"m": 20}

LLVM_BACKEND = ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
OPT_GENERAL = ROOT / "native-hs" / "mstg" / "MstgOptGeneral.hs"

BC_MAGIC = b"BC\xc0\xde"

COMPILE_TIMEOUT = 900
LINK_TIMEOUT = 300
RUN_TIMEOUT = 300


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


class Slice3ContractTests(unittest.TestCase):
    """Regression (source contract): the Slice 3 lowering rules exist.

    Fails on the pre-fix tree, which has neither the bignum lowering
    nor the expected-type apply, unboxed-tuple, and lift-guard notes.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_bignum_lowering_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Canonical Integer Bignum Lowering]", src)
        for symbol in ("integerMulBuiltin", "emitIntegerMul",
                       "mstg.integerMul", "emitIntegerBinOp"):
            self.assertIn(symbol, src,
                          msg=f"missing bignum symbol: {symbol}")

    def test_expected_type_apply_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Expected-Type Higher-Order Apply]", src)
        for symbol in ("applyClosureExpected", "applyClosureOn"):
            self.assertIn(symbol, src,
                          msg=f"missing apply symbol: {symbol}")

    def test_unboxed_tuple_note_and_symbols(self) -> None:
        src = self._read(LLVM_BACKEND)
        self.assertIn("Note [Unboxed Tuple Returns]", src)
        for symbol in ("conLayoutOf", "lowerCon"):
            self.assertIn(symbol, src,
                          msg=f"missing tuple symbol: {symbol}")

    def test_lift_guard_note_and_symbols(self) -> None:
        src = self._read(OPT_GENERAL)
        self.assertIn("Note [Lifted Higher-Order Pair Results]", src)
        for symbol in ("isMultiLaneResult", "appliedFunIdents"):
            self.assertIn(symbol, src,
                          msg=f"missing lift-guard symbol: {symbol}")


class BernoulliGapClosedTests(unittest.TestCase):
    """Regression: the ``integerMul`` emit-target refusal is gone.

    Failing-first history: on the pre-fix tree this exact compile
    exited 3 with ``CANONICAL_COMPILE_UNSUPPORTED`` naming
    ``integerMul`` at ``stage=emit-target`` and emitted no artifact.
    """

    def test_bernoulli_compiles_ok_no_gap(self) -> None:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        with tempfile.TemporaryDirectory(prefix="canon-s3-bern-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "bern.bc"
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--source", str(BERNOULLI),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg="bernoulli llvm-pb must compile: "
                             + stdout[:1000]
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertNotIn("unknown identifier", stdout)
            self.assertNotIn("integerMul", stdout)
            self.assertTrue(artifact.is_file())
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)


class BernoulliLiveParityTests(unittest.TestCase):
    """Positive (+): same-source 2-seed live parity, bernoulli llvm-pb."""

    def test_bernoulli_two_seed_live_parity(self) -> None:
        compiler, ghc, clang = require_live_toolchain(self)
        self.assertTrue(BERNOULLI.is_file(),
                        msg=f"missing canonical source: {BERNOULLI}")
        src_hash = cmb.sha256_file(BERNOULLI)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        self.assertEqual(hashlib.sha256(
            BERNOULLI.read_bytes()).hexdigest(), src_hash)
        with tempfile.TemporaryDirectory(prefix="canon-s3-bern-live-") as tmp:
            work = Path(tmp)
            objdir = work / "native-obj"
            objdir.mkdir(parents=True, exist_ok=True)
            native_exe = work / "native-exe"
            proc = run_capture(
                [ghc, "-O2", str(BERNOULLI),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(BERNOULLI.parent),
                 "-odir", str(objdir), "-hidir", str(objdir),
                 "-o", str(native_exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed on bernoulli: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            artifact = work / "target.bc"
            proc = run_capture(
                [compiler, "--target", "llvm-pb",
                 "--source", str(BERNOULLI),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="target compile failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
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
                argv = (cmb.build_argv(BERNOULLI_PARAMS, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"native execution failed seed={seed}")
                native_out[seed] = got.stdout or b""
                argv = (cmb.build_argv(BERNOULLI_PARAMS, 3, 1, seed)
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


class HonestRefusalTests(unittest.TestCase):
    """Negative (-): malformed inputs and tampered evidence fail closed."""

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s3-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "bogus",
                 "--source", str(BERNOULLI),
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
        with tempfile.TemporaryDirectory(prefix="canon-s3-ref-") as tmp:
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

    def test_type_error_source_never_pairs(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s3-ref-") as tmp:
            work = Path(tmp)
            source = work / "Bad.hs"
            source.write_text(
                "module Main (main) where\n"
                "main :: IO ()\n"
                "main = putStrLn 42\n",
                encoding="utf-8")
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--source", str(source),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "bad.bc"),
                 "--workdir", str(work / "w")],
                COMPILE_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                msg="ill-typed source must not compile")
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_tampered_source_hash_never_pairs(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s3-ref-") as tmp:
            work = Path(tmp)
            native_src = work / "Native.hs"
            native_src.write_text("module Main where\nmain = pure ()\n",
                                  encoding="utf-8")
            target_src = work / "Target.hs"
            target_src.write_text("module Main where\nmain = pure ()  \n",
                                  encoding="utf-8")
            with self.assertRaises(ValueError):
                cmb.check_source_pairing(cmb.sha256_file(native_src),
                                         cmb.sha256_file(target_src))

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 897848652\n",
                seed2: b"checksum 897848652\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)


class ToolchainReportTests(unittest.TestCase):
    """Positive (+): every installed verifier passes; absent ones skip.

    ``clang`` re-links the ``bernoulli`` artifact (proving the bitcode
    loads); ``opt -passes=verify`` / ``llvm-bcanalyzer`` run only when
    installed, with versions recorded here.
    """

    def test_toolchain_report_pins_oracle(self) -> None:
        versions = {
            "ghc": which("ghc") or "unavailable",
            "clang": which("clang") or "unavailable",
            "opt": which("opt") or "unavailable",
            "llvm-bcanalyzer": which("llvm-bcanalyzer") or "unavailable",
        }
        for tool, state in sorted(versions.items()):
            print(f"s3 toolchain {tool}: {state}")
        ghc = which("ghc")
        self.assertIsNotNone(ghc, msg="s3 oracle leg needs ghc on PATH")
        assert ghc is not None
        proc = run_capture([ghc, "--version"], 60)
        self.assertIn("9.14", (proc.stdout or b"").decode("utf-8",
                                                           "replace"),
                      msg="oracle is not the pinned GHC 9.14")
        self.assertIsNotNone(which("clang"),
                             msg="s3 live leg needs clang on PATH")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")

    def test_llvm_bitcode_verifies(self) -> None:
        compiler, _, _ = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-s3-verify-") as tmp:
            work = Path(tmp)
            artifact = work / "bern.bc"
            proc = run_capture(
                [compiler, "--target", "llvm-pb",
                 "--source", str(BERNOULLI),
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(artifact),
                 "--workdir", str(work / "target-work")],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0)
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
            opt = which("opt")
            if opt is not None:
                proc = run_capture([opt, "-passes=verify", str(artifact)],
                                   LINK_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="opt -passes=verify failed: "
                                 + (proc.stderr or b"").decode(
                                     "utf-8", "replace")[:1000])
            else:
                print("verifier opt: unavailable; verify pass skipped")
            bca = which("llvm-bcanalyzer")
            if bca is not None:
                proc = run_capture([bca, str(artifact)], LINK_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 msg="llvm-bcanalyzer failed")
            else:
                print("verifier llvm-bcanalyzer: unavailable; skipped")


if __name__ == "__main__":
    unittest.main()
