# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend LIVE execution parity, slice 2 (Track F, 22-4A).

End-to-end proof for the 22-4A External Manifest Constants slice: the
exact same canonical ``benchmarks/suite/tier2/bernoulli/Main.hs``
source compiles through the real in-tree pipeline
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> Target``) with the
manifest-constant link gap closed, and the pinned native GHC 9.14
oracle runs it live on two distinct canary seeds.

Test triad (INV-QUAL-007) for the 22-4A defects:

* Regression: ``bernoulli`` via ``llvm-pb`` previously refused at
  link with ``unknown identifier`` -- the defining module of the
  library-private Enum-Ratio manifest constant (for example
  ``GHC.Internal.Real.$fEnumRatio1``, the ``IS 1#`` CAF the
  ``Rational`` recurrence threads through ``integerMul``) is never
  linked, so the bare external reference refused downstream. Both
  adapters now materialize the closed literal unfolding as a
  synthesized home binding (see Note [External Manifest Constants]
  in ``native-hs/mstg/StgToMstg.hs``) and the link keeps one copy
  of each exact-duplicate binding (see Note [Merge Drops
  Exact-Duplicate Bindings] in
  ``native-hs/mstg/StgMultiTargetPipeline.hs``). The old
  ``unknown identifier`` link refusal is gone; the remaining
  refusal names the honest downstream ``integerMul`` emit-target
  gap instead. Both legs fail on the pre-fix tree.
* Positive (+): the pinned GHC 9.14 oracle compiles the identical
  canonical bytes and runs them live on both canary seeds with
  distinct (never prebaked) stdout, a 64-hex source-hash proof,
  and a passing native-vs-native canary -- the denominator a
  future executable target must match byte-for-byte.
* Negative (-): every unexecutable leg fails closed with zero
  fabricated ratios -- the ``integerMul`` emit-target gap, the
  ``clr`` higher-order-global gap, and the ``wasmgc`` lifted
  gap all exit 3 with ``CANONICAL_COMPILE_UNSUPPORTED`` and emit
  no artifact; unknown targets and missing sources never report
  ``CANONICAL_COMPILE_OK``; tampered hashes and constant stdout
  never verify.

Targets whose host runtimes are absent are skipped dynamically;
the test reports the pinned oracle version it actually ran.
Only ``llvm-pb`` + ``clang`` could execute live (fib/tak/rfib,
covered by ``test_canonical_multibackend_live_exec.py``); the
Slice 3 test adds the executable ``bernoulli`` leg.
``bernoulli`` still has no ``clr``/``wasmgc`` leg (honest gaps).
"""
from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
BERNOULLI = ROOT / "benchmarks" / "suite" / "tier2" / "bernoulli" / "Main.hs"
BERNOULLI_PARAMS: dict[str, int] = {"m": 20}

STG_TO_MSTG = ROOT / "native-hs" / "mstg" / "StgToMstg.hs"
EXPORT = ROOT / "frontend" / "src" / "GhcJvm" / "Frontend" / "Export.hs"
PIPELINE = ROOT / "native-hs" / "mstg" / "StgMultiTargetPipeline.hs"

COMPILE_TIMEOUT = 900
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


class ManifestContractTests(unittest.TestCase):
    """Regression (source contract): the 22-4A synthesis rule exists in
    both adapters and the merge keeps one copy of exact duplicates.

    Fails on the pre-fix tree, which has neither the
    ``[External Manifest Constants]`` note nor the
    ``[Merge Drops Exact-Duplicate Bindings]`` note.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_manifest_rule_in_direct_mstg_adapter(self) -> None:
        src = self._read(STG_TO_MSTG)
        self.assertIn("Note [External Manifest Constants]", src)
        for symbol in ("manifestConst", "noteManifest", "synthManifest",
                       "ManifestConst", "manifestKey"):
            self.assertIn(symbol, src,
                          msg=f"missing manifest symbol: {symbol}")
        self.assertIn("isEvaldUnfolding", src)
        self.assertIn("isDataConId_maybe", src)

    def test_manifest_rule_mirrored_in_jstg_adapter(self) -> None:
        src = self._read(EXPORT)
        self.assertIn("See Note [External Manifest Constants]", src)
        for symbol in ("manifestConst", "noteManifest", "synthManifest",
                       "ManifestConst"):
            self.assertIn(symbol, src,
                          msg=f"JSTG adapter must mirror: {symbol}")

    def test_merge_drops_exact_duplicate_bindings(self) -> None:
        src = self._read(PIPELINE)
        self.assertIn("Note [Merge Drops Exact-Duplicate Bindings]", src)
        self.assertIn("dedupeTopItems", src)
        self.assertIn("dedupeOn tyconIdent", src)


class BernoulliNativeOracleTests(unittest.TestCase):
    """Positive (+): pinned GHC 9.14 runs the identical canonical
    bernoulli bytes live on both canary seeds with distinct stdout.

    This pins the denominator (source hash + per-seed oracle
    stdout) that a future executable bernoulli target must match
    byte-for-byte; no ratio is recorded here because there is no
    executable target leg to pair with (INV-TEST-004).
    """

    def test_pinned_oracle_is_ghc_914(self) -> None:
        ghc = which("ghc")
        self.assertIsNotNone(ghc, msg="pinned native ghc is required")
        assert ghc is not None
        proc = run_capture([ghc, "--version"], 60)
        self.assertEqual(proc.returncode, 0)
        version = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("9.14", version,
                      msg=f"oracle is not the pinned GHC 9.14: {version!r}")

    def test_bernoulli_two_seed_oracle_runs_distinct(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live oracle leg needs ghc on PATH")
        assert ghc is not None
        self.assertTrue(BERNOULLI.is_file(),
                        msg=f"missing canonical source: {BERNOULLI}")
        src_hash = cmb.sha256_file(BERNOULLI)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        seed2 = cmb.canary_seed(1)
        self.assertNotEqual(1, seed2)
        with tempfile.TemporaryDirectory(
                prefix="canon-s2-bern-oracle-") as tmp:
            work = Path(tmp)
            objdir = work / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            exe = work / "bern-native"
            proc = run_capture(
                [ghc, "-O2", str(BERNOULLI),
                 "-i" + str(HARNESS_DIR),
                 "-i" + str(BERNOULLI.parent),
                 "-odir", str(objdir), "-hidir", str(objdir),
                 "-o", str(exe)],
                COMPILE_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="pinned ghc -O2 failed on bernoulli: "
                             + (proc.stderr or b"").decode(
                                 "utf-8", "replace")[:2000])
            oracle_out: dict[int, bytes] = {}
            for seed in (1, seed2):
                argv = (cmb.build_argv(BERNOULLI_PARAMS, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = run_capture([str(exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"oracle failed seed={seed}")
                oracle_out[seed] = got.stdout or b""
                samples = cmb.parse_metrics_sidecar(
                    work / f"n-{seed}.txt")
                self.assertTrue(samples,
                                msg=f"empty metrics sidecar seed={seed}")
            # Both seeds do real work: stdout differs across seeds,
            # so the oracle itself is not prebaked output.
            self.assertNotEqual(oracle_out[1], oracle_out[seed2],
                                msg="oracle stdout constant across seeds: "
                                "bernoulli ignores its seed")
            passed, reason = cmb.verify_seeded_canary(
                dict(oracle_out), dict(oracle_out))
            self.assertTrue(passed, msg=reason)


class BernoulliGapProgressionTests(unittest.TestCase):
    """Regression + Negative (-): the manifest link gap is closed and
    every remaining bernoulli leg refuses honestly with no artifact.

    Regression anchor: before 22-4A the ``llvm-pb`` leg refused
    with ``unknown identifier`` at link. After 22-4A the
    synthesized home binding links, and the compile reaches
    ``emit-target`` where it honestly refuses the still-unsupported
    ``integerMul`` bignum callee. The ``clr``/``wasmgc`` legs keep
    their pre-existing honest gaps.
    """

    def compile_bernoulli(self, target: str, work: Path,
                          name: str) -> subprocess.CompletedProcess:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")
        artifact = work / name
        return run_capture(
            [str(COMPILER), "--target", target,
             "--source", str(BERNOULLI),
             "--harness-dir", str(HARNESS_DIR),
             "--out", str(artifact),
             "--workdir", str(work / "target-work")],
            COMPILE_TIMEOUT)

    @staticmethod
    def gap_stdout(proc: subprocess.CompletedProcess) -> str:
        return (proc.stdout or b"").decode("utf-8", "replace")

    def test_manifest_link_gap_closed_integer_mul_refused(self) -> None:
        """Regression: no ``unknown identifier`` link refusal remains.

        Slice 3 then closed the ``integerMul`` emit-target gap as
        well (see Note [Canonical Integer Bignum Lowering]), so the
        compile now succeeds: the ``unknown identifier`` link
        refusal is still gone, and the ``integerMul`` refusal is
        gone too. Full 2-seed live parity lives in the Slice 3
        test (``test_canonical_multibackend_live_exec_s3.py``).
        """
        with tempfile.TemporaryDirectory(prefix="canon-s2-bern-gap-") as tmp:
            work = Path(tmp)
            proc = self.compile_bernoulli("llvm-pb", work, "bern.bc")
            self.assertEqual(proc.returncode, 0,
                             msg="expected Slice 3 compile success, got "
                             f"rc={proc.returncode}: "
                             + self.gap_stdout(proc)[:500])
            stdout = self.gap_stdout(proc)
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertNotIn("unknown identifier", stdout,
                             msg="manifest link gap persists after 22-4A: "
                             + stdout[:500])
            self.assertNotIn("integerMul", stdout,
                             msg="integerMul gap persists after Slice 3: "
                             + stdout[:500])
            self.assertTrue((work / "bern.bc").is_file(),
                            msg="Slice 3 must emit the bernoulli artifact")

    def test_bernoulli_clr_gap_names_bignum_callee(self) -> None:
        # Slice 4 closed the higher-order-global refusal for the
        # programs it lowers, but ``bernoulli`` still needs the
        # unlisted ``integerAbs`` bignum callee: the honest gap
        # moved downstream and still fails closed with no artifact.
        with tempfile.TemporaryDirectory(prefix="canon-s2-bern-clr-") as tmp:
            work = Path(tmp)
            proc = self.compile_bernoulli("clr", work, "bern.out")
            self.assertEqual(proc.returncode, 3,
                             msg="expected honest gap (exit 3), got "
                             f"rc={proc.returncode}")
            stdout = self.gap_stdout(proc)
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn("integerAbs", stdout)
            self.assertFalse((work / "bern.out").exists())

    def test_bernoulli_wasmgc_gap_names_representation(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-s2-bern-wasm-") as tmp:
            work = Path(tmp)
            proc = self.compile_bernoulli("wasmgc", work, "bern.out")
            self.assertEqual(proc.returncode, 3,
                             msg="expected honest gap (exit 3), got "
                             f"rc={proc.returncode}")
            stdout = self.gap_stdout(proc)
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn("refuse-wasmgc", stdout)
            self.assertFalse((work / "bern.out").exists())

    def test_gap_never_pairs_a_ratio(self) -> None:
        """Negative (-): with no target artifact there is nothing to
        pair -- the missing target hash refuses fail-closed and the
        one-sided canary never verifies, so zero ratios fabricate."""
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(cmb.sha256_file(BERNOULLI), None)
        with self.assertRaises(ValueError):
            cmb.check_source_pairing(cmb.sha256_file(BERNOULLI), "")
        seed2 = cmb.canary_seed(1)
        native = {1: b"seed=1 checksum=10\n",
                  seed2: b"seed=2 checksum=20\n"}
        passed, _ = cmb.verify_seeded_canary(dict(native), {})
        self.assertFalse(passed)


class HonestToolRefusalTests(unittest.TestCase):
    """Negative (-): unknown targets, missing sources, and prebaked
    stdout all fail closed; absent tools skip instead of faking."""

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-s2-ref-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="canon-s2-ref-") as tmp:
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
        flat = {1: b"checksum 897848652\n",
                seed2: b"checksum 897848652\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)

    def test_toolchain_report_pins_oracle(self) -> None:
        versions = {
            "ghc": which("ghc") or "unavailable",
            "clang": which("clang") or "unavailable",
            "opt": which("opt") or "unavailable",
        }
        for tool, state in sorted(versions.items()):
            print(f"s2 toolchain {tool}: {state}")
        self.assertIsNotNone(which("ghc"),
                             msg="s2 oracle leg needs ghc on PATH")
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")


if __name__ == "__main__":
    unittest.main()
