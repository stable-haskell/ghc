# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 254 Linux9 stratified perf runner (Goal 0005).

Owned scope (exactly these two files, nothing else):

    scripts/run_linux9_stratified_perf.py
    tests/foundation/test_perf_w254_linux9_stratified_triad.py (this file)

Contract: ``run_linux9_stratified_perf.py`` sweeps the full variant
matrix (``stock``, ``ghc-ng-ncg``, ``ghc-ng-llvm``, ``temurin-jar``,
``graal-jar``) across stratified tiers (``tier1``/``tier2``/``tier3``)
on the ``x86_64-linux`` canonical platform. Every paired cell proves
INV-TEST-004 same-source provenance (SHA-256 of the exact ``.hs``
bytes on both sides plus a 2-seed canary that refuses constant
stdout); missing toolchains report honest
``unsupported-canonical-gap`` cells and never fabricated ratios.

Triad layout (INV-QUAL-007):

* regression: divergent/tampered sources fail the same-source gate
  failing-first; the dry-run matrix covers all 5 variants x 3 tiers.
* positive (+): identical sources verify to one digest; dry-run
  emits the full 15-leg matrix; a synthetic 2-benchmark suite
  produces a well-formed receipt on ``x86_64-linux`` with paired
  provenance; platform normalization reuses ``ingest_wave_results``.
* negative (-): unknown variant/tier, malformed platform, missing
  suite dir, empty benchmark selection, and protected receipt paths
  all fail closed (exit 2, no receipt); constant-stdout canaries
  refuse to pair.
"""

from __future__ import annotations

import hashlib
import json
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

import run_linux9_stratified_perf as runner  # noqa: E402
import ingest_wave_results as ingest  # noqa: E402

RUNNER = SCRIPTS / "run_linux9_stratified_perf.py"

FIB_HS = """module Main (main) where

import System.Environment (getArgs)

fib :: Int -> Integer
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

main :: IO ()
main = do
  args <- getArgs
  let n = case args of
        (x : _) -> read x :: Int
        [] -> 10
  print (fib (2 + (n `mod` 14)))
"""

SUM_HS = """module Main (main) where

import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let n = case args of
        (x : _) -> read x :: Integer
        [] -> 100
  print (sum [1 .. (100 + n)] :: Integer)
"""


def _sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _synthetic_suite(root: Path) -> Path:
    """Two-benchmark ``tier1`` suite with ``bench.json`` cells."""
    suite = root / "suite"
    for name, src in (("fib", FIB_HS), ("nsum", SUM_HS)):
        bench = suite / "tier1" / name
        bench.mkdir(parents=True, exist_ok=True)
        (bench / "Main.hs").write_text(src, encoding="utf-8")
        (bench / "bench.json").write_text(
            json.dumps({"benchmark": name, "tier": "tier1",
                        "main": "Main.hs"}),
            encoding="utf-8")
    return suite


def _run_cli(*argv: str) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(RUNNER), *argv],
                          capture_output=True, text=True, timeout=300,
                          cwd=str(ROOT))


def _resolve_ghc() -> str | None:
    """A working GHC binary, or ``None`` when the host has none."""
    found = shutil.which("ghc")
    if found:
        return found
    home = Path.home() / ".ghcup" / "bin"
    for name in ("ghc-9.8.4", "ghc-9.14.1", "ghc-9.14", "ghc"):
        cand = home / name
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    return None


class RegressionTests(unittest.TestCase):
    def test_divergent_sources_fail_same_source_gate(self) -> None:
        """Regression: pairing refuses divergent bytes failing-first."""
        with tempfile.TemporaryDirectory(
                prefix="w254-linux9-reg-") as tmp:
            first = Path(tmp) / "A.hs"
            second = Path(tmp) / "B.hs"
            first.write_text(FIB_HS, encoding="utf-8")
            second.write_text(SUM_HS, encoding="utf-8")
            with self.assertRaises(ValueError):
                runner.verify_same_source(first, second)

    def test_tampered_copy_fails_same_source_gate(self) -> None:
        """Regression: a one-byte tamper breaks the digest equality."""
        with tempfile.TemporaryDirectory(
                prefix="w254-linux9-reg-") as tmp:
            first = Path(tmp) / "A.hs"
            second = Path(tmp) / "B.hs"
            first.write_text(FIB_HS, encoding="utf-8")
            second.write_text(FIB_HS + "-- tampered\n", encoding="utf-8")
            self.assertNotEqual(_sha256_bytes(first.read_bytes()),
                                _sha256_bytes(second.read_bytes()))
            with self.assertRaises(ValueError):
                runner.verify_same_source(first, second)

    def test_dry_run_covers_full_matrix(self) -> None:
        """Regression: dry-run pins all 5 variants x 3 tiers."""
        proc = _run_cli("--matrix", "--dry-run", "--platform",
                        "x86_64-linux")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for variant in runner.MATRIX_VARIANTS:
            for tier in runner.STRATIFIED_TIERS:
                self.assertIn(f"{variant} x {tier}", proc.stdout)
        self.assertIn("matrix=15", proc.stdout)


class PositiveTests(unittest.TestCase):
    def test_identical_sources_verify_to_one_digest(self) -> None:
        """Positive: the same bytes verify to their SHA-256."""
        with tempfile.TemporaryDirectory(
                prefix="w254-linux9-pos-") as tmp:
            src = Path(tmp) / "Main.hs"
            src.write_text(FIB_HS, encoding="utf-8")
            self.assertEqual(runner.verify_same_source(src, src),
                             _sha256_bytes(FIB_HS.encode()))

    def test_variant_kinds_stratified(self) -> None:
        """Positive: native vs jar kinds split the matrix correctly."""
        for variant in ("stock", "ghc-ng-ncg", "ghc-ng-llvm"):
            self.assertEqual(runner.variant_kind(variant), "ghc-native")
        for variant in ("temurin-jar", "graal-jar"):
            self.assertEqual(runner.variant_kind(variant), "jar")
        self.assertEqual(len(runner.MATRIX_VARIANTS), 5)
        self.assertEqual(len(runner.STRATIFIED_TIERS), 3)

    def test_platform_normalization_reuses_ingest(self) -> None:
        """Positive: platform labels flow through ingest_wave_results."""
        self.assertEqual(
            ingest.normalize_platform("x86_64-linux", "linux-9"),
            "x86_64-linux")
        proc = _run_cli("--variants", "stock", "--tiers", "tier1",
                        "--dry-run", "--platform", "x86_64-linux")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("platform=x86_64-linux", proc.stdout)

    def test_synthetic_suite_receipt_paired(self) -> None:
        """Positive: a 2-benchmark suite receipts with real provenance."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host: live legs deferred")
        with tempfile.TemporaryDirectory(
                prefix="w254-linux9-pos-") as tmp:
            suite = _synthetic_suite(Path(tmp))
            out = Path(tmp) / "receipt.json"
            proc = _run_cli("--suite", str(suite), "--tiers", "tier1",
                            "--variants", "stock,ghc-ng-ncg",
                            "--ghc", ghc,
                            "--platform", "x86_64-linux",
                            "--allow-foreign-platform",
                            "--out", str(out))
            self.assertEqual(proc.returncode, 0,
                             f"stdout={proc.stdout}\nstderr={proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(receipt["schema"], runner.RECEIPT_SCHEMA)
            self.assertEqual(receipt["platform"], "x86_64-linux")
            self.assertEqual(receipt["counts"]["cells"], 4)
            for cell in receipt["cells"]:
                with self.subTest(cell=(cell["benchmark"],
                                        cell["variant"])):
                    self.assertEqual(cell["status"], "paired")
                    self.assertTrue(cell["seeded_canary_passed"])
                    self.assertRegex(
                        cell["canonical_source_sha256"], r"\A[0-9a-f]{64}\Z")
                    self.assertIsNotNone(
                        cell["ratio_target_over_native"])
            self.assertTrue(
                receipt["provenance"]["seeded_canary_passed"])
            self.assertEqual(
                len(receipt["provenance"]["canonical_source_sha256"]), 2)


class NegativeTests(unittest.TestCase):
    def test_unknown_variant_refused(self) -> None:
        proc = _run_cli("--variants", "stock,graal-exe", "--tiers",
                        "tier1", "--dry-run", "--platform",
                        "x86_64-linux")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("unknown variant", proc.stderr)

    def test_unknown_tier_refused(self) -> None:
        proc = _run_cli("--variants", "stock", "--tiers", "tier9",
                        "--dry-run", "--platform", "x86_64-linux")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("unknown tier", proc.stderr)

    def test_malformed_platform_refused(self) -> None:
        with self.assertRaises(ValueError):
            runner.plan_matrix(["stock"], ["nope"])
        with self.assertRaises(ValueError):
            runner.plan_matrix(["nope"], ["tier1"])
        proc = _run_cli("--matrix", "--dry-run", "--platform",
                        "linux9-unknown")
        self.assertEqual(proc.returncode, 2)

    def test_missing_suite_fails_closed_without_receipt(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="w254-linux9-neg-") as tmp:
            out = Path(tmp) / "receipt.json"
            proc = _run_cli("--suite", str(Path(tmp) / "no-suite"),
                            "--tiers", "tier1", "--variants", "stock",
                            "--platform", "x86_64-linux",
                            "--allow-foreign-platform",
                            "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(out.exists(), "no receipt on missing suite")

    def test_unknown_benchmark_selection_refused(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="w254-linux9-neg-") as tmp:
            suite = _synthetic_suite(Path(tmp))
            out = Path(tmp) / "receipt.json"
            proc = _run_cli("--suite", str(suite), "--tiers", "tier1",
                            "--variants", "stock", "--benchmarks",
                            "no-such-bench", "--platform",
                            "x86_64-linux", "--allow-foreign-platform",
                            "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(out.exists())

    def test_protected_receipt_path_refused(self) -> None:
        # Exercise the protected-path guard via a real run.
        with tempfile.TemporaryDirectory(
                prefix="w254-linux9-neg-") as tmp:
            suite = _synthetic_suite(Path(tmp))
            out = Path(tmp) / "perf-history.json"
            proc = _run_cli("--suite", str(suite), "--tiers", "tier1",
                            "--variants", "stock", "--platform",
                            "x86_64-linux", "--allow-foreign-platform",
                            "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(out.exists())

    def test_constant_stdout_canary_refuses_pairing(self) -> None:
        """Negative: prebaked (constant) stdout never pairs."""
        native = {7: b"42\n", 12345: b"42\n"}
        target = {7: b"42\n", 12345: b"42\n"}
        passed, _reason = runner.cmb.verify_seeded_canary(native, target)
        self.assertFalse(passed)

    def test_mismatched_stdout_canary_refuses_pairing(self) -> None:
        """Negative: target/native stdout divergence never pairs."""
        seed2 = runner.cmb.canary_seed(7)
        native = {7: b"fib 7\n", seed2: b"fib 9\n"}
        target = {7: b"fib 7\n", seed2: b"fib 8\n"}
        passed, _reason = runner.cmb.verify_seeded_canary(native, target)
        self.assertFalse(passed)


if __name__ == "__main__":
    unittest.main()
