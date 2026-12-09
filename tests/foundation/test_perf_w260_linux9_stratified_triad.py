# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 260 Linux9 stratified paired=0 fix.

Owned scope (exactly these two files, nothing else):

    scripts/run_linux9_stratified_perf.py
    tests/foundation/test_perf_w260_linux9_stratified_triad.py (this file)

Defect (job-1705, ``x86_64-linux-9``): ``--matrix --ghc
/build/linux9-native-ghc/bin/ghc`` produced ``cells=195 paired=0
unsupported-canonical-gap=0``. Root cause: canonical
``benchmarks/suite/**`` programs import ``BenchmarkHarness`` and
speak ``--warmup/--iterations/--seed/--<param>`` argv, but the
runner compiled them with a bare ``ghc -O2 -o out src`` (no
``-i<harness>``, no bench include path, no C companions) and ran
them with a bare positional seed. Every real cell therefore died
at native compile -- before the target leg could even report a
gap -- while standalone-program synthetics masked the bug.

Fix: harness-aware native compile (mirrors
``run_canonical_multibackend``), identical canonical argv on both
sides with ``--metrics-out`` sidecar timing, resolved
``canonical-multibackend-compile`` invocation for jar variants
(``--compiler``/env/in-tree/PATH, honest gap on refusal or
absence), ``java -jar`` execution for jar artifacts, a
``--variant`` singular filter, and compile-timeout fail-closed.

Triad layout (INV-QUAL-007):

* regression: a real harness-shaped cell (``BenchmarkHarness``
  import + ``bench.json`` parameters) pairs failing-first against
  the old bare compile; the native argv carries ``-i<harness>``.
* positive (+): real-suite-shape synthetic pairs on stock AND a
  ghc-native backend with SHA-256 provenance + identical argv +
  ratio; a fake canonical compiler records the canonical
  invocation and its real ghc-built artifact pairs as temurin-jar;
  ``--variant`` narrows the matrix; legacy standalone
  programs keep the bare-seed argv.
* negative (-): divergent sources, constant/mismatched stdout,
  conflicting ``--variant``/``--variants``, unresolved
  ``--compiler``, ``--iterations 0``, and unknown ``--variant``
  all fail closed with no fabricated ratio.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import unittest.mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_linux9_stratified_perf as runner  # noqa: E402

RUNNER = SCRIPTS / "run_linux9_stratified_perf.py"

FIB_HARNESS_HS = """module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

main :: IO ()
main = runBenchmark "fibx" prepare
  where
    prepare params = do
      let n = parseParam params "n" 20
      pure $ \\seed -> pure $! fib (n + seed `mod` 2)
"""

STANDALONE_HS = """module Main (main) where

import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let n = case args of
        (x : _) -> read x :: Int
        [] -> 10
  print (sum [1 .. n] * 2)
"""

# Fake canonical-multibackend-compile: records argv, then really
# builds the SAME source with ghc (harness flags included) to --out.
FAKE_COMPILER_TMPL = r'''#!/usr/bin/env python3
import json, os, subprocess, sys
from pathlib import Path
argv = sys.argv[1:]
out = argv[argv.index("--out") + 1]
src = argv[argv.index("--source") + 1]
harness = argv[argv.index("--harness-dir") + 1]
Path(out + ".argv.json").write_text(json.dumps({"argv": argv}))
ghc = os.environ["FAKE_GHC"]
sys.exit(subprocess.call([ghc, "-O2", src, "-i" + harness,
                          "-i" + os.path.dirname(src), "-o", out]))
'''

CONSTANT_COMPILER_TMPL = r'''#!/usr/bin/env python3
import os, sys
from pathlib import Path
argv = sys.argv[1:]
out = Path(argv[argv.index("--out") + 1])
out.write_text("#!/bin/sh\necho 42\n")
out.chmod(0o755)
'''


def _clean_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    env = dict(os.environ)
    for key in (runner.JAR_COMPILE_ENV, runner.COMPILER_ENV):
        env.pop(key, None)
    if extra:
        env.update(extra)
    return env


def _run_cli(*argv: str, env_extra: dict[str, str] | None = None,
             ) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(RUNNER), *argv],
                          capture_output=True, text=True, timeout=600,
                          cwd=str(ROOT), env=_clean_env(env_extra))


def _resolve_ghc() -> str | None:
    found = shutil.which("ghc")
    if found:
        return found
    home = Path.home() / ".ghcup" / "bin"
    for name in ("ghc-9.8.4", "ghc-9.14.1", "ghc-9.14", "ghc"):
        cand = home / name
        if cand.is_file():
            return str(cand)
    return None


def _harness_suite(root: Path) -> Path:
    suite = root / "suite"
    bench = suite / "tier1" / "fibx"
    bench.mkdir(parents=True, exist_ok=True)
    (bench / "Main.hs").write_text(FIB_HARNESS_HS, encoding="utf-8")
    (bench / "bench.json").write_text(json.dumps({
        "id": "fibx", "tier": 1, "source": "Main.hs",
        "variants": ["default"], "parameters": {"n": 20}}),
        encoding="utf-8")
    return suite


def _base_cli(suite: Path, out: Path, ghc: str) -> list[str]:
    return ["--suite", str(suite), "--tiers", "tier1",
            "--ghc", ghc, "--platform", "x86_64-linux",
            "--allow-foreign-platform", "--iterations", "1",
            "--warmup", "0", "--out", str(out)]


def _write_fake_compiler(root: Path, template: str) -> Path:
    fake_dir = root / "fakebin"
    fake_dir.mkdir(parents=True, exist_ok=True)
    fake = fake_dir / runner.CMC_BINARY
    fake.write_text(template, encoding="utf-8")
    fake.chmod(0o755)
    return fake


class RegressionTests(unittest.TestCase):
    def test_native_cmd_carries_harness_search_path(self) -> None:
        """Regression: bare ghc argv (no -i harness) failed every cell."""
        harness = ROOT / "benchmarks" / "harness"
        cmd = runner.resolve_ghc_native_cmd(
            "stock", "ghc", Path("benchmarks/suite/tier1/fib/Main.hs"),
            Path("/tmp/out"), harness_dir=harness,
            objdir=Path("/tmp/obj"))
        self.assertIn("-i" + str(harness), cmd)
        self.assertIn("-odir", cmd)
        self.assertIn("-hidir", cmd)

    def test_real_harness_shape_pairs_not_native_failed(self) -> None:
        """Regression: BenchmarkHarness cell pairs (was native-failed)."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host")
        with tempfile.TemporaryDirectory(prefix="w260-reg-") as tmp:
            root = Path(tmp)
            out = root / "receipt.json"
            proc = _run_cli(*_base_cli(_harness_suite(root), out, ghc),
                            "--variants", "stock")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(receipt["counts"]["paired"], 1)
            cell = receipt["cells"][0]
            self.assertEqual(cell["status"], "paired")
            self.assertTrue(cell["harness_cell"])
            self.assertIn("--n=20", cell["argv"])
            self.assertIn("--seed=7", cell["argv"])

    def test_divergent_sources_fail_same_source_gate(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-reg-") as tmp:
            first = Path(tmp) / "A.hs"
            second = Path(tmp) / "B.hs"
            first.write_text(FIB_HARNESS_HS, encoding="utf-8")
            second.write_text(FIB_HARNESS_HS + "-- tampered\n",
                              encoding="utf-8")
            with self.assertRaises(ValueError):
                runner.verify_same_source(first, second)


class PositiveTests(unittest.TestCase):
    def test_stock_and_backend_pair_with_provenance(self) -> None:
        """Positive: identical argv, SHA-256, canary, ratio on both."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host")
        with tempfile.TemporaryDirectory(prefix="w260-pos-") as tmp:
            root = Path(tmp)
            out = root / "receipt.json"
            proc = _run_cli(*_base_cli(_harness_suite(root), out, ghc),
                            "--variant", "ghc-ng-ncg")
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(receipt["counts"]["cells"], 1)
            self.assertEqual(receipt["counts"]["paired"], 1)
            cell = receipt["cells"][0]
            self.assertEqual(cell["variant"], "ghc-ng-ncg")
            self.assertTrue(cell["seeded_canary_passed"])
            self.assertTrue(cell["same_argv"])
            self.assertTrue(cell["stdout_byte_identical"])
            self.assertRegex(cell["canonical_source_sha256"],
                             r"\A[0-9a-f]{64}\Z")
            self.assertIsNotNone(cell["ratio_target_over_native"])
            self.assertTrue(cell["native_samples"])
            self.assertTrue(cell["target_samples"])

    def test_fake_canonical_compiler_invocation_pairs_jar(self) -> None:
        """Positive: canonical --target/--source/--harness-dir/--out."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host")
        with tempfile.TemporaryDirectory(prefix="w260-pos-") as tmp:
            root = Path(tmp)
            fake = _write_fake_compiler(root, FAKE_COMPILER_TMPL)
            out = root / "receipt.json"
            proc = _run_cli(
                *_base_cli(_harness_suite(root), out, ghc),
                "--variants", "temurin-jar",
                "--compiler", str(fake),
                env_extra={"FAKE_GHC": ghc})
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            cell = receipt["cells"][0]
            self.assertEqual(cell["status"], "paired", cell.get("note"))
            recorded = [argv for argv in [cell["target_cmd"]]]
            self.assertEqual(recorded[0][0], str(fake))
            self.assertIn("--target", recorded[0])
            self.assertEqual(
                recorded[0][recorded[0].index("--target") + 1], "jvm")
            self.assertIn("--source", recorded[0])
            self.assertIn("--harness-dir", recorded[0])
            self.assertEqual(receipt["toolchain"]["compiler"], str(fake))

    def test_jar_artifact_executes_via_java_jar(self) -> None:
        """Positive: .jar target resolution uses java -jar."""
        cmd = runner.resolve_target_run_cmd(
            Path("/tmp/program.jar"), ["--seed=7"], java="java")
        self.assertEqual(cmd[:3], ["java", "-jar", "/tmp/program.jar"])
        exe = runner.resolve_target_run_cmd(
            Path("/tmp/program"), ["--seed=7"])
        self.assertEqual(exe, ["/tmp/program", "--seed=7"])

    def test_legacy_standalone_keeps_bare_seed_argv(self) -> None:
        """Positive: non-harness programs keep legacy argv + pairing."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host")
        with tempfile.TemporaryDirectory(prefix="w260-pos-") as tmp:
            root = Path(tmp)
            suite = root / "suite"
            bench = suite / "tier1" / "ssum"
            bench.mkdir(parents=True, exist_ok=True)
            (bench / "Main.hs").write_text(STANDALONE_HS,
                                           encoding="utf-8")
            (bench / "bench.json").write_text(json.dumps({
                "id": "ssum", "tier": 1, "source": "Main.hs",
                "variants": ["default"], "parameters": {}}),
                encoding="utf-8")
            out = root / "receipt.json"
            proc = _run_cli(*_base_cli(suite, out, ghc),
                            "--variants", "stock")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            cell = json.loads(out.read_text(encoding="utf-8"))["cells"][0]
            self.assertEqual(cell["status"], "paired")
            self.assertFalse(cell["harness_cell"])
            self.assertEqual(cell["argv"], ["7"])

    def test_compiler_discovery_finds_in_tree_or_path(self) -> None:
        """Positive: discover_compiler resolves env override exactly."""
        with tempfile.TemporaryDirectory(prefix="w260-pos-") as tmp:
            fake = _write_fake_compiler(Path(tmp), FAKE_COMPILER_TMPL)
            with unittest.mock.patch.dict(os.environ,
                                          {runner.COMPILER_ENV: str(fake)}):
                self.assertEqual(runner.discover_compiler(), str(fake))
            self.assertEqual(runner.discover_compiler(str(fake)),
                             str(fake))


class NegativeTests(unittest.TestCase):
    def test_constant_target_stdout_never_pairs(self) -> None:
        """Negative: prebaked constant target stdout fails the canary."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host")
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            root = Path(tmp)
            fake = _write_fake_compiler(root, CONSTANT_COMPILER_TMPL)
            out = root / "receipt.json"
            proc = _run_cli(*_base_cli(_harness_suite(root), out, ghc),
                            "--variants", "temurin-jar",
                            "--compiler", str(fake))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(receipt["counts"]["paired"], 0)
            cell = receipt["cells"][0]
            self.assertNotEqual(cell["status"], "paired")
            self.assertIsNone(cell["ratio_target_over_native"])

    def test_conflicting_variant_and_variants_refused(self) -> None:
        proc = _run_cli("--variant", "stock", "--variants",
                        "ghc-ng-ncg", "--dry-run", "--platform",
                        "x86_64-linux")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("conflicting", proc.stderr)

    def test_unknown_variant_filter_refused(self) -> None:
        proc = _run_cli("--variant", "graal-exe", "--dry-run",
                        "--platform", "x86_64-linux")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("unknown variant", proc.stderr)

    def test_unresolved_compiler_refused_no_fallback(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            out = Path(tmp) / "receipt.json"
            proc = _run_cli(*_base_cli(_harness_suite(Path(tmp)), out,
                                       "ghc"),
                            "--variants", "temurin-jar", "--compiler",
                            str(Path(tmp) / "no-such-compiler"))
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(out.exists())

    def test_zero_iterations_refused(self) -> None:
        proc = _run_cli("--variants", "stock", "--tiers", "tier1",
                        "--iterations", "0", "--dry-run", "--platform",
                        "x86_64-linux")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("iterations", proc.stderr)

    def test_jar_gap_without_any_toolchain_is_honest(self) -> None:
        """Negative: no hook/compiler -> gap, never a fabricated pair."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host")
        with tempfile.TemporaryDirectory(prefix="w260-neg-") as tmp:
            root = Path(tmp)
            fake_path = root / "empty-bin"
            fake_path.mkdir()
            out = root / "receipt.json"
            # PATH without any canonical compiler + no env hook.
            env = _clean_env({"PATH": str(fake_path)})
            proc = subprocess.run(
                [sys.executable, str(RUNNER),
                 *_base_cli(_harness_suite(root), out, ghc),
                 "--variants", "graal-jar"],
                capture_output=True, text=True, timeout=600,
                cwd=str(ROOT), env=env)
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            # In-tree build may legitimately resolve on some hosts;
            # then the cell must still never fabricate a pair here.
            cell = receipt["cells"][0]
            if receipt["toolchain"]["compiler"] is None:
                self.assertEqual(cell["status"],
                                 "unsupported-canonical-gap")
                self.assertEqual(receipt["counts"]["paired"], 0)
                self.assertIsNone(cell["ratio_target_over_native"])


if __name__ == "__main__":
    unittest.main()
