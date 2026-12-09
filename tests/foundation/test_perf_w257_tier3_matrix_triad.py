# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 257 Tier-3 linux9 runner slice (Goal 0005).

Owned scope (exactly these two files, nothing else):

    scripts/run_linux9_stratified_perf.py
    tests/foundation/test_perf_w257_tier3_matrix_triad.py (this file)

Contract: the Wave 257 slice extends the Wave 254 stratified runner so
Tier-3 (spectral/shootout) jar cells forward a pinned ``--libdir``
cleanly to ``canonical-multibackend-compile`` (appended
``--libdir <dir>`` when the ``LINUX9_JAR_COMPILE`` hook names that
binary, or substituted into a ``{libdir}`` placeholder; omitted by
default per INV-COMP-001 and never decorating foreign hooks), every
executed cell pins INV-TEST-004 provenance (canonical ``.hs``
SHA-256 plus per-side stdout SHA-256 digests over the two canary
seeds), and ``--host x86_64-linux-9`` derives the canonical
``x86_64-linux`` platform plus receipt emission seamlessly.

Triad layout (INV-QUAL-007):

* regression: the canonical-multibackend-compile hook without a
  pinned libdir omits ``--libdir`` (INV-COMP-001 default); the
  ``x86_64-linux-9`` host and platform spellings land on the
  canonical platform in dry-run.
* positive (+): a pinned libdir is forwarded to the
  canonical-multibackend-compile hook and substituted into
  ``{libdir}`` placeholders; foreign hooks stay untouched; a live
  Tier-3 synthetic suite receipts paired cells carrying matching
  per-side stdout digests, two distinct canary seeds, and
  host/libdir invocation provenance.
* negative (-): an unknown ``--libdir`` fails closed (exit 2, no
  receipt); an unrecognizable host without ``--platform`` fails
  closed; a tampered per-side stdout digest pair is refused by the
  ingest verifier; divergent stdout hashes to divergent digests.
"""

from __future__ import annotations

import hashlib
import json
import os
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
import ingest_linux9_stratified_perf as ingest_linux9  # noqa: E402

RUNNER = SCRIPTS / "run_linux9_stratified_perf.py"

TIER3_FIB_HS = """module Main (main) where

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

TIER3_SUM_HS = """module Main (main) where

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


def _synthetic_tier3_suite(root: Path) -> Path:
    """Two-benchmark ``tier3`` suite with ``bench.json`` cells."""
    suite = root / "suite"
    for name, src in (("spec-fib", TIER3_FIB_HS),
                      ("shoot-sum", TIER3_SUM_HS)):
        bench = suite / "tier3" / name
        bench.mkdir(parents=True, exist_ok=True)
        (bench / "Main.hs").write_text(src, encoding="utf-8")
        (bench / "bench.json").write_text(
            json.dumps({"benchmark": name, "tier": "tier3",
                        "main": "Main.hs"}),
            encoding="utf-8")
    return suite


def _run_cli(*argv: str,
             env_extra: dict[str, str] | None = None
             ) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if env_extra:
        env.update(env_extra)
    return subprocess.run([sys.executable, str(RUNNER), *argv],
                          capture_output=True, text=True, timeout=300,
                          cwd=str(ROOT), env=env)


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
    def test_cmc_hook_without_libdir_omits_flag(self) -> None:
        """Regression: unpinned default never decorates the hook."""
        template = ("canonical-multibackend-compile --source {src} "
                    "--out {out}")
        with tempfile.TemporaryDirectory(
                prefix="w257-libdir-reg-") as tmp:
            src = Path(tmp) / "Main.hs"
            src.write_text(TIER3_FIB_HS, encoding="utf-8")
            out = Path(tmp) / "a.jar"
            old = os.environ.get(runner.JAR_COMPILE_ENV)
            os.environ[runner.JAR_COMPILE_ENV] = template
            try:
                argv = runner.resolve_jar_cmd("temurin-jar", src, out)
            finally:
                if old is None:
                    os.environ.pop(runner.JAR_COMPILE_ENV, None)
                else:
                    os.environ[runner.JAR_COMPILE_ENV] = old
        self.assertIsNotNone(argv)
        assert argv is not None
        self.assertNotIn("--libdir", argv)
        self.assertIn(str(src), argv)
        self.assertIn(str(out), argv)

    def test_host_linux9_lands_on_canonical_platform(self) -> None:
        """Regression: ``--host x86_64-linux-9`` runs seamlessly."""
        proc = _run_cli("--tiers", "tier3", "--variants", "stock",
                        "--dry-run", "--host", "x86_64-linux-9")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("platform=x86_64-linux", proc.stdout)
        self.assertIn("stock x tier3", proc.stdout)

    def test_platform_linux9_alias_lands_on_canonical(self) -> None:
        """Regression: explicit ``--platform x86_64-linux-9`` accepted."""
        proc = _run_cli("--tiers", "tier3", "--variants", "stock",
                        "--dry-run", "--platform", "x86_64-linux-9")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("platform=x86_64-linux", proc.stdout)

    def test_normalize_requested_platform_prefers_explicit(self) -> None:
        """Regression: explicit platform wins over a foreign host."""
        self.assertEqual(
            runner.normalize_requested_platform("x86_64-linux",
                                                "buildhost-9"),
            "x86_64-linux")
        self.assertEqual(
            runner.normalize_requested_platform(None, "x86_64-linux-9"),
            "x86_64-linux")


class PositiveTests(unittest.TestCase):
    def test_pinned_libdir_forwarded_to_cmc_hook(self) -> None:
        """Positive: pinned libdir appends ``--libdir`` to the hook."""
        template = ("canonical-multibackend-compile --source {src} "
                    "--out {out}")
        with tempfile.TemporaryDirectory(
                prefix="w257-libdir-pos-") as tmp:
            libdir = Path(tmp) / "libdir"
            libdir.mkdir()
            src = Path(tmp) / "Main.hs"
            src.write_text(TIER3_FIB_HS, encoding="utf-8")
            out = Path(tmp) / "a.jar"
            old = os.environ.get(runner.JAR_COMPILE_ENV)
            os.environ[runner.JAR_COMPILE_ENV] = template
            try:
                argv = runner.resolve_jar_cmd("temurin-jar", src, out,
                                              libdir=str(libdir))
            finally:
                if old is None:
                    os.environ.pop(runner.JAR_COMPILE_ENV, None)
                else:
                    os.environ[runner.JAR_COMPILE_ENV] = old
        self.assertIsNotNone(argv)
        assert argv is not None
        self.assertEqual(argv[-2:], ["--libdir", str(libdir)])

    def test_libdir_placeholder_substituted(self) -> None:
        """Positive: a ``{libdir}`` placeholder is substituted."""
        template = "my-javac --libdir {libdir} --src {src} --out {out}"
        with tempfile.TemporaryDirectory(
                prefix="w257-libdir-pos-") as tmp:
            libdir = Path(tmp) / "libdir"
            libdir.mkdir()
            src = Path(tmp) / "Main.hs"
            src.write_text(TIER3_FIB_HS, encoding="utf-8")
            out = Path(tmp) / "a.jar"
            old = os.environ.get(runner.JAR_COMPILE_ENV)
            os.environ[runner.JAR_COMPILE_ENV] = template
            try:
                argv = runner.resolve_jar_cmd("graal-jar", src, out,
                                              libdir=str(libdir))
            finally:
                if old is None:
                    os.environ.pop(runner.JAR_COMPILE_ENV, None)
                else:
                    os.environ[runner.JAR_COMPILE_ENV] = old
        self.assertIsNotNone(argv)
        assert argv is not None
        self.assertIn(str(libdir), argv)
        self.assertNotIn("--libdir", argv[:1])

    def test_foreign_hook_never_decorated(self) -> None:
        """Positive: foreign hooks never receive surprise flags."""
        template = "my-javac --src {src} --out {out}"
        with tempfile.TemporaryDirectory(
                prefix="w257-libdir-pos-") as tmp:
            src = Path(tmp) / "Main.hs"
            src.write_text(TIER3_FIB_HS, encoding="utf-8")
            out = Path(tmp) / "a.jar"
            old = os.environ.get(runner.JAR_COMPILE_ENV)
            os.environ[runner.JAR_COMPILE_ENV] = template
            try:
                argv = runner.resolve_jar_cmd("temurin-jar", src, out,
                                              libdir="/pinned/ghc/lib")
            finally:
                if old is None:
                    os.environ.pop(runner.JAR_COMPILE_ENV, None)
                else:
                    os.environ[runner.JAR_COMPILE_ENV] = old
        self.assertEqual(argv, ["my-javac", "--src", str(src),
                               "--out", str(out)])

    def test_tier3_matrix_dry_run_covers_jar_legs(self) -> None:
        """Positive: Tier-3 dry-run covers all 5 variants."""
        proc = _run_cli("--tiers", "tier3", "--matrix", "--dry-run",
                        "--platform", "x86_64-linux")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for variant in runner.MATRIX_VARIANTS:
            self.assertIn(f"{variant} x tier3", proc.stdout)
        self.assertIn("matrix=5", proc.stdout)

    def test_tier3_receipt_pins_stdout_digests(self) -> None:
        """Positive: paired Tier-3 cells pin matching stdout digests."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host: live legs "
                                    "deferred")
        with tempfile.TemporaryDirectory(
                prefix="w257-tier3-pos-") as tmp:
            suite = _synthetic_tier3_suite(Path(tmp))
            out = Path(tmp) / "receipt.json"
            proc = _run_cli("--suite", str(suite), "--tiers", "tier3",
                            "--variants", "stock,ghc-ng-ncg",
                            "--ghc", ghc,
                            "--host", "x86_64-linux-9",
                            "--allow-foreign-platform",
                            "--out", str(out))
            self.assertEqual(proc.returncode, 0,
                             f"stdout={proc.stdout}\nstderr={proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(receipt["schema"], runner.RECEIPT_SCHEMA)
            self.assertEqual(receipt["platform"], "x86_64-linux")
            self.assertEqual(receipt["host"], "x86_64-linux-9")
            self.assertEqual(receipt["toolchain"]["libdir"],
                             "pinned-default")
            self.assertIsNone(receipt["invocation"]["libdir"])
            self.assertEqual(receipt["counts"]["cells"], 4)
            for cell in receipt["cells"]:
                with self.subTest(cell=(cell["benchmark"],
                                        cell["variant"])):
                    self.assertEqual(cell["status"], "paired")
                    self.assertTrue(cell["seeded_canary_passed"])
                    self.assertRegex(
                        cell["canonical_source_sha256"], r"\A[0-9a-f]{64}\Z")
                    seeds = cell["seeded_canary_seeds"]
                    self.assertIsInstance(seeds, list)
                    self.assertEqual(len(seeds), 2)
                    self.assertNotEqual(seeds[0], seeds[1])
                    self.assertRegex(cell["native_stdout_sha256"],
                                     r"\A[0-9a-f]{64}\Z")
                    self.assertEqual(cell["native_stdout_sha256"],
                                     cell["target_stdout_sha256"])
            verdict, reason = ingest_linux9.verify_receipt(receipt)
            self.assertIsNotNone(verdict, reason)


class NegativeTests(unittest.TestCase):
    def test_unknown_libdir_refused_without_receipt(self) -> None:
        """Negative: a pinned libdir that is not a dir fails closed."""
        with tempfile.TemporaryDirectory(
                prefix="w257-libdir-neg-") as tmp:
            suite = _synthetic_tier3_suite(Path(tmp))
            out = Path(tmp) / "receipt.json"
            proc = _run_cli("--suite", str(suite), "--tiers", "tier3",
                            "--variants", "stock",
                            "--platform", "x86_64-linux",
                            "--libdir", str(Path(tmp) / "no-such-libdir"),
                            "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("--libdir", proc.stderr)
            self.assertFalse(out.exists(), "no receipt on bad libdir")

    def test_unrecognizable_host_refused_without_platform(self) -> None:
        """Negative: a foreign host with no platform fails closed."""
        proc = _run_cli("--tiers", "tier3", "--variants", "stock",
                        "--dry-run", "--host", "buildhost-9")
        self.assertEqual(proc.returncode, 2)
        self.assertNotIn("stock x tier3", proc.stdout)

    def test_malformed_platform_still_refused(self) -> None:
        """Negative: unknown platform spellings still fail closed."""
        proc = _run_cli("--matrix", "--dry-run", "--platform",
                        "linux9-unknown")
        self.assertEqual(proc.returncode, 2)
        with self.assertRaises(ValueError):
            runner.normalize_requested_platform("linux9-unknown", None)

    def test_divergent_stdout_hashes_to_divergent_digests(self) -> None:
        """Negative: stdout divergence is digest-visible per side."""
        native = [b"fib 7\n", b"fib 9\n"]
        diverged = [b"fib 7\n", b"fib 8\n"]
        self.assertNotEqual(runner.stdout_digest(native),
                            runner.stdout_digest(diverged))
        self.assertEqual(runner.stdout_digest(native),
                         runner.stdout_digest(list(native)))

    def test_tampered_digest_pair_refused_by_ingest(self) -> None:
        """Negative: a mismatched stdout digest pair never ingests."""
        ghc = _resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC on this host: live legs "
                                    "deferred")
        with tempfile.TemporaryDirectory(
                prefix="w257-tier3-neg-") as tmp:
            suite = _synthetic_tier3_suite(Path(tmp))
            out = Path(tmp) / "receipt.json"
            proc = _run_cli("--suite", str(suite), "--tiers", "tier3",
                            "--variants", "stock",
                            "--ghc", ghc,
                            "--platform", "x86_64-linux",
                            "--allow-foreign-platform",
                            "--out", str(out))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            receipt = json.loads(out.read_text(encoding="utf-8"))
            paired = [c for c in receipt["cells"]
                      if c["status"] == "paired"]
            self.assertTrue(paired, "need a paired cell to tamper")
            paired[0]["target_stdout_sha256"] = "0" * 64
            verdict, reason = ingest_linux9.verify_receipt(receipt)
            self.assertIsNone(verdict, reason)
            self.assertIn("stdout digests", reason)


if __name__ == "__main__":
    unittest.main()
