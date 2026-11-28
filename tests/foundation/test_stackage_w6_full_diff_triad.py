#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 full-diff live campaign & closeout triad (stackage-conformance).

Multi-package differential execution through ``run_wave``: the full
pinned Wave-6 probe corpus plus real upstream ``--extra-source`` suites
run on BOTH legs with identical seeds/flags, per-suite receipts keep
the Wave-4 key contract plus ``source_sha256`` (same-source,
INV-TEST-004), and the wave aggregates into ``w6-wave.json`` consumable
by ``render_stackage_pixel_report --wave-dir``.

- regression: the exact failing-first closeout reproducers -- a wave
  carrying one diverged suite must exit nonzero with
  ``output-diff`` counts and a captured ``reproducer.sh`` (never a
  silent partial pass), and a wave naming a missing extra-source must
  refuse as a harness error (exit 2) with no fabricated
  ``w6-wave.json``;
- positive (+): the full 11-probe corpus plus two real upstream-shaped
  extra-source suites pass byte-identically on both real ``ghc`` legs
  with exact ``w6-wave.json`` suites/counts, every receipt carries the
  Wave-4 keys and a hex64 ``source_sha256``, the wave seed is recorded,
  and the whole report dir projects through the pixel reporter
  (``2N`` cells, dashboard/rendering compatible);
- negative (-): corrupt, missing, or adversarial wave inputs fail
  closed deterministically -- tampered counts / deleted suites /
  forged passes are refused by ``check``, an empty report dir reports
  ``missing:suites``, malformed ``--extra-source`` specs exit 2, and
  the pixel projector refuses a corrupt wave instead of rendering it.

Real-``ghc`` legs run only when ``ghc`` is on ``PATH`` (skipped
otherwise, never faked); stub-compiler legs prove the orchestration
and fail-closed gates with zero toolchain dependence. No network, no
remote hosts, no JVM leg required (it runs wherever
``jvm-unknown-java25-ghc`` exists).
"""

from __future__ import annotations

import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver
import render_stackage_pixel_report as pixel

GHC = shutil.which("ghc")

HEX64 = set("0123456789abcdef")

# Two real upstream-shaped suites run as ``--extra-source`` entries
# (``origin=upstream``): distinct packages, distinct bytes, boot-library
# imports only so plain ``ghc`` builds them with no package-db setup.
EXTRA_UPSTREAM_A = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "w6-up-a: tasty-suite: prop_addition: OK"
  putStrLn "w6-up-a: tasty-suite: unit_singleton: OK"
  putStrLn "All 6 tests passed"
"""

EXTRA_UPSTREAM_B = """\
module Main (main) where

main :: IO ()
main = do
  putStrLn "w6-up-b: +++ OK, passed 100 tests."
"""


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT``, emits a fixed runner, exits 0."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _wave_with_stubs(test: unittest.TestCase, extra: list | None = None,
                     seed: str = "42"):
    """Full-corpus wave on stub legs; returns (tmp, wave, code, rep)."""
    tmp = Path(tempfile.mkdtemp(prefix="w6full-"))
    test.addCleanup(shutil.rmtree, str(tmp), True)
    probe_dir = tmp / "probes"
    driver.emit_probes(probe_dir)
    native = _write_stub(tmp / "native-ghc",
                         _compiler_stub("echo 'w6-full-stub-agree'\n"))
    target = _write_stub(tmp / "target-ghc",
                         _compiler_stub("echo 'w6-full-stub-agree'\n"))
    work = tmp / "work"
    rep = tmp / "rep"
    wave, code = driver.run_wave(
        probe_dir, work, rep, native, target, seed, 60, 60,
        extra_sources=extra)
    return tmp, wave, code, rep


def _wave6_suite_paths(rep: Path) -> list[Path]:
    return sorted(rep.glob("*.suite.json"))


class Regression(unittest.TestCase):
    """Regression: diverged and missing suites fail closed at wave scope."""

    def test_diverged_wave_fails_closed_with_reproducer(self) -> None:
        # Exact closeout reproducer: every target leg emits different
        # bytes, so the whole wave diverges. The wave must refuse a
        # pass, keep a schema-valid report, and capture a reproducer --
        # never a silent partial pass.
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            probe_dir = base / "probes"
            driver.emit_probes(probe_dir)
            extra_src = base / "UpstreamB.hs"
            extra_src.write_text(EXTRA_UPSTREAM_B, encoding="utf-8")
            native = _write_stub(base / "native-ghc",
                                 _compiler_stub("echo 'w6-agree'\n"))
            target = _write_stub(base / "target-ghc",
                                 _compiler_stub(
                                     "echo 'w6-DIVERGED-output'\n"))
            work = base / "work"
            rep = base / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, native, target, "42", 60, 60,
                extra_sources=[("w6-upstream", "quickcheck",
                                str(extra_src), "pure")])
            self.assertEqual(code, 1)
            self.assertEqual(wave["counts"], {"output-diff": 12})
            self.assertEqual(wave["problems"], [])
            self.assertEqual(driver.check_report_dir(rep), [])
            self.assertTrue((rep / "reproducer.sh").is_file())
            doc = json.loads((rep / "w6-wave.json").read_text(
                encoding="utf-8"))
            self.assertEqual(len(doc["suites"]), 12)
            self.assertIn("w6-upstream:quickcheck", doc["suites"])

    def test_missing_extra_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            probe_dir = base / "probes"
            driver.emit_probes(probe_dir)
            native = _write_stub(base / "native-ghc",
                                 _compiler_stub("echo 'w6-ok'\n"))
            target = _write_stub(base / "target-ghc",
                                 _compiler_stub("echo 'w6-ok'\n"))
            work = base / "work"
            rep = base / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, native, target, "42", 60, 60,
                extra_sources=[("w6-upstream", "ghost",
                                str(base / "NoSuch.hs"), "pure")])
            self.assertEqual(code, 2)
            self.assertIn("error", wave)
            # No fabricated wave summary for a harness error.
            self.assertFalse((rep / "w6-wave.json").is_file())

    def test_malformed_extra_source_spec_refused(self) -> None:
        with self.assertRaises(ValueError):
            driver.parse_extra_source("pkg-only-no-colons")
        with self.assertRaises(ValueError):
            driver.parse_extra_source("pkg::{")
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            code = driver.main(
                ["run-wave", "--probe-dir", str(base),
                 "--work", str(base / "work"),
                 "--report-dir", str(base / "rep"),
                 "--extra-source", "malformed-spec"])
            self.assertEqual(code, 2)
            self.assertFalse((base / "rep" / "w6-wave.json").is_file())


class Positive(unittest.TestCase):
    """Positive (+): multi-package waves pass with exact receipts."""

    def test_stub_full_corpus_wave_all_pass(self) -> None:
        _tmp, wave, code, rep = _wave_with_stubs(self)
        self.assertEqual(code, 0)
        self.assertEqual(wave["snapshot"], "stackage-914")
        self.assertEqual(wave["wave"], 6)
        self.assertEqual(wave["seed"], "42")
        self.assertEqual(len(wave["suites"]), 11)
        self.assertEqual(wave["counts"], {"pass": 11})
        self.assertEqual(wave["problems"], [])
        self.assertEqual(driver.check_report_dir(rep), [])
        paths = _wave6_suite_paths(rep)
        self.assertEqual(len(paths), 11)
        origins = set()
        for path in paths:
            doc = driver.parse_suite_report(path)
            self.assertEqual(doc["classification"], "pass")
            self.assertEqual(doc["native_rc"], 0)
            self.assertEqual(doc["target_rc"], 0)
            self.assertEqual(doc["suite_type"], "exitcode-stdio-1.0")
            digest = doc["source_sha256"]
            self.assertEqual(len(digest), 64)
            self.assertTrue(set(digest) <= HEX64)
            origins.add(doc["origin"])
        self.assertEqual(origins, {"probe"})

    def test_cli_run_wave_happy_path(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            probe_dir = base / "probes"
            driver.emit_probes(probe_dir)
            native = _write_stub(base / "native-ghc",
                                 _compiler_stub("echo 'w6-cli-agree'\n"))
            target = _write_stub(base / "target-ghc",
                                 _compiler_stub("echo 'w6-cli-agree'\n"))
            code = driver.main(
                ["--native-ghc", native, "--target-ghc", target,
                 "--seed", "7",
                 "run-wave", "--probe-dir", str(probe_dir),
                 "--work", str(base / "work"),
                 "--report-dir", str(base / "rep")])
            self.assertEqual(code, 0)
            wave = json.loads((base / "rep" / "w6-wave.json").read_text(
                encoding="utf-8"))
            self.assertEqual(wave["seed"], "7")
            self.assertEqual(wave["counts"], {"pass": 11})
            self.assertEqual(driver.check_report_dir(base / "rep"), [])

    def test_wave_projects_through_pixel_reporter(self) -> None:
        _tmp, wave, _code, rep = _wave_with_stubs(self)
        cells, summary = pixel._wave6_cells(rep)
        self.assertEqual(summary["suites"], len(wave["suites"]))
        self.assertEqual(summary["wave"], 6)
        self.assertEqual(len(cells), 2 * len(wave["suites"]))
        self.assertTrue(all(c["verdict"] == "w6-pass" for c in cells))
        self.assertEqual({c["target"] for c in cells},
                         {"wave6-native", "wave6-target"})
        # Same-source evidence (INV-TEST-004) survives projection.
        self.assertTrue(all(len(c["source_sha256"]) == 64
                            for c in cells))

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_live_multi_package_real_ghc(self) -> None:
        """Live campaign shape: probes + 2 upstream extras, real legs."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            probe_dir = base / "probes"
            driver.emit_probes(probe_dir)
            src_a = base / "UpstreamA.hs"
            src_b = base / "UpstreamB.hs"
            src_a.write_text(EXTRA_UPSTREAM_A, encoding="utf-8")
            src_b.write_text(EXTRA_UPSTREAM_B, encoding="utf-8")
            work = base / "work"
            rep = base / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, GHC, GHC, "42", 120, 600,
                extra_sources=[("w6-upstream", "tasty", str(src_a),
                                "pure"),
                               ("w6-upstream", "quickcheck", str(src_b),
                                "pure")])
            self.assertEqual(code, 0)
            self.assertEqual(len(wave["suites"]), 13)
            self.assertEqual(wave["counts"], {"pass": 13})
            self.assertEqual(wave["problems"], [])
            self.assertEqual(driver.check_report_dir(rep), [])
            by_key = {}
            for path in _wave6_suite_paths(rep):
                doc = driver.parse_suite_report(path)
                by_key["%s:%s" % (doc["package"], doc["suite"])] = doc
            # Upstream extras ran as upstream with exact counts.
            self.assertEqual(by_key["w6-upstream:tasty"]["origin"],
                             "upstream")
            self.assertEqual(
                (by_key["w6-upstream:tasty"]["pass_count"],
                 by_key["w6-upstream:tasty"]["fail_count"],
                 by_key["w6-upstream:tasty"]["skip_count"]), (6, 0, 0))
            self.assertEqual(
                (by_key["w6-upstream:quickcheck"]["pass_count"],
                 by_key["w6-upstream:quickcheck"]["fail_count"]),
                (100, 0))
            # Wave-4 receipt contract + same-source digest on every
            # receipt, probes and upstream alike.
            for key, doc in by_key.items():
                self.assertTrue(
                    {"package", "suite", "native_rc", "target_rc",
                     "pass_count", "fail_count", "stdout_hash",
                     "classification", "timed_out", "reproducer"}
                    <= set(doc), key)
                self.assertEqual(len(doc["source_sha256"]), 64)
            # Pixel projection covers probes and upstream suites.
            cells, summary = pixel._wave6_cells(rep)
            self.assertEqual(summary["suites"], 13)
            self.assertEqual(len(cells), 26)
            self.assertTrue(all(c["verdict"] == "w6-pass" for c in cells))


class Negative(unittest.TestCase):
    """Negative (-): corrupt or adversarial wave inputs fail closed."""

    def test_tampered_wave_counts_refused(self) -> None:
        _tmp, wave, _code, rep = _wave_with_stubs(self)
        self.assertEqual(driver.check_report_dir(rep), [])
        path = rep / "w6-wave.json"
        doc = json.loads(path.read_text(encoding="utf-8"))
        doc["counts"] = {"pass": 1}
        path.write_text(json.dumps(doc), encoding="utf-8")
        self.assertIn("count:wave-counts-mismatch",
                      driver.check_report_dir(rep))

    def test_deleted_suite_breaks_wave(self) -> None:
        _tmp, _wave, _code, rep = _wave_with_stubs(self)
        victim = _wave6_suite_paths(rep)[0]
        victim.unlink()
        self.assertIn("count:wave-suites-mismatch",
                      driver.check_report_dir(rep))

    def test_forged_pass_receipt_refused_in_wave(self) -> None:
        _tmp, _wave, _code, rep = _wave_with_stubs(self)
        path = _wave6_suite_paths(rep)[0]
        doc = json.loads(path.read_text(encoding="utf-8"))
        doc["fail_count"] = 2
        path.write_text(json.dumps(doc), encoding="utf-8")
        self.assertIn("bad-suite:%s:fabricated-pass" % path.name,
                      driver.check_report_dir(rep))

    def test_empty_report_dir_reports_missing_suites(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp) / "rep"
            rep.mkdir()
            self.assertIn("missing:suites",
                          driver.check_report_dir(rep))

    def test_pixel_refuses_corrupt_wave(self) -> None:
        _tmp, _wave, _code, rep = _wave_with_stubs(self)
        path = _wave6_suite_paths(rep)[0]
        doc = json.loads(path.read_text(encoding="utf-8"))
        doc["classification"] = "pass"
        doc["native_rc"] = 1
        path.write_text(json.dumps(doc), encoding="utf-8")
        with self.assertRaises(pixel.PixelError):
            pixel._wave6_cells(rep)

    def test_cli_check_refuses_tampered_wave(self) -> None:
        _tmp, _wave, _code, rep = _wave_with_stubs(self)
        path = rep / "w6-wave.json"
        path.write_text("{nope", encoding="utf-8")
        code = driver.main(["check", "--report-dir", str(rep)])
        self.assertEqual(code, 1)


if __name__ == "__main__":
    unittest.main()
