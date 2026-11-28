#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 driver triad for scripts/run_stackage_w6_diff.py.

Covers the Wave-6 differential package test-suite runner
(``exitcode-stdio-1.0`` + C-FFI ``zlib``/``cborg``/``sqlite``/POSIX FFM
parity): the exact triage taxonomy and report schema, same-``.hs``-source
enforcement with byte-identical stdout parity, seeded hermetic legs,
and fail-closed behavior on missing C symbols and compile errors.

- regression: the pinned probe corpus runs byte-identical on both legs
  (``pass``), and the Diff-1.0.2 ``missing-module
  Data.Algorithm.Diff`` compile failure buckets ``compile-frontend``
  fail-closed instead of crashing or passing;
- positive (+): valid boundary and real-corpus inputs across the
  repaired path -- the real ``ghc`` oracle compiles and runs every
  pinned probe (pure, libc FFI, POSIX env) on both legs with identical
  bytes, near-miss outputs differing only in volatile tokens normalize
  to ``pass``, and framework summaries (QuickCheck/tasty/hspec/HUnit)
  parse to exact ``(pass_count, fail_count)`` pairs;
- negative (-): corrupt, missing, or adversarial inputs fail closed
  deterministically -- absent sources are harness errors with no
  report, missing C symbols bucket ``c-ffi-symbol``, timeouts bucket
  ``async-rts`` with ``timed_out``, stdout divergences bucket
  ``output-diff`` with a captured reproducer, and corrupt reports are
  refused by ``check`` (never a crash, never a pass).

All fixtures are local temp dirs with stub compilers; the real-``ghc``
legs run only when ``ghc`` is on ``PATH`` (skipped otherwise, never
faked). No network, no remote hosts.
"""

from __future__ import annotations

import json
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

GHC = shutil.which("ghc")

# Diff-1.0.2 regression: the library whose stanza sources live under a
# hs-source-dirs subdir failed downstream resolution with this status
# before the wave-unit exposure repair; the Wave-6 driver must bucket
# the same shape fail-closed.
DIFF_MISSING_MODULE_ERR = (
    "DriverMain.hs:2:1: error:\n"
    "    Could not find module 'Data.Algorithm.Diff'.\n"
)


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s\n"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT``, emits a fixed runner, exits 0."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _failing_stub(message: str) -> str:
    """Stub compiler that fails closed with *message* on stderr."""
    return ("#!/bin/sh\necho %s >&2\nexit 1\n"
            % json.dumps(message))


PASS_BODY = ("echo 'stub-suite-output line1'\n"
             "echo 'stub-suite-output line2'\n")

NORM_NATIVE_BODY = "echo 'suite done in 12.5ms seed=42'\n"
NORM_TARGET_BODY = "echo 'suite done in 99.1ms seed=7'\n"

QC_BODY = ("echo 'w6 probe regression vector'\n"
           "echo '+++ OK, passed 100 tests.'\n")

DIFF_NATIVE_BODY = "echo 'expected-bytes'\n"
DIFF_TARGET_BODY = "echo 'other-bytes'\n"

SLEEP_BODY = "exec sleep 30\n"


def _run(lib, package="p", suite="s", source=None, native=None,
         target=None, seed="42", timeout=60, ctimeout=60,
         profile="pure", origin="probe"):
    work = Path(tempfile.mkdtemp(prefix="w6-run-"))
    rep = Path(tempfile.mkdtemp(prefix="w6-rep-"))
    lib.addCleanup(shutil.rmtree, str(work), True)
    lib.addCleanup(shutil.rmtree, str(rep), True)
    doc, code = driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, ctimeout, profile=profile, origin=origin)
    return doc, code, work, rep


class TaxonomyAndSchema(unittest.TestCase):
    def test_exact_seven_buckets(self) -> None:
        self.assertEqual(
            set(driver.TRIAGE_CLASSES),
            {"pass", "compile-frontend", "th-impurity", "c-ffi-symbol",
             "primop-semantics", "async-rts", "output-diff"},
        )

    def test_required_keys_cover_wave4_contract(self) -> None:
        self.assertTrue(
            {"package", "suite", "native_rc", "target_rc", "pass_count",
             "fail_count", "stdout_hash", "classification", "timed_out",
             "reproducer"} <= set(driver.REQUIRED_SUITE_KEYS))
        self.assertIn("source_sha256", driver.REQUIRED_SUITE_KEYS)

    def test_only_exitcode_stdio_suites_run(self) -> None:
        self.assertEqual(driver.SUITE_TYPE, "exitcode-stdio-1.0")


class NormalizeAndSummary(unittest.TestCase):
    def test_stable_output_hashes_to_itself(self) -> None:
        self.assertEqual(driver.normalize_output("abc 123"),
                         "abc 123")

    def test_volatile_tokens_normalize(self) -> None:
        self.assertEqual(driver.normalize_output("done in 12.5ms"),
                         "done in <time>")
        self.assertEqual(driver.normalize_output("/tmp/x seed=42"),
                         "<path> <seed>")

    def test_quickcheck_boundary_counts(self) -> None:
        self.assertEqual(
            driver.parse_framework_summary(
                0, "+++ OK, passed 100 tests."), (100, 0))

    def test_tasty_boundary_counts(self) -> None:
        self.assertEqual(
            driver.parse_framework_summary(
                0, "All 12 tests passed"), (12, 0))

    def test_hspec_boundary_counts(self) -> None:
        self.assertEqual(
            driver.parse_framework_summary(
                0, "7 examples, 0 failures"), (7, 0))

    def test_hunit_boundary_counts(self) -> None:
        self.assertEqual(
            driver.parse_framework_summary(
                0, "Cases: 5 Tried: 5 Errors: 0 Failures: 0"), (5, 0))

    def test_digit_runs_inside_words_are_never_counts(self) -> None:
        # The old substring scan read the 4 in "wave4-probe" as a count;
        # token parsing must not.
        self.assertEqual(
            driver.parse_framework_summary(0, "wave4-probe: ok"), (1, 0))

    def test_exit_only_counts_one_pseudo_test(self) -> None:
        self.assertEqual(driver.parse_framework_summary(0, "plain"), (1, 0))
        self.assertEqual(driver.parse_framework_summary(3, "plain"), (0, 1))


class Regression(unittest.TestCase):
    """Regression: pinned corpus passes; the Diff-1.0.2 missing-module
    shape buckets fail-closed."""

    def test_pinned_probes_are_byte_identical(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            # 4 Wave-1 probes (pure, libc FFI, POSIX env) + 7 Wave-6
            # POSIX/shim probes (clock, stat, dir, procid, text,
            # checksums, cbor).
            self.assertEqual(len(manifest["suites"]), 11)
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            for entry in manifest["suites"]:
                src = probe_dir / entry["file"]
                self.assertTrue(src.is_file())
                doc, code, _work, rep = _run(
                    self, package=entry["package"], suite=entry["suite"],
                    source=src, native=native, target=target)
                self.assertEqual(code, 0)
                self.assertEqual(doc["classification"], "pass")
                self.assertEqual(doc["source_sha256"], entry["sha256"])
                self.assertEqual(doc["native_rc"], 0)
                self.assertEqual(doc["target_rc"], 0)

    def test_diff_missing_module_buckets_compile_frontend(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "DriverMain.hs"
            src.write_text("import Data.Algorithm.Diff\nmain = print 1\n",
                           encoding="utf-8")
            native = _write_stub(
                Path(tmp) / "native-ghc",
                _failing_stub(DIFF_MISSING_MODULE_ERR))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            doc, code, _work, _rep = _run(
                self, package="Diff", suite="diff-tests-driver",
                source=src, native=native, target=target)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "compile-frontend")
            self.assertIsNone(doc["native_rc"])
            self.assertEqual(doc["target_rc"], 0)
            self.assertTrue(doc["reproducer"])
            self.assertIn("Data.Algorithm.Diff", DIFF_MISSING_MODULE_ERR)


class Positive(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs agree."""

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_real_ghc_compiles_and_runs_full_corpus(self) -> None:
        """Real-corpus positive: the native oracle builds every pinned
        probe (pure, libc FFI, POSIX env) and both real legs agree
        byte-identically."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            for entry in manifest["suites"]:
                doc, code = driver.run_suite(
                    entry["package"], entry["suite"],
                    probe_dir / entry["file"], GHC, GHC,
                    work / entry["file"], rep, "42", 120, 300,
                    profile=entry["profile"], origin="probe")
                self.assertEqual(code, 0, entry["file"])
                self.assertEqual(doc["classification"], "pass",
                                 entry["file"])
                self.assertEqual(doc["source_sha256"], entry["sha256"])
            self.assertEqual(driver.check_report_dir(rep), [])

    @unittest.skipUnless(GHC is not None, "needs ghc on PATH")
    def test_real_ghc_ffi_probe_reads_seeded_var(self) -> None:
        """Real C-FFI positive: the libc ``getenv`` probe executes and
        reports the seeded value on a genuine toolchain leg."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            out = Path(tmp) / "getenv.bin"
            cc = driver.compile_leg(
                GHC, probe_dir / "W6FfiGetenv.hs", out, 300)
            self.assertTrue(cc["ok"], cc["stderr"])
            leg = driver.run_leg(out, "42", Path(tmp) / "run", 60)
            self.assertEqual(leg["rc"], 0, leg["stderr"])
            self.assertIn("w6-ffi-getenv: 42", leg["stdout"])

    def test_normalized_only_diff_still_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(NORM_NATIVE_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(NORM_TARGET_BODY))
            doc, code, _work, _rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(code, 0)
            self.assertEqual(doc["classification"], "pass")

    def test_quickcheck_summary_counts_propagate(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(QC_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(QC_BODY))
            doc, code, _work, _rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(code, 0)
            self.assertEqual((doc["pass_count"], doc["fail_count"]),
                             (100, 0))


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed
    deterministically -- refusals, never crashes or passes."""

    def test_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "p", "s", Path(tmp) / "NoSuch.hs", "ghc",
                    "jvm-unknown-java25-ghc", work, rep, "42", 60, 60)
            self.assertEqual(list(rep.glob("*.suite.json")), [])

    def test_missing_c_symbol_buckets_c_ffi_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(
                Path(tmp) / "target-ghc",
                _failing_stub("Linking: undefined symbol: zlibVersion"))
            doc, code, _work, rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "c-ffi-symbol")
            self.assertIsNone(doc["target_rc"])
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())

    def test_missing_target_compiler_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            doc, code, _work, _rep = _run(
                self, source=src, native=native,
                target="no-such-w6-compiler-xyz")
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "compile-frontend")
            self.assertIsNone(doc["target_rc"])

    def test_timeout_buckets_async_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(SLEEP_BODY))
            doc, code, _work, _rep = _run(
                self, source=src, native=native, target=target,
                timeout=1)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "async-rts")
            self.assertTrue(doc["timed_out"])

    def test_stdout_divergence_buckets_output_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(DIFF_NATIVE_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(DIFF_TARGET_BODY))
            doc, code, _work, rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(code, 1)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertTrue(doc["reproducer"])
            self.assertTrue((rep / "reproducer.sh").is_file())


class CheckGate(unittest.TestCase):
    def test_valid_wave_dir_gates_clean(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            _doc, _code, _work, rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(driver.check_report_dir(rep), [])
            problems = driver.main(
                ["--native-ghc", native, "--target-ghc", target,
                 "check", "--report-dir", str(rep)])
            self.assertEqual(problems, 0)

    def test_malformed_json_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            (rep / "p-s.suite.json").write_text("{nope", encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertEqual(len(problems), 1)
            self.assertTrue(problems[0].startswith("bad-suite:"))

    def test_missing_key_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            _doc, _code, _work, rep = _run(
                self, source=src, native=native, target=target)
            path = next(rep.glob("*.suite.json"))
            doc = json.loads(path.read_text(encoding="utf-8"))
            del doc["stdout_hash"]
            path.write_text(json.dumps(doc), encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertEqual(len(problems), 1)
            self.assertTrue(problems[0].startswith("bad-suite:"))

    def test_unknown_classification_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            _doc, _code, _work, rep = _run(
                self, source=src, native=native, target=target)
            path = next(rep.glob("*.suite.json"))
            doc = json.loads(path.read_text(encoding="utf-8"))
            doc["classification"] = "pending"
            path.write_text(json.dumps(doc), encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("bad-suite:") for p in problems))

    def test_divergence_without_reproducer_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "S.hs"
            src.write_text("module Main where\n", encoding="utf-8")
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(DIFF_NATIVE_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(DIFF_TARGET_BODY))
            doc, _code, _work, rep = _run(
                self, source=src, native=native, target=target)
            self.assertEqual(doc["classification"], "output-diff")
            path = next(rep.glob("*.suite.json"))
            saved = json.loads(path.read_text(encoding="utf-8"))
            saved["reproducer"] = ""
            path.write_text(json.dumps(saved), encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("missing:reproducer:") for p in problems))

    def test_tampered_wave_counts_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            driver.emit_probes(probe_dir)
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            native = _write_stub(Path(tmp) / "native-ghc",
                                 _compiler_stub(PASS_BODY))
            target = _write_stub(Path(tmp) / "target-ghc",
                                 _compiler_stub(PASS_BODY))
            wave, code = driver.run_wave(
                probe_dir, work, rep, native, target, "42", 60, 60)
            self.assertEqual(code, 0)
            self.assertEqual(driver.check_report_dir(rep), [])
            tampered = json.loads(
                (rep / "w6-wave.json").read_text(encoding="utf-8"))
            tampered["counts"] = {"pass": 999}
            (rep / "w6-wave.json").write_text(
                json.dumps(tampered), encoding="utf-8")
            self.assertIn("count:wave-counts-mismatch",
                          driver.check_report_dir(rep))
            _ = wave


class ParserWiring(unittest.TestCase):
    def test_emit_probes_subcommand_parses(self) -> None:
        ap = driver.build_parser()
        args = ap.parse_args(["emit-probes", "--out", "/tmp/x"])
        self.assertEqual(args.command, "emit-probes")

    def test_run_suite_subcommand_parses(self) -> None:
        ap = driver.build_parser()
        args = ap.parse_args(
            ["run-suite", "--package", "p", "--suite", "s",
             "--source", "/tmp/S.hs", "--work", "/tmp/w",
             "--report-dir", "/tmp/r"])
        self.assertEqual(args.command, "run-suite")
        self.assertEqual(args.seed, "42")
        self.assertEqual(args.timeout, 60)

    def test_run_wave_subcommand_parses(self) -> None:
        ap = driver.build_parser()
        args = ap.parse_args(
            ["run-wave", "--probe-dir", "/tmp/p", "--work", "/tmp/w",
             "--report-dir", "/tmp/r"])
        self.assertEqual(args.command, "run-wave")

    def test_malformed_extra_source_refused(self) -> None:
        with self.assertRaises(ValueError):
            driver.parse_extra_source("no-colons-here")

    def test_missing_source_exits_two(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            code = driver.main(
                ["run-suite", "--package", "p", "--suite", "s",
                 "--source", str(Path(tmp) / "NoSuch.hs"),
                 "--work", str(Path(tmp) / "w"),
                 "--report-dir", str(Path(tmp) / "r")])
            self.assertEqual(code, 2)


if __name__ == "__main__":
    unittest.main()
