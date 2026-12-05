# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: stock optasm ``--way`` audit (job-1279, 22 failures).

Audit verdict (pinned here, ``INV-TEST-003``: no suppression): the 22
unexpected failures in the stock 9.14.1 ``optasm`` run
(``runtests:stock:optasm:4a4557d83``) are genuine upstream ``-O1``
behaviors, not runner misplumbing:

* ``scripts/run_upstream_runtests.py`` forwards ``--way optasm``
  verbatim as a single upstream driver ``--way`` token (test.mk parity:
  ``$(patsubst %, --way=%, $(WAY))``); the upstream driver filters the
  run to that way lane (``config.cmdline_ways`` intersection), it does
  not "add optasm on top of every test".
* ``--only-way`` is a deprecated alias for the same ``--way`` slot
  (conflict when both are given); ``TEST_HC``/``--hc`` is the compiler
  channel and is unrelated to way selection.
* The persistent stock-optasm trio (``T21755``/``T24224``/``T24726``)
  fails identically across every stock ``optasm`` run in
  ``docs/reports/testsuite-pixel-normal.json`` with dump-output deltas
  (``-O0`` blessed output vs ``-O1`` reality, e.g. ``T21755`` arity /
  strictness signatures); the jar-lane ``ffi`` failures (``T22043``,
  ``T24034``, ``T25255``) never appear in a stock ``optasm`` run, so
  lane attribution stays honest.

* regression: ``--way optasm`` and ``--only-way optasm`` converge to
  the identical driver ``--way`` token, conflicting ``--way`` /
  ``--only-way`` pairs fail closed, and the pinned job-1279 run keeps
  exactly 22 ``unexpected failure`` details with the expected trio;
* positive (``+``): the driver argv carries exactly one ``--way
  optasm`` (no ``--only-way``/``--skipway`` leakage), and the pinned
  run records ``0 caused framework failures`` with the trio's
  diagnostic payloads intact;
* negative (``-``): unknown ways, managed-target ``optasm``, and a
  missing ``TEST_HC`` all fail closed on their own channel, and the
  jar-lane ``ffi`` failures stay out of the stock ``optasm`` run.
"""

import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
RUNNER_FILE = Path(os.environ.get("RUN_UPSTREAM_RUNTESTS_PY", "")) \
    if os.environ.get("RUN_UPSTREAM_RUNTESTS_PY") else REPO / "scripts" / "run_upstream_runtests.py"
PIXEL_NORMAL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"

# Pinned job-1279 run: stock 9.14.1, optasm lane.
JOB1279_RUN_ID = "runtests:stock:optasm:4a4557d83"
JOB1279_UNEXPECTED = 22
# Persistent stock-optasm trio, present in every stock optasm run.
JOB1279_TRIO = (
    "arityanal/should_compile:T21755",
    "cmm/should_compile:T24224",
    "simplCore/should_compile:T24726",
)
# Jar-lane ffi failures: must NOT leak into the stock optasm run.
JAR_LANE_FFI = (
    "ffi/should_compile:T22043",
    "ffi/should_compile:T24034",
    "ffi/should_compile:T25255",
)


def _load_runner():
    spec = importlib.util.spec_from_file_location(
        "run_upstream_runtests", str(RUNNER_FILE))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load_runner()


def _apply_way_alias(args):
    """Mirror the ``--only-way`` alias block at the top of ``main``."""
    if args.only_way is not None:
        if args.way != "normal":
            raise SystemExit("--way and --only-way conflict; use one")
        args.way = args.only_way
    args.way = runner.normalize_way(args.way)
    return runner.validate_way(args.way)


def _args(extra=()):
    with tempfile.TemporaryDirectory() as tmp:
        argv = ["--ghc-src", tmp, "--hc", "/tmp/fake-hc",
                "--ghc-pkg", "/tmp/fake-ghc-pkg",
                "--junit", str(Path(tmp) / "j.xml"),
                "--summary-file", str(Path(tmp) / "s.txt")]
        return runner.parse_args(list(argv) + list(extra))


_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
    "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
    "have_interp": True, "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": True, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True, "threaded_rts": True,
    "dynamic_rts": True, "target_has_smp": True,
    "tables_next_to_code": True, "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
}

_TOOLS = {"ghc_pkg": "/tmp/fake-ghc-pkg", "timeout_prog": "/tmp/fake-timeout",
          "cross": False, "target_wrapper": "", "haddock": "",
          "hp2ps": "", "hpc": "", "gs": "", "have_gdb": False,
          "have_readelf": False, "have_fast_bignum": False}


def _job1279_run():
    payload = json.loads(PIXEL_NORMAL.read_text(encoding="utf-8"))
    for run in payload["runs"]:
        if run.get("run_id") == JOB1279_RUN_ID:
            return run
    raise AssertionError("pinned job-1279 run %r absent" % (JOB1279_RUN_ID,))


class WayAliasRegressionTest(unittest.TestCase):
    """Regression: ``--way`` vs ``--only-way`` CLI propagation."""

    def test_only_way_alias_converges(self):
        # Before: risk that --only-way drifts from --way (a TEST_HC-side
        # channel inventing its own filter). Now: both spellings land on
        # the same validated way token.
        self.assertEqual(_apply_way_alias(_args(["--way", "optasm"])),
                         "optasm")
        self.assertEqual(_apply_way_alias(_args(["--only-way", "optasm"])),
                         "optasm")

    def test_way_conflict_fails_closed(self):
        # --way optasm + --only-way normal: the alias block refuses to
        # guess which lane was meant.
        with self.assertRaises(SystemExit):
            _apply_way_alias(_args(["--way", "optasm",
                                    "--only-way", "normal"]))

    def test_job1279_run_keeps_22_unexpected(self):
        # The pinned run keeps exactly 22 FAIL outcomes (matching the
        # summary's "22 unexpected failures"): no suppression, no
        # silent reclassification (INV-TEST-003).  Note the detail
        # channel is diagnostic text, not status: T21755's detail is
        # the raw -O0/-O1 dump diff with no "unexpected failure"
        # prefix, so the count pins outcomes, not detail prefixes.
        run = _job1279_run()
        outcomes = run.get("outcomes") or {}
        failed = sorted(k for k, v in outcomes.items() if v == "FAIL")
        self.assertEqual(len(failed), JOB1279_UNEXPECTED)
        for name in JOB1279_TRIO:
            self.assertIn(name, failed)

    def test_job1279_summary_counts_intact(self):
        run = _job1279_run()
        summary = run.get("summary_text") or ""
        self.assertIn("%d unexpected failures" % JOB1279_UNEXPECTED,
                      summary)
        self.assertIn("0 caused framework failures", summary)


class WayPropagationPositiveTest(unittest.TestCase):
    """Positive (+): exact upstream driver propagation + intact evidence."""

    def test_optasm_forwarded_as_single_way_token(self):
        # test.mk parity: exactly one `--way optasm` pair, no alias
        # leakage into the executed driver argv.
        args = _args(["--way", "optasm"])
        args.driver_way = "optasm"
        argv = runner.build_argv(args, dict(_FACTS), dict(_TOOLS))
        hits = [i for i, t in enumerate(argv) if t == "--way"]
        self.assertEqual(len(hits), 1)
        self.assertEqual(argv[hits[0] + 1], "optasm")
        self.assertNotIn("--only-way", argv)
        self.assertNotIn("--skipway", argv)

    def test_only_selections_travel_separately(self):
        # --only names tests, never the way lane: a way token and a
        # test selection coexist without merging.
        args = _args(["--way", "optasm", "--only", "T21755"])
        args.driver_way = "optasm"
        argv = runner.build_argv(args, dict(_FACTS), dict(_TOOLS))
        self.assertIn("T21755", argv[argv.index("--only") + 1:])
        self.assertEqual(argv[argv.index("--way") + 1], "optasm")

    def test_trio_diagnostics_preserved(self):
        # The failure payloads are real diagnostics, not swallowed
        # one-liners: T21755 shows the -O0/-O1 arity delta, T24224 and
        # T24726 carry stderr-mismatch diffs.
        details = _job1279_run().get("details") or {}
        self.assertIn("Arity", details[JOB1279_TRIO[0]])
        self.assertIn("stderr mismatch", details[JOB1279_TRIO[1]])
        self.assertIn("stderr mismatch", details[JOB1279_TRIO[2]])


class WayLaneNegativeTest(unittest.TestCase):
    """Negative (-): each channel fails closed on its own error."""

    def test_unknown_way_fails_closed(self):
        with self.assertRaises(SystemExit):
            runner.validate_way("optwat")

    def test_managed_target_optasm_refused(self):
        # optasm implies emitted native assembly: honest on NCG
        # (stock), refused on managed/jar targets with the opt
        # correction -- never a silent relabel.
        self.assertEqual(
            runner.check_way_for_target("optasm", "stock"), "optasm")
        with self.assertRaises(SystemExit) as ctx:
            runner.check_way_for_target("optasm", "temurin-jar")
        self.assertIn("opt", str(ctx.exception))

    def test_missing_hc_is_compiler_channel_error(self):
        # Way selection never masks a missing compiler: an empty
        # TEST_HC channel stays its own failure, not a way error.
        args = _args(["--way", "optasm"])
        self.assertTrue(args.hc)  # explicit --hc above; env fallback below
        env = {k: v for k, v in os.environ.items() if k != "TEST_HC"}
        with mock.patch.dict(os.environ, env, clear=True):
            bare = runner.parse_args(["--ghc-src", "/tmp/x",
                                      "--ghc-pkg", "/tmp/y",
                                      "--junit", "/tmp/j.xml",
                                      "--summary-file", "/tmp/s.txt"])
            self.assertIsNone(bare.hc)

    def test_jar_lane_ffi_absent_from_stock_optasm(self):
        # T22043/T24034/T25255 fail on jar lanes (normal/opt), never in
        # the stock optasm run: lane attribution stays honest so a
        # future stock-optasm fix cannot "heal" jar-only failures.
        details = _job1279_run().get("details") or {}
        for name in JAR_LANE_FFI:
            self.assertNotIn(name, details)


if __name__ == "__main__":
    unittest.main()
