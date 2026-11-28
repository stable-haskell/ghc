# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 9 simplCore -O2 remediation.

Sample (``docs/reports/testsuite-pixel-normal.json``, ``-O2`` facet at
``matrix:7b48a7069a:jvm-temurin:O2`` vs ``matrix:18550f0b55:jvm-temurin:normal``,
pinned GHC 9.14.1 source):

* 41 simplCore ``-O2`` non-pass rows: 39 ``FAIL:COMPILE`` + 2 ``FAIL``
  (``T24726``, ``T7702``); the pixel ``stranal/`` surface is empty --
  the pinned tree has no ``testsuite/tests/stranal`` directory, so
  strictness-analyser coverage lives in ``simplCore/should_compile``
  ``T``-tests and there are zero ``stranal/``-prefixed pixel keys.
* 15 of the 20 in-scope rows not covered by the Slot 10
  polykinds/simplCore triad already compile clean through the
  current-code driver (multimod-top, JSON-depth and verbosity fixes
  landed after the pixel run): ``T15056``, ``T15445``, ``T17366_AR``,
  ``T20112``, ``T21286``, ``T21851``, ``T21851_2``, ``T22097``,
  ``T22272``, ``T23491a-d``, ``T17151``, ``T5441``.
* 2 rows stay red for one general root cause fixed here:
  ``simplCore/should_compile:T15002`` and ``T21694`` carry the
  upstream ``req_profiling`` gate with ``-prof`` in their ``hc`` line,
  which the matrix never implemented: the lane compiled them anyway
  and died with ``FAIL:COMPILE`` ("profiling libraries for package
  'base-...' not installed"). The stock oracle skips the same tests
  (absent from its outcomes), so the lane disagreed with the oracle
  on unevaluatable rows.
* 3 rows are analyzed and honestly retained, never weakened:
  ``T24726`` is oracle-faithful (stock ``optasm`` fails identically:
  rules fire only at ``-O0`` while the golden records ``-O0`` rule
  output); ``T7702`` needs an upstream ``pre_cmd`` plugin package-db
  build plus the RTS linker (stock fails it too); ``T21575b`` needs
  ``containers-0.8`` (``Data.Map``), which the 207-document boot
  snapshot does not ship, so admission refuses the call and the link
  lane reports ``FAIL:COMPILE``.

Fix (``scripts/run_full_testsuite_matrix.py``,
Note [Matrix req_profiling gate]): the matrix operationalizes
upstream ``have_profiling`` (``compiler_supports_way(['-prof'])``: a
real test compile) as a cached per-lane live ``-prof`` probe. A
``req_profiling``-tagged test whose effective flags (way flags plus
the test's file/test ``hc`` tokens, exact ``-prof`` match) request
profiling on a lane whose compiler serves none now SKIPs with
``SKIPPED:NO_PROFILING`` instead of burning its budget on a
predetermined ``FAIL:COMPILE``. Tagged tests that compile without
``-prof`` on the lane (``typecheck`` goldens omitting the prof ways)
still run, so no passing row flips; untagged ``-prof`` carriers
(``profiling/should_fail:proffail001``) are untouched; a lane that
later gains profiling re-passes the probe and runs the tests again.

Regression leg: the exact failing-before rows (pixel ``FAIL:COMPILE``
at ``7b48a7069a``/``O2``) plus source pins for the Note, the probe,
and the gate call site, plus live ``run_one`` legs proving the two
rows now SKIP while tagged-without-``-prof`` and fixed multimod rows
still compile clean.

Positive (+) legs: valid general, boundary, and real-corpus inputs
across the repaired path -- capable-lane probe success runs the test,
tagged-without-``-prof`` and untagged-with-``-prof`` shapes run, the
``-prof`` token match is exact (``-fprof-auto`` alone does not gate),
and the probe result is cached per lane.

Negative (-) legs: corrupt, missing, and adversarial lanes fail
closed deterministically -- a missing compiler, a bad-shebang
compiler, and a non-compiling lane all report no-profiling (SKIP,
never a faked PASS), and malformed ``hc`` shapes cannot crash the
gate.
"""

import importlib.util
import json
import os
import shutil
import stat
import subprocess
import tempfile
import types
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MATRIX = REPO / "scripts" / "run_full_testsuite_matrix.py"
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"

# The eight sampled cells this slot re-ran live (pixel -O2 FAIL rows).
SAMPLED_FAIL_COMPILE = [
    "simplCore/should_compile:T15002",
    "simplCore/should_compile:T21694",
    "simplCore/should_compile:T15445",
    "simplCore/should_compile:T20112",
    "simplCore/should_compile:T21286",
    "simplCore/should_compile:T21851",
    "simplCore/should_run:T21575b",
    "simplCore/should_run:T5441",
]
SAMPLED_NOW_PASS = [
    "simplCore/should_compile:T15445",
    "simplCore/should_compile:T20112",
    "simplCore/should_compile:T21286",
    "simplCore/should_compile:T21851",
    "simplCore/should_run:T5441",
]


def _have_pinned():
    return (PINNED / "testsuite" / "tests").is_dir()


def _have_launcher():
    """Installed wrapper for full-matrix live legs (prefix-gated)."""
    path = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
    return (path and Path(path).is_file() and os.access(path, os.X_OK))


def _load_matrix():
    spec = importlib.util.spec_from_file_location(
        "run_full_testsuite_matrix", MATRIX)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_catalog():
    with open(CATALOG, encoding="utf-8") as fh:
        return {t["id"]: t for t in json.load(fh)["tests"]}


def _load_runs():
    with open(PIXEL, encoding="utf-8") as fh:
        return {r["run_id"]: r for r in json.load(fh)["runs"]}


def _load_o2():
    return _load_runs()[O2_RUN]["outcomes"]


class ProfilingGateSourceTest(unittest.TestCase):
    """Regression + positive/negative source pins (no toolchain needed)."""

    def test_regression_failing_before_rows_pinned(self):
        # Regression: the exact failing-before pixel verdicts the gate
        # remediates (O2 facet at 7b48a7069a).
        outcomes = _load_o2()
        self.assertEqual(outcomes["simplCore/should_compile:T15002"],
                         "FAIL:COMPILE")
        self.assertEqual(outcomes["simplCore/should_compile:T21694"],
                         "FAIL:COMPILE")

    def test_regression_catalog_gates_pinned(self):
        # Regression: both rows carry the upstream req_profiling gate
        # with -prof in their hc line (the shape the gate keys on).
        catalog = _load_catalog()
        for tid in ("simplCore/should_compile:T15002",
                    "simplCore/should_compile:T21694"):
            t = catalog[tid]
            self.assertIn("req_profiling", t.get("g") or [])
            self.assertIn("-prof", (t.get("hc") or "").split())

    def test_regression_note_and_entry_points_pinned(self):
        # Regression: the Note plus the probe/gate entry points the
        # live legs exercise.
        src = MATRIX.read_text(encoding="utf-8")
        self.assertIn("Note [Matrix req_profiling gate]", src)
        for name in ("def _effective_hc_extra", "def lane_have_profiling",
                     "def _probe_profiling", "def profiling_skip"):
            self.assertIn(name, src)
        gate_call = src.index("prof_skip = profiling_skip(test, args, way)")
        reuse = src.index("reuse_outcomes")
        self.assertLess(
            gate_call, reuse,
            "profiling gate must run before the reuse short-circuit so "
            "a lane that gains profiling re-runs instead of reusing a "
            "stale SKIP")

    def test_regression_stranal_surface_empty_pinned(self):
        # Regression: the slot's stranal/ surface is empty -- the pixel
        # matrix carries zero stranal/-prefixed keys on every facet, so
        # the strictness-analyser coverage lives in simplCore T-tests.
        runs = _load_runs().values()
        for run in runs:
            stranal = [k for k in run["outcomes"] if k.startswith("stranal/")]
            self.assertEqual(stranal, [],
                             f"unexpected stranal keys in {run['run_id']}")

    def test_positive_oracle_faithful_t24726_pinned(self):
        # Positive (+): T24726 is oracle-faithful, not a defect -- the
        # stock oracle fails it on optasm exactly like the JVM lane
        # (rules fire only at -O0), so the gate leaves it alone.
        runs = _load_runs()
        o2 = runs[O2_RUN]["outcomes"]
        stock_optasm = runs[
            "runtests:stock-ghc-oracle:optasm:stock-ghc-9."]["outcomes"]
        self.assertEqual(o2["simplCore/should_compile:T24726"], "FAIL")
        self.assertEqual(stock_optasm["simplCore/should_compile:T24726"],
                         "FAIL")

    def test_positive_plugin_make_t7702_pinned(self):
        # Positive (+): T7702 needs an upstream pre_cmd plugin
        # package-db build the matrix never stages -- documented,
        # never weakened; the gate does not claim it.
        catalog = _load_catalog()
        t = catalog["simplCore/should_compile:T7702"]
        self.assertNotIn("-prof", (t.get("hc") or "").split())


class ProfilingGateUnitTest(unittest.TestCase):
    """Hermetic legs through the real gate (fake compilers, no lane)."""

    @classmethod
    def setUpClass(cls):
        cls.matrix = _load_matrix()
        cls.catalog = _load_catalog()

    def _args(self, compiler, target="jvm-temurin"):
        return types.SimpleNamespace(
            target=target, compiler=compiler, way="O2",
            ghcsource=str(PINNED), test_timeout=30, warm_pool=None,
            reuse_outcomes=None)

    @unittest.skipUnless(_have_pinned(), "pinned GHC source missing")
    def test_positive_tagged_without_prof_runs(self):
        # Positive (+): a req_profiling-tagged test whose effective
        # flags carry no -prof runs without firing the probe (the
        # compiler may not even exist).
        mod = self.matrix
        t = dict(self.catalog["typecheck/should_compile:T13032"])
        reason = mod.profiling_skip(
            t, self._args("/nonexistent/no-compiler-here"), "O2")
        self.assertIsNone(reason)

    @unittest.skipUnless(_have_pinned(), "pinned GHC source missing")
    def test_positive_untagged_with_prof_runs(self):
        # Positive (+): an untagged -prof carrier is not the gate's
        # business -- proffail001 keeps its correct-rejection PASS.
        mod = self.matrix
        t = dict(self.catalog["profiling/should_fail:proffail001"])
        self.assertNotIn("req_profiling", t.get("g") or [])
        reason = mod.profiling_skip(
            t, self._args("/nonexistent/no-compiler-here"), "O2")
        self.assertIsNone(reason)

    @unittest.skipUnless(_have_pinned(), "pinned GHC source missing")
    def test_positive_exact_token_match(self):
        # Positive (+): the -prof match is an exact token --
        # -fprof-auto alone never gates. The synthetic name misses
        # the suite's .T records, so the catalog hc rides verbatim.
        mod = self.matrix
        t = {"id": "synthetic-token-shape", "n": "nosuchsimpltest",
             "s": "simplCore/should_compile",
             "f": "testsuite/tests/simplCore/should_compile/all.T",
             "hc": "-O -fprof-auto", "g": ["req_profiling"],
             "r": "compile"}
        reason = mod.profiling_skip(
            t, self._args("/nonexistent/no-compiler-here"), "O2")
        self.assertIsNone(reason)
        t["hc"] = "-O -prof"
        mod._profiling_probe_cache.pop(
            ("jvm-temurin", "/bin/false"), None)
        reason = mod.profiling_skip(t, self._args("/bin/false"), "O2")
        self.assertIn("SKIPPED:NO_PROFILING", reason)

    def test_negative_missing_compiler_fails_closed(self):
        # Negative (-): a missing lane compiler reports no profiling
        # (SKIP downstream), never a faked capability.
        mod = self.matrix
        mod._profiling_probe_cache.pop(
            ("jvm-temurin", "/nonexistent/no-compiler-here"), None)
        self.assertFalse(mod.lane_have_profiling(
            self._args("/nonexistent/no-compiler-here")))

    def test_negative_bad_shebang_fails_closed(self):
        # Negative (-): an unexecutable lane script fails the probe
        # closed instead of hanging or crashing the gate.
        mod = self.matrix
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "bad-ghc"
            fake.write_text("#!/nonexistent/interpreter-xyz\nexit 0\n",
                            encoding="utf-8")
            fake.chmod(fake.stat().st_mode | stat.S_IEXEC)
            key = ("jvm-temurin", str(fake))
            mod._profiling_probe_cache.pop(key, None)
            self.assertFalse(mod.lane_have_profiling(
                self._args(str(fake)), timeout_s=60.0))

    @unittest.skipUnless(_have_pinned(), "pinned GHC source missing")
    def test_negative_probe_failure_reports_skip(self):
        # Negative (-): the full gate maps a dead lane to the SKIP
        # reason, never to a compile attempt.
        mod = self.matrix
        key = ("jvm-temurin", "/bin/false")
        mod._profiling_probe_cache.pop(key, None)
        t = self.catalog["simplCore/should_compile:T15002"]
        reason = mod.profiling_skip(t, self._args("/bin/false"), "O2")
        self.assertIsNotNone(reason)
        self.assertIn("SKIPPED:NO_PROFILING", reason)

    @staticmethod
    def _true_binary():
        return shutil.which("true")

    def test_positive_capable_lane_runs(self):
        # Positive (+): a lane that serves -prof runs the test --
        # the platform `true` models capability without any toolchain.
        binary = self._true_binary()
        if binary is None:
            self.skipTest("no `true` on PATH")
        mod = self.matrix
        key = ("jvm-temurin", binary)
        mod._profiling_probe_cache.pop(key, None)
        self.assertTrue(mod.lane_have_profiling(self._args(binary)))
        t = dict(self.catalog["simplCore/should_compile:T15002"])
        self.assertIsNone(
            mod.profiling_skip(t, self._args(binary), "O2"))

    def test_positive_probe_cached_per_lane(self):
        # Positive (+): the probe compiles at most once per lane --
        # the second sighting serves from the cache.
        binary = self._true_binary()
        if binary is None:
            self.skipTest("no `true` on PATH")
        mod = self.matrix
        key = ("jvm-temurin", binary)
        mod._profiling_probe_cache.pop(key, None)
        args = self._args(binary)
        self.assertTrue(mod.lane_have_profiling(args))
        self.assertIn(key, mod._profiling_probe_cache)
        self.assertTrue(mod.lane_have_profiling(args))

    def test_negative_malformed_hc_cannot_crash(self):
        # Negative (-): malformed hc shapes (None, non-string) cannot
        # crash the effective-flags assembly.
        mod = self.matrix
        for hc in (None, 12345, ["-prof"]):
            t = {"id": "x", "n": "nosuchtest",
                 "s": "simplCore/should_compile", "hc": hc, "g": []}
            flags = mod._effective_hc_extra(t, PINNED)
            self.assertIsInstance(flags, list)


@unittest.skipUnless(_have_launcher() and _have_pinned(),
                     "live lane needs GHC_JVM_JAVA_DRIVER and pinned source")
class ProfilingGateLiveTest(unittest.TestCase):
    """Live legs through the real matrix on the installed lane."""

    @classmethod
    def setUpClass(cls):
        cls.matrix = _load_matrix()
        cls.catalog = _load_catalog()
        launcher = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
        cls.args = types.SimpleNamespace(
            target="jvm-temurin", compiler=launcher, way="O2",
            ghcsource=str(PINNED), test_timeout=300, warm_pool=None,
            reuse_outcomes=None)
        cls.out = Path(tempfile.mkdtemp(prefix="p3-o2-simplcore-"))
        (cls.out / ".scratch").mkdir(parents=True, exist_ok=True)

    def _run_one(self, tid):
        return self.matrix.run_one(self.catalog[tid], self.args, self.out)

    def test_regression_t15002_skips_no_profiling(self):
        # Regression: the exact failing-before row now SKIPs instead
        # of FAIL:COMPILE on the lane without profiling libraries.
        rec = self._run_one("simplCore/should_compile:T15002")
        self.assertEqual(rec["status"], "SKIPPED")
        self.assertIn("NO_PROFILING", rec.get("detail", ""))

    def test_regression_t21694_skips_no_profiling(self):
        # Regression: the second -prof row takes the same gate.
        rec = self._run_one("simplCore/should_compile:T21694")
        self.assertEqual(rec["status"], "SKIPPED")
        self.assertIn("NO_PROFILING", rec.get("detail", ""))

    def test_positive_fixed_multimod_still_passes(self):
        # Positive (+): real-corpus multimod rows fixed by earlier
        # slices still compile clean through the refactored flags
        # assembly (the shared _effective_hc_extra path).
        for tid in ("simplCore/should_compile:T15445",
                    "simplCore/should_compile:T21851"):
            with self.subTest(tid=tid):
                rec = self._run_one(tid)
                self.assertEqual(rec["status"], "PASS", rec.get("detail"))

    def test_positive_t13032_still_runs(self):
        # Positive (+): the tagged-without--prof typecheck golden
        # still runs (and passes) -- the gate flips no passing row.
        rec = self._run_one("typecheck/should_compile:T13032")
        self.assertEqual(rec["status"], "PASS", rec.get("detail"))


if __name__ == "__main__":
    unittest.main()
