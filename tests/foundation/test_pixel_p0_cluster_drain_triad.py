# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel P0 cluster drain (canonical cross-facet repair).

Root cause of the unreadable ``temurin-jar``/``graal-jar`` cluster signal.
The live pixel store (``docs/reports/testsuite-pixel-normal.json``) carries
only current-label facets (``temurin-jar``/``graal-jar`` plus
``stock-stable-ghc``), but ``scripts/analyze_pixel_clusters.py`` still
defaulted its auto cross-facet matrix to the retired custom-runner
spellings ``jvm-temurin/normal=jvm-temurin/O2`` and
``jvm-temurin/normal=jvm-graal/normal``.  Those match no facet in any
current store, so ``default_compare_specs`` returned ``[]`` and every
bare ``--summary`` silently shipped an empty ``cross_facets`` matrix:
the VM/JIT divergence signal (the one comparison that proves the
``1 PASS / 7147 FAIL`` collapse is VM-independent) was never emitted.
The ``Mirrors ...CANONICAL_CROSS_SPECS`` comment was false:
``scripts/testsuite_pixel_matrix.py`` canonicalized to
``temurin-jar/normal=graal-jar/normal`` (lane 67) while this default
stayed behind.

The adapter / wrapper / exec-route sides are NOT the defect here: a full
replay of the 7102-row oracle-PASS -> jar-FAIL population through the
current ``ghc_testsuite_compiler_adapter`` forwards 6772 rows and every
remaining refusal is genuine product scope (package/trust surface,
optimizer/codegen toggles, native inputs, deliberate invalid-warning
probes) or an explicitly pinned refusal (warning-category namespace,
multi-pin dumps, ``=``-payload spellings) -- including the lone
``-ddump-cmm`` row, which stays co-blocked on its ``.cmm`` input.  The
wrapper's RTS/manifest/emulator routes are heavily pinned and clean on
review.  The fix therefore prepends the canonical
``temurin-jar/normal=graal-jar/normal`` pair to
``CANONICAL_COMPARE_SPECS`` (now a true mirror of the matrix constant)
and keeps the two retired ``jvm-*`` pairs so archived legacy stores
keep their auto-summary, as the lane-67 matrix note relies on.

Live effect (read-only store): before, the auto ``--summary`` carried
``cross_facets: []``; after, it carries the
``temurin-jar/normal=graal-jar/normal`` comparison over the real 7186
rows with 0 divergences -- every jar failure lands before any VM
executes, identically on both JVMs.

No verdict is weakened: explicit ``--compare-facets`` parsing,
unknown-facet/malformed-spec refusal, and the empty-auto behavior on
stores without a paired facet are unchanged, and no test, suite,
oracle, threshold, or golden is touched.
"""

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ANALYZER_PATH = SCRIPTS / "analyze_pixel_clusters.py"
ADAPTER_PATH = SCRIPTS / "ghc_testsuite_compiler_adapter.py"
STORE_PATH = REPO / "docs" / "reports/testsuite-pixel-normal.json"

# Exact ``-S`` pickaxe marker for :func:`_head_source`: the tuple entry
# this lane adds.  It occurs exactly once in the analyzer file (every
# other mention uses double backquotes, never straight quotes).
MARKER = '"temurin-jar/normal=graal-jar/normal",'

CANONICAL = "temurin-jar/normal=graal-jar/normal"
LEGACY_O2 = "jvm-temurin/normal=jvm-temurin/O2"
LEGACY_GRAAL = "jvm-temurin/normal=jvm-graal/normal"

# Pinned live observations (see module docstring).  Store-level, so the
# assertions below hold with or without a testsuite catalog checkout.
OBSERVED_TEMURIN_RUN = "runtests:temurin-jar:normal:7d09fba6d"
OBSERVED_GRAAL_RUN = "runtests:graal-jar:normal:7d09fba6d"
OBSERVED_AUTO_BEFORE = []
OBSERVED_AUTO_AFTER = [CANONICAL]
OBSERVED_CROSS_COUNTS = {"compared": 7186, "diverged": 0, "identical": 7186,
                         "pass_to_fail": 0, "fail_to_pass": 0}

# The exact upstream default compile line every driver compile carries
# (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in the runner).
ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
          "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
          "-fshow-warning-groups -fdiagnostics-color=never "
          "-fno-diagnostics-show-caret -fprint-error-index-links=never "
          "-Werror=compat -dno-debug-output").split()

# Real witnessed driver shapes from the current regression population
# that the adapter forwards (proving the adapter side of the P0
# collapse is drained: execution reaches the pinned frontend, whose
# verdicts flow byte-identically).
WITNESSED_FORWARD_SHAPES = (
    ["--make", "-o", "prog", "WarningCategory1", *ALWAYS,
     "-v0", "-Wall", "-Werror"],
    ["-c", "M.hs", *ALWAYS, "-O0", "-dsuppress-uniques", "-ddump-parsed"],
    ["--make", "A.hs", "B.hs", *ALWAYS, "-v0", "-XRankNTypes"],
)

# Row-name tokens of the live P0 clusters: none may appear in the
# analyzer (no per-test carve-out; evidence lives in counts/suites).
CLUSTER_NAME_TOKENS = (
    "T19495", "T24224", "ExportWarnings1", "WarningCategory4",
    "T20718", "T23083", "ado004", "cgrun003",
)


def _load(name, path):
    key = "_p0drain_" + name
    spec = importlib.util.spec_from_file_location(key, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


def _current_analyzer():
    return _load("analyzer", ANALYZER_PATH)


def _current_adapter():
    return _load("adapter", ADAPTER_PATH)


def _head_source():
    """Pre-change analyzer source for the failing-first comparison.

    Resolves the parent commit before this lane's marker
    (``git log --reverse --format=%P -S <marker>``, first line) so
    the comparison never pins bare ``HEAD:`` once later commits
    land; falls back to ``HEAD`` while the fix is still uncommitted.
    No ``-n 1``: that flag limits before the pickaxe filters on
    this toolchain, silently degrading to ``HEAD`` once the marker
    commit stops being newest.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", MARKER, "--",
             "scripts/analyze_pixel_clusters.py"],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git unavailable: %s" % exc)
    if proc.returncode != 0:
        raise unittest.SkipTest("git log failed: %s"
                                % ((proc.stderr or proc.stdout or "").strip()))
    lines = [(line or "").strip().split()
             for line in (proc.stdout or "").splitlines()]
    lines = [words for words in lines if words]
    parent = lines[0] if lines else []
    rev = parent[0] if parent else "HEAD"
    try:
        blob = subprocess.run(
            ["git", "show",
             "%s:scripts/analyze_pixel_clusters.py" % rev],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git show unavailable: %s" % exc)
    if blob.returncode != 0 or not blob.stdout:
        raise unittest.SkipTest("no pre-change analyzer at %s" % rev)
    key = "_p0drain_head_analyzer"
    spec = importlib.util.spec_from_file_location(key, ANALYZER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    exec(compile(blob.stdout, str(ANALYZER_PATH), "exec"), mod.__dict__)
    return mod


def _runs():
    return {run["run_id"]: run for run in json.loads(
        STORE_PATH.read_text(encoding="utf-8"))["runs"]}


def _run_list():
    return json.loads(STORE_PATH.read_text(encoding="utf-8"))["runs"]


def _synthetic_store(targets_ways):
    """Minimal run list with one stock run plus one run per facet."""
    runs = [{"run_id": "stock:oracle", "commit": "stock",
             "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock", "way": "normal",
             "outcomes": {"s:a": "PASS"}}]
    for i, (target, way) in enumerate(targets_ways):
        runs.append({"run_id": "r:%d" % i, "commit": "c%d" % i,
                     "timestamp": "2026-01-0%dT00:00:00Z" % (i + 2),
                     "target": target, "way": way,
                     "outcomes": {"s:a": "PASS"}})
    return runs


class P0DrainRegressionTest(unittest.TestCase):
    """Regression: the auto cross-facet matrix was dead on live stores."""

    def test_canonical_pair_absent_before_fix(self):
        old = _head_source()
        self.assertEqual(old.CANONICAL_COMPARE_SPECS, (LEGACY_O2, LEGACY_GRAAL))

    def test_live_store_auto_empty_before_fix(self):
        old = _head_source()
        self.assertEqual(old.default_compare_specs(_run_list()),
                         OBSERVED_AUTO_BEFORE)

    def test_live_store_carries_both_canonical_facets(self):
        runs = _runs()
        self.assertIn(OBSERVED_TEMURIN_RUN, runs)
        self.assertIn(OBSERVED_GRAAL_RUN, runs)
        self.assertEqual(runs[OBSERVED_TEMURIN_RUN]["target"], "temurin-jar")
        self.assertEqual(runs[OBSERVED_GRAAL_RUN]["target"], "graal-jar")

    def test_marker_occurs_exactly_once(self):
        text = ANALYZER_PATH.read_text(encoding="utf-8")
        self.assertEqual(text.count(MARKER), 1)


class P0DrainPositiveTest(unittest.TestCase):
    """Positive (+): the canonical pair resolves on real and legacy stores."""

    def test_canonical_tuple_exact(self):
        apc = _current_analyzer()
        self.assertEqual(apc.CANONICAL_COMPARE_SPECS,
                         (CANONICAL, LEGACY_O2, LEGACY_GRAAL))

    def test_live_store_auto_selects_canonical(self):
        apc = _current_analyzer()
        self.assertEqual(apc.default_compare_specs(_run_list()),
                         OBSERVED_AUTO_AFTER)

    def test_live_cross_facet_proves_vm_independence(self):
        apc = _current_analyzer()
        crosses = apc.compute_cross_facets(_run_list(), [CANONICAL])
        self.assertEqual(len(crosses), 1)
        cross = crosses[0]
        self.assertEqual(cross["spec"], CANONICAL)
        self.assertEqual(cross["label"],
                         "temurin-jar/normal vs graal-jar/normal")
        self.assertEqual(cross["base"]["run_id"], OBSERVED_TEMURIN_RUN)
        self.assertEqual(cross["other"]["run_id"], OBSERVED_GRAAL_RUN)
        self.assertEqual(cross["counts"], OBSERVED_CROSS_COUNTS)
        self.assertEqual(cross["pass_to_fail"], [])
        self.assertEqual(cross["fail_to_pass"], [])
        self.assertEqual(cross["transitions"], [])

    def test_legacy_store_keeps_auto_summary(self):
        apc = _current_analyzer()
        runs = _synthetic_store([("jvm-temurin", "normal"),
                                 ("jvm-temurin", "O2")])
        self.assertEqual(apc.default_compare_specs(runs), [LEGACY_O2])

    def test_current_store_auto_ignores_retired_pairs(self):
        apc = _current_analyzer()
        runs = _synthetic_store([("temurin-jar", "normal"),
                                 ("graal-jar", "normal")])
        self.assertEqual(apc.default_compare_specs(runs), [CANONICAL])

    def test_real_sample_shapes_forward_through_adapter(self):
        adapter = _current_adapter()
        for argv in WITNESSED_FORWARD_SHAPES:
            with self.subTest(argv=[a for a in argv if a.startswith("-")]):
                out = adapter.compile_arguments(list(argv))
                self.assertIsInstance(out, list)
                for token in argv:
                    if token in ("--make", "-o", "prog", "M", "A.hs", "B.hs",
                                 "WarningCategory1"):
                        continue
                    self.assertIn(token, out)


class P0DrainFailClosedTest(unittest.TestCase):
    """Negative (-): malformed/unknown comparisons still refuse cleanly."""

    def test_malformed_and_unknown_specs_refuse(self):
        apc = _current_analyzer()
        with self.assertRaises(apc.StoreError):
            apc.parse_compare_spec("not-a-spec")
        with self.assertRaises(apc.StoreError):
            apc.parse_compare_spec("a/b/c=d")
        runs = _synthetic_store([("temurin-jar", "normal")])
        with self.assertRaises(apc.StoreError):
            apc.compute_cross_facets(runs, ["temurin-jar/normal=nope/normal"])
        with self.assertRaises(apc.StoreError):
            apc.analyze("/nonexistent-store.json", None,
                         compare_facets=("temurin-jar/normal=graal-jar/normal",))

    def test_auto_empty_without_paired_facets(self):
        apc = _current_analyzer()
        runs = _synthetic_store([("temurin-jar", "normal"),
                                 ("stock-stable-ghc", "normal")])
        self.assertEqual(apc.default_compare_specs(runs), [])
        with tempfile.TemporaryDirectory() as tmp:
            spath = Path(tmp) / "store.json"
            spath.write_text(json.dumps({"schema": 1, "runs": runs}),
                             encoding="utf-8")
            out = Path(tmp) / "summary.json"
            self.assertEqual(apc.main(["--store", str(spath),
                                       "--no-catalog",
                                       "--summary", str(out)]), 0)
            compact = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(compact["cross_facets"], [])

    def test_no_cluster_names_in_analyzer(self):
        text = ANALYZER_PATH.read_text(encoding="utf-8")
        for token in CLUSTER_NAME_TOKENS:
            self.assertNotIn(token, text,
                             "per-test special-casing: %r" % token)

    def test_canonical_tuple_carries_no_test_ids(self):
        apc = _current_analyzer()
        for spec in apc.CANONICAL_COMPARE_SPECS:
            base, other = apc.parse_compare_spec(spec)
            for _target, way in (base, other):
                self.assertIn(way, ("normal", "opt", "optasm", "O2"))
            for token in CLUSTER_NAME_TOKENS:
                self.assertNotIn(token, spec)


if __name__ == "__main__":
    unittest.main()
