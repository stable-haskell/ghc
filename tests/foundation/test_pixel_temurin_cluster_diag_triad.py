# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: temurin-jar/normal cluster diagnosis (pixel-temurin-diag).

Systemic root cause of the stored ``temurin-jar/normal`` ``PASS=1 FAIL=7147``
(``runtests:temurin-jar:normal:7d09fba6d``) collapse, diagnosed from the
read-only ``docs/reports/testsuite-pixel-normal.json`` telemetry plus a
full replay of the failure population's per-test flag shapes through the
current ``scripts/ghc_testsuite_compiler_adapter.py``:

* the collapse is harness-side and systemic, not per-test: the stock
  oracle baselines in the same store are healthy (``stock-ghc-oracle``
  normal: 8462 PASS), while ``graal-jar/normal`` at the same commit is
  byte-identical to ``temurin-jar/normal`` (7147/38/1) -- every failure
  lands before any VM executes;
* the dominant historic families (``-c`` compile-only lane, lint/dump
  batches) were already repaired by earlier lanes: the current adapter
  forwards 6652 of the 7102 oracle-PASS -> jar-FAIL regression rows;
* the remaining systemic gap was six exact diagnostic dump/rendering
  spellings the adapter refused while the pinned real-GHC frontend
  validates each loudly (``Session.hs`` ordinary ``make_ord_flag``
  dumps; ``flagSpec "suppress-unfoldings"`` renders as the ``-d``
  spelling): ``-ddump-parsed`` (52 rows: the ``haddock`` compile
  family plus one ``warnings`` row), ``-ddump-prep`` / ``-ddump-stg-final``
  (3 rows each), ``-ddump-ds`` (3 rows), ``-dsuppress-unfoldings`` and
  ``-dkeep-comments`` (3 rows each). The fix forwards exactly these six
  (66 of 67 residual rows unblock; ``simplCore`` ``T23083`` keeps its
  principled ``-dppr-cols=99999`` ``=``-payload refusal);
* the honest remainder is genuine lane/product scope, not an adapter
  defect: native codegen/linker spellings (``-fasm``, ``-m*``,
  ``-optc*``, ``-fPIC``), profiling (``-fprof-auto``), RTS/package trust
  (``+RTS``, ``-fpackage-trust``), package databases (``-package ghc``
  / ``containers``), C/``.cmm`` inputs, deliberate invalid-warning
  probes (``-Wfoo``), plus product gaps owned elsewhere (missing
  RTS/compiler features, ``ghc-pkg library-dirs``, dump fidelity).

No verdict is weakened: forwarded flags ride verbatim and order-preserved
(the pinned CLI validates loudly, exit codes and diagnostics flow
byte-identically), refusals still exit 2 with the same taxonomy, and no
test, suite, oracle, threshold, or golden is touched.
"""

import importlib.util
import json
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ADAPTER_PATH = SCRIPTS / "ghc_testsuite_compiler_adapter.py"
RUNNER_PATH = SCRIPTS / "run_upstream_runtests.py"
STORE_PATH = REPO / "docs/reports/testsuite-pixel-normal.json"

JAR_RUN = "runtests:temurin-jar:normal:7d09fba6d"
GRAAL_RUN = "runtests:graal-jar:normal:7d09fba6d"
ORACLE_RUN = "runtests:stock-ghc-oracle:normal:stock-ghc-9."

# Exact ``-S`` pickaxe marker for :func:`_head_source`: the tuple entry this
# lane adds. It must not occur anywhere else in the adapter file (in
# particular ``"-ddump-parsed-ast",`` does not contain it).
MARKER = '"-ddump-parsed",'

# Pinned live observation (see module docstring). Store-level, so the
# assertions below hold with or without a testsuite catalog checkout.
OBSERVED_JAR_COARSE = {"FAIL": 7147, "EXPECTED_BROKEN": 38, "PASS": 1}
OBSERVED_ORACLE_PASS = 8462
OBSERVED_REGRESSION_POPULATION = 7102

# The exact upstream default compile line every driver compile carries
# (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in the runner).
ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
          "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
          "-fshow-warning-groups -fdiagnostics-color=never "
          "-fno-diagnostics-show-caret -fprint-error-index-links=never "
          "-Werror=compat -dno-debug-output").split()

# Witnessed driver shapes for the six repaired spellings (catalog-free:
# generic module names; ``-c`` for compile-runner rows, ``--make`` for
# the multimod row). Each refused with ``AdapterError`` before the fix.
WITNESSED_SHAPES = (
    ["-c", "M.hs", *ALWAYS, "-haddock", "-Winvalid-haddock",
     "-ddump-parsed"],
    ["--make", "A.hs", "B.hs", *ALWAYS, "-XRankNTypes",
     "-XExistentialQuantification", "-haddock", "-ddump-parsed"],
    ["-c", "M.hs", *ALWAYS, "-O0", "-dsuppress-uniques", "-ddump-prep"],
    ["-c", "M.hs", *ALWAYS, "-O", "-ddump-stg-final",
     "-dno-typeable-binds", "-dsuppress-uniques"],
    ["-c", "M.hs", *ALWAYS, "-ddump-ds", "-dsuppress-uniques"],
    ["-c", "M.hs", *ALWAYS, "-dsuppress-uniques", "-ddump-parsed-ast",
     "-dkeep-comments"],
    ["-c", "M.hs", *ALWAYS, "-O", "-ddump-simpl", "-dsuppress-uniques",
     "-dno-typeable-binds", "-dsuppress-unfoldings"],
)

# Near-miss and adjacent families that must keep refusing (no generic
# namespace escape, no ``=``-payload escape, no native/interpreter lane).
STILL_REFUSED = (
    "-ddump-tc-trace", "-ddump-parse", "-ddump-parsed=yes",
    "-dsuppress-foo", "-dkeep-comment", "-dppr-cols=99999",
    "-Wfoo", "-fasm", "-fprof-auto",
)

# Row-name tokens of the 67-row residual cluster: none may appear in the
# adapter (no per-test carve-out; evidence lives in counts/suites).
CLUSTER_NAME_TOKENS = (
    "haddockA001", "haddockTySyn", "haddockLinear", "haddock.Test",
    "DumpParsedAstComments", "T20718", "T22375", "T22428", "T23083",
    "T23270", "T14895", "T24124", "T21392", "T20040", "T18112",
    "T16615", "T21531", "T23465",
)


def _load(name, path):
    key = "_temurin_diag_" + name
    spec = importlib.util.spec_from_file_location(key, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


def _current_adapter():
    return _load("adapter", ADAPTER_PATH)


def _current_runner():
    return _load("runner", RUNNER_PATH)


def _expected(argv):
    """Adapter output for a driver argv made explicit.

    :func:`compile_arguments` consumes the structural ``--make`` token
    (the installed CLI always performs the real whole-source link) and
    prepends the ``-O0`` harness default when no ``-O`` spelling is
    present, exactly as the live driver line (whose ``normal`` way
    contributes no opt flag) observes it.
    """
    body = [token for token in argv if token != "--make"]
    if any(token in ("-O", "-O0", "-O1", "-O2") for token in body):
        return body
    return ["-O0", *body]


def _head_source():
    """Pre-change adapter source for the failing-first comparison.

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
             "scripts/ghc_testsuite_compiler_adapter.py"],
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
             "%s:scripts/ghc_testsuite_compiler_adapter.py" % rev],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git show unavailable: %s" % exc)
    if blob.returncode != 0 or not blob.stdout:
        raise unittest.SkipTest("no pre-change adapter at %s" % rev)
    key = "_temurin_diag_head_adapter"
    spec = importlib.util.spec_from_file_location(key, ADAPTER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    exec(compile(blob.stdout, str(ADAPTER_PATH), "exec"), mod.__dict__)
    return mod


def _runs():
    return {run["run_id"]: run for run in json.loads(
        STORE_PATH.read_text(encoding="utf-8"))["runs"]}


def _coarse(run):
    counts = {}
    for verdict in run["outcomes"].values():
        counts[verdict] = counts.get(verdict, 0) + 1
    return counts


def _adapter_code_text():
    """Adapter source with comments and docstrings stripped.

    Evidence citations legitimately appear in comments; behavior cannot
    branch on a name that never appears in code.
    """
    code, in_doc = [], False
    for line in ADAPTER_PATH.read_text(encoding="utf-8").splitlines():
        if line.count('"""') % 2 == 1 or line.count("'''") % 2 == 1:
            in_doc = not in_doc
            continue
        stripped = line.strip()
        if in_doc or not stripped or stripped.startswith("#"):
            continue
        code.append(line)
    return "\n".join(code)


class ClusterDiagnosisRegressionTest(unittest.TestCase):
    """Regression: the stored collapse pins and the old code refused it."""

    def test_stored_jar_collapse_is_pinned(self):
        runs = _runs()
        self.assertEqual(_coarse(runs[JAR_RUN]), OBSERVED_JAR_COARSE)
        self.assertEqual(sum(_coarse(runs[JAR_RUN]).values()), 7186)

    def test_graal_facet_identical_failure_before_any_vm(self):
        runs = _runs()
        self.assertEqual(_coarse(runs[GRAAL_RUN]), OBSERVED_JAR_COARSE)

    def test_oracle_baseline_healthy_so_cause_is_harness_side(self):
        runs = _runs()
        oracle = _coarse(runs[ORACLE_RUN])
        self.assertEqual(oracle.get("PASS"), OBSERVED_ORACLE_PASS)
        self.assertLessEqual(oracle.get("FAIL", 0), 200)
        jar = _coarse(runs[JAR_RUN])
        self.assertLessEqual(jar.get("PASS", 0), 5)

    def test_regression_population_pinned(self):
        runs = _runs()
        jar, oracle = runs[JAR_RUN]["outcomes"], runs[ORACLE_RUN]["outcomes"]
        pop = [key for key, verdict in jar.items()
               if verdict == "FAIL" and oracle.get(key) == "PASS"]
        self.assertEqual(len(pop), OBSERVED_REGRESSION_POPULATION)

    def test_witnessed_shapes_refused_before_fix(self):
        old = _head_source()
        for argv in WITNESSED_SHAPES:
            with self.subTest(argv=[a for a in argv if a.startswith("-d")]):
                with self.assertRaises(old.AdapterError):
                    old.compile_arguments(list(argv))

    def test_witnessed_shapes_forward_after_fix(self):
        adapter = _current_adapter()
        for argv in WITNESSED_SHAPES:
            with self.subTest(argv=[a for a in argv if a.startswith("-d")]):
                self.assertEqual(adapter.compile_arguments(list(argv)),
                                 _expected(argv))


class DumpRenderingPositiveTest(unittest.TestCase):
    """Positive (+): the six spellings ride verbatim in every lane shape."""

    def test_each_spelling_forwards_in_compile_and_make_lanes(self):
        adapter = _current_adapter()
        for flag in ("-ddump-parsed", "-ddump-prep", "-ddump-stg-final",
                     "-ddump-ds", "-dsuppress-unfoldings",
                     "-dkeep-comments"):
            with self.subTest(flag=flag):
                for argv in (["-c", "M.hs", flag],
                             ["--make", "-o", "prog", "M", flag],
                             ["--make", "A.hs", "B.hs", flag]):
                    self.assertEqual(adapter.compile_arguments(list(argv)),
                                     _expected(argv))

    def test_order_and_repeats_preserved_with_always_flags(self):
        adapter = _current_adapter()
        argv = ["--make", "-o", "prog", "M", *ALWAYS,
                "-ddump-parsed", "-dsuppress-unfoldings"]
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         _expected(argv))

    def test_tables_hold_exactly_the_evidenced_members(self):
        adapter = _current_adapter()
        self.assertEqual(
            adapter._OUTPUT_NORMALIZATION_FLAGS,
            ("-dsuppress-uniques", "-dsuppress-idinfo",
             "-dno-typeable-binds", "-dppr-debug",
             "-dsuppress-all", "-dsuppress-ticks",
             "-dsuppress-unfoldings", "-dkeep-comments"))
        self.assertEqual(
            adapter._UNBOUNDED_DUMP_FLAGS,
            ("-ddump-simpl",
             "-ddump-types", "-ddump-rule-firings", "-ddump-rules",
             "-ddump-parsed-ast", "-ddump-spec",
             "-ddump-parsed", "-ddump-prep", "-ddump-stg-final",
             "-ddump-ds",
             "-ddump-rn", "-ddump-rn-ast", "-ddump-tc-ast",
             "-ddump-rule-rewrites", "-ddump-cmm-from-stg"))
        # Contract expansion (pixel-adapter-residual lane): the five
        # residual dump siblings above rode after this triad with
        # their own + / - / regression triad
        # (test_pixel_adapter_residual_triad); nothing was removed.

    def test_jar_route_still_delegates_through_adapter(self):
        runner = _current_runner()
        test_hc = runner.resolve_test_hc(
            "/prefix/bin/jvm-unknown-java25-ghc", "temurin-jar", "/usr/bin/python3")
        self.assertIn("ghc_testsuite_compiler_adapter.py", test_hc)
        self.assertEqual(
            runner.resolve_test_hc("/usr/bin/ghc", "stock", "/usr/bin/python3"),
            "/usr/bin/ghc")

    def test_normal_way_carries_no_extra_way_flags(self):
        runner = _current_runner()
        self.assertEqual(runner.validate_way("normal"), "normal")
        self.assertEqual(
            runner.check_way_for_target("normal", "temurin-jar"), "normal")


class FailClosedNegativeTest(unittest.TestCase):
    """Negative (-): neighbors refuse, verdicts never weaken, no names."""

    def test_near_miss_and_native_spellings_still_refuse(self):
        adapter = _current_adapter()
        for flag in STILL_REFUSED:
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["--make", "-o", "prog", "M", flag])

    def test_dppr_cols_payload_marks_the_honest_residual(self):
        adapter = _current_adapter()
        with self.assertRaisesRegex(adapter.AdapterError, "unsupported"):
            adapter.compile_arguments(
                ["-c", "M.hs", "-O", "-ddump-prep", "-dsuppress-uniques",
                 "-dppr-cols=99999"])

    def test_no_cluster_names_in_adapter_behavior(self):
        code = _adapter_code_text()
        for token in CLUSTER_NAME_TOKENS:
            self.assertNotIn(token, code,
                             "per-test special-casing: %r" % token)
        full = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in CLUSTER_NAME_TOKENS:
            self.assertNotIn(token, full,
                             "per-test special-casing: %r" % token)

    def test_no_suite_path_branch_in_adapter_behavior(self):
        code = _adapter_code_text()
        for suite in ("haddock/should_compile", "simplCore/should_compile",
                      "parser/should_compile", "core-to-stg",
                      "deSugar/should_compile"):
            self.assertNotIn(suite, code,
                             "per-suite special-casing: %r" % suite)

    def test_refusal_taxonomy_unchanged_for_genuine_limits(self):
        adapter = _current_adapter()
        for argv in (["--make", "-o", "prog", "M", "-fasm"],
                     ["--make", "-o", "prog", "M", "-package", "ghc"],
                     ["--make", "-o", "prog", "M", "-fprof-auto"],
                     ["--make", "-o", "prog", "M", "+RTS"],
                     ["--make", "-o", "prog", "M\0.hs"]):
            with self.subTest(argv=argv[-1]):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
