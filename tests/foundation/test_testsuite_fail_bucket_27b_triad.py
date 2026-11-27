# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Batch 31 Slot 2B
``driver`` / ``safeHaskell`` ``multimod_compile`` pixel cluster.

Ground truth: ``docs/reports/testsuite-pixel-normal.json``,
``jvm-temurin`` / ``normal`` at run ``matrix:18550f0b55`` versus the
pinned stock GHC 9.14 oracle row ``runtests:stock-ghc-9.14.1:normal``.
The oracle-PASS / jvm-FAIL ``multimod_compile`` rows in the
``driver*`` (11 rows, every one verdict ``FAIL``) and
``safeHaskell*`` (8 rows, every one verdict ``FAIL``) suites are
exactly the 19 ``CLUSTER`` rows below. The ``th/compile`` (26/26
``FAIL:COMPILE``) and ``quotes/compile`` (18/18 ``FAIL:COMPILE``)
transitions at the same run are the file-wide ``setTestOpts``
``-XTemplateHaskell`` / ``-XTemplateHaskellQuotes`` flag gap the
pending Slot 2A repair already closes (same worktree: frontend
replay of ``th:TH_repPrim`` with the resolved flags evaluates the
splices with rc 0); they are not re-closed here.

Live triage on current code (pinned GHC 9.14 oracle versus the
matrix's own ``run_one``) groups the 19 into two facets of one
general root cause -- matrix multimod argv infidelity against
upstream ``testlib.simple_build``:

1. Multi-word ``mm`` tops never resolved (7 rows): upstream
   ``multimod_compile`` passes its ``top_mod`` argument verbatim to
   one ``--make`` invocation (``'I.hs K.hs'``, ``'O.hs N.hs'``,
   ``'UOL1_2.hs UOL1.hs UOL2.hs'``, ``'UOL1_1.hs UOL1_2.hs UOL1.hs
   UOL2.hs'``), but the matrix resolved the whole string as one
   module, matched nothing, and fell back to a single-module
   ``-c`` of an arbitrary sibling -- ``FAIL:COMPILE`` (module not
   found) where the oracle passes.
2. Non-upstream ``-v0`` in ``NATIVE_BASELINE_FLAGS`` (12 rows):
   upstream ``testsuite/mk/test.mk`` ``TEST_HC_OPTS`` carries no
   verbosity flag (only the interactive
   ``TEST_HC_OPTS_INTERACTIVE`` variant adds ``-v0``), and
   ``testlib`` runs ``--make`` multimod compiles at default
   verbosity -- upstream ``.stderr`` goldens record the ``[N of M]
   Compiling`` progress lines. The matrix injected ``-v0`` on
   every native compile, silencing those lines into
   ``STDERR_MISMATCH`` failures.

The fix repairs both facets with two general rules and zero
test-name special-casing: ``_split_top_modules`` splits the
verbatim catalog ``mm`` on whitespace (order-preserving,
deduplicated) for staging, ``--make`` argv construction, and the
JVM single entry (first top); the non-upstream ``-v0`` leaves
``NATIVE_BASELINE_FLAGS`` so the native lane matches upstream
``TEST_HC_OPTS`` token for token.

Coverage contract (INV-QUAL-007): regression (exact 19-row pixel
shape at run ``18550f0b55``, the repair pinned in source as the
two general rules, no test-name special-casing anywhere on the
lane), positive (``+``: every cluster row replays ``PASS`` end to
end through the matrix's own ``run_one`` against the pinned
oracle, the adjacent single-top ``driver:T21866`` row replays
``PASS`` natively too, and the native baseline is asserted token
identical to upstream ``test.mk``), negative (``-``:
corrupt/truncated/empty ``.T`` and ``mm`` inputs fail closed
deterministically, unknown flags still ride, and the
``multimod_compile_fail`` duplicate-input lane stays
fail-closed).

Open by design (not closed by this slice): the ``jvm-temurin``
branch verdicts for these rows need driver-product fidelity the
matrix cannot supply (GHC ``Compiling`` progress chatter on the
wrapper's stderr; the ``-no-link`` spelling, which the
``executable_command`` argparse does not accept -- the adjacent
``driver:T21866`` row is ``FAIL:COMPILE`` on ``jvm-temurin``
for that reason while replaying ``PASS`` natively here).
"""

import argparse
import importlib.util
import json
import os
import re
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
sys.path.insert(0, str(SCRIPTS))
import testsuite_t_parser as parser  # noqa: E402

with open(REPO / "docs/testing" / "testsuite-catalog.json") as _cat:
    CATALOG = {t["id"]: t for t in json.load(_cat)["tests"]}

# The exact oracle-PASS / jvm-FAIL multimod_compile rows at run
# matrix:18550f0b55:jvm-temurin:normal (11 driver* + 8 safeHaskell*,
# every one verdict FAIL).
CLUSTER = frozenset({
    "driver:T8101b",
    "driver/T20030/test1:T20030_test1",
    "driver/T20030/test1:T20030_test1j",
    "driver/T20030/test2:T20030_test2",
    "driver/T20030/test3:T20030_test3",
    "driver/T20030/test4:T20030_test4",
    "driver/T20030/test5:T20030_test5",
    "driver/T20030/test6:T20030_test6",
    "driver/T20696:T20696-static",
    "driver/fat-iface:fat011",
    "driver/fat-iface:fat013",
    "safeHaskell/check:Check07",
    "safeHaskell/check:CheckB",
    "safeHaskell/overlapping:SH_Overlap3",
    "safeHaskell/overlapping:SH_Overlap4",
    "safeHaskell/overlapping:SH_Overlap8",
    "safeHaskell/overlapping:SH_Overlap9",
    "safeHaskell/overlapping:SH_Overlap10",
    "safeHaskell/overlapping:SH_Overlap11",
})

# Multi-word tops among the cluster (upstream passes every one to a
# single --make). The rest are single-top rows fixed by the -v0 facet.
MULTI_WORD_ROWS = frozenset({
    "driver/T20030/test1:T20030_test1",
    "driver/T20030/test1:T20030_test1j",
    "driver/T20030/test3:T20030_test3",
    "driver/T20030/test4:T20030_test4",
    "driver/T20030/test5:T20030_test5",
    "driver/T20030/test6:T20030_test6",
})

# Adjacent same-runner row, other transition: single top, compiles
# clean natively after the fix; FAIL:COMPILE on jvm-temurin for the
# driver-product -no-link spelling (open, documented above).
ADJACENT_OPEN_ROW = "driver:T21866"

# The intended jvm-temurin/normal run the cluster was triaged
# against. The pixel file carries several same-(target, way) rows
# (longitudinal ingests), so the run MUST be selected by explicit
# run id -- a {(target, way): outcomes} dict would silently clobber
# to whichever row ingested last. The stock oracle row is unique
# per (target, way).
JVM_RUN_ID = "matrix:18550f0b55:jvm-temurin:normal"


def _pixel_shape():
    with open(REPO / "docs/reports"
              / "testsuite-pixel-normal.json") as f:
        pix = json.load(f)
    oracle_rows = [r["outcomes"] for r in pix["runs"]
                   if (r["target"], r["way"])
                   == ("stock-ghc-oracle", "normal")]
    if len(oracle_rows) != 1:
        raise AssertionError(
            "expected one stock-ghc-oracle/normal row, found %d"
            % len(oracle_rows))
    jvm_rows = [r["outcomes"] for r in pix["runs"]
                if r.get("run_id") == JVM_RUN_ID]
    if len(jvm_rows) != 1:
        raise AssertionError(
            "expected one %s row, found %d" % (JVM_RUN_ID, len(jvm_rows)))
    return oracle_rows[0], jvm_rows[0]


def _needs_oracle(test):
    if shutil.which("ghc") is None:
        test.skipTest("pinned GHC 9.14 oracle (ghc) not on PATH")


def _native_args(compiler):
    return argparse.Namespace(
        target="stock-ghc-oracle", compiler=compiler, way="normal",
        ghcsource=str(PINNED), test_timeout=120, warm_pool=None,
        reuse_outcomes=None)


def _native_argv_probe(tid, compiler):
    """Capture the native compile argv ``run_one`` builds for *tid*.

    Intercepts the bounded subprocess spawn (never executed) and
    returns the first compile argv; deterministic, needs no compiler.
    """
    captured = []
    real = matrix.run_bounded

    def fake(argv, cwd, timeout, stdin_data=None, env=None,
             merge_stderr=False):
        captured.append(list(argv))
        return 0, "", ""

    matrix.run_bounded = fake
    try:
        with tempfile.TemporaryDirectory(prefix="w30-27b-argv-") as tmp:
            out_dir = Path(tmp)
            (out_dir / ".scratch").mkdir()
            matrix.run_one(dict(CATALOG[tid]), _native_args(compiler),
                           out_dir)
    finally:
        matrix.run_bounded = real
    if not captured:
        raise AssertionError("no compile argv captured for %s" % tid)
    return captured[0]


def _upstream_test_hc_opts():
    """Upstream ``testsuite/mk/test.mk`` TEST_HC_OPTS tokens, in order.

    Make continuations joined, ``$(...)`` expansions (``EXTRA_HC_OPTS``,
    empty by default) dropped -- the ground truth the native baseline
    must mirror token for token.
    """
    text = (PINNED / "testsuite" / "mk" / "test.mk").read_text(
        encoding="utf-8")
    # Join backslash continuations first, then collect the = / +=
    # stanzas in order (never TEST_HC_OPTS_INTERACTIVE).
    logical: list[str] = []
    for ln in text.splitlines():
        if logical and logical[-1].endswith("\\"):
            logical[-1] = logical[-1][:-1] + " " + ln.strip()
        else:
            logical.append(ln.strip())
    toks: list[str] = []
    for ln in logical:
        if ln.startswith("TEST_HC_OPTS =") or ln.startswith(
                "TEST_HC_OPTS +="):
            rhs = re.sub(r"\$\([^)]*\)", "", ln.split("=", 1)[1])
            toks.extend(rhs.split())
    return toks


def _code_without_docs_or_comments(source):
    """Strip docstrings/comments so grounding citations do not count.

    The no-special-casing gate targets conditional logic keyed off
    test names, not prose: docstrings and ``#`` comments may cite rows
    as grounding evidence, so both are blanked before matching.
    """
    import ast
    import io
    import tokenize
    try:
        tree = ast.parse(source)
    except SyntaxError:
        return source
    doc_lines = set()
    for node in ast.walk(tree):
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef,
                             ast.ClassDef, ast.Module)):
            if node.body and isinstance(node.body[0], ast.Expr):
                first = node.body[0]
                if (isinstance(first.value, ast.Constant)
                        and isinstance(first.value.value, str)):
                    doc_lines.update(
                        range(first.lineno, (first.end_lineno or 0) + 1))
    lines = source.splitlines(keepends=True)
    text = "".join(
        ln for i, ln in enumerate(lines, 1) if i not in doc_lines)
    try:
        toks = list(tokenize.generate_tokens(io.StringIO(text).readline))
    except (tokenize.TokenError, IndentationError, SyntaxError):
        return text
    offsets = [0]
    for ln in text.splitlines(keepends=True):
        offsets.append(offsets[-1] + len(ln))
    chars = list(text)
    for tok in toks:
        if tok.type == tokenize.COMMENT:
            start = offsets[tok.start[0] - 1] + tok.start[1]
            end = offsets[tok.end[0] - 1] + tok.end[1]
            for i in range(start, end):
                if chars[i] != "\n":
                    chars[i] = " "
    return "".join(chars)


class ClusterShapeTest(unittest.TestCase):
    """Regression: the pixel cluster is exactly these 19 rows."""

    def test_cluster_is_exactly_oracle_pass_jvm_fail_multimod(self):
        # Token-level definition: oracle PASS + jvm FAIL at the
        # triaged run, restricted to the driver*/safeHaskell*
        # multimod_compile suites.
        oracle, jvm = _pixel_shape()
        self.assertEqual(len(CLUSTER), 19)
        got = frozenset(
            tid for tid in oracle
            if oracle.get(tid) == "PASS"
            and jvm.get(tid) == "FAIL"
            and tid in CATALOG
            and CATALOG[tid].get("r") == "multimod_compile"
            and (str(CATALOG[tid].get("s")) == "driver"
                 or str(CATALOG[tid].get("s")).startswith("driver/")
                 or str(CATALOG[tid].get("s")) == "safeHaskell"
                 or str(CATALOG[tid].get("s")).startswith("safeHaskell/")))
        self.assertEqual(got, CLUSTER,
                         "drift: missing %s extra %s"
                         % (sorted(CLUSTER - got)[:5],
                            sorted(got - CLUSTER)[:5]))

    def test_all_cluster_rows_are_catalogued(self):
        missing = [tid for tid in CLUSTER if tid not in CATALOG]
        self.assertEqual(missing, [])

    def test_cluster_runners_and_tops_resolve(self):
        # Every cluster row is a multimod_compile with a non-empty
        # verbatim top whose every whitespace-separated token
        # resolves to a real suite file (the mechanism the fix acts
        # on); the multi-word subset is exactly the stated rows.
        multi = set()
        for tid in sorted(CLUSTER):
            t = CATALOG[tid]
            self.assertEqual(t.get("r"), "multimod_compile", tid)
            toks = matrix._split_top_modules(t.get("mm"))
            self.assertTrue(toks, tid)
            suite_dir = PINNED / "testsuite" / "tests" / t["s"]
            for tok in toks:
                self.assertIsNotNone(
                    matrix._resolve_in(suite_dir, tok),
                    "%s top token %s" % (tid, tok))
            if len(toks) > 1:
                multi.add(tid)
        self.assertEqual(multi, set(MULTI_WORD_ROWS))

    def test_fix_pinned_in_source(self):
        # Regression: the repair stays two general rules in the
        # matrix -- whitespace-split multimod tops and an upstream-
        # identical native baseline (no injected -v0).
        matrix_src = (SCRIPTS / "run_full_testsuite_matrix.py"
                      ).read_text(encoding="utf-8")
        self.assertIn("_split_top_modules", matrix_src)
        self.assertIn("list(tops)", matrix_src)
        self.assertNotIn('"-v0"', matrix_src)
        self.assertNotIn("'-v0'", matrix_src)

    def test_fix_mechanism_names_no_test_or_suite(self):
        # The repair is unconditional over the lane: no conditional
        # logic may key off the 19 test stems (or suite segments).
        # Docstrings and comments may cite rows as grounding
        # evidence, so both are blanked before matching. Suites are
        # matched per path segment with word boundaries (a bare
        # substring check would false-positive on English).
        stems = {tid.split(":")[-1] for tid in CLUSTER}
        segments = {seg for tid in CLUSTER
                    for seg in tid.split(":")[0].split("/")}
        for path in (SCRIPTS / "run_full_testsuite_matrix.py",
                     SCRIPTS / "testsuite_t_parser.py"):
            code = _code_without_docs_or_comments(
                path.read_text(encoding="utf-8"))
            for stem in sorted(stems):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), code),
                    "%s names cluster test %s" % (path.name, stem))
            for seg in sorted(segments):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(seg), code),
                    "%s names cluster suite segment %s"
                    % (path.name, seg))


class ArgvFidelityTest(unittest.TestCase):
    """Positive (+): the fixed argv mirrors upstream testlib."""

    def test_split_top_modules_cases(self):
        # Failing-first repro for the multi-word gap: the verbatim
        # catalog string splits on whitespace, order-preserving and
        # deduplicated; empty/missing inputs mean single-module.
        self.assertEqual(matrix._split_top_modules("T21866"), ["T21866"])
        self.assertEqual(matrix._split_top_modules("I.hs K.hs"),
                         ["I.hs", "K.hs"])
        self.assertEqual(
            matrix._split_top_modules("O.hs N.hs"), ["O.hs", "N.hs"])
        self.assertEqual(
            matrix._split_top_modules("T23944 T23944A"),
            ["T23944", "T23944A"])
        self.assertEqual(
            matrix._split_top_modules(
                "UOL1_1.hs  UOL1_2.hs\tUOL1.hs UOL2.hs"),
            ["UOL1_1.hs", "UOL1_2.hs", "UOL1.hs", "UOL2.hs"])
        self.assertEqual(matrix._split_top_modules("A A B"), ["A", "B"])
        self.assertEqual(matrix._split_top_modules(""), [])
        self.assertEqual(matrix._split_top_modules(None), [])
        self.assertEqual(matrix._split_top_modules("   \t "), [])

    def test_native_baseline_matches_upstream_test_mk(self):
        # The native baseline is upstream TEST_HC_OPTS token for
        # token (ground truth read from the pinned tree, never
        # hardcoded here): in particular no injected -v0.
        self.assertEqual(matrix.NATIVE_BASELINE_FLAGS,
                         _upstream_test_hc_opts())
        self.assertNotIn("-v0", matrix.NATIVE_BASELINE_FLAGS)

    def test_make_argv_carries_all_tops_without_v0(self):
        # The captured native argv for a multi-word row passes one
        # --make with every top (staged file names) and no -v0; a
        # single-top row passes one --make with the bare module name
        # (upstream ``ghc --make <Top>`` spelling, never ``<Top>.hs``)
        # and no -v0. Unknown hc flags (here -Werror) still ride:
        # nothing is silently dropped.
        compiler = shutil.which("ghc") or "ghc"
        for tid in ("driver/T20030/test1:T20030_test1",
                    "driver/T20030/test3:T20030_test3",
                    "driver:T21866",
                    "safeHaskell/overlapping:SH_Overlap9"):
            with self.subTest(row=tid):
                argv = _native_argv_probe(tid, compiler)
                self.assertIn("--make", argv, tid)
                self.assertNotIn("-v0", argv, tid)
                mm = str(CATALOG[tid].get("mm") or "")
                toks = matrix._split_top_modules(CATALOG[tid].get("mm"))
                for tok in toks:
                    resolved = matrix._resolve_in(
                        PINNED / "testsuite" / "tests"
                        / CATALOG[tid]["s"], tok)
                    if (len(toks) == 1 and "/" not in mm
                            and "\\" not in mm
                            and Path(mm).stem == Path(resolved or "").stem):
                        self.assertIn(mm, argv, tid)
                    else:
                        self.assertIn(resolved, argv, tid)
        argv9 = _native_argv_probe(
            "safeHaskell/overlapping:SH_Overlap9", compiler)
        self.assertIn("-Werror", argv9)

    def test_single_module_argv_still_uses_c(self):
        # The empty-mm lane is untouched: a plain compile passes -c
        # and never --make.
        compiler = shutil.which("ghc") or "ghc"
        argv = _native_argv_probe("quotes:T2931", compiler)
        self.assertIn("-c", argv)
        self.assertNotIn("--make", argv)


class LiveNativeReplayTest(unittest.TestCase):
    """Positive (+): every cluster row replays PASS on the oracle lane."""

    def _replay(self, tid):
        _needs_oracle(self)
        compiler = shutil.which("ghc")
        with tempfile.TemporaryDirectory(prefix="w30-27b-live-") as tmp:
            out_dir = Path(tmp)
            (out_dir / ".scratch").mkdir()
            rec = matrix.run_one(dict(CATALOG[tid]),
                                 _native_args(compiler), out_dir)
        self.assertEqual(rec.get("status"), "PASS",
                         "%s: %s" % (tid, rec.get("detail")))

    def test_all_cluster_rows_replay_pass(self):
        for tid in sorted(CLUSTER):
            with self.subTest(row=tid):
                self._replay(tid)

    def test_adjacent_single_top_row_replays_pass(self):
        # The adjacent same-runner row (FAIL:COMPILE on
        # jvm-temurin for the driver-product -no-link spelling)
        # replays PASS natively: the matrix argv itself is now
        # stock-faithful.
        self._replay(ADJACENT_OPEN_ROW)


class NegativeFailClosedTest(unittest.TestCase):
    """Negative (-): malformed inputs fail closed, lanes stay general."""

    def test_corrupt_t_file_parses_to_empty(self):
        # Negative malformed: garbage is not executed and never
        # raises; the parse degrades to zero records.
        parsed = parser.parse_t_source(
            "this is not python {{{", t_relpath="x/all.T",
            suite_relpath="x")
        self.assertEqual(parsed.records, [])

    def test_truncated_t_file_parses_to_empty(self):
        # Negative adversarial: a truncated declaration never raises
        # and never yields a half record.
        parsed = parser.parse_t_source(
            "test('T1', [extra_files(", t_relpath="x/all.T",
            suite_relpath="x")
        self.assertEqual(parsed.records, [])

    def test_empty_mm_never_makes(self):
        # Negative boundary: empty/whitespace-only tops mean the
        # single-module lane; --make never appears without a top.
        compiler = shutil.which("ghc") or "ghc"
        self.assertEqual(matrix._split_top_modules(""), [])
        argv = _native_argv_probe("th:TH_repPrim", compiler)
        self.assertIn("-c", argv)
        self.assertNotIn("--make", argv)

    def test_duplicate_input_lane_stays_fail_closed(self):
        # Negative: the multimod_compile_fail duplicate-input lane
        # (entry also named in hc) never passes -- it stays a
        # fail-closed non-PASS without crashing.
        _needs_oracle(self)
        compiler = shutil.which("ghc")
        with tempfile.TemporaryDirectory(prefix="w30-27b-neg-") as tmp:
            out_dir = Path(tmp)
            (out_dir / ".scratch").mkdir()
            rec = matrix.run_one(
                dict(CATALOG["driver:MultiRootsErr"]),
                _native_args(compiler), out_dir)
        self.assertNotEqual(rec.get("status"), "PASS",
                            rec.get("detail"))

    def test_no_test_name_special_casing_in_scripts(self):
        # Negative: the lanes the fix rides name no cluster test
        # either -- the repair is the data rule, never a per-test
        # branch.
        for path in (SCRIPTS / "run_full_testsuite_matrix.py",
                     SCRIPTS / "testsuite_t_parser.py"):
            text = path.read_text(encoding="utf-8")
            code = _code_without_docs_or_comments(text)
            for tid in sorted(CLUSTER):
                stem = tid.split(":")[-1]
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), code),
                    "%s names cluster test %s" % (path.name, stem))


if __name__ == "__main__":
    unittest.main()
