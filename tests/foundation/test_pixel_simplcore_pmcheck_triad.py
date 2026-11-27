# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the simplCore/pmcheck O2 triage.

The simplCore/should_compile + pmcheck triage (``-O2`` way) repaired four
defect classes in the testsuite catalog/parser/matrix/driver chain:

1. multimod tops were passed to GHC as file spellings (``Completesig03.hs``),
   so object paths and ``[i of n] Compiling`` progress rendered unlike the
   upstream ``ghc --make <Top>`` goldens;
2. an explicit caller ``-v0`` was dropped by the wrapper passthrough while a
   ``-v0`` was unconditionally injected into the frontend argv, so neither
   explicit-silence nor default-verbosity goldens matched;
3. upstream ``grep_errmsg`` / ``check_errmsg`` / ``multiline_grep_errmsg``
   normalisers were unmodelled, so every ``-ddump-*`` golden comparison on
   simplCore tests mismatched;
4. suite-local flag bindings (``overlapping_incomplete = '...'``) and their
   ``+`` concatenations never resolved, so pmcheck entries lost their
   warning flags.

The regression leg pins each exact previously-failing behavior. The positive
(+) leg pins valid general, boundary, and real-corpus inputs across the
repaired paths. The negative (-) leg pins corrupt, out-of-range, ill-typed,
and adversarial inputs failing closed deterministically -- never a crash,
never a silently passed-through filter.
"""

import importlib.util
import json
import stat
import tempfile
import types
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ghc_jvm = _load("ghc_jvm")
runner = _load("run_full_testsuite_matrix")
t_parser = _load("testsuite_t_parser")


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _executable(path, text):
    p = _write(path, text)
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return p


RECORD_COMPILER = (
    "#!/bin/sh\n"
    'echo "$@" > "$(dirname "$0")/argv.txt"\n'
    "exit 0\n"
)


def _ghcsource_with(tmp, suite, names):
    """Create a synthetic GHC source tree with suite sources."""
    src = Path(tmp) / "ghcsource" / "testsuite" / "tests" / suite
    src.mkdir(parents=True, exist_ok=True)
    (src / "all.T").write_text("", encoding="utf-8")
    for name in names:
        (src / ("%s.hs" % name)).write_text("main = return ()\n",
                                            encoding="utf-8")
    return Path(tmp) / "ghcsource"


def _args(tmp, compiler, way="optasm", target="stock-ghc-oracle",
          ghcsource=None):
    return types.SimpleNamespace(
        way=way, target=target,
        ghcsource=str(ghcsource or (Path(tmp) / "ghcsource")),
        compiler=str(compiler), test_timeout=30)


def _out_dir(tmp):
    out = Path(tmp) / "out"
    (out / ".scratch").mkdir(parents=True, exist_ok=True)
    return out


def _recorded_argv(tmp):
    return (Path(tmp) / "argv.txt").read_text(encoding="utf-8").split()


class MultimodBareTopRegressionTest(unittest.TestCase):
    """Regression leg: multimod tops travel bare, like ``ghc --make``.

    Repro: the matrix passed the staged file spelling (``Completesig03.hs``)
    for multimod tops, so object paths and progress lines mismatched the
    upstream goldens (``Completesig03.o``, ``[2 of 2] Compiling Module``).
    """

    def test_bare_top_native_oracle_argv(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "pmcheck/complete_sigs", ["Top"])
            comp = _executable(Path(tmp) / "compiler", RECORD_COMPILER)
            test = {"id": "pmcheck/complete_sigs:Top", "b": 7,
                    "s": "pmcheck/complete_sigs",
                    "f": "pmcheck/complete_sigs/all.T", "l": 1, "n": "Top",
                    "r": "multimod_compile", "col": 0, "mm": "Top"}
            rec = runner.run_one(
                test, _args(tmp, comp, way="optasm",
                            target="stock-ghc-oracle", ghcsource=src),
                _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS", rec)
            argv = _recorded_argv(tmp)
            self.assertIn("--make", argv)
            self.assertIn("Top", argv)
            self.assertNotIn("Top.hs", argv)

    def test_single_module_keeps_file_spelling(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "pmcheck/should_compile", ["T11245"])
            comp = _executable(Path(tmp) / "compiler", RECORD_COMPILER)
            test = {"id": "pmcheck/should_compile:T11245", "b": 7,
                    "s": "pmcheck/should_compile",
                    "f": "pmcheck/should_compile/all.T", "l": 108,
                    "n": "T11245", "r": "compile", "col": 0}
            rec = runner.run_one(
                test, _args(tmp, comp, way="normal",
                            target="stock-ghc-oracle", ghcsource=src),
                _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS", rec)
            argv = _recorded_argv(tmp)
            self.assertIn("-c", argv)
            self.assertIn("T11245.hs", argv)


class VerbosityRegressionTest(unittest.TestCase):
    """Regression leg: explicit ``-v0`` rides verbatim; none is injected.

    Repro: the passthrough dropped ``-v0`` (the driver's quiet default) and
    the frontend argv unconditionally appended ``-v0``, so explicit-silence
    goldens and default-verbosity progress (single-module silent like
    ``ghc -c``, multi-module ``[i of n]`` like ``ghc --make``) mismatched.
    """

    def test_explicit_v0_rides_verbatim(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-v0"])
        self.assertIsNone(err)
        self.assertFalse(verbose)
        self.assertIn("-v0", extra)

    def test_no_injected_v0_without_caller_flag(self):
        args = types.SimpleNamespace(opt="-O2", extra_frontend_args=[],
                                     source="Foo.hs",
                                     extra_source_spellings=[])
        argv = ghc_jvm.executable_frontend_argv(
            args, {"frontend": Path("/bin/frontend")},
            Path("/src/Foo.hs"), Path("/tmp/jstg"))
        self.assertNotIn("-v0", argv)
        self.assertIn("-outputdir", argv)
        self.assertEqual(argv[argv.index("-outputdir") + 1], ".")

    def test_explicit_v0_reaches_frontend(self):
        args = types.SimpleNamespace(opt="-O1", extra_frontend_args=["-v0"],
                                     source="Foo.hs",
                                     extra_source_spellings=[])
        argv = ghc_jvm.executable_frontend_argv(
            args, {"frontend": Path("/bin/frontend")},
            Path("/src/Foo.hs"), Path("/tmp/jstg"))
        self.assertIn("-v0", argv)


class ErrmsgFilterRegressionTest(unittest.TestCase):
    """Regression leg: upstream errmsg normalisers apply to both sides.

    Repro: simplCore ``-ddump-*`` tests carry ``grep_errmsg`` /
    ``check_errmsg`` filters that were unmodelled, so stderr golden
    comparison mismatched even for identical compiler output.
    """

    def test_grep_group_extraction_t20103_shape(self):
        text = ("Foo {\n"
                "  Unf=Unf{Arity=1}\n"
                "}\n"
                "noise line\n")
        out = runner.apply_errmsg_filters(
            text, [{"f": "grep_errmsg", "needle": "(Arity=[0-9]*)",
                    "groups": [1]}])
        self.assertEqual(out, "Arity=1")

    def test_check_errmsg_contained_verdict(self):
        out = runner.apply_errmsg_filters(
            "some thunk here\n",
            [{"f": "check_errmsg", "needle": "thunk"}])
        self.assertIn("contained in -ddump-simpl", out)


class SuiteLocalBindingPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid suite-local bindings and real-corpus fields."""

    def test_pmcheck_flag_binding_resolves(self):
        src = ("overlapping_incomplete = "
               "'-Woverlapping-patterns -Wincomplete-patterns '\n"
               "test('T11245', [], compile, [overlapping_incomplete])\n")
        parsed = t_parser.parse_t_source(
            src, t_relpath="pmcheck/should_compile/all.T",
            suite_relpath="pmcheck/should_compile")
        self.assertEqual(len(parsed.records), 1)
        hc = parsed.records[0]["exec"]["hc"]
        self.assertIn("-Woverlapping-patterns -Wincomplete-patterns ", hc)

    def test_concatenated_binding_resolves(self):
        src = ("overlapping_incomplete = "
               "'-Woverlapping-patterns -Wincomplete-patterns '\n"
               "test('T12957', [], compile, "
               "[overlapping_incomplete+'-Wincomplete-record-updates'])\n")
        parsed = t_parser.parse_t_source(
            src, t_relpath="pmcheck/should_compile/all.T",
            suite_relpath="pmcheck/should_compile")
        hc = parsed.records[0]["exec"]["hc"]
        self.assertIn("-Woverlapping-patterns -Wincomplete-patterns "
                      "-Wincomplete-record-updates", hc)

    def test_grep_keeps_only_matching_lines(self):
        text = "keep SPEC here\ndrop this\nkeep SPEC too\n"
        out = runner.apply_errmsg_filters(
            text, [{"f": "grep_errmsg", "needle": "SPEC"}])
        self.assertEqual(out, "keep SPEC here\nkeep SPEC too\n")

    def test_multiline_grep_keeps_first_match(self):
        text = "ANSWER = NO\nANSWER = YES\n"
        out = runner.apply_errmsg_filters(
            text, [{"f": "multiline_grep_errmsg", "needle": "ANSWER = YES"}])
        self.assertEqual(out, "ANSWER = YES")

    def test_committed_catalog_carries_triage_fields(self):
        """Valid real-corpus evidence: triaged entries carry ``hc``/``em``."""
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"]: t for t in catalog["tests"]}
        # Warning-flag triage (pmcheck): entries carry ``hc``; dump-golden
        # triage (simplCore ``-ddump-*``): entries carry ``em`` filters.
        for tid in ("simplCore/should_compile:T21960",
                    "simplCore/should_compile:T20103",
                    "simplCore/should_compile:T14137",
                    "pmcheck/should_compile:T11245"):
            with self.subTest(test=tid):
                self.assertIn(tid, by_id)
                self.assertTrue(by_id[tid].get("hc"), tid)
        for tid in ("simplCore/should_compile:T21960",
                    "simplCore/should_compile:T20103",
                    "simplCore/should_compile:T14137"):
            with self.subTest(test=tid):
                self.assertTrue(by_id[tid].get("em"), tid)


class ErrmsgFilterNegativeTest(unittest.TestCase):
    """Negative (-) leg: malformed filters fail closed, never pass through."""

    def test_unknown_filter_shape_refused(self):
        with self.assertRaises(ValueError):
            runner.apply_errmsg_filters(
                "text\n", [{"f": "normalise_fun", "needle": "x"}])

    def test_non_string_needle_refused(self):
        with self.assertRaises(ValueError):
            runner.apply_errmsg_filters(
                "text\n", [{"f": "grep_errmsg", "needle": 42}])

    def test_non_int_groups_refused(self):
        with self.assertRaises(ValueError):
            runner.apply_errmsg_filters(
                "text\n", [{"f": "grep_errmsg", "needle": "x",
                             "groups": ["1"]}])

    def test_group_index_out_of_range_refused(self):
        with self.assertRaises(ValueError):
            runner.apply_errmsg_filters(
                "Arity=1\n", [{"f": "grep_errmsg",
                               "needle": "(Arity=([0-9]*))",
                               "groups": [5]}])

    def test_check_errmsg_with_groups_refused(self):
        with self.assertRaises(ValueError):
            runner.apply_errmsg_filters(
                "text\n", [{"f": "check_errmsg", "needle": "x",
                             "groups": [1]}])

    def test_dynamic_needle_stays_unclaimed(self):
        import ast as _ast
        call = _ast.parse("grep_errmsg(compute())\n").body[0].value
        self.assertIsNone(t_parser._static_errmsg_filter(call, {}))

    def test_loop_shadowed_binding_stays_unclaimed(self):
        src = ("flag = '-Wall'\n"
               "for flag in ['a']:\n"
               "    test(flag, [], compile, [flag])\n")
        parsed = t_parser.parse_t_source(
            src, t_relpath="s/all.T", suite_relpath="s")
        for rec in parsed.records:
            self.assertNotIn("-Wall", rec["exec"]["hc"])


if __name__ == "__main__":
    unittest.main()
