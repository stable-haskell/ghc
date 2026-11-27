# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-BENCH-NOFIB-DIAGNOSTIC.

Defect 1 -- run-link over-staging (high impact): single-module run runners
(``compile_and_run`` and friends) linked EVERY prefix-sharing staged ``.hs``
file, which is usually another test's ``Main`` (``gadt22.hs`` beside
``gadt2.hs``, ``operator2.hs`` beside ``operator`` -- 78 catalog tests carry
such colliding siblings). The oracle GHC refuses with a duplicate-main
refusal (``GHC-29235`` style), so the harness manufactured false
``FAIL:COMPILE`` rows. Live repro before the fix (stock oracle, normal way)::

    gadt:gadt2             => FAIL:COMPILE | gadt22.hs
    parser/should_run:operator => FAIL:COMPILE | operator2.hs

The fix links only the primary source (GHC follows imports; every staged
sibling stays on disk for that), mirroring both the compile-only path in
this file and upstream ``testlib`` ``srcname``-only builds.

Defect 2 -- runner discovery (lexical artifacts): the catalog records the
T-file runner source verbatim, so ``libraries/base/tests/System:system001``
arrives as backslash+tab-prefixed ``compile_and_run`` and
``concurrent/T13615`` as ``[fragile_for(17269, 'threaded1'),
multimod_compile_and_run]``. Neither matched the runner sets, so both were
misreported ``BLOCKED:UNSUPPORTED_RUNNER`` (and invisible to
``--runner-types`` filtering) instead of running. The fix canonicalizes
both spellings via ``base_runner`` in ``run_one`` and ``select_tests``.
``'X (via helper ...)'`` markers are intentionally NOT unwrapped: helpers
inject dynamic options the catalog drops (``check_bounds_test``'s
``exit_code(127 if opsys(...) else 134)``), so executing the bare base with
catalog data alone would misverdict -- those entries stay ``BLOCKED``.

A companion hardening in the same argv builder drops catalog ``hc`` tokens
that re-name an already-passed source (``hc "T13615"`` beside
``T13615.hs``), another oracle-proven duplicate-input refusal, while real
flags (``-fcheck-prim-bounds``) and distinct files (``T.cmm``) ride along.
The drop is lane-split on the JVM branch: link lanes strip the entry
dup (a linked dup would manufacture a false duplicate-main refusal),
while compile lanes keep it -- the driver forwards redundant same-file
spellings and GHC itself reports the duplicate (``GHC-29235``,
``testsuite driver:MultiRootsErr``), exactly like upstream ``testlib``
which never dedupes (Batch 19a ``RedundantDuplicateTest`` pins both
halves of the split).

Regression leg: the exact failing-first repros -- a two-main staging dir
fails the emulated-oracle compile when the link argv carries both sources
(the pre-fix shape), and passes once only the primary is linked; the
backslash/tab and wrapper-list runner spellings execute instead of
reporting ``BLOCKED:UNSUPPORTED_RUNNER`` (way-gated entries report
``SKIPPED:WAY_NA``, never ``BLOCKED``).

Positive (+) leg: valid boundary inputs behave exactly -- one-``.hs``
link argv with ``-o <prog>``, C inputs still appended, ``--make`` tops
pass verbatim for multimod entries (upstream ``ghc --make <Top>``;
Batch 27b pins the object-path/progress fidelity), helpers still staged
on disk for import resolution, flags and distinct ``.cmm`` files
preserved, wrapper entries discoverable through ``--runner-types``
filtering, and the JVM entry-dup lane split holds (compile lanes keep,
link lanes strip).

Negative (-) leg: corrupt/adversarial inputs fail closed deterministically --
unknown runners (``makefile_test``, ``frobnicate``), empty runners, and
helper-dependent ``via helper`` entries stay ``BLOCKED`` with the runner
named (never a faked ``PASS``); missing suite dirs stay
``SKIPPED:MISSING_SUITE_DIR``; no ``hc`` flag is ever eaten by the dedup.
"""

import importlib.util
import shutil
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load_matrix():
    spec = importlib.util.spec_from_file_location(
        "run_full_testsuite_matrix",
        SCRIPTS / "run_full_testsuite_matrix.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


m = _load_matrix()


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


GADT2 = "module Main where\nmain :: IO ()\nmain = putStrLn \"gadt2\"\n"
GADT22 = "module Main where\nmain :: IO ()\nmain = putStrLn \"gadt22\"\n"


def _suite_tree(root, suite, files):
    d = Path(root) / "testsuite" / "tests" / suite
    for name, text in files.items():
        _write(d / name, text)
    return d


def _test(suite, name, runner, **extra):
    t = {"id": "%s:%s" % (suite, name), "b": 1, "s": suite,
         "f": "testsuite/tests/%s/all.T" % suite, "l": 1, "n": name,
         "r": runner, "col": 0}
    t.update(extra)
    return t


def _args(ghcsource, way="normal", target="stock-ghc-oracle"):
    return SimpleNamespace(way=way, target=target, ghcsource=str(ghcsource),
                           compiler="/usr/bin/ghc", test_timeout=30)


class _OracleStub:
    """Emulate the oracle GHC duplicate-translation-unit refusal.

    Encodes the observed oracle behavior (``ghc Foo Foo.hs -o ...`` ->
    ``module 'main:Main' is defined in multiple files`` and the live
    ``FAIL:COMPILE | gadt22.hs`` detail): a link carrying more than one
    ``.hs`` source fails naming the extra file; anything else succeeds,
    creating the ``-o`` program so the run phase can proceed.
    """

    def __init__(self):
        self.calls = []

    def __call__(self, argv, cwd, timeout, stdin_data=None, env=None,
                 merge_stderr=False):
        self.calls.append(list(argv))
        hs = [a for a in argv if a.endswith((".hs", ".lhs"))]
        if len(hs) > 1:
            return (1, "",
                    "error: module 'main:Main' is defined in multiple "
                    "files: %s\n" % hs[1])
        if "-o" in argv:
            (Path(cwd) / argv[argv.index("-o") + 1]).write_bytes(b"x")
        return (0, "", "")


class BaseRunnerNormalizationTest(unittest.TestCase):
    """Positive (+) unit contract for ``base_runner`` boundary spellings."""

    def test_plain_runners_pass_through(self):
        self.assertEqual(m.base_runner("compile_and_run"), "compile_and_run")
        self.assertEqual(m.base_runner("multimod_compile"), "multimod_compile")
        self.assertEqual(m.base_runner("  compile  "), "compile")
        self.assertEqual(m.base_runner(""), "")
        self.assertEqual(m.base_runner(None), "")

    def test_continuation_junk_strips_to_base(self):
        # libraries/base/tests/System/all.T spells the runner after a
        # backslash-newline-tab continuation (system001).
        self.assertEqual(m.base_runner("\\ \tcompile_and_run".replace(" ", "")),
                         "compile_and_run")
        self.assertEqual(m.base_runner("\\\tcompile_and_run"), "compile_and_run")

    def test_wrapper_list_unwraps_to_last_element(self):
        self.assertEqual(
            m.base_runner("[fragile_for(17269, 'threaded1'), "
                          "multimod_compile_and_run]"),
            "multimod_compile_and_run")

    def test_via_helper_markers_survive_verbatim(self):
        # Semantic marker, not lexical noise: catalog data alone cannot
        # execute these faithfully (dynamic exit_code is dropped).
        raw = "compile_and_run (via helper check_bounds_test)"
        self.assertEqual(m.base_runner(raw), raw)


class SelectTestsDiscoveryTest(unittest.TestCase):
    """Positive (+) discovery contract: filters see the base runner."""

    def test_runner_types_match_canonical_base(self):
        cat = {"bands": [], "tests": [
            _test("s", "plain", "compile_and_run"),
            _test("s", "cont", "\\\tcompile_and_run"),
            _test("s", "wrap",
                  "[fragile_for(17269, 'threaded1'), multimod_compile_and_run]"),
            _test("s", "helper",
                  "compile_and_run (via helper check_bounds_test)"),
            _test("s", "mk", "makefile_test"),
        ]}
        got = {t["n"] for t in
               m.select_tests(cat, [], [], ["compile_and_run"])}
        self.assertEqual(got, {"plain", "cont"})
        got_mm = {t["n"] for t in
                  m.select_tests(cat, [], [], ["multimod_compile_and_run"])}
        self.assertEqual(got_mm, {"wrap"})
        self.assertEqual(len(m.select_tests(cat, [], [], [])), 5)


class SingleModuleLinkArgvTest(unittest.TestCase):
    """Regression + positive contract for the run-link over-staging fix."""

    def setUp(self):
        self.tmp = Path(self._tmpdir())
        self.tmp.mkdir(parents=True, exist_ok=True)
        self.addCleanup(shutil.rmtree, self.tmp, True)
        (self.tmp / ".scratch").mkdir(exist_ok=True)
        self.stub = _OracleStub()
        self._orig = m.run_bounded
        m.run_bounded = self.stub
        self.addCleanup(setattr, m, "run_bounded", self._orig)

    def _tmpdir(self):
        import tempfile
        return tempfile.mkdtemp(prefix="triage-")

    def _run(self, test, suite_files, suite="gadt", way="normal",
             target="stock-ghc-oracle"):
        ghc = self.tmp / "ghc"
        _suite_tree(ghc, suite, suite_files)
        return m.run_one(test, _args(ghc, way, target), self.tmp)

    def test_two_main_staging_links_only_primary(self):
        # Exact failing-first repro: gadt2.hs beside gadt22.hs (another
        # test's Main). Pre-fix the link argv carried both and the oracle
        # refused (live detail: FAIL:COMPILE | gadt22.hs).
        rec = self._run(_test("gadt", "gadt2", "compile_and_run"),
                        {"gadt2.hs": GADT2, "gadt22.hs": GADT22})
        self.assertEqual(rec["status"], "PASS")
        link_argv = [c for c in self.stub.calls if "-o" in c]
        self.assertEqual(len(link_argv), 1)
        hs = [a for a in link_argv[0] if a.endswith((".hs", ".lhs"))]
        self.assertEqual(hs, ["gadt2.hs"])

    def test_old_argv_shape_is_refused_by_oracle_rule(self):
        # The stub encodes the oracle-proven refusal: the pre-fix argv
        # shape (both mains on one link line) fails naming the extra file.
        rc, _out, err = self.stub(
            ["ghc", "gadt2.hs", "gadt22.hs", "-o", "gadt2"], self.tmp, 30)
        self.assertEqual(rc, 1)
        self.assertIn("gadt22.hs", err)

    def test_colliding_sibling_stays_staged_for_imports(self):
        ghc = self.tmp / "ghc2"
        suite_dir = _suite_tree(ghc, "gadt",
                                {"gadt2.hs": GADT2, "gadt22.hs": GADT22})
        (self.tmp / "stage").mkdir(parents=True, exist_ok=True)
        staged = m.stage_sources(
            suite_dir, _test("gadt", "gadt2", "compile_and_run"),
            self.tmp / "stage", ghc)
        names = {p.name for p in staged}
        # Staging is unchanged (helpers stay on disk for import
        # resolution); only the link argv narrowed.
        self.assertIn("gadt2.hs", names)
        self.assertIn("gadt22.hs", names)

    def test_multimod_top_still_uses_make(self):
        rec = self._run(
            _test("s", "T1", "multimod_compile_and_run", mm="T1",
                  mc=["Help.hs"], hc="-rtsopts"),
            {"T1.hs": GADT2, "Help.hs": "module Help where\n"}, "s")
        self.assertEqual(rec["status"], "PASS")
        make_argv = [c for c in self.stub.calls if "--make" in c]
        self.assertTrue(make_argv)
        # Upstream ``multimod_compile`` passes ``top_mod`` verbatim
        # (``ghc --make T1``, never ``T1.hs``) so object paths and
        # progress render like the goldens; Batch 27b pins this.
        self.assertIn("T1", make_argv[-1])
        self.assertNotIn("T1.hs", make_argv[-1])
        self.assertIn("-rtsopts", make_argv[-1])


class HcDedupTest(unittest.TestCase):
    """Positive (+) boundary contract: no double source, no eaten flags.

    The entry-dup rule is lane-split on the JVM branch (Batch 19a
    ``RedundantDuplicateTest`` pins the same split at the unit level):
    compile lanes keep the self-naming ``hc`` token so the driver and
    GHC judge the duplicate (upstream ``testlib`` never dedupes),
    while link lanes strip it so the link cannot manufacture a false
    duplicate-main refusal. The native branch always drops it.
    """

    def setUp(self):
        self.tmp = Path(self._tmpdir())
        self.tmp.mkdir(parents=True, exist_ok=True)
        self.addCleanup(shutil.rmtree, self.tmp, True)
        (self.tmp / ".scratch").mkdir(exist_ok=True)
        self.stub = _OracleStub()
        self._orig = m.run_bounded
        m.run_bounded = self.stub
        self.addCleanup(setattr, m, "run_bounded", self._orig)

    def _tmpdir(self):
        import tempfile
        return tempfile.mkdtemp(prefix="triage-hc-")

    def _compile_argv(self, test, files, suite="s", target="stock-ghc-oracle"):
        ghc = self.tmp / "ghc"
        _suite_tree(ghc, suite, files)
        rec = m.run_one(test, _args(ghc, "normal", target), self.tmp)
        self.assertEqual(rec["status"], "PASS")
        return self.stub.calls[0]

    def test_bare_stem_matching_source_is_dropped(self):
        argv = self._compile_argv(
            _test("s", "T13615", "compile", hc="T13615"),
            {"T13615.hs": GADT2})
        self.assertIn("T13615.hs", argv)
        self.assertNotIn("T13615", argv)

    def test_real_flags_ride_along(self):
        argv = self._compile_argv(
            _test("s", "T1", "compile", hc="-fcheck-prim-bounds -O0"),
            {"T1.hs": GADT2})
        self.assertIn("-fcheck-prim-bounds", argv)
        self.assertIn("-O0", argv)
        self.assertEqual(argv.count("T1.hs"), 1)

    def test_distinct_cmm_file_is_kept_once(self):
        argv = self._compile_argv(
            _test("s", "T", "compile", hc="T.cmm"),
            {"T.hs": GADT2, "T.cmm": ""})
        self.assertEqual(argv.count("T.cmm"), 1)
        self.assertEqual(argv.count("T.hs"), 1)

    def test_jvm_compile_lane_keeps_entry_spelling(self):
        # Compile lanes never link, so the self-naming ``hc`` token
        # rides through for the driver/GHC to judge (stock ``GHC-29235``
        # / ``driver:MultiRootsErr``), exactly like upstream ``testlib``
        # which never dedupes.
        argv = self._compile_argv(
            _test("s", "T13615", "compile", hc="T13615"),
            {"T13615.hs": GADT2}, target="jvm-temurin")
        self.assertEqual(argv.count("T13615.hs"), 1)
        self.assertIn("T13615", argv)

    def test_jvm_link_lane_dedups_entry_source(self):
        # Link lanes strip the bare stem: a linked dup would turn the
        # link into a false duplicate-main refusal. The entry file
        # itself still rides exactly once.
        ghc = self.tmp / "ghc"
        _suite_tree(ghc, "s", {"T1.hs": GADT2})
        rec = m.run_one(_test("s", "T1", "compile_and_run", hc="T1"),
                        _args(ghc, "normal", "jvm-temurin"), self.tmp)
        self.assertEqual(rec["status"], "PASS")
        link_argv = [c for c in self.stub.calls if "-o" in c]
        self.assertEqual(len(link_argv), 1)
        self.assertEqual(link_argv[0].count("T1.hs"), 1)
        # The bare stem rides exactly once: the ``-o`` program name.
        # A leaked entry dup would make it twice.
        self.assertEqual(link_argv[0].count("T1"), 1)


class RunnerGatingTest(unittest.TestCase):
    """Regression + negative contract for runner gating boundaries."""

    def setUp(self):
        self.tmp = Path(self._tmpdir())
        self.tmp.mkdir(parents=True, exist_ok=True)
        self.addCleanup(shutil.rmtree, self.tmp, True)
        (self.tmp / ".scratch").mkdir(exist_ok=True)
        self.stub = _OracleStub()
        self._orig = m.run_bounded
        m.run_bounded = self.stub
        self.addCleanup(setattr, m, "run_bounded", self._orig)

    def _tmpdir(self):
        import tempfile
        return tempfile.mkdtemp(prefix="triage-gate-")

    def _run(self, test, files=None, suite="s", way="normal"):
        ghc = self.tmp / "ghc"
        _suite_tree(ghc, suite, files or {"T1.hs": GADT2})
        return m.run_one(test, _args(ghc, way), self.tmp)

    def test_continuation_runner_executes(self):
        rec = self._run(_test("s", "T1", "\\\tcompile_and_run"))
        self.assertEqual(rec["status"], "PASS")

    def test_wrapper_runner_way_gates_instead_of_blocking(self):
        rec = self._run(
            _test("s", "T13615",
                  "[fragile_for(17269, 'threaded1'), multimod_compile_and_run]",
                  wl={"only": ["threaded1"]}),
            {"T13615.hs": GADT2})
        self.assertEqual(rec["status"], "SKIPPED")
        self.assertIn("WAY_NA", rec["detail"])

    def test_unknown_runners_stay_blocked(self):
        for runner in ("makefile_test", "frobnicate", ""):
            rec = self._run(_test("s", "T1", runner))
            self.assertEqual(rec["status"], "BLOCKED")
            self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"])

    def test_via_helper_stays_blocked_pending_helper_extraction(self):
        # Helper-injected dynamic exit_code is absent from the catalog;
        # executing the bare base would misverdict, so this stays BLOCKED
        # (never a faked PASS) until helper-aware extraction lands.
        rec = self._run(
            _test("s", "CheckBoundsWriteArray",
                  "compile_and_run (via helper check_bounds_test)",
                  hc="-fcheck-prim-bounds", io="E"),
            {"CheckBoundsWriteArray.hs": GADT2})
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertIn("via helper", rec["detail"])

    def test_missing_suite_dir_skips(self):
        ghc = self.tmp / "ghc"
        ghc.mkdir(parents=True, exist_ok=True)
        rec = m.run_one(_test("nosuch", "T1", "compile"),
                        _args(ghc), self.tmp)
        self.assertEqual(rec["status"], "SKIPPED")
        self.assertIn("MISSING_SUITE_DIR", rec["detail"])


if __name__ == "__main__":
    unittest.main()
