#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: upstream ``runtests.py`` multi-subdir ID ingestion.

Covers the live ``darwin-4`` defect where a full 623-``.T`` official
upstream ``testsuite/driver/runtests.py`` sweep (``stock-stable-ghc``
``normal``) produced complete ``junit.xml`` + ``summary.txt`` yet
``--ingest-into`` / ``ingest --from-runtests`` exited non-zero at the
very end with::

    ingest: unknown runtests test IDs (4):
    /private/tmp/ghc-src-914/testsuite/tests/driver/boot-target/boot1.run:boot1,
    .../boot2.run:boot2, .../boot3.run:boot3, records

Upstream records ``str(opts.testdir)`` as the SUMMARY directory, so
per-test ``<test>.run`` directories arrive as full paths, while JUnit
carries only ``name=testname(way)`` with no directory at all.  The
four IDs failed for two distinct reasons:

* ``boot1``/``boot2``/``boot3`` are helper-expanded
  (``test_boot('bootN')`` in ``driver/boot-target/all.T``); the stale
  catalog held the unexpanded helper parameter (``...:name``) instead.
  The fix relativizes nested ``testsuite/tests/...`` directories to
  suite form before the exact ``suite:name`` lookup.
* ``records`` is a same-suite conditional duplicate
  (``if fast(): ... compile`` else ``... compile_and_run`` in
  ``gadt/all.T``); directory-less JUnit evidence cannot split the
  phases, so it maps deterministically to the default-speed branch
  (``gadt:records#compile_and_run``), validated against the live
  catalog.

* regression: the exact ``boot1``/``boot2``/``boot3``/``records``
  inputs ingest to their canonical catalog IDs (summary verdicts
  override JUnit for the same test; the JUnit-only ``records`` PASS
  lands on the default-speed branch);
* positive (``+``): multi-subdir ``.T`` sources parsed through the
  real ``.T`` parser + ``update_catalog`` flow ingest end to end,
  including nested ``testsuite/tests/...`` ``.run`` directories,
  bare ``<test>.run``/plain suite directories, and backslash paths;
* negative (``-``): genuinely unknown fabricated IDs (JUnit-only,
  SUMMARY-only, cross-suite ambiguous, stale-map-target) still fail
  closed with actionable errors, and the runner refuses
  ``--ingest-into`` under ``--speed 2`` (fast mode runs the alternate
  conditional branch the deterministic map does not cover).
"""

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
runner = _load("run_upstream_runtests")

WAY = "normal"

# Exact full-path SUMMARY directories from the live darwin-4 sweep.
BOOT_SUMMARY_DIRS = {
    "boot1": "/private/tmp/ghc-src-914/testsuite/tests/driver/boot-target/boot1.run",
    "boot2": "/private/tmp/ghc-src-914/testsuite/tests/driver/boot-target/boot2.run",
    "boot3": "/private/tmp/ghc-src-914/testsuite/tests/driver/boot-target/boot3.run",
}


def _catalog_doc(extra=()):
    """Synthetic catalog mirroring the real healed shapes."""
    tests = [
        {"id": "driver/boot-target:boot1", "b": 16,
         "s": "driver/boot-target",
         "f": "testsuite/tests/driver/boot-target/all.T", "l": 2,
         "n": "boot1", "r": "makefile_test",
         "g": ["extra_files"], "col": 0},
        {"id": "driver/boot-target:boot2", "b": 16,
         "s": "driver/boot-target",
         "f": "testsuite/tests/driver/boot-target/all.T", "l": 2,
         "n": "boot2", "r": "makefile_test",
         "g": ["extra_files"], "col": 1},
        {"id": "driver/boot-target:boot3", "b": 16,
         "s": "driver/boot-target",
         "f": "testsuite/tests/driver/boot-target/all.T", "l": 2,
         "n": "boot3", "r": "makefile_test",
         "g": ["extra_files"], "col": 2},
        {"id": "gadt:records#compile", "b": 5, "s": "gadt",
         "f": "testsuite/tests/gadt/all.T", "l": 50,
         "n": "records", "r": "compile", "col": 3},
        {"id": "gadt:records#compile_and_run", "b": 5, "s": "gadt",
         "f": "testsuite/tests/gadt/all.T", "l": 52,
         "n": "records", "r": "compile_and_run", "col": 4},
        {"id": "gadt:tc", "b": 5, "s": "gadt",
         "f": "testsuite/tests/gadt/all.T", "l": 44,
         "n": "tc", "r": "compile_and_run", "col": 5},
        {"id": "suiteA:dup", "b": 1, "s": "suiteA",
         "f": "testsuite/tests/suiteA/all.T", "l": 1,
         "n": "dup", "r": "compile", "col": 6},
        {"id": "suiteB:dup", "b": 1, "s": "suiteB",
         "f": "testsuite/tests/suiteB/all.T", "l": 1,
         "n": "dup", "r": "compile", "col": 7},
    ]
    tests.extend(extra)
    return {"schema": 1, "bands": [{"order": 1, "id": "x"}],
            "tests": tests}


def _junit(names, failures=()):
    """JUnit with bare expected passes plus ``<failure>`` cases."""
    cases = []
    for name in names:
        if name in failures:
            cases.append(
                '    <testcase classname="%s" name="%s(%s)">\n'
                '      <failure type="unexpected failure" '
                'message="bad exit">out</failure>\n'
                "    </testcase>" % (WAY, name, WAY))
        else:
            cases.append(
                '    <testcase classname="%s" name="%s(%s)"/>'
                % (WAY, name, WAY))
    return ("<testsuites>\n"
            '  <testsuite id="0" package="ghc" tests="%d" '
            'failures="%d" errors="0">\n%s\n'
            "  </testsuite>\n</testsuites>\n"
            % (len(names), len(failures), "\n".join(cases)))


def _summary(entries):
    """SUMMARY text with verdict sections; entries are ``(section, dir,
    test, reason)`` with ``section`` one of ``unexpected failures`` /
    ``unexpected passes``."""
    blocks = {}
    for section, directory, test, reason in entries:
        blocks.setdefault(section, []).append(
            "   %s  %s [%s] (%s)" % (directory, test, reason, WAY))
    text = ("OVERALL SUMMARY for test run started at Tue Jan  1 00:00:00 2030\n"
            " 0:00:00 spent to go through\n"
            "       8 total tests, which gave rise to\n"
            "       8 test cases, of which 0 were skipped\n\n")
    for section, lines in blocks.items():
        text += "%s:\n%s\n" % (section.title(), "\n".join(lines))
    return text


def _ingest(root, catalog_tests_extra=(), junit_names=(),
            junit_failures=(), summary_entries=(), target="stock",
            commit="abc123def456"):
    catalog = root / "catalog.json"
    catalog.write_text(json.dumps(_catalog_doc(catalog_tests_extra)),
                       encoding="utf-8")
    junit = root / "junit.xml"
    junit.write_text(_junit(junit_names, junit_failures), encoding="utf-8")
    args = {"junit_path": str(junit), "target": target, "way": WAY,
            "commit": commit}
    summary = None
    if summary_entries:
        summary = root / "summary.txt"
        summary.write_text(_summary(summary_entries), encoding="utf-8")
        args["summary_path"] = str(summary)
    _, by_id = tpm.load_catalog(str(catalog))
    (run,) = tpm.ingest_runtests(by_id=by_id, **args)
    return run


class NestedPathRegressionTest(unittest.TestCase):
    """Regression: the exact darwin-4 ``boot1/2/3`` + ``records`` IDs."""

    def test_exact_sweep_ids_ingest_to_canonical_ids(self):
        # Defect reproducer: these four IDs exited ingest non-zero.
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                junit_names=("boot1", "boot2", "boot3", "records", "tc"),
                junit_failures=(),
                summary_entries=[
                    ("unexpected failures", BOOT_SUMMARY_DIRS["boot1"],
                     "boot1", "bad exit code"),
                    ("unexpected failures", BOOT_SUMMARY_DIRS["boot2"],
                     "boot2", "bad exit code"),
                    ("unexpected failures", BOOT_SUMMARY_DIRS["boot3"],
                     "boot3", "bad exit code"),
                ])
            outcomes = run["outcomes"]
            # SUMMARY is the final word: unexpected failures override
            # the JUnit expected-pass entries for the same tests.
            self.assertEqual(
                outcomes["driver/boot-target:boot1"], "FAIL")
            self.assertEqual(
                outcomes["driver/boot-target:boot2"], "FAIL")
            self.assertEqual(
                outcomes["driver/boot-target:boot3"], "FAIL")
            # JUnit-only conditional duplicate: the default-speed
            # (not-fast) compile_and_run branch ran and passed.
            self.assertEqual(
                outcomes["gadt:records#compile_and_run"], "PASS")
            self.assertNotIn("gadt:records#compile", outcomes)
            self.assertEqual(outcomes["gadt:tc"], "PASS")

    def test_summary_unexpected_pass_for_boot_resolves_too(self):
        # Same nested directory through the unexpected-pass section:
        # resolution must not depend on the verdict section.
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                junit_names=("boot1",),
                summary_entries=[
                    ("unexpected passes", BOOT_SUMMARY_DIRS["boot1"],
                     "boot1", "unexpected"),
                ])
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot1"],
                "UNEXPECTED_PASS")


class MultiSubdirPositiveTest(unittest.TestCase):
    """Positive (+): real ``.T`` parse -> catalog -> ingest, multi-subdir."""

    _BOOT_T = ("def test_boot(name):\n"
               "    return test(name,\n"
               "     [extra_files(['A.hs', 'A.hs-boot', 'B.hs'])],\n"
               "      makefile_test,\n"
               "      [])\n"
               "\n"
               "test_boot('boot1')\n"
               "test_boot('boot2')\n"
               "test_boot('boot3')\n")

    _GADT_T = ("test('tc', normal, compile_and_run, [''])\n"
               "if fast():\n"
               "    test('records', normal, compile, [''])\n"
               "else:\n"
               "    test('records', normal, compile_and_run, [''])\n")

    def _parsed_catalog(self, root):
        tree = root / "ghc-src" / "testsuite" / "tests"
        boot = tree / "driver" / "boot-target"
        boot.mkdir(parents=True)
        (boot / "all.T").write_text(self._BOOT_T, encoding="utf-8")
        gadt = tree / "gadt"
        gadt.mkdir(parents=True)
        (gadt / "all.T").write_text(self._GADT_T, encoding="utf-8")
        catalog = {"schema": 1, "bands": [{"order": 1, "id": "x"}],
                   "tests": []}
        for rel, suite, order in (
                ("testsuite/tests/driver/boot-target/all.T",
                 "driver/boot-target", 16),
                ("testsuite/tests/gadt/all.T", "gadt", 5)):
            catalog, added, _ = tpm.update_catalog(
                catalog, rel, suite, order, "band",
                source_root=str(root / "ghc-src"))
            self.assertTrue(added, rel)
        # The conditional duplicate needs the same phase-suffixed
        # shape the curated catalog uses (one row per runner phase).
        for t in catalog["tests"]:
            if t["id"] == "gadt:records":
                t["id"] = "gadt:records#%s" % t["r"]
        self.assertEqual(
            sorted(t["id"] for t in catalog["tests"]),
            ["driver/boot-target:boot1", "driver/boot-target:boot2",
             "driver/boot-target:boot3", "gadt:records#compile",
             "gadt:records#compile_and_run", "gadt:tc"])
        return catalog

    def test_helper_and_conditional_t_files_ingest_end_to_end(self):
        # General mechanism (not hardcoded IDs): helper-expanded
        # tests in one subdir plus a fast()-conditional duplicate in
        # another resolve through nested SUMMARY dirs + bare JUnit.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = self._parsed_catalog(root)
            (root / "catalog.json").write_text(json.dumps(catalog),
                                               encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(
                _junit(("boot1", "boot2", "boot3", "records", "tc")),
                encoding="utf-8")
            summary = root / "summary.txt"
            top = "/private/tmp/ghc-src-914/testsuite/tests"
            summary.write_text(_summary([
                ("unexpected failures",
                 "%s/driver/boot-target/boot1.run" % top,
                 "boot1", "bad exit code"),
                ("unexpected failures",
                 "%s/driver/boot-target/boot2.run" % top,
                 "boot2", "bad exit code"),
                ("unexpected failures",
                 "%s/driver/boot-target/boot3.run" % top,
                 "boot3", "bad exit code"),
            ]), encoding="utf-8")
            _, by_id = tpm.load_catalog(str(root / "catalog.json"))
            (run,) = tpm.ingest_runtests(
                str(junit), by_id, summary_path=str(summary),
                target="stock", way=WAY, commit="abc123")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot1"], "FAIL")
            self.assertEqual(
                run["outcomes"]["gadt:records#compile_and_run"], "PASS")

    def test_plain_and_bare_run_dirs_still_resolve(self):
        # Boundary: plain suite dirs exact-match; a bare
        # ``<test>.run`` dir without a tree marker falls back to the
        # unique by-name hit instead of failing.
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                junit_names=("boot1", "tc"),
                summary_entries=[
                    ("unexpected failures", "gadt", "tc", "boom"),
                    ("unexpected failures", "boot1.run",
                     "boot1", "bad exit"),
                ])
            self.assertEqual(run["outcomes"]["gadt:tc"], "FAIL")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot1"], "FAIL")

    def test_backslash_nested_dir_relativizes(self):
        # Windows-style separators in the recorded testdir still map
        # to the same canonical catalog ID (no second column).
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                junit_names=("boot2",),
                summary_entries=[
                    ("unexpected failures",
                     "C:\\ghc\\testsuite\\tests\\driver\\"
                     "boot-target\\boot2.run",
                     "boot2", "bad exit"),
                ])
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot2"], "FAIL")


class UnknownIdNegativeTest(unittest.TestCase):
    """Negative (-): fabricated/ambiguous IDs still fail closed."""

    def test_fabricated_junit_only_id_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog = Path(tmp) / "catalog.json"
            catalog.write_text(json.dumps(_catalog_doc()), encoding="utf-8")
            junit = Path(tmp) / "junit.xml"
            junit.write_text(_junit(("tc", "NoSuchTest_xyz")),
                             encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id, target="stock",
                                    way=WAY)
            self.assertIn("NoSuchTest_xyz", str(ctx.exception))
            self.assertIn("unknown runtests test IDs", str(ctx.exception))

    def test_fabricated_summary_id_refused_with_dir(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            run_kwargs = dict(
                junit_names=("tc", "bogus123"),
                summary_entries=[
                    ("unexpected failures", "fakedir", "bogus123",
                     "bad exit"),
                ])
            with self.assertRaises(ValueError) as ctx:
                _ingest(root, **run_kwargs)
            self.assertIn("fakedir:bogus123", str(ctx.exception))

    def test_cross_suite_ambiguous_name_refused(self):
        # ``dup`` exists in two suites: a directory-less verdict must
        # not silently pick one (no misattribution).
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError) as ctx:
                _ingest(Path(tmp), junit_names=("tc", "dup"))
            self.assertIn("dup", str(ctx.exception))

    def test_stale_known_map_target_refused(self):
        # The deterministic map is validated: if the pinned target
        # is not a live same-name candidate, resolution fails closed
        # instead of redirecting to a foreign test.
        self.assertIn("records", tpm._RUNTTESTS_KNOWN_AMBIGUOUS)
        by_id = {"gadt:records#compile": {"id": "gadt:records#compile",
                                          "n": "records"},
                 "gadt:records#other": {"id": "gadt:records#other",
                                        "n": "records"}}
        by_name = {"records": ["gadt:records#compile",
                               "gadt:records#other"]}
        self.assertIsNone(tpm._runtests_resolve(None, "records",
                                                by_id, by_name))
        self.assertIsNone(tpm._runtests_resolve("gadt", "records",
                                                by_id, by_name))

    def test_unmarked_absolute_run_dir_refused(self):
        # A full path that cannot be rooted at testsuite/tests/ is
        # not guessed at: a fabricated test under it fails closed
        # with the raw recorded ID (a unique real name would still
        # resolve via the JUnit-equivalent by-name fallback).
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError) as ctx:
                _ingest(
                    Path(tmp), junit_names=("tc", "bogus999"),
                    summary_entries=[
                        ("unexpected failures",
                         "/tmp/elsewhere/bogus999.run",
                         "bogus999", "bad exit"),
                    ])
            self.assertIn("/tmp/elsewhere/bogus999.run:bogus999",
                          str(ctx.exception))

    def test_speed_two_ingest_refused_by_runner(self):
        # Fast mode runs the alternate conditional branch, which the
        # deterministic default-speed map does not cover: refusing
        # beats silently misrecording.
        import io
        from contextlib import redirect_stderr, redirect_stdout
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = root / "ghc-src"
            (ghc_src / "testsuite" / "driver").mkdir(parents=True)
            (ghc_src / "testsuite" / "driver" / "runtests.py").write_text(
                "# driver\n", encoding="utf-8")
            (ghc_src / "testsuite" / "config").mkdir(parents=True)
            (ghc_src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            argv = ["--ghc-src", str(ghc_src), "--hc", "/tmp/fake-hc",
                    "--ghc-pkg", "/tmp/fake-ghc-pkg",
                    "--junit", str(root / "j.xml"),
                    "--summary-file", str(root / "s.txt"),
                    "--target", "stock", "--speed", "2",
                    "--ingest-into", str(root / "runs.json")]
            buf = io.StringIO()
            with redirect_stdout(buf), redirect_stderr(buf):
                with self.assertRaises(SystemExit) as ctx:
                    runner.main(argv)
            self.assertIn("--speed 2", str(ctx.exception))


def _nested_extra():
    """Ambiguous-name rows exercising the general nested-ID mapping."""
    return [
        {"id": "driver/boot-target:deep", "b": 16,
         "s": "driver/boot-target",
         "f": "testsuite/tests/driver/boot-target/all.T", "l": 3,
         "n": "deep", "r": "makefile_test", "col": 8},
        {"id": "rename/should_compile:deep", "b": 1,
         "s": "rename/should_compile",
         "f": "testsuite/tests/rename/should_compile/all.T", "l": 8,
         "n": "deep", "r": "compile", "col": 9},
        {"id": "suiteA/nest:wob", "b": 1, "s": "suiteA/nest",
         "f": "testsuite/tests/suiteA/nest/all.T", "l": 1,
         "n": "wob", "r": "compile", "col": 10},
        {"id": "suiteB/nest:wob", "b": 1, "s": "suiteB/nest",
         "f": "testsuite/tests/suiteB/nest/all.T", "l": 1,
         "n": "wob", "r": "compile", "col": 11},
    ]


class NestedBasenameLiveRegressionTest(unittest.TestCase):
    """Regression: the live ``darwin-4`` ghci-way bare-basename shape.

    Upstream JUnit carries only ``name=testname(way)`` with no suite
    directory, and passing verdicts never reach ``summary.txt`` at
    all, so nested tests such as ``boot1``/``boot2``/``boot3``
    (``driver/boot-target``) arrive as bare basenames with no
    directory evidence anywhere.  They must still land on their
    canonical nested IDs; a summary failure for the same test keeps
    overriding the JUnit pass.
    """

    def test_ghci_bare_basenames_without_summary_ingest(self):
        # Exact live shape: ghci JUnit, no summary entries (all passed).
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                junit_names=("boot1", "boot2", "boot3"),
                summary_entries=[],
                target="stock", commit="abc123def456")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot1"], "PASS")
            # ``_ingest`` only writes a summary when entries exist;
            # rewrite the JUnit ways to ghci to match the live XML.
            junit = Path(tmp) / "junit.xml"
            junit.write_text(
                junit.read_text(encoding="utf-8").replace(
                    "(normal)", "(ghci)").replace(
                    'classname="normal"', 'classname="ghci"'),
                encoding="utf-8")
            catalog = Path(tmp) / "catalog.json"
            _, by_id = tpm.load_catalog(str(catalog))
            (rerun,) = tpm.ingest_runtests(
                str(junit), by_id, target="stock", way="ghci",
                commit="abc123def456")
            self.assertEqual(
                rerun["outcomes"]["driver/boot-target:boot1"], "PASS")
            self.assertEqual(
                rerun["outcomes"]["driver/boot-target:boot2"], "PASS")
            self.assertEqual(
                rerun["outcomes"]["driver/boot-target:boot3"], "PASS")
            self.assertEqual(rerun["way"], "ghci")

    def test_summary_failure_overrides_junit_pass_for_nested(self):
        # Same bare JUnit passes, but the summary records unexpected
        # failures under full ``<test>.run`` directories: the summary
        # stays the final word for the same tests.
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                junit_names=("boot1", "boot2"),
                junit_failures=(),
                summary_entries=[
                    ("unexpected failures", BOOT_SUMMARY_DIRS["boot1"],
                     "boot1", "bad exit code"),
                ])
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot1"], "FAIL")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot2"], "PASS")


class NestedSuffixPositiveTest(unittest.TestCase):
    """Positive (+): omitted/extra directory prefixes resolve generally."""

    def test_omitted_prefix_resolves_unique_suffix(self):
        # The record omits the ``driver/`` prefix; exactly one
        # same-name candidate lives under that trailing directory.
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                catalog_tests_extra=_nested_extra(),
                junit_names=("deep",),
                summary_entries=[
                    ("unexpected failures", "boot-target",
                     "deep", "bad exit code"),
                ])
            self.assertEqual(
                run["outcomes"]["driver/boot-target:deep"], "FAIL")
            self.assertNotIn("rename/should_compile:deep",
                             run["outcomes"])

    def test_extra_prefix_without_marker_resolves(self):
        # An unrooted absolute path without the ``testsuite/tests/``
        # marker still carries the catalog suite as a trailing path.
        with tempfile.TemporaryDirectory() as tmp:
            run = _ingest(
                Path(tmp),
                catalog_tests_extra=_nested_extra(),
                junit_names=("deep",),
                summary_entries=[
                    ("unexpected failures",
                     "/Treeroot/driver/boot-target",
                     "deep", "bad exit code"),
                ])
            self.assertEqual(
                run["outcomes"]["driver/boot-target:deep"], "FAIL")

    def test_summary_hint_pins_junit_bare_ambiguous_name(self):
        # ``dup`` exists in two suites; the summary's full directory
        # pins suiteA for this run, so the directory-less JUnit entry
        # (another way) follows the same-run attribution.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_catalog_doc()), encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(
                _junit(("dup",)).replace("(normal)", "(ghci)").replace(
                    'classname="normal"', 'classname="ghci"'),
                encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(_summary([
                ("unexpected failures", "suiteA", "dup", "boom"),
            ]), encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog))
            (run,) = tpm.ingest_runtests(
                str(junit), by_id, summary_path=str(summary),
                target="stock", way="ghci", commit="abc123def456")
            self.assertEqual(run["outcomes"]["suiteA:dup"], "PASS")
            self.assertNotIn("suiteB:dup", run["outcomes"])

    def test_normalize_runtests_test_id_direct(self):
        # The shared mapping entry point: exact, unique by-name,
        # unique suffix, hint, and fail-closed paths.
        catalog = _catalog_doc(_nested_extra())
        by_id = {t["id"]: t for t in catalog["tests"]}
        self.assertEqual(
            tpm.normalize_runtests_test_id(
                "driver/boot-target", "boot1", by_id),
            "driver/boot-target:boot1")
        self.assertEqual(
            tpm.normalize_runtests_test_id(None, "boot1", by_id),
            "driver/boot-target:boot1")
        self.assertEqual(
            tpm.normalize_runtests_test_id("boot-target", "deep", by_id),
            "driver/boot-target:deep")
        self.assertEqual(
            tpm.normalize_runtests_test_id(
                None, "dup", by_id, hint_by_test={"dup": "suiteB:dup"}),
            "suiteB:dup")
        self.assertIsNone(
            tpm.normalize_runtests_test_id(None, "dup", by_id))
        self.assertIsNone(
            tpm.normalize_runtests_test_id(
                None, "dup", by_id,
                hint_by_test={"dup": "suiteC:nope"}))


class NestedSuffixNegativeTest(unittest.TestCase):
    """Negative (-): shared trailing dirs and conflicts still fail closed."""

    def test_shared_trailing_dir_refused(self):
        # ``nest`` trails both ``suiteA/nest`` and ``suiteB/nest``:
        # an omitted-prefix record cannot pick one.
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError) as ctx:
                _ingest(
                    Path(tmp),
                    catalog_tests_extra=_nested_extra(),
                    junit_names=("wob",),
                    summary_entries=[
                        ("unexpected failures", "nest",
                         "wob", "bad exit code"),
                    ])
            self.assertIn("nest:wob", str(ctx.exception))
            self.assertIn("unknown runtests test IDs", str(ctx.exception))

    def test_bare_ambiguous_without_hint_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError) as ctx:
                _ingest(
                    Path(tmp),
                    catalog_tests_extra=_nested_extra(),
                    junit_names=("deep",))
            self.assertIn("deep", str(ctx.exception))

    def test_conflicting_summary_hints_refused(self):
        # The summary pins ``dup`` in both suites: no unanimous
        # attribution, so the bare JUnit entry fails closed.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_catalog_doc()), encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(
                _junit(("dup",)).replace("(normal)", "(ghci)").replace(
                    'classname="normal"', 'classname="ghci"'),
                encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(_summary([
                ("unexpected failures", "suiteA", "dup", "boom"),
                ("unexpected failures", "suiteB", "dup", "boom"),
            ]), encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(
                    str(junit), by_id, summary_path=str(summary),
                    target="stock", way="ghci", commit="abc123def456")
            self.assertIn("dup", str(ctx.exception))

    def test_fabricated_nested_id_refused_with_dir(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError) as ctx:
                _ingest(
                    Path(tmp),
                    catalog_tests_extra=_nested_extra(),
                    junit_names=("bogus999",),
                    summary_entries=[
                        ("unexpected failures", "driver/boot-target",
                         "bogus999", "bad exit"),
                    ])
            self.assertIn("driver/boot-target:bogus999",
                          str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
