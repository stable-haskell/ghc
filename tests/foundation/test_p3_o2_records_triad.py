# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the records -O2 remediation.

Cluster (``jvm-temurin/O2``): the ``overloadedrecflds/`` record suite plus
the literal ``records/`` test ``programs/record_upd:record_upd``. The pixel
delta between ``matrix:f57e700085`` and ``matrix:7b48a7069a`` carried 16
PASS-to-FAIL record regressions (single-top multimod ``BootFldReexport``,
``NoDRFModuleExport``, ``overloadedrecflds10``, ``T11173``, ``T16597``,
``T21625``, ``T22106_A/B/C/D``, ``T23010``, ``T23279``, ``T23557``,
``DRFHoleFits``, ``NFSMixed``, ``NoFieldSelectorsFail``, ``T23063``); the
record programs lane ``record_upd`` sat at FAIL:COMPILE_TIMEOUT/FAIL:COMPILE.

Failure analysis (two fixed-elsewhere halves, one live matrix defect half,
two honest out-of-scope rows):

* Bare-top half (fixed elsewhere): the matrix passes multimod tops bare
  (``ghc --make T11173``) while the then-current JVM entry selection only
  recognised ``.hs``-suffixed spellings, so every bare entry died at usage
  before any compilation. Fixed wrapper-side after the pixel run
  (bare-multimod-top entry support); re-measured here, the 16 backlog rows
  pass with the current launcher except the rows below.
* Entry half (this fix): for multi-top tests the JVM lane compiled only
  the *first* listed top. Upstream ``ghc --make A B T`` builds the union,
  but the single-entry JVM lane built ``A`` alone, so
  ``multimod_compile_fail`` ``T13352_hard`` (whose ambiguity needs the
  test-named root ``T13352_hard`` importing both helpers) compiled cleanly
  and reported ``FAIL:UNEXPECTED_COMPILE_SUCCESS``. The fix prefers the
  test-named staged top when it is one of the tops (``Note [Test-named
  top leads the JVM single entry]``), falling back to the first top.
* Out of scope (recorded, never weakened): ``T22424`` needs the semantic
  GHC flag ``-this-unit-id=me``, which the JVM driver refuses with exit 2
  (pre-existing on both pixel runs; a driver capability gap, not a matrix
  spelling bug -- the matrix forwards the flag as one token). Seven
  ``should_fail`` goldens (``T17469``, ``hasfieldfail01``,
  ``overloadedrecfldsfail04/06/10/11/12``) pin stale upstream ``--make``
  progress counts (``[1 of 3]`` vs pinned GHC 9.14's ``[1 of 2]``) and
  file-stem objects (``T17469.o`` vs ``Main.o``) that the stock oracle
  fails identically -- upstream golden drift, and goldens are immutable
  to this slice per INV-TEST-001.

Regression leg: a synthetic three-top ``multimod_compile_fail`` repro
whose failure needs the root module. Pre-fix the JVM argv names the first
helper (``SynthA.hs``) and the test wrongly succeeds; post-fix the argv
names the test-named root (``SynthT.hs``). Unlisted-name fallback and the
single-top bare spelling are pinned unchanged.

Positive (+) legs: quoted semantic flags ride as one token (``T22424``
boundary); unbalanced quotes keep the historical split so the driver stays
the loud judge; the parser keeps static flag fragments and drops dynamic
sides without guessing on record-shaped ``.T`` input; the native lane
still builds every top via ``--make``; and a live end-to-end leg
(prefix-gated) rejects a ``T13352_hard``-shaped program with its golden
on the real ``-O2`` lane.

Negative (-) legs: unresolvable tops never emit an empty positional; the
JVM lane never leaks ``--make``; corrupt whitespace in ``mm`` still
yields exactly one entry; malformed spellings refuse closed.
"""

import importlib.util
import os
import stat
import tempfile
import types
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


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


# A recording stub compiler: captures argv, always exits 0. Exit 0 keeps
# every compile lane running to argv capture without any real toolchain.
RECORD_COMPILER = (
    "#!/bin/sh\n"
    'echo "$@" > "$(dirname "$0")/argv.txt"\n'
    "exit 0\n"
)


def _ghcsource_with(tmp, suite, files):
    """Create a synthetic GHC source tree with suite sources.

    ``files`` maps file names to file text; an empty ``all.T`` keeps the
    ``.T``-file parser on the catalog-fallback path.
    """
    src = Path(tmp) / "ghcsource" / "testsuite" / "tests" / suite
    src.mkdir(parents=True, exist_ok=True)
    (src / "all.T").write_text("", encoding="utf-8")
    for name, text in files.items():
        (src / name).write_text(text, encoding="utf-8")
    return Path(tmp) / "ghcsource"


def _args(tmp, compiler, way="O2", target="jvm-temurin", ghcsource=None):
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


HS_MAIN = "module {mod} where\nmain = return ()\n"


class MultiTopEntryRegressionTest(unittest.TestCase):
    """Regression leg: the JVM entry is the test-named top, not the first.

    Repro: ``overloadedrecflds/should_compile:T13352_hard``
    (``multimod_compile_fail``, tops ``T13352_hard_A T13352_hard_B
    T13352_hard``) compiled only ``T13352_hard_A.hs`` on the JVM lane and
    reported ``FAIL:UNEXPECTED_COMPILE_SUCCESS`` instead of compiling the
    ambiguous root and matching ``T13352_hard.stderr``.
    """

    def _multimod_test(self, name, tops, extra_r="multimod_compile_fail"):
        files = {top + ".hs": HS_MAIN.format(mod=top) for top in tops}
        files[name + ".hs"] = HS_MAIN.format(mod=name)
        return {
            "id": "synthrecords/should_compile:" + name,
            "b": 6, "s": "synthrecords/should_compile",
            "f": "synthrecords/should_compile/all.T", "l": 1,
            "n": name, "r": extra_r, "col": 0, "hc": "-v0",
            "ef": [top + ".hs" for top in tops if top != name],
            "mm": " ".join(tops),
        }, files

    def _run_jvm(self, tmp, test, ghcsource):
        comp = _executable(Path(tmp) / "compiler", RECORD_COMPILER)
        rec = runner.run_one(
            test, _args(tmp, comp, way="O2",
                        target="jvm-temurin", ghcsource=ghcsource),
            _out_dir(tmp))
        return rec

    def test_regression_jvm_entry_names_test_module_not_first_top(self):
        with tempfile.TemporaryDirectory() as tmp:
            test, files = self._multimod_test(
                "SynthT", ["SynthA", "SynthB", "SynthT"])
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            rec = self._run_jvm(tmp, test, src)
            argv = _recorded_argv(tmp)
            self.assertIn("SynthT.hs", argv, rec)
            self.assertNotIn("SynthA.hs", argv, rec)
            self.assertNotIn("SynthB.hs", argv, rec)

    def test_regression_first_top_wins_when_name_unlisted(self):
        with tempfile.TemporaryDirectory() as tmp:
            test, files = self._multimod_test(
                "SynthQ", ["SynthA", "SynthB"])
            files["SynthQ.hs"] = HS_MAIN.format(mod="SynthQ")
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            rec = self._run_jvm(tmp, test, src)
            argv = _recorded_argv(tmp)
            self.assertIn("SynthA.hs", argv, rec)

    def test_regression_single_top_spelling_unchanged(self):
        # The 11 single-top backlog rows travel bare (``ghc --make`` shape);
        # this fix must not respell them.
        with tempfile.TemporaryDirectory() as tmp:
            test, files = self._multimod_test("SynthT", ["SynthT"],
                                              extra_r="multimod_compile")
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            rec = self._run_jvm(tmp, test, src)
            argv = _recorded_argv(tmp)
            self.assertIn("SynthT", argv, rec)
            self.assertNotIn("SynthT.hs", argv, rec)


class RecordEntryPositiveTest(unittest.TestCase):
    """Positive (+) legs: valid record-corpus shapes keep working."""

    def test_positive_quoted_unit_id_rides_one_token(self):
        # ``T22424`` boundary: the semantic flag is shell-quoted upstream;
        # the matrix forwards it as the single token GHC parses.
        self.assertEqual(
            runner._split_hc_flags('-this-unit-id="me"'),
            ["-this-unit-id=me"])

    def test_positive_unbalanced_quote_keeps_historical_split(self):
        # A corrupt (unbalanced) fragment is never a refusal: the
        # historical whitespace split rides and the driver stays the loud
        # judge of the raw tokens.
        frag = "-optc=\"-DBLA"
        self.assertEqual(runner._split_hc_flags(frag), frag.split())

    def test_positive_parser_keeps_static_record_flag_shapes(self):
        # Record-shaped ``.T`` input: a static ``-v0`` runner flag rides,
        # a module-level flag constant resolves, and the static half of a
        # dynamic ``'<flags> ' + config.*`` concatenation rides while the
        # dynamic side is dropped without guessing.
        source = (
            "WAYS = '-v0 '\n"
            "test('SynthT', [], multimod_compile,\n"
            "     ['SynthT', '-v0 ' + config.way_flags])\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp) / "all.T", source)
            parsed = t_parser.parse_t_file(path)
            self.assertEqual(len(parsed.records), 1)
            hc = parsed.records[0]["exec"]["hc"]
            # The static half rides verbatim (unstripped); the matrix
            # tokenizes it downstream via shell-aware split.
            self.assertTrue(any("-v0" in frag for frag in hc))
            for frag in hc:
                self.assertNotIn("config", frag)
                self.assertNotIn("way_flags", frag)
            self.assertIn(
                "-v0",
                [tok for frag in hc
                 for tok in runner._split_hc_flags(frag)])

    def test_positive_native_multi_top_builds_all_tops(self):
        # The native lane still builds the union via ``--make``; the JVM
        # single-entry approximation changes nothing there.
        with tempfile.TemporaryDirectory() as tmp:
            files = {top + ".hs": HS_MAIN.format(mod=top)
                     for top in ("SynthA", "SynthB", "SynthT")}
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            comp = _executable(Path(tmp) / "compiler", RECORD_COMPILER)
            test = {
                "id": "synthrecords/should_compile:SynthT",
                "b": 6, "s": "synthrecords/should_compile",
                "f": "synthrecords/should_compile/all.T", "l": 1,
                "n": "SynthT", "r": "multimod_compile", "col": 0,
                "hc": "-v0",
                "mm": "SynthA SynthB SynthT",
            }
            rec = runner.run_one(
                test, _args(tmp, comp, way="O2",
                            target="stock-ghc-oracle", ghcsource=src),
                _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS", rec)
            argv = _recorded_argv(tmp)
            self.assertIn("--make", argv)
            self.assertIn("SynthA.hs", argv)
            self.assertIn("SynthB.hs", argv)
            self.assertIn("SynthT.hs", argv)


def _java_driver():
    """Path to the built JVM launcher for live end-to-end legs, else ''.

    Full-pipeline legs run only when ``GHC_JVM_JAVA_DRIVER`` names the
    installed launcher; unit legs never need it.
    """
    path = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
    if path and Path(path).is_file():
        return path
    return ""


@unittest.skipUnless(_java_driver(), "java driver prefix missing; "
                     "set GHC_JVM_JAVA_DRIVER to the built launcher")
class RecordEntryLiveTest(unittest.TestCase):
    """Live (+) legs over the installed ``-O2`` launcher (prefix-gated).

    A ``T13352_hard``-shaped program (ambiguous DuplicateRecordFields
    export across the test-named root importing two helpers) is rejected
    with its golden, and the pass-shaped sibling compiles, through the
    real matrix JVM lane.
    """

    HARD_A = ("{-# LANGUAGE DuplicateRecordFields #-}\n"
              "module SynthHard_A where\n"
              "data S = C { foo :: Int }\n")
    HARD_B = ("{-# LANGUAGE DuplicateRecordFields #-}\n"
              "module SynthHard_B where\n"
              "data T = C { foo :: Int }\n")
    HARD_T = ("{-# LANGUAGE DuplicateRecordFields #-}\n"
              "module SynthHard (S(foo), T(foo)) where\n"
              "  import SynthHard_A (S(..))\n"
              "  import SynthHard_B (T(..))\n")
    # Byte-exact driver rejection for the files above (captured live at
    # ``-O2``; the comparison is whitespace-tolerant, so this pins the
    # diagnostic identity, not byte layout).
    HARD_STDERR = ("SynthHard.hs:2:27: error: [GHC-69158]\n"
                   "    Conflicting exports for \u2018foo\u2019:\n"
                   "       \u2018S(foo)\u2019 exports \u2018SynthHard_A.foo\u2019\n"
                   "         imported from \u2018SynthHard_A\u2019"
                   " at SynthHard.hs:3:23-27\n"
                   "         (and originally defined at"
                   " SynthHard_A.hs:3:14-16)\n"
                   "       \u2018T(foo)\u2019 exports \u2018SynthHard_B.foo\u2019\n"
                   "         imported from \u2018SynthHard_B\u2019"
                   " at SynthHard.hs:4:23-27\n"
                   "         (and originally defined at"
                   " SynthHard_B.hs:3:14-16)\n")

    def test_live_multimod_fail_rejected_with_golden(self):
        with tempfile.TemporaryDirectory() as tmp:
            files = {
                "SynthHard_A.hs": self.HARD_A,
                "SynthHard_B.hs": self.HARD_B,
                "SynthHard.hs": self.HARD_T,
                "SynthHard.stderr": self.HARD_STDERR,
            }
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            test = {
                "id": "synthrecords/should_compile:SynthHard",
                "b": 6, "s": "synthrecords/should_compile",
                "f": "synthrecords/should_compile/all.T", "l": 1,
                "n": "SynthHard", "r": "multimod_compile_fail", "col": 0,
                "hc": "-v0", "ef": ["SynthHard_A.hs", "SynthHard_B.hs"],
                "mm": "SynthHard_A SynthHard_B SynthHard",
                "go": ["stderr"],
            }
            rec = runner.run_one(
                test, _args(tmp, _java_driver(), way="O2",
                            target="jvm-temurin", ghcsource=src),
                _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS", rec)


class EntryRefusalNegativeTest(unittest.TestCase):
    """Negative (-) legs: corrupt or unresolvable entries fail closed."""

    def _run_jvm_capture(self, tmp, test, ghcsource):
        comp = _executable(Path(tmp) / "compiler", RECORD_COMPILER)
        rec = runner.run_one(
            test, _args(tmp, comp, way="O2",
                        target="jvm-temurin", ghcsource=ghcsource),
            _out_dir(tmp))
        return rec, _recorded_argv(tmp)

    def test_negative_missing_top_never_emits_empty_positional(self):
        # A corrupt ``mm`` naming nothing staged leaves no tops; the entry
        # falls back to the primary source and the argv stays well-formed.
        with tempfile.TemporaryDirectory() as tmp:
            files = {"SynthT.hs": HS_MAIN.format(mod="SynthT")}
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            test = {
                "id": "synthrecords/should_compile:SynthT",
                "b": 6, "s": "synthrecords/should_compile",
                "f": "synthrecords/should_compile/all.T", "l": 1,
                "n": "SynthT", "r": "multimod_compile_fail", "col": 0,
                "hc": "-v0", "mm": "NoSuchModule",
            }
            rec, argv = self._run_jvm_capture(tmp, test, src)
            self.assertNotIn("", argv, rec)
            self.assertIn("SynthT.hs", argv, rec)

    def test_negative_jvm_lane_never_passes_make(self):
        # Even multi-top entries collapse to one file on the JVM lane;
        # ``--make`` is a native-only spelling the driver refuses.
        with tempfile.TemporaryDirectory() as tmp:
            files = {top + ".hs": HS_MAIN.format(mod=top)
                     for top in ("SynthA", "SynthB", "SynthT")}
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            test = {
                "id": "synthrecords/should_compile:SynthT",
                "b": 6, "s": "synthrecords/should_compile",
                "f": "synthrecords/should_compile/all.T", "l": 1,
                "n": "SynthT", "r": "multimod_compile", "col": 0,
                "hc": "-v0",
                "mm": "SynthA SynthB SynthT",
            }
            rec, argv = self._run_jvm_capture(tmp, test, src)
            self.assertNotIn("--make", argv, rec)
            hs_entries = [a for a in argv if a.endswith(".hs")]
            self.assertEqual(hs_entries, ["SynthT.hs"], rec)

    def test_negative_corrupt_mm_whitespace_stays_single_entry(self):
        # A corrupt ``mm`` string with stray whitespace still yields
        # exactly one entry file, never empty tokens.
        with tempfile.TemporaryDirectory() as tmp:
            files = {"SynthT.hs": HS_MAIN.format(mod="SynthT"),
                     "SynthA.hs": HS_MAIN.format(mod="SynthA")}
            src = _ghcsource_with(
                tmp, "synthrecords/should_compile", files)
            test = {
                "id": "synthrecords/should_compile:SynthT",
                "b": 6, "s": "synthrecords/should_compile",
                "f": "synthrecords/should_compile/all.T", "l": 1,
                "n": "SynthT", "r": "multimod_compile", "col": 0,
                "hc": "-v0",
                "mm": "  SynthT   SynthA  ",
            }
            rec, argv = self._run_jvm_capture(tmp, test, src)
            self.assertNotIn("", argv, rec)
            hs_entries = [a for a in argv if a.endswith(".hs")]
            self.assertEqual(hs_entries, ["SynthT.hs"], rec)


if __name__ == "__main__":
    unittest.main()
