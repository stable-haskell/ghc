# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for honest way labeling
(``normal (-O0)`` / ``opt (-O1)`` / ``O2 (-O2)``) and full GHC
``-O``/``-Onot``/``-O2``/``-O3+`` support.

Defects:

1. ``scripts/testsuite_pixel_matrix.py`` rendered raw ``optasm`` for
   ``jvm-temurin`` facets, implying emitted native assembly on a
   managed backend.
2. ``scripts/run_full_testsuite_matrix.py`` clamped ``"O2"`` to
   ``["-O1"]`` even though the driver already implements genuine
   ``-O2`` (``FRONTEND_O2_UNFOLDING_FLAGS``).
3. ``SourceDriver.java`` (and the ``ghc_jvm.py`` /
   ``jvm_unknown_java25_ghc.py`` wrappers) rejected bare ``-O``,
   ``-Onot``, and ``-O3+`` with ``unknown option`` instead of
   applying GHC ``DynFlags`` semantics.

Regression leg: the ``O2`` clamp stays fixed; ``SourceDriver`` still
wires ``-O``/``-Onot``/``-O2``/``-O3+`` normalization and the
malformed-``-O`` refusal; the pixel viewer still renders ``opt (-O1)``
(not bare ``optasm``) for managed targets while keeping ``optasm`` as
the gate key.

Positive (+) leg: ``-O2`` normalizes to ``-O2`` (enabling the
``FRONTEND_O2_UNFOLDING_FLAGS`` lane), ``-O3`` clamps cleanly to
``-O2``, every documented way renders its honest label, and
``--way O1``/``--way opt`` alias to ``optasm``.

Negative (-) leg: malformed ``-Oxyz`` / ``-O-1`` fail closed with
exit 2 (never a silent default, never a crash).
"""

import contextlib
import importlib.util
import io
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
SOURCE_DRIVER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "SourceDriver.java")


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ghc_jvm = _load("ghc_jvm")
tpm = _load("testsuite_pixel_matrix")
matrix = _load("run_full_testsuite_matrix")


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


class MatrixWayTableRegressionTest(unittest.TestCase):
    """The ``O2 -> ["-O1"]`` clamp stays dead."""

    def test_o2_maps_to_o2_not_o1(self):
        # Regression: the exact stale clamp (128: "O2": ["-O1"]).
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["O2"], ["-O2"])

    def test_o1_opt_aliases_map_to_o1(self):
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["O1"], ["-O1"])
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["opt"], ["-O1"])

    def test_threaded2_o2_supported(self):
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["threaded2_O2"],
                         ["-O2"])
        self.assertEqual(matrix.WAY_HC_FLAGS["threaded2_O2"],
                         ["-threaded", "-O2"])
        self.assertEqual(matrix.WAY_RTS_FLAGS["threaded2_O2"],
                         ["+RTS", "-N2", "-RTS"])

    def test_untouched_ways_unchanged(self):
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["normal"], ["-O0"])
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["optasm"], ["-O1"])
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["threaded1"],
                         ["-O0"])
        self.assertEqual(matrix.JVM_WRAPPER_OPT_FLAGS["threaded2"],
                         ["-O1"])


class MatrixWayAliasTest(unittest.TestCase):
    """Positive (+): ``--way O1`` / ``--way opt`` alias to ``optasm``."""

    def test_canonical_way_aliases(self):
        self.assertEqual(matrix.canonical_way("O1"), "optasm")
        self.assertEqual(matrix.canonical_way("opt"), "optasm")
        self.assertEqual(matrix.canonical_way("O0"), "normal")

    def test_canonical_way_passthrough(self):
        for way in ("normal", "optasm", "O2", "threaded1", "threaded2",
                    "threaded2_O2", "ghci", "ghci-opt"):
            self.assertEqual(matrix.canonical_way(way), way)


class PythonOptNormalizationTriadTest(unittest.TestCase):
    """``ghc_jvm`` GHC ``-O`` semantics: regression / + / - legs."""

    def test_regression_o2_no_longer_clamped(self):
        # Regression: -O2 must survive as -O2 (the matrix used to pass
        # -O1 for the O2 way; the driver honors real -O2).
        self.assertEqual(ghc_jvm.normalize_opt_level("-O2"), "-O2")
        cleaned, opt, err = ghc_jvm.extract_opt_level(
            ["-O2", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(opt, "-O2")
        self.assertEqual(cleaned, ["Foo.hs"])

    def test_positive_bare_o_and_onot(self):
        # Positive (+): valid GHC spellings normalize per DynFlags.
        self.assertEqual(ghc_jvm.normalize_opt_level("-O"), "-O1")
        self.assertEqual(ghc_jvm.normalize_opt_level("-O1"), "-O1")
        self.assertEqual(ghc_jvm.normalize_opt_level("-Onot"), "-O0")
        self.assertEqual(ghc_jvm.normalize_opt_level("-O0"), "-O0")

    def test_positive_o3_plus_clamps_to_o2(self):
        # Positive (+): GHC has no level above -O2; -O3+ clamps.
        for flag in ("-O3", "-O4", "-O9", "-O10", "-O99"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    ghc_jvm.normalize_opt_level(flag), "-O2")

    def test_positive_last_wins(self):
        cleaned, opt, err = ghc_jvm.extract_opt_level(
            ["-O0", "Foo.hs", "-O2"])
        self.assertIsNone(err)
        self.assertEqual(opt, "-O2")
        self.assertEqual(cleaned, ["Foo.hs"])

    def test_negative_malformed_o_fails_closed(self):
        # Negative (-): corrupt -O shapes never silently default.
        for flag in ("-Ofoo", "-O-1", "-Ox", "-O1x", "-O 1"):
            with self.subTest(flag=flag):
                self.assertIsNone(
                    ghc_jvm.normalize_opt_level(flag))
                _cleaned, _opt, err = ghc_jvm.extract_opt_level(
                    [flag, "Foo.hs"])
                self.assertIsNotNone(err)
                self.assertIn("unrecognized arguments", err)

    def test_negative_malformed_o_exits_2_through_driver(self):
        # Negative (-): end to end through executable_command parsing.
        with tempfile.TemporaryDirectory() as tmp:
            src = _write(Path(tmp) / "Foo.hs",
                         "module Foo where\nx = 1\n")
            for flag in ("-Ofoo", "-O-1"):
                with self.subTest(flag=flag):
                    with mock.patch.dict(
                            os.environ,
                            {"GHC_JVM_HOME": "/nonexistent-home"}):
                        out, err = io.StringIO(), io.StringIO()
                        with contextlib.redirect_stdout(out), \
                                contextlib.redirect_stderr(err):
                            try:
                                rc = ghc_jvm.executable_command(
                                    [flag, str(src)])
                            except SystemExit as e:
                                rc = e.code
                    self.assertEqual(rc, 2)
                    self.assertIn("unrecognized arguments", err.getvalue())


class PythonOptDriverParsingTest(unittest.TestCase):
    """``-O`` spellings reach discovery (not argparse death)."""

    def _call(self, tmp, argv):
        with mock.patch.dict(os.environ,
                              {"GHC_JVM_HOME": "/nonexistent-home"}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(argv)
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def test_valid_o_spellings_reach_discovery(self):
        # Positive (+): every documented spelling parses; without an
        # install tree the call then fails closed at discovery.
        with tempfile.TemporaryDirectory() as tmp:
            src = _write(Path(tmp) / "Foo.hs",
                         "module Foo where\nx = 1\n")
            for flag in ("-O", "-Onot", "-O0", "-O1", "-O2", "-O3"):
                with self.subTest(flag=flag):
                    rc, _out, err = self._call(
                        tmp, [flag, str(src)])
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertIn("is missing", err)


class SourceDriverOptWiringTest(unittest.TestCase):
    """``SourceDriver.java`` GHC ``-O`` wiring (source-idiom leg).

    The always-runs leg pins the normalization idiom: deleting it
    reopens the ``unknown option: -O`` / ``unknown option: -Onot`` /
    ``unknown option: -O3`` red campaigns. Live-verified 2026-11-26
    on nix-pinned Temurin 25.0.4.1 (all 508 ``jvm/*/src`` files
    compiled clean; probe in the same package through ``run()``):
    ``-O``/``-O1`` -> ``-O1``, ``-Onot``/``-O0``/``-O00`` -> ``-O0``,
    ``-O2``/``-O3``/``-O4``/``-O10``/``-O0003`` -> ``-O2`` with
    co-tuning on at ``-O1``/``-O2`` only, ``-Ofoo``/``-O-1``/
    ``-Ox``/``-O1x`` -> ``unknown option`` with exit 2, and
    ``run(-O3, missing-file)`` fails on the missing file (exit 2),
    never on the flag.
    """

    @classmethod
    def setUpClass(cls):
        cls.text = SOURCE_DRIVER.read_text(encoding="utf-8")

    def test_regression_normalize_opt_level_wired(self):
        # Regression: the normalizer stays wired with DynFlags cases.
        for needle in ("normalizeOptLevel", '"-Onot"', '"-O"',
                       "checkMalformedOpt"):
            self.assertIn(needle, self.text)

    def test_regression_o_cases_accept_bare_forms(self):
        # Regression: the arg switch accepts -O and -Onot (exact
        # labels), while -O<n> normalizes in the default branch.
        self.assertIn('case "-O":', self.text)
        self.assertIn('case "-Onot":', self.text)

    def test_positive_o2_unfolding_lane_present(self):
        # Positive (+): -O2 still enables the genuine unfolding /
        # specialization lane (the reason the ["-O1"] clamp was
        # wrong to keep).
        self.assertIn("FRONTEND_O2_UNFOLDING_FLAGS", self.text)
        self.assertIn("-fexpose-all-unfoldings", self.text)
        self.assertIn("-fspecialise-aggressively", self.text)

    def test_negative_malformed_o_refused_with_exit_2(self):
        # Negative (-): malformed -O shapes fail closed via usageError
        # (exit 2), never a silent default.
        self.assertIn('return usageError("unknown option: " + arg)',
                      self.text)
        self.assertIn('if (arg.startsWith("-O"))', self.text)


class WayLabelTriadTest(unittest.TestCase):
    """Honest viewer labels: regression / + / - legs."""

    def test_regression_no_bare_optasm_on_managed_targets(self):
        # Regression: the exact reported defect -- rendering raw
        # "jvm-temurin / optasm" implied emitted native assembly.
        for target in ("jvm-temurin", "jvm-temurin25", "jvm",
                       "clr-net10", "wasm", "llvm-bc"):
            with self.subTest(target=target):
                label = tpm.way_display_label("optasm", target)
                self.assertNotEqual(label, "optasm")
                self.assertEqual(label, "opt (-O1)")
                self.assertIn("opt (-O1)", tpm.facet_display_label(
                    target, "optasm"))

    def test_regression_viewer_js_labels_managed_optasm(self):
        # Regression: the shipped JS carries the same honesty rule so
        # the Facet selector never shows bare optasm for managed
        # targets; gate keys (r.way) stay untouched.
        self.assertIn("MANAGED_RE", tpm.VIEWER_JS)
        self.assertIn("opt (-O1)", tpm.VIEWER_JS)
        self.assertIn("facetLabel", tpm.VIEWER_JS)
        self.assertIn("function wayTip(w)", tpm.VIEWER_JS)
        self.assertIn("o.title = wayTip(f.w)", tpm.VIEWER_JS)

    def test_positive_all_ways_labeled(self):
        # Positive (+): every documented way renders its real flags.
        cases = {
            "normal": "normal (-O0)",
            "O2": "O2 (-O2)",
            "threaded1": "threaded1 (-threaded -O0, -N2)",
            "threaded2": "threaded2 (-threaded -O1, -N2)",
            "threaded2_O2": "threaded2_O2 (-threaded -O2, -N2)",
        }
        for way, want in cases.items():
            with self.subTest(way=way):
                self.assertEqual(
                    tpm.way_display_label(way, "jvm-temurin"), want)

    def test_positive_native_targets_keep_optasm(self):
        # Positive (+): native NCG/stock targets keep the upstream
        # name (it is truthful there), with the opt level explicit.
        for target in ("stock-ghc-oracle", "ncg-x86_64", "ncg-aarch64"):
            with self.subTest(target=target):
                self.assertEqual(
                    tpm.way_display_label("optasm", target),
                    "optasm (-O1)")

    def test_positive_tooltip_keeps_gate_key(self):
        # Positive (+): the floating cards attribute the true .T key.
        self.assertEqual(tpm.way_tooltip("optasm"), "GHC way: optasm")
        self.assertIn("'GHC way: ' + w", tpm.VIEWER_JS)

    def test_positive_scope_card_carries_facet(self):
        # Positive (+): the server-rendered KPI Scope card names the
        # facet with its honest label (first-paint parity with the
        # JS updateKpis rewrite).
        catalog = {"bands": [], "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
             "l": 1, "n": "a", "r": "compile", "col": 0}]}
        runs = {"runs": [
            {"run_id": "r1", "commit": "abc123", "timestamp": "",
             "target": "jvm-temurin", "way": "optasm",
             "outcomes": {"s:a": "PASS"}},
            {"run_id": "r2", "commit": "abc123", "timestamp": "",
             "target": "stock-ghc-oracle", "way": "optasm",
             "outcomes": {"s:a": "PASS"}}]}
        doc = tpm.render_html(catalog, runs)
        self.assertIn("jvm-temurin / opt (-O1)", doc)
        self.assertIn("GHC way: optasm", doc)

    def test_negative_unknown_ways_pass_through(self):
        # Negative (-): labels never rewrite what they do not know
        # (ghci ways, future ways) into a wrong opt claim.
        self.assertEqual(tpm.way_display_label("ghci", "jvm"), "ghci")
        self.assertEqual(
            tpm.way_display_label("ghci-opt", "jvm"), "ghci-opt")
        self.assertEqual(
            tpm.way_display_label("mystery", "jvm"), "mystery")


if __name__ == "__main__":
    unittest.main()
