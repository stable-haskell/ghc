# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P1/Wave-1 Backpack
pixel clusters ``ts-cluster-normal-backpack-blocked`` (79 stock-PASS
``backpack`` tests ``BLOCKED``) and ``ts-cluster-normal-backpack-fail-compile``
(56 stock-PASS ``backpack`` tests ``FAIL:COMPILE``) on ``jvm-temurin/normal``.

Defect (stock-runtests entry path; the matrix entry path was already honest
per the ``test_p3_backpack_*`` triads): the product driver
(``jvm-unknown-java25-ghc`` via ``ghc_jvm.executable_command``) refuses the
``--backpack`` lane with exit 2 ``unrecognized arguments: --backpack`` --
the exact signal the matrix ``backpack_lane_refused`` classifier keys on --
while the stock-``runtests.py`` wrapper (``ghc_testsuite_hc_wrapper``)
refused the same lane with exit 1 ``unsupported input --backpack`` (and
likewise ``-unit*``), so the classifier never fired there: one missing
feature produced two different verdict classes depending on the entry path.
The wrapper additionally refused ``-no-hs-main`` (which both GHC and the
product driver accept and forward), and the product driver refused GHC's
``-this-unit-id`` value flag (which the wrapper forwards and the pinned
frontend validates), so unit-qualified compiles died as usage errors on one
path and worked on the other.

Fix (general, zero per-test special-casing, zero new product flags):
``ghc_testsuite_hc_wrapper.parse_invocation`` refuses ``--backpack`` and
remaining ``-unit*`` shapes with exit 2 naming the flag (the product
driver's own usage signal) and forwards ``-no-hs-main`` verbatim;
``ghc_jvm.extract_frontend_passthrough`` accepts ``-this-unit-id`` as a
value-taking frontend flag (forwarded, GHC-validated). ``_fail`` lanes keep
``FAIL:COMPILE`` on a lane refusal (a refusal is still a compile failure
there); success lanes report the honest ``BLOCKED:UNSUPPORTED_BACKPACK``.

Scope (``INV-TEST-001..004``): no oracle, threshold, normalizer, or
classification is weakened -- the pixel representatives below keep their
stored verdicts, and stock GHC (exit 1 for genuine elaboration failures,
verified live) never triggers the lane-refusal classifier on either path.
The pinned GHC 9.14 ``.T``/``.bkp`` sources live outside this worktree, so
real-case coverage is via the committed catalog records plus the pixel run
store (labeled as such); the indefinite-unit / signature / instantiation /
missing-implementation shapes are exercised live through both drivers with
a synthetic ``.bkp`` recipe of the upstream shape (nothing is claimed from
sources not read).
"""

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))

from ghc_testsuite_hc_wrapper import (  # noqa: E402 -- repo scripts on sys.path
    parse_invocation,
    strip_rts_tokens,
)
from ghc_jvm import extract_frontend_passthrough  # noqa: E402
from run_full_testsuite_matrix import (  # noqa: E402
    backpack_lane_refused,
    jvm_entry_unique,
)

PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
DRIVER = SCRIPTS / "jvm_unknown_java25_ghc.py"
WRAPPER = SCRIPTS / "ghc_testsuite_hc_wrapper.py"

JVM_RUN = "matrix:a285ee726:jvm-temurin:normal"
STOCK_RUN = "runtests:stock-ghc-9.14.1:normal"

# Work-order representatives (pixel store, stock-PASS on both sides).
BLOCKED_REPS = [
    "backpack/reexport:bkpreex01",
    "backpack/reexport:bkpreex02",
    "backpack/reexport:bkpreex06",
    "backpack/reexport:bkpreex07",
    "backpack/reexport:bkpreex08",
]
FAIL_COMPILE_REPS = [
    "backpack/should_fail:bkpfail01",
    "backpack/should_fail:bkpfail03",
    "backpack/should_fail:bkpfail07",
]

# Synthetic upstream-shaped recipe: an indefinite unit exposing a
# signature, a concrete instantiation, and a missing-implementation
# variant (dependency with no implementing unit on disk).
BKPS = {
    "instantiated": (
        "unit str where\n"
        "  signature Str\n"
        "  module StrImpl\n"
        "unit main where\n"
        "  dependency str[Str=str]\n"
        "  module Main\n"
    ),
    "missing_impl": (
        "unit str where\n"
        "  signature Str\n"
        "unit main where\n"
        "  dependency str\n"
        "  module Main\n"
    ),
}


def _pixel_outcomes():
    store = json.loads(PIXEL.read_text(encoding="utf-8"))
    runs = {r["run_id"]: r for r in store["runs"]}
    return runs[STOCK_RUN]["outcomes"], runs[JVM_RUN]["outcomes"]


def _catalog_backpack():
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    return [t for t in catalog["tests"]
            if str(t.get("s", "")).startswith("backpack")]


def _driver(argv, cwd):
    return subprocess.run(
        [sys.executable, str(DRIVER), *argv],
        cwd=str(cwd), capture_output=True, text=True, timeout=120)


def _wrapper_parse(argv):
    return parse_invocation(strip_rts_tokens(argv))


class BackpackClusterAnatomyTest(unittest.TestCase):
    """Regression: the cluster the work order names is pinned from the store."""

    def test_pixel_cluster_counts_and_representatives(self):
        stock, jvm = _pixel_outcomes()
        blocked = [k for k, v in stock.items()
                   if "backpack" in k and v == "PASS"
                   and jvm.get(k) == "BLOCKED"]
        fail_compile = [k for k, v in stock.items()
                        if "backpack" in k and v == "PASS"
                        and jvm.get(k) == "FAIL:COMPILE"]
        self.assertEqual(len(blocked), 79)
        self.assertEqual(len(fail_compile), 56)
        for rep in BLOCKED_REPS:
            self.assertEqual(stock.get(rep), "PASS")
            self.assertEqual(jvm.get(rep), "BLOCKED")
        for rep in FAIL_COMPILE_REPS:
            self.assertEqual(stock.get(rep), "PASS")
            self.assertEqual(jvm.get(rep), "FAIL:COMPILE")

    def test_real_backpack_lanes_in_catalog(self):
        tests = {t["id"]: t for t in _catalog_backpack()}
        # Real indefinite/signature lanes behind the representatives.
        self.assertEqual(tests["backpack/reexport:bkpreex01"]["r"],
                         "backpack_typecheck")
        self.assertEqual(tests["backpack/should_compile:bkp01"]["r"],
                         "backpack_compile")
        self.assertEqual(tests["backpack/should_fail:bkpfail01"]["r"],
                         "backpack_typecheck_fail")
        runners = {t["r"] for t in tests.values()}
        self.assertTrue({"backpack_compile", "backpack_typecheck",
                         "backpack_run"} <= runners)

    def test_wrapper_refusal_matches_classifier_signal(self):
        # Regression pin: the wrapper-shaped refusal must fire the same
        # lane classifier as the product-driver refusal (exit 2 naming
        # the flag). The pre-fix signal (exit 1 ``unsupported input``)
        # never fired it, splitting one missing feature into two
        # verdict classes by entry path.
        with self.assertRaises(SystemExit) as ctx:
            _wrapper_parse(["--backpack", "mini.bkp"])
        self.assertEqual(ctx.exception.code, 2)
        self.assertTrue(backpack_lane_refused(
            2, "", "ghc-jvm-hc: unrecognized arguments: --backpack"))
        self.assertTrue(backpack_lane_refused(
            2, "",
            "jvm-unknown-java25-ghc: error: unrecognized arguments: "
            "--backpack"))
        # Stock's genuine elaboration failures (exit 1, e.g. GHC-58481
        # on a broken recipe) never trigger the lane rule on either path.
        self.assertFalse(backpack_lane_refused(
            1, "", "error: GHC-58481: unsatisfied signature hole"))
        self.assertFalse(backpack_lane_refused(
            2, "", "error: something else failed"))


class BackpackValidShapesTest(unittest.TestCase):
    """Positive (+): valid general/boundary inputs across the repaired path."""

    def test_wrapper_forwards_no_hs_main(self):
        inv = _wrapper_parse(["-no-hs-main", "-c", "Main.hs"])
        self.assertIn("-no-hs-main", inv.forward)
        self.assertEqual(inv.sources, ["Main.hs"])

    def test_wrapper_forwards_this_unit_id_pair(self):
        inv = _wrapper_parse(["-this-unit-id", "main", "Main.hs"])
        self.assertEqual(inv.forward[:2], ["-this-unit-id", "main"])
        self.assertEqual(inv.sources, ["Main.hs"])

    def test_driver_extracts_this_unit_id_pair(self):
        cleaned, extra, _verbose, err = extract_frontend_passthrough(
            ["-this-unit-id", "main", "Main.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Main.hs"])
        self.assertEqual(extra[:2], ["-this-unit-id", "main"])

    def test_entry_filter_keeps_unit_identity(self):
        self.assertEqual(
            jvm_entry_unique(["-this-unit-id", "main", "-O0"],
                             Path("Main.hs"), [], True),
            ["-this-unit-id", "main", "-O0"])

    def test_live_instantiated_recipe_refused_at_lane(self):
        # A valid instantiation shape reaches the lane flag refusal
        # (exit 2 naming it) instead of a half-elaboration: the recipe
        # is never attempted, on the product driver end to end.
        with tempfile.TemporaryDirectory(prefix="bkp-triAD-") as tmp:
            recipe = Path(tmp) / "mini.bkp"
            recipe.write_text(BKPS["instantiated"], encoding="utf-8")
            proc = _driver(["--backpack", recipe.name, "-o", "mini.jar"],
                           tmp)
        self.assertEqual(proc.returncode, 2)
        self.assertIn("--backpack", proc.stderr)
        self.assertTrue(backpack_lane_refused(
            proc.returncode, proc.stdout, proc.stderr))


class BackpackRefusalTest(unittest.TestCase):
    """Negative (-): adversarial/missing inputs fail closed deterministically."""

    def test_wrapper_unit_shapes_refused(self):
        for argv in (["-unit-id", "main", "Main.hs"],
                     ["-unit", "@u", "A.hs"]):
            with self.assertRaises(SystemExit) as ctx:
                _wrapper_parse(argv)
            self.assertEqual(ctx.exception.code, 2)

    def test_live_missing_impl_recipe_refused_not_built(self):
        # A recipe whose signature hole has no implementing unit on
        # disk is refused at the lane (exit 2 naming ``--backpack``),
        # never silently elaborated and never reported as a golden
        # mismatch: no artifact is produced.
        with tempfile.TemporaryDirectory(prefix="bkp-triAD-") as tmp:
            recipe = Path(tmp) / "hole.bkp"
            recipe.write_text(BKPS["missing_impl"], encoding="utf-8")
            proc = _driver(["--backpack", recipe.name, "-o", "hole.jar"],
                           tmp)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("--backpack", proc.stderr)
            self.assertFalse((Path(tmp) / "hole.jar").exists())

    def test_classifier_never_fires_off_lane(self):
        # Exit 2 without the lane flag, and the flag without exit 2,
        # are genuine failures, never lane refusals.
        self.assertFalse(backpack_lane_refused(2, "ok", "all good"))
        self.assertFalse(backpack_lane_refused(
            1, "", "ghc-jvm-hc: unrecognized arguments: --backpack"))
        self.assertFalse(backpack_lane_refused(
            124, "", "--backpack timed out"))


if __name__ == "__main__":
    unittest.main()
