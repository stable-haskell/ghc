# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
testsuite-closure units gap (``GHC.Internal.System.Mem`` / ``System.Mem`` /
public ``Data.Set``).

Defect: live ``pixel`` Wave 1 (``temurin-jar@78788f1d9`` ``normal`` on a
clean ``darwin-4`` checkout) declined two campaign tests at link
admission:

* ``T21141``: ``link refused: reachable binding Main.main_sat#0 is
  refused: value GHC.Internal.System.Mem.performGC from unit
  ghc-internal is not in the program``.
* ``T15696_3``: ``link refused: reachable binding Main.main2 is
  refused: value Data.Set.Internal.$fShowSet1 from unit containers-0.8
  is not in the program``.

Two independent gaps combined. First, ``GHC.Internal.System.Mem`` (home
of ``performGC``/``performMajorGC``/``performBlockingMajorGC``) and the
base ``System.Mem`` re-export wrapper were in neither the Hello-closure
derived boot archive (absent by design: unreachable from Hello) nor
``CLOSURE_SPECS`` in ``scripts/build_testsuite_closure.py``, so no
materialization path could ever provide them. Second, on clean checkouts
even the specified ``Data.Set.Internal`` document was absent, because
nothing in the pixel lane builds ``.build/testsuite-closure``:
``run_nofib.py`` is the only ``ensure_testsuite_closure`` caller,
``refresh_boot_archive.py`` only stamps a present dir, and ``pixel.sh``
never materialized it.

Fix (general, zero new flags): the two Mem specs join ``CLOSURE_SPECS``
(``GHC.Internal.System.Mem`` on the internal recipe path,
``System.Mem`` on the base plain path), and ``pixel.sh`` materializes
the closure on jar lanes before the runner. No public ``Data.Set``
wrapper spec: re-exports resolve to the defining module at rename time
(the -O0 mains reference ``Data.Set.Internal.fromList`` /
``$fShowSet`` and ``GHC.Internal.System.Mem.performGC``, never the
wrapper modules, measured with the pinned frontend), and the wrapper
sources define no bindings, so their documents would carry only
``$trModule`` tracers. No RTS/compiler change: Admission already
admits the ``performMajorGC``/``performBlockingMajorGC``/``performGC``
foreign rows and the RTS already serves the ``performGC`` route.

Scope (``INV-TEST-001..004``): this triad pins the spec rows, the
pixel.sh materialization seam, and the specs' fail-closed routing. Full
campaign acceptance of ``T21141``/``T15696_3`` stays with the pixel
campaign.
"""

from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import build_testsuite_closure as btc  # noqa: E402

PIXEL_SH = ROOT / "scripts" / "pixel.sh"

NEW_SPECS: list[tuple[str, str, str, str]] = [
    ("GHC.Internal.System.Mem.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.System.Mem"),
    ("System.Mem.jstg.json", "base-4.22.0.0",
     "libraries/base/src", "System.Mem"),
]


def spec_by_filename(name: str) -> tuple[str, str, str, str]:
    for spec in btc.CLOSURE_SPECS:
        if spec[0] == name:
            return spec
    raise AssertionError(f"CLOSURE_SPECS has no {name}")


class ClosureUnitsRegressionTests(unittest.TestCase):
    """Regression leg: the exact refused bindings now have providers."""

    def test_new_specs_present_verbatim(self) -> None:
        for want in NEW_SPECS:
            self.assertIn(
                want, btc.CLOSURE_SPECS,
                f"regression: CLOSURE_SPECS lost {want[0]} "
                f"(T21141/T15696_3 refuse again)")

    def test_system_mem_routes_to_internal_recipe_path(self) -> None:
        spec = spec_by_filename("GHC.Internal.System.Mem.jstg.json")
        self.assertEqual(spec[1], "ghc-internal")
        self.assertFalse(
            btc._is_batch_unit(spec[1]),
            "regression: ghc-internal must stay off the batch path "
            "(its docs need the generated-first -DBIGNUM_NATIVE recipe)")
        src = btc.PINNED_SOURCE / spec[2] / (
            spec[3].replace(".", "/") + ".hs")
        if not btc.PINNED_SOURCE.is_dir():
            self.skipTest("pinned GHC source tree absent here")
        self.assertTrue(
            src.is_file(),
            f"regression: no source for the new spec: {src}")

    def test_base_system_mem_routes_to_plain_path(self) -> None:
        spec = spec_by_filename("System.Mem.jstg.json")
        self.assertEqual(spec[1], "base-4.22.0.0")
        self.assertFalse(btc._is_batch_unit(spec[1]))

    def test_data_set_internal_is_the_provider(self) -> None:
        # The exact refused binding ($fShowSet1) lives in Internal: its
        # spec is the complete T15696_3 provider set, present verbatim.
        self.assertIn(
            ("containers-0.8_Data.Set.Internal.jstg.json", "containers-0.8",
             "libraries/containers", "Data.Set.Internal"),
            btc.CLOSURE_SPECS,
            "regression: Data.Set.Internal spec is gone "
            "(T15696_3 refuses again)")

    def test_pixel_materializes_closure_on_jar_lanes(self) -> None:
        text = PIXEL_SH.read_text(encoding="utf-8")
        self.assertIn(
            "scripts/build_testsuite_closure.py", text,
            "regression: pixel.sh stopped materializing the closure "
            "(clean checkouts refuse again)")
        self.assertIn("*-jar", text,
                      "regression: the closure seam lost its jar-lane gate")


class ClosureUnitsPositiveTests(unittest.TestCase):
    """Positive (+) leg: the wiring is complete and stays general."""

    def test_new_sources_resolve(self) -> None:
        if not btc.PINNED_SOURCE.is_dir():
            self.skipTest("pinned GHC source tree absent here")
        for name in ("GHC.Internal.System.Mem.jstg.json",
                     "System.Mem.jstg.json"):
            spec = spec_by_filename(name)
            src = btc.PINNED_SOURCE / spec[2] / (
                spec[3].replace(".", "/") + ".hs")
            self.assertTrue(src.is_file(), f"positive: missing {src}")

    def test_mem_wrapper_defines_no_bindings(self) -> None:
        # System.Mem.hs is a pure re-export wrapper: strip pragmas,
        # comments, the module header (through `where`) and imports;
        # nothing may remain. Its document therefore carries only
        # $trModule tracers, and compiled references resolve to the
        # defining GHC.Internal.System.Mem bindings instead.
        if not btc.PINNED_SOURCE.is_dir():
            self.skipTest("pinned GHC source tree absent here")
        src = (btc.PINNED_SOURCE / "libraries" / "base" / "src"
               / "System" / "Mem.hs")
        self.assertTrue(src.is_file(), f"positive: missing {src}")
        lines = src.read_text(encoding="utf-8").splitlines()
        body = "\n".join(
            line.split("--", 1)[0]
            for line in lines
            if not line.strip().startswith("{-#"))
        body = body.split("where", 1)[1]
        rest = "\n".join(
            line for line in body.splitlines()
            if line.strip() and not line.strip().startswith("import "))
        self.assertEqual(
            rest, "",
            f"positive: System.Mem.hs gained definitions: {rest!r}")

    def test_pixel_seam_adds_no_flags(self) -> None:
        # INV-QUAL-006: the materialization rides the existing jar-lane
        # gate; pixel.sh's own flag surface (the case arms) must not
        # grow (flag-sprawl registry). Runner pass-through words in
        # BASE_ARGS are not pixel flags and are ignored here.
        text = PIXEL_SH.read_text(encoding="utf-8")
        arms = set(re.findall(r"^    (--[a-z][a-z0-9-]*|--)(?: \| -h)?\)",
                              text, flags=re.MULTILINE))
        self.assertEqual(
            arms,
            {"--dry-run", "--out-dir", "--allow-dirty", "--allow-no-git",
             "--ghc-pkg", "--", "--help"},
            f"positive: pixel.sh flag surface changed: {sorted(arms)}")


class ClosureUnitsNegativeTests(unittest.TestCase):
    """Negative (-) leg: malformed specs and silent skips stay refused."""

    def test_no_duplicate_filenames_or_modules(self) -> None:
        names = [spec[0] for spec in btc.CLOSURE_SPECS]
        self.assertEqual(len(names), len(set(names)),
                         "negative: duplicate closure filenames")
        pairs = [(spec[1], spec[3]) for spec in btc.CLOSURE_SPECS]
        self.assertEqual(len(pairs), len(set(pairs)),
                         "negative: duplicate (unit, module) specs")

    def test_every_new_spec_routes_to_a_build_path(self) -> None:
        # A spec whose unit is neither batch, plain (in-tree source) nor
        # internal (ghc-internal) falls into the loud `skipped` report;
        # the new rows must each take a real path.
        for spec in NEW_SPECS:
            _, unit_id, src_rel, mod_name = spec
            if btc._is_batch_unit(unit_id):
                continue
            if unit_id == "ghc-internal":
                continue
            if (btc.PINNED_SOURCE / src_rel / (
                    mod_name.replace(".", "/") + ".hs")).is_file():
                continue
            self.fail(f"negative: {spec[0]} routes nowhere "
                      "(would only print `skipped`)")

    def test_no_containers_wrapper_specs(self) -> None:
        # The public containers wrappers (Data.Set/Map/IntMap/IntSet)
        # define no bindings and compiled references resolve to the
        # defining Internal modules, so wrapper documents carry only
        # $trModule tracers and can never close a program. Pin their
        # absence: re-adding one would force a whole-unit -O2 rebuild
        # for a valueless document.
        wrappers = [spec[0] for spec in btc.CLOSURE_SPECS
                    if spec[1] == "containers-0.8"
                    and spec[3] in ("Data.Set", "Data.Map",
                                    "Data.IntMap", "Data.IntSet")]
        self.assertEqual(
            wrappers, [],
            f"negative: valueless wrapper specs present: {wrappers}")

    def test_pixel_seam_is_fail_closed_and_ordered(self) -> None:
        text = PIXEL_SH.read_text(encoding="utf-8")
        idx_build = text.index("scripts/build_testsuite_closure.py")
        # After the --dry-run early exit (dry runs never materialize),
        # before the runner exec (clean checkouts link with the docs).
        self.assertLess(
            text.index('exit 0', text.index('DRY_RUN')), idx_build,
            "negative: closure build runs on --dry-run")
        self.assertLess(
            idx_build, text.index('exec python3 "${RUNNER}"'),
            "negative: closure build runs after the runner exec")
        window = text[max(0, idx_build - 600):idx_build]
        self.assertIn("*-jar", window,
                      "negative: the build is no longer jar-lane gated")
        self.assertNotIn(
            "|| true", window,
            "negative: the build failure is swallowed (must fail closed)")


if __name__ == "__main__":
    unittest.main()
