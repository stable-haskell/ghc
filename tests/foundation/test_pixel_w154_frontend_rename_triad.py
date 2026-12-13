# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Wave 154 item ``[52]``
(rename/multimod_compile) at the frontend seam: home-unit
(``-unit @<file>``) and ``-i<dir>`` multi-module target resolution and
JSTG export in ``frontend/``.

Failing-first shape: the testsuite adapter forwards multi-home-unit
rows (``driver/multipleHomeUnits`` ``multiunit_compile``) as
``--make -unit @<unit> ...`` verbatim to the pinned frontend, but the
frontend only runs ``parseDynamicFlags`` -- which knows no ``-unit``
spelling (it is a driver *mode* flag, parsed by ``parseModeFlags``
ahead of dynamic flags). Every such row died at usage before any
compilation ran (observed pre-fix with the identical-source binary)::

    ghc: unrecognised flag: -unit

(exit 1, zero documents). Behind that refusal hid two export defects a
valid multi-module program would hit next: a module built in two home
units (``multipleHomeUnits_shared``: ``A[shared1]`` plus
``A[shared2]``) collapsed both documents onto one name-keyed
``A.jstg.json`` (silent loss the name-keyed missing check could not
see), and a cross-unit home import (``multipleHomeUnits004``: ``E[e]``
importing ``B`` from unit ``b``) resolved the dependency in the
importer's own unit, missed the interface hash, and silently dropped
the ``interface.imports`` entry. A fourth defect broke the golden
comparison itself: the single-module silence gate muted the
``[1 of 1] Compiling A`` progress the ``multipleHomeUnits_single1``
golden requires.

Fix (``frontend/`` only, zero per-test carving, mirroring
``ghc/Main.hs`` + ``GHC.Driver.Session.Units``): extract ``-unit``
mode args pre-parse (``takeHomeUnits`` over the recursively
response-expanded argv, ``SepArg`` semantics), build the
multi-home-unit session with ``initMulti`` plus a per-unit refusal
lint, guess unit-qualified targets, name one document per
(unit, module) pair (``M`` for one home unit, ``M[uid]`` otherwise --
GHC's own display rule), resolve import dependencies through the
renamer's own choice (``dep_direct_mods`` first, same-unit then
unique-module fallback), compare the qualified names in the missing
check, and bypass the silence gate when ``-unit`` was spelled.
``--jstg-only`` refuses ``-unit`` loudly (per-unit artifact isolation
is unimplemented).

* regression: the exact pre-fix reproducer (``-unit`` died at usage)
  plus source pins on the mode extraction, the ``initMulti`` wiring,
  the qualified display names, and the silence-gate exception;
* positive (+): the ``001`` union with the golden progress lines and
  two unit-identified documents, the ``shared`` pair with two
  documents and no clobbered ``A.jstg.json``, the ``single1``
  ``[1 of 1]`` progress with a bare ``A.jstg.json``, the ``004``
  cross-unit hash agreement (``E`` imports ``B`` with ``B``'s own
  interface hash), the ``import_order`` home-first resolution, and the
  unaffected ``rename`` multimod rows (``T17832`` union, ``rn009``
  ``.hs-boot`` row);
* negative (-): an unreadable unit file, duplicate unit ids, a
  missing ``-unit`` argument, ``--jstg-only`` with units, an unknown
  flag inside a unit file, and ``--unit`` (never a mode spelling)
  all fail closed with zero documents.
"""

from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(__import__("os").environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_MHU = PINNED / "testsuite" / "tests" / "driver" / "multipleHomeUnits"
PIN_RENAME = PINNED / "testsuite" / "tests" / "rename" / "should_compile"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
_LIBDIR_ENV = "GHC_" + "JVM_LIBDIR"
LIBDIR = Path(__import__("os").environ.get(
    _LIBDIR_ENV,
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"))
MAIN_HS = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"

# Upstream golden progress lines (each '*.stderr' beside the row).
GOLDEN_001 = [
    "[1 of 2] Compiling A[a]",
    "[2 of 2] Compiling B[b]",
]
GOLDEN_SHARED = [
    "[1 of 2] Compiling A[shared1]",
    "[2 of 2] Compiling A[shared2]",
]
GOLDEN_SINGLE1 = ["[1 of 1] Compiling A"]
GOLDEN_004 = [
    "[1 of 2] Compiling B[b]",
    "[2 of 2] Compiling E[e]",
]
GOLDEN_IMPORT_ORDER = [
    "[1 of 4] Compiling A[order-matters1]",
    "[2 of 4] Compiling A[order-matters2]",
    "[3 of 4] Compiling B[order-matters1]",
    "[4 of 4] Compiling B[order-matters2]",
]
GOLDEN_T17832 = [
    "[1 of 2] Compiling T17832M1         ( T17832M1.hs, T17832M1.o )",
    "[2 of 2] Compiling T17832M2         ( T17832M2.hs, T17832M2.o )",
]


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PINNED / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def _run(argv, cwd, timeout_s):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _stage_units(tmp, rels):
    """Stage upstream multi-unit fixtures with /bin/cp -Rc (APFS clone)."""
    stage = Path(tmp)
    proc = subprocess.run(
        ["/bin/cp", "-Rc", *rels, str(stage)],
        cwd=str(PIN_MHU), capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        raise AssertionError("staging failed: %s" % proc.stderr[-500:])
    # Store files are read-only; the frontend writes objects beside
    # the sources and TemporaryDirectory must clean the tree up.
    subprocess.run(["chmod", "-R", "u+w", str(stage)],
                   capture_output=True, timeout=120)
    return stage


def _stage_rename(tmp, rels):
    stage = Path(tmp)
    proc = subprocess.run(
        ["/bin/cp", "-Rc", *rels, str(stage)],
        cwd=str(PIN_RENAME), capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        raise AssertionError("staging failed: %s" % proc.stderr[-500:])
    subprocess.run(["chmod", "-R", "u+w", str(stage)],
                   capture_output=True, timeout=120)
    return stage


def _frontend_units(stage, units, jstg, extras=(), timeout=300):
    return _run([str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), *extras,
                 "-no-link", "-outputdir", ".",
                 "-fhide-source-paths",
                 *(x for u in units for x in ("-unit", "@" + u))],
                stage, timeout)


def _frontend_single(stage, entry, extras, jstg, timeout=300):
    return _run([str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), *extras,
                 "-no-link", "-outputdir", ".",
                 "-i" + str(stage), *entry], stage, timeout)


def _doc(path):
    return json.loads(Path(path).read_text(encoding="utf-8"))


class HomeUnitContractTest(unittest.TestCase):
    """Always-run source pins for the remediated contracts."""

    def test_regression_take_home_units_present(self):
        # Regression: '-unit' settles pre-parse as a GHC mode, never as
        # a dynamic flag (the pre-fix shape died in refuseUnknownFlags).
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("takeHomeUnits", text)
        self.assertIn('"-unit" : arg : xs', text)
        self.assertIn('["-unit"]', text)
        self.assertIn("expandTopArgs", text)
        self.assertIn("initMulti neUnits lintUnitFlags", text)

    def test_regression_targets_guessed_with_unit(self):
        # Regression: with units the roots come from initMulti and are
        # guessed with their unit, never as bare module names.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("G.guessTarget src uid phase", text)
        self.assertIn("import GHC.Driver.Session.Units (initMulti)", text)

    def test_regression_display_names_and_iface_deps(self):
        # Regression: one document per (unit, module) pair, GHC's own
        # display rule, with renamer-precise dependency units.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("displayModule", text)
        self.assertIn("resolveHomeDep", text)
        self.assertIn("dep_direct_mods", text)
        self.assertIn('"[" ++ unitString (moduleUnit m) ++ "]"', text)

    def test_regression_silence_gate_has_units(self):
        # Regression: the single-module silence gate must not mute
        # '-unit' builds (the single1 golden carries [1 of 1]).
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("explicitVerbosity || hasUnits", text)

    def test_positive_upstream_rows_pinned(self):
        # Positive (+): the covered rows really are multiunit_compile
        # rows with unit response files upstream (no invented argv),
        # and the rename rows are multimod_compile rows.
        all_t = (PIN_MHU / "all.T").read_text(encoding="utf-8")
        self.assertIn("multiunit_compile, [['unitA', 'unitB'], "
                      "'-fhide-source-paths']", all_t)
        self.assertIn("multiunit_compile, [['unitA'], "
                      "'-fhide-source-paths']", all_t)
        self.assertIn("multiunit_compile, [['unitB', 'unitE'], "
                      "'-fhide-source-paths']", all_t)
        self.assertIn("multiunit_compile, [['unitShared1', 'unitShared2'], "
                      "'-fhide-source-paths']", all_t)
        self.assertIn("multiunit_compile, [['unitOrder1', 'unitOrder2'], "
                      "'-fhide-source-paths']", all_t)
        rename_t = (PIN_RENAME / "all.T").read_text(encoding="utf-8")
        self.assertIn("test('T17832', [], multimod_compile, "
                      "['T17832M1', 'T17832M2'])", rename_t)
        self.assertIn("test('rn009', [extra_files(['Imp10Aux.hs', "
                      "'Imp10Aux.hs-boot'])], multimod_compile, "
                      "['rn009', '-v0'])", rename_t)
        goldens = {
            "multipleHomeUnits001.stderr": GOLDEN_001,
            "multipleHomeUnits_shared.stderr": GOLDEN_SHARED,
            "multipleHomeUnits_single1.stderr": GOLDEN_SINGLE1,
            "multipleHomeUnits004.stderr": GOLDEN_004,
            "multipleHomeUnits_import_order.stderr": GOLDEN_IMPORT_ORDER,
        }
        for name, lines in goldens.items():
            golden = (PIN_MHU / name).read_text(encoding="utf-8")
            for line in lines:
                self.assertIn(line, golden)


class HomeUnitLaneTest(unittest.TestCase):
    """Live legs over byte-exact upstream reproducers."""

    def test_regression_units_reach_compilation(self):
        # Regression: the exact pre-fix reproducer. Before the fix the
        # frontend died 'ghc: unrecognised flag: -unit' (exit 1, zero
        # documents) before any compilation; now the 001 union compiles
        # with the golden progress lines and two unit-identified
        # documents.
        needs_frontend(self)
        needs_pinned(self,
                     "testsuite/tests/driver/multipleHomeUnits/all.T",
                     "testsuite/tests/driver/multipleHomeUnits/a/A.hs",
                     "testsuite/tests/driver/multipleHomeUnits/b/B.hs")
        with tempfile.TemporaryDirectory(prefix="w154-units-001-") as tmp:
            stage = _stage_units(tmp, ["a", "b", "unitA", "unitB"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_units(stage, ["unitA", "unitB"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            for line in GOLDEN_001:
                self.assertIn(line, out + err)
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual([p.name for p in docs],
                             ["A[a].jstg.json", "B[b].jstg.json"])

    def test_positive_shared_two_docs(self):
        # Positive (+): the same module built in two home units exports
        # two documents instead of clobbering one A.jstg.json.
        needs_frontend(self)
        needs_pinned(self,
                     "testsuite/tests/driver/multipleHomeUnits/A.hs")
        with tempfile.TemporaryDirectory(prefix="w154-shared-") as tmp:
            stage = _stage_units(tmp, ["A.hs", "unitShared1", "unitShared2"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_units(
                stage, ["unitShared1", "unitShared2"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            for line in GOLDEN_SHARED:
                self.assertIn(line, out + err)
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual([p.name for p in docs],
                             ["A[shared1].jstg.json", "A[shared2].jstg.json"])
            units = sorted(_doc(p)["module"]["unit"] for p in docs)
            self.assertEqual(units, ["shared1", "shared2"])
            for p in docs:
                self.assertEqual(_doc(p)["module"]["name"], "A")

    def test_positive_single1_progress_and_bare_doc(self):
        # Positive (+): a single-module -unit build still prints
        # [1 of 1] (silence-gate exception) and keeps the bare document
        # name (one home unit, GHC's display rule).
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-single1-") as tmp:
            stage = _stage_units(tmp, ["a", "unitA"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_units(stage, ["unitA"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            for line in GOLDEN_SINGLE1:
                self.assertIn(line, out + err)
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual([p.name for p in docs], ["A.jstg.json"])

    def test_positive_cross_unit_dep_hash(self):
        # Positive (+): E[e] imports B from another home unit; the E
        # document must list B with B's own interface hash (no silent
        # drop from same-unit attribution).
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-004-") as tmp:
            stage = _stage_units(tmp, ["b", "e", "unitB", "unitE"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_units(
                stage, ["unitB", "unitE"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            for line in GOLDEN_004:
                self.assertIn(line, out + err)
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual([p.name for p in docs],
                             ["B[b].jstg.json", "E[e].jstg.json"])
            b_doc = _doc(stage / "jstg" / "B[b].jstg.json")
            e_doc = _doc(stage / "jstg" / "E[e].jstg.json")
            self.assertEqual(
                [i["module"] for i in e_doc["interface"]["imports"]], ["B"])
            self.assertEqual(e_doc["interface"]["imports"][0]["hash"],
                             b_doc["interface"]["hash"])

    def test_positive_import_order_home_first(self):
        # Positive (+): each unit's B imports its own unit's A (GHC's
        # home-before-dependency rule); both edges carry the matching
        # same-unit interface hash.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-order-") as tmp:
            stage = _stage_units(
                tmp, ["order-matters1", "order-matters2",
                      "unitOrder1", "unitOrder2"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_units(
                stage, ["unitOrder1", "unitOrder2"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            for line in GOLDEN_IMPORT_ORDER:
                self.assertIn(line, out + err)
            names = sorted(p.name for p in jstg.glob("*.jstg.json"))
            self.assertEqual(names, ["A[order-matters1].jstg.json",
                                     "A[order-matters2].jstg.json",
                                     "B[order-matters1].jstg.json",
                                     "B[order-matters2].jstg.json"])
            a_hash = {}
            for unit in ("order-matters1", "order-matters2"):
                a_hash[unit] = _doc(
                    stage / "jstg" / ("A[%s].jstg.json" % unit)
                )["interface"]["hash"]
                b_doc = _doc(
                    stage / "jstg" / ("B[%s].jstg.json" % unit))
                self.assertEqual(
                    [i["module"] for i in b_doc["interface"]["imports"]],
                    ["A"])
                self.assertEqual(b_doc["interface"]["imports"][0]["hash"],
                                 a_hash[unit])

    def test_positive_rename_t17832_still_green(self):
        # Positive (+): the rename multimod union stays green through
        # the untouched no-units path (unit work must not regress it).
        needs_frontend(self)
        needs_pinned(self,
                     "testsuite/tests/rename/should_compile/T17832M1.hs",
                     "testsuite/tests/rename/should_compile/T17832M2.hs")
        with tempfile.TemporaryDirectory(prefix="w154-t17832-") as tmp:
            stage = _stage_rename(tmp, ["T17832M1.hs", "T17832M2.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_single(
                stage, ["T17832M2", "T17832M1"], ["--make"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            for line in GOLDEN_T17832:
                self.assertIn(line, out + err)
            self.assertEqual(len(sorted(jstg.glob("*.jstg.json"))), 2)

    def test_positive_rename_boot_row(self):
        # Positive (+): the rn009 .hs-boot multimod row still exports
        # through the new dependency resolution (source imports stay
        # out of interface.imports, like before).
        needs_frontend(self)
        needs_pinned(self,
                     "testsuite/tests/rename/should_compile/rn009.hs")
        with tempfile.TemporaryDirectory(prefix="w154-rn009-") as tmp:
            stage = _stage_rename(
                tmp, ["rn009.hs", "Imp10Aux.hs", "Imp10Aux.hs-boot"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_single(
                stage, ["rn009"], ["-v0"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            # rn009.hs defines module Imp10 (file target, like upstream):
            # both sides of the .hs-boot edge export, and the normal
            # import edge carries the matching interface hash while the
            # SOURCE-only side lists no dependencies (as before).
            imp = _doc(jstg / "Imp10.jstg.json")
            aux = _doc(jstg / "Imp10Aux.jstg.json")
            self.assertEqual(imp["interface"]["imports"], [])
            self.assertEqual(
                [i["module"] for i in aux["interface"]["imports"]],
                ["Imp10"])
            self.assertEqual(aux["interface"]["imports"][0]["hash"],
                             imp["interface"]["hash"])

    def test_negative_unknown_unit_file(self):
        # Negative (-): an unreadable unit file fails closed with
        # GHC's response-file diagnostic and zero documents.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-neg-missing-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\n", encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-no-link", "-outputdir", ".",
                 "-unit", "@no-such-unit"], stage, 120)
            self.assertNotEqual(rc, 0)
            self.assertIn("response file", out + err)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])

    def test_negative_duplicate_units(self):
        # Negative (-): the same unit twice fails closed (GHC's
        # duplicate-unit check) with zero documents.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-neg-dupe-") as tmp:
            stage = _stage_units(tmp, ["a", "unitA"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_units(stage, ["unitA", "unitA"], jstg)
            self.assertNotEqual(rc, 0)
            self.assertIn("same unit-id", out + err)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])

    def test_negative_unit_missing_arg(self):
        # Negative (-): a trailing '-unit' with no argument is a
        # UsageError like GHC's missingArgErr (exit 1), never silent.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-neg-arg-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\n", encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-no-link", "-outputdir", ".",
                 "-i" + str(stage), "-unit"], stage, 120)
            self.assertEqual(rc, 1)
            self.assertIn("missing argument for flag: -unit", out + err)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])

    def test_negative_jstg_only_refuses_units(self):
        # Negative (-): --jstg-only refuses -unit loudly (per-unit
        # artifact isolation is unimplemented); the explicit -no-link
        # gate still holds first.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-neg-only-") as tmp:
            stage = _stage_units(tmp, ["a", "unitA"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "--jstg-only", "-no-link",
                 "-outputdir", ".", "-unit", "@unitA"], stage, 120)
            self.assertEqual(rc, 2)
            self.assertIn("--jstg-only does not support -unit home units",
                          out + err)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])

    def test_negative_unknown_flag_in_unit_file(self):
        # Negative (-): an unknown flag inside a unit file fails closed
        # with zero documents (never a silent accept).
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-neg-uflag-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\n", encoding="utf-8")
            (stage / "unitBad").write_text(
                "-i A -this-unit-id bad --frobnicate\n", encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend_units(stage, ["unitBad"], jstg)
            self.assertNotEqual(rc, 0)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])

    def test_negative_double_dash_unit(self):
        # Negative (-): '--unit' is never the mode spelling (GHC only
        # accepts single-dash '-unit'); it refuses loudly.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w154-neg-dd-") as tmp:
            stage = _stage_units(tmp, ["a", "unitA"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-no-link", "-outputdir", ".",
                 "--unit", "@unitA"], stage, 120)
            self.assertNotEqual(rc, 0)
            self.assertIn("unrecognised flag: --unit", out + err)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])


if __name__ == "__main__":
    unittest.main()
