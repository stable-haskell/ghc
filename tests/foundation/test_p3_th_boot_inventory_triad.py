# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the snapshot-absent TH boot-inventory gap (testsuite-pixel Slot 10).

Cluster (``th/`` on ``jvm-temurin/O2``): ``9bad2af8e`` (Slot 2) fixed the
link-lane pruning collapse, but the three TH-lib-referencing named tests
(``th/overloaded:TH_overloaded_csp``, ``th/overloaded:TH_overloaded_extract``,
``th:Lift_ByteArray``) plus ``th/should_compile`` ``T24081`` still refuse at
link, naming a missing module. Live audit at HEAD (pinned GHC 9.14.1
source, HEAD ``ghc-jvm-frontend`` at ``-O2`` plus ``BASELINE`` flags) shows
the five missing modules and exactly which test pulls each one in:

* ``TH_overloaded_csp`` -> ``GHC.Internal.TH.Syntax``, ``GHC.Internal.TH.Lift``
* ``TH_overloaded_extract`` -> ``GHC.Internal.TH.Syntax``, ``GHC.Internal.TH.Lib``
* ``Lift_ByteArray`` -> ``Data.Array.Byte``
* ``T24081/TH.hs`` -> ``GHC.Internal.TH.Syntax``, ``GHC.Internal.TH.Lib``,
  ``GHC.Internal.Control.Monad.IO.Class``
* ``T10620`` / ``T10697_decided_1`` -> no missing refs (pure pruning victims)

Root causes, all in the boot-snapshot tooling (``jvm/`` untouched):

1. Content: the 207-document snapshot is Hello-closure derived
   (``prepare-demo-stage``: 204 hello-keepalive docs + 3 System extras).
   Hello never imports Template Haskell, so the five gap modules are
   simply never listed.
2. No staging path: ``refresh_boot_archive.py`` only re-exports docs
   already listed in ``bootlib.index.json``; nothing can add a module.
3. Broken re-export resolution: ``resolve_doc_source`` probed only
   ``<lib>/<Mod>.hs``, but the 9.14 tree lays ``ghc-internal``/``base``
   sources under ``src/`` (and ``GHC.Internal.Bignum.*`` under
   ``ghc-internal/src``), and ``reexport_docs`` invokes frontend-style
   argv (``--jstg-out``, which stock ``ghc`` rejects). Re-export from the
   raw tree could never work.

Fix (this slot): ``scripts/refresh_boot_archive.py`` gains boot-inventory
classification (``core`` / ``th-support`` / ``extra``) plus staging
support (``--stage-th-support`` over the pinned
``scripts/boot_inventory_th_support.txt``, ``--stage-list``,
``--stage-module``) that exports absent modules with the built frontend
using the retained fd1 recipe, appends them to the index in staging
order, and records ``inventory_classes`` in the manifest profile; and
``scripts/emit_boot_archive_manifest.py`` gains the ``--expect-module``
coverage gate. Without any staging flag the refresh stays byte-identical.

Regression legs: the exact audit shape (live per-case missing sets plus
the plan covering the gap), the staging CLI surface, and source
resolution for every absent stem. Positive (+) legs: classification of
core/th-support/extra stems, live staged export with ``jstg2``
validation, and the emit gate accepting the staged set. Negative (-)
legs: unknown/malformed staging input refuses without writing, the emit
gate refuses a missing or duplicated expected module, and the production
snapshot is still core-only (staging is a build/campaign step, not yet
minted here).

Explicit remainder (out of scope): minting a mixed snapshot (a Root-window
``prepare-demo-stage`` + ``refresh --stage-th-support`` + jar rebuild,
then the link lane) -- this triad stages into temp dirs only and never
touches ``.build``.
"""

import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
REFRESH = SCRIPTS / "refresh_boot_archive.py"
EMIT = SCRIPTS / "emit_boot_archive_manifest.py"
INVENTORY = SCRIPTS / "boot_inventory_th_support.txt"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
PIN_SRC = PINNED
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
_LIBDIR_ENV = "GHC_" + "JVM_LIBDIR"
_ORACLE_ENV = "GHC_" + "ORACLE_GHC"
LIBDIR = Path(os.environ.get(
    _LIBDIR_ENV,
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"))
ORACLE_GHC = Path(os.environ.get(
    _ORACLE_ENV, str(LIBDIR.parent / "bin" / "ghc")))
SNAP_INDEX = REPO / ".build" / "demo-bootlib" / "bootlib.index.json"

# Matrix JVM baseline (scripts/run_full_testsuite_matrix.py
# JVM_BASELINE_FLAGS subset the frontend accepts).
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# Pinned gap set, dependency order (TH.Lib/TH.Lift import TH.Syntax).
EXPECTED_GAP = ["GHC.Internal.TH.Syntax", "GHC.Internal.TH.Lib",
                "GHC.Internal.TH.Lift",
                "GHC.Internal.Control.Monad.IO.Class", "Data.Array.Byte"]

EXPECTED_BY_CASE = {
    "csp": {"GHC.Internal.TH.Lift", "GHC.Internal.TH.Syntax"},
    "extract": {"GHC.Internal.TH.Lib", "GHC.Internal.TH.Syntax"},
    "bytearray": {"Data.Array.Byte"},
    "t24081": {"GHC.Internal.Control.Monad.IO.Class",
               "GHC.Internal.TH.Lib", "GHC.Internal.TH.Syntax"},
    "t10620": set(),
    "t10697": set(),
}

CASES = [
    ("csp", ["th/overloaded/TH_overloaded_csp.hs"], ["-v0"]),
    ("extract", ["th/overloaded/TH_overloaded_extract.hs"], []),
    ("bytearray", ["th/Lift_ByteArray.hs"], []),
    ("t24081", ["th/should_compile/T24081/TH.hs",
                "th/should_compile/T24081/Main.hs"],
     ["-v0", "-ddump-splices", "-dsuppress-uniques"]),
    ("t10620", ["th/T10620.hs"], ["-v0"]),
    ("t10697", ["th/T10697_decided_1.hs"], ["-v0"]),
]

CORE_SAMPLES = ["GHC.Internal.Base", "GHC.Internal.Bits", "GHC.Internal.Maybe"]


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_libdir(test):
    if not LIBDIR.is_dir():
        test.skipTest("oracle libdir missing (%s): %s" % (_LIBDIR_ENV, LIBDIR))


def needs_oracle(test):
    if not ORACLE_GHC.is_file():
        test.skipTest("oracle ghc missing (%s): %s" % (_ORACLE_ENV, ORACLE_GHC))
    if not PIN_SRC.is_dir():
        test.skipTest("pinned GHC source missing: %s" % PIN_SRC)


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def needs_snapshot(test):
    if not SNAP_INDEX.is_file():
        test.skipTest("demo boot snapshot missing (.build/demo-bootlib)")


def _run(argv, cwd, timeout_s):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _load_refresh():
    spec = importlib.util.spec_from_file_location(
        "refresh_boot_archive", str(REFRESH))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _snapshot_stems():
    index = json.loads(SNAP_INDEX.read_text(encoding="utf-8"))
    return {str(r["path"]).split("/")[-1][:-len(".jstg.json")]
            for r in index["docs"]}


def _walk_modules(doc, acc):
    if isinstance(doc, dict):
        module = doc.get("module")
        if isinstance(module, str):
            acc.add(module)
        for value in doc.values():
            _walk_modules(value, acc)
    elif isinstance(doc, list):
        for value in doc:
            _walk_modules(value, acc)


def _doc_refs(doc_path):
    parsed = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    acc = set()
    _walk_modules(parsed, acc)
    acc.discard(parsed["module"]["name"])
    acc.discard(":Main")
    return acc


def _frontend_case(stage, relpaths, extras, timeout_s=600):
    for rel in relpaths:
        shutil.copy2(PIN_TESTS / rel, Path(stage) / Path(rel).name)
    jstg = Path(stage) / "jstg"
    jstg.mkdir(parents=True, exist_ok=True)
    entries = [Path(r).name for r in relpaths]
    rc, out, err = _run(
        [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
         "--jstg-out", str(jstg), "-O2", *BASELINE, *extras,
         "-no-link", "-outputdir", str(Path(stage) / "ghc"),
         "-i" + str(stage), *entries],
        stage, timeout_s)
    return rc, out, err, sorted(jstg.glob("*.jstg.json"))


def _validate(docs, timeout_s=240):
    return _run([sys.executable, "-m", "jstg2",
                 *[str(d) for d in docs]], str(REPO), timeout_s)


class BootInventoryRegressionTest(unittest.TestCase):
    """Failing-first shapes of the snapshot-absent TH inventory gap."""

    def test_regression_stage_flag_advertised(self):
        """The refresh CLI offers the staging selectors (absent pre-fix)."""
        rc, out, err = _run(
            [sys.executable, str(REFRESH), "--help"], str(REPO), 120)
        self.assertEqual(rc, 0, err[-1000:])
        for flag in ("--stage-th-support", "--stage-list", "--stage-module",
                     "--frontend"):
            self.assertIn(flag, out, "refresh --help lacks %s" % flag)

    def test_regression_gap_matches_live_refs(self):
        """Live per-case missing sets equal the pinned inventory exactly."""
        needs_frontend(self)
        needs_libdir(self)
        needs_snapshot(self)
        for _, relpaths, _ in CASES:
            needs_pinned(self, *relpaths)
        refresh = _load_refresh()
        listed = refresh.load_inventory_list(INVENTORY)
        self.assertEqual(listed, EXPECTED_GAP)
        snap = _snapshot_stems()
        self.assertEqual(len(snap), 207)
        with tempfile.TemporaryDirectory() as tmp:
            for name, relpaths, extras in CASES:
                with self.subTest(case=name):
                    stage = Path(tmp) / name
                    stage.mkdir()
                    rc, out, err, docs = _frontend_case(
                        stage, relpaths, extras)
                    self.assertEqual(rc, 0, (out or "")[-300:]
                                     + (err or "")[-1500:])
                    self.assertTrue(docs, "frontend emitted no docs")
                    # Sibling staged sources reference each other (Main
                    # -> TH); only snapshot-absent refs count as gap.
                    own = {Path(r).stem for r in relpaths}
                    missing = sorted(
                        m for d in docs for m in _doc_refs(d)
                        if m not in snap and m not in own)
                    self.assertEqual(set(missing), EXPECTED_BY_CASE[name],
                                     "%s missing refs" % name)
        gap = sorted(set().union(*EXPECTED_BY_CASE.values()))
        self.assertEqual(gap, sorted(EXPECTED_GAP))
        present, absent = refresh.plan_staging(snap, listed)
        self.assertEqual(present, [])
        self.assertEqual(absent, EXPECTED_GAP)

    def test_regression_plan_resolves_all_absent(self):
        """Every absent gap stem resolves to a real pinned source."""
        needs_oracle(self)
        refresh = _load_refresh()
        listed = refresh.load_inventory_list(INVENTORY)
        ghc_bin = ORACLE_GHC
        ghc_root = PIN_SRC
        oracle = ghc_bin.resolve().parent.parent
        gen_dirs = {lib: refresh.find_unit_gen_build(
            oracle, refresh.UNIT_FOR_LIB[lib])
            for lib in refresh.GHC_LIB_DIRS}
        want_unit = {"GHC.Internal.TH.Syntax": "ghc-internal",
                     "GHC.Internal.TH.Lib": "ghc-internal",
                     "GHC.Internal.TH.Lift": "ghc-internal",
                     "GHC.Internal.Control.Monad.IO.Class": "ghc-internal",
                     "Data.Array.Byte": "base"}
        for stem in listed:
            with self.subTest(stem=stem):
                source, srcdir, unit, origin = refresh.locate_stage_module(
                    ghc_root, gen_dirs, stem)
                self.assertTrue(source.is_file(), source)
                self.assertEqual(unit, want_unit[stem])
                self.assertEqual(origin, "source")


class BootInventoryPositiveTest(unittest.TestCase):
    """Valid inputs across the repaired boot-inventory paths."""

    def test_positive_classification(self):
        """Core stems classify core, gap stems th-support, extras extra."""
        needs_snapshot(self)
        refresh = _load_refresh()
        snap = _snapshot_stems()
        th_stems = set(refresh.load_inventory_list(INVENTORY))
        for stem in CORE_SAMPLES:
            with self.subTest(stem=stem):
                self.assertIn(stem, snap)
                self.assertEqual(
                    refresh.classify_boot_module(
                        stem, core_stems=snap, th_stems=th_stems), "core")
        for stem in EXPECTED_GAP:
            with self.subTest(stem=stem):
                self.assertNotIn(stem, snap)
                self.assertEqual(
                    refresh.classify_boot_module(
                        stem, core_stems=snap, th_stems=th_stems),
                    "th-support")
        self.assertEqual(
            refresh.classify_boot_module(
                "GHC.Internal.TH.Quote", core_stems=snap, th_stems=th_stems),
            "extra")

    def test_positive_staged_export_validates(self):
        """The full gap set exports live and validates under jstg2."""
        needs_frontend(self)
        needs_oracle(self)
        refresh = _load_refresh()
        listed = refresh.load_inventory_list(INVENTORY)
        with tempfile.TemporaryDirectory() as tmp:
            out_dir = Path(tmp) / "staged"
            out_dir.mkdir()
            log_dir = Path(tmp) / "logs"
            log_dir.mkdir()
            exported = refresh.export_staged_docs(
                frontend=FRONTEND,
                ghc_bin=ORACLE_GHC,
                ghc_root=PIN_SRC,
                out_dir=out_dir,
                stems=list(listed),
                flags=["-O1"],
                log_dir=log_dir)
            self.assertEqual(sorted(exported), sorted(listed))
            docs = [exported[stem] for stem in listed]
            for stem, doc in zip(listed, docs):
                with self.subTest(stem=stem):
                    self.assertTrue(doc.is_file(), doc)
                    parsed = json.loads(doc.read_text(encoding="utf-8"))
                    self.assertEqual(parsed["module"]["name"], stem)
            rc, out, err = _validate(docs)
            self.assertEqual(rc, 0, (out or "")[-500:] + (err or "")[-1500:])

    def test_positive_emit_gate_accepts_staged_set(self):
        """The manifest gate passes when every expected module is indexed."""
        with tempfile.TemporaryDirectory() as tmp:
            archive, index, _ = _craft_snapshot(tmp, EXPECTED_GAP)
            out = Path(tmp) / "manifest.json"
            argv = _emit_argv(archive, index, out, EXPECTED_GAP)
            rc, _, err = _run(argv, tmp, 120)
            self.assertEqual(rc, 0, err[-1500:])
            manifest = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(manifest["manifest"], "boot-archive-manifest/2")
            self.assertEqual(
                [r["path"] for r in manifest["docs"]],
                ["docs/%s.jstg.json" % stem for stem in EXPECTED_GAP])


def _craft_snapshot(tmp, stems):
    """Minimal index + archive fixture carrying exactly ``stems`` docs."""
    tmp = Path(tmp)
    docs = [{"path": "docs/%s.jstg.json" % stem,
             "sha256": "%064x" % (i + 1)} for i, stem in enumerate(stems)]
    index = tmp / "bootlib.index.json"
    index.write_text(json.dumps({"docs": docs}) + "\n", encoding="utf-8")
    archive = tmp / "boot-archive.jar"
    with zipfile.ZipFile(str(archive), "w") as handle:
        handle.writestr("META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n")
        for stem in stems:
            handle.writestr("%s.class" % stem, b"class-bytes")
            handle.writestr("%s.link.json" % stem, b"{}")
    return str(archive), str(index), stems


def _emit_argv(archive, index, out, expect_modules):
    argv = [sys.executable, str(EMIT),
            "--index-index-json", index,
            "--archive", archive,
            "--archive-sha256", "a" * 64,
            "--index-sha256", "b" * 64,
            "--frontend-sha256", "c" * 64,
            "--ghc-version", "9.14",
            "--jdk-profile", "jdk-25",
            "--writer-version", "boot-archiver-1",
            "--producer", "reference-java-bootstrap",
            "--producer-receipt-sha256", "d" * 64,
            "--producer-input", "compiler.jar=%s" % ("e" * 64),
            "--producer-input", "rts.jar=%s" % ("f" * 64),
            "--producer-input", "bcprov.jar=%s" % ("1" * 64),
            "--feature-sha256", "2" * 64,
            "--profile-key", "ghc_version=9.14"]
    for stem in expect_modules:
        argv += ["--expect-module", stem]
    return argv + ["--out", str(out)]


class BootInventoryNegativeTest(unittest.TestCase):
    """Malformed and out-of-contract inventory inputs fail closed."""

    def test_negative_unknown_module_refuses(self):
        """Unknown stems, bad shapes, and corrupt lists refuse, no writes."""
        refresh = _load_refresh()
        with tempfile.TemporaryDirectory() as tmp:
            oracle = ORACLE_GHC.resolve().parent.parent \
                if ORACLE_GHC.is_file() else Path(tmp)
            gen_dirs: dict = {}
            with self.assertRaises(SystemExit):
                refresh.locate_stage_module(
                    PIN_SRC if PIN_SRC.is_dir() else Path(tmp),
                    gen_dirs, "No.Such.Module")
            for bad in ("not a module!", "", "lowercase", "GHC..TH",
                        "GHC.Internal.TH.Syntax!"):
                with self.subTest(stem=bad), self.assertRaises(SystemExit):
                    refresh.check_module_stem(bad, "--stage-module")
            dup = Path(tmp) / "dup.txt"
            dup.write_text("GHC.Internal.TH.Syntax\n"
                           "GHC.Internal.TH.Syntax\n", encoding="utf-8")
            with self.assertRaises(SystemExit):
                refresh.load_inventory_list(dup)
            malformed = Path(tmp) / "malformed.txt"
            malformed.write_text("GHC.Internal.TH.Syntax\nbogus stem!\n",
                                 encoding="utf-8")
            with self.assertRaises(SystemExit):
                refresh.load_inventory_list(malformed)
            empty = Path(tmp) / "empty.txt"
            empty.write_text("# only a comment\n\n", encoding="utf-8")
            with self.assertRaises(SystemExit):
                refresh.load_inventory_list(empty)
            with self.assertRaises(SystemExit):
                refresh.load_inventory_list(Path(tmp) / "absent.txt")
            self.assertEqual(list(Path(tmp).glob("*.jstg.json")), [])

    def test_negative_emit_gate_refuses_missing(self):
        """A missing or duplicated expected module refuses, writing nothing."""
        with tempfile.TemporaryDirectory() as tmp:
            archive, index, _ = _craft_snapshot(
                tmp, ["GHC.Internal.TH.Syntax"])
            out = Path(tmp) / "manifest.json"
            rc, _, err = _run(
                _emit_argv(archive, index, out,
                           ["GHC.Internal.TH.Syntax", "No.Such.Module"]),
                tmp, 120)
            self.assertNotEqual(rc, 0)
            self.assertIn("No.Such.Module", err)
            self.assertFalse(out.exists())
            rc, _, err = _run(
                _emit_argv(archive, index, out,
                           ["GHC.Internal.TH.Syntax",
                            "GHC.Internal.TH.Syntax"]),
                tmp, 120)
            self.assertNotEqual(rc, 0)
            self.assertIn("duplicate", err)
            self.assertFalse(out.exists())

    def test_negative_snapshot_still_core_only(self):
        """The production snapshot is untouched: gap set still absent.

        Staging is a build/campaign step (Root-window refresh + jar
        rebuild); this change ships the support plus the plan, never a
        minted mixed snapshot.
        """
        needs_snapshot(self)
        snap = _snapshot_stems()
        self.assertEqual(snap & set(EXPECTED_GAP), set())


if __name__ == "__main__":
    unittest.main()