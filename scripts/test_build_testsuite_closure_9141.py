#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Focused tests for the GHC 9.14.1 unified-closure exact unit-ID profile.

Lightweight pure tests (fake exe scripts, fixture libdirs): positive,
negative (refusal) and legacy-regression cases for
``build_testsuite_closure`` / ``build_testsuite_closure_jar``. No real
compiler is ever invoked beyond the fake ``--numeric-version`` echo.
"""
from __future__ import annotations

import json
import re
import sys
import tempfile
import unittest
from unittest import mock
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import build_testsuite_closure as closure
import build_testsuite_closure_jar as jar

HASHES = {"base": "1a0f", "transformers": "3bed"}
VERSION_BUMP = {
    "ghc-boot": ("9.14", "9.14.1"),
    "ghc-boot-th": ("9.14", "9.14.1"),
    "ghc-heap": ("9.14", "9.14.1"),
    "ghc-experimental": ("9.1400.0", "9.1401.0"),
    "ghc": ("9.14", "9.14.1"),
}


def _split(unit: str) -> tuple[str, str]:
    name, sep, ver = unit.rpartition("-")
    if not sep or not ver[:1].isdigit():
        return unit, ""
    return name, ver


def make_libdir(root: Path, *, bump: bool, skip: str | None = None,
                version_override: dict[str, str] | None = None) -> Path:
    lib = root / "lib"
    pkgdb = lib / "package.conf.d"
    pkgdb.mkdir(parents=True)
    (pkgdb / "package.cache").write_text("", encoding="utf-8")
    (lib / "settings").write_text("settings\n", encoding="utf-8")
    units = sorted({s[1] for s in closure.CLOSURE_SPECS})
    for unit in units:
        if unit == skip:
            continue
        name, ver = _split(unit)
        if unit == "ghc-internal":
            name, ver = "ghc-internal", ("9.1401.0" if bump else "9.1400.0")
        elif bump and name in VERSION_BUMP:
            ver = VERSION_BUMP[name][1]
        if version_override and name in version_override:
            ver = version_override[name]
        exact = f"{name}-{ver}" + (f"-{HASHES.get(name, '9141')}" if bump else "")
        (pkgdb / f"{exact}.conf").write_text(
            f"name: {name}\nversion: {ver}\nid: {exact}\nkey: {exact}\n",
            encoding="utf-8")
    return lib


def make_exe(root: Path, version: str) -> Path:
    exe = root / f"ghc-{version}"
    exe.write_text(f"#!/bin/sh\necho {version}\n", encoding="utf-8")
    exe.chmod(0o755)
    return exe


def make_raw_exe(root: Path, name: str, body: str) -> Path:
    exe = root / name
    exe.write_text(body, encoding="utf-8")
    exe.chmod(0o755)
    return exe


def write_doc(path: Path, *, module: str, unit: str) -> Path:
    path.write_text(json.dumps({
        "format": "jstg", "version": "2.3-draft",
        "module": {"name": module, "unit": unit},
        "bindings": [], "interface": {"hash": "abc", "imports": []},
    }), encoding="utf-8")
    return path


class Profile9141Test(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)
        self.lib1 = make_libdir(self.root / "v1", bump=True)
        self.lib0 = make_libdir(self.root / "v0", bump=False)
        self.env1 = {"GHC_JVM_CAPTURE_LIBDIR": str(self.lib1)}

    def tearDown(self) -> None:
        self.tmp.cleanup()

    # --- positive -----------------------------------------------------
    def test_resolve_profile_9141_override(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        libdir, is_9141 = closure.resolve_producer_profile(exe, env=self.env1)
        self.assertEqual(libdir, self.lib1)
        self.assertTrue(is_9141)

    def test_resolve_profile_9140_keeps_pinned(self) -> None:
        exe = make_exe(self.root, "9.14.0")
        libdir, is_9141 = closure.resolve_producer_profile(exe, env={})
        self.assertEqual(libdir, closure._pinned_ghc_libdir())
        self.assertFalse(is_9141)

    def test_exact_unit_map(self) -> None:
        unit_map = closure.exact_unit_map(self.lib1)
        self.assertEqual(unit_map["base-4.22.0.0"], "base-4.22.0.0-1a0f")
        self.assertEqual(unit_map["transformers-0.6.1.2"],
                         "transformers-0.6.1.2-3bed")
        self.assertEqual(unit_map["ghc-heap-9.14"], "ghc-heap-9.14.1-9141")
        self.assertEqual(unit_map["ghc-experimental-9.1400.0"],
                         "ghc-experimental-9.1401.0-9141")
        self.assertEqual(unit_map["ghc-internal"], "ghc-internal")

    def test_exact_unit_map_legacy_bare_libdir(self) -> None:
        unit_map = closure.exact_unit_map(self.lib0)
        self.assertEqual(unit_map["base-4.22.0.0"], "base-4.22.0.0")
        self.assertEqual(unit_map["ghc-heap-9.14"], "ghc-heap-9.14")

    def test_doc_acceptance_exact_unit(self) -> None:
        good = write_doc(self.root / "Data.List.jstg.json",
                         module="Data.List", unit="base-4.22.0.0-1a0f")
        bare = write_doc(self.root / "Data.Char.jstg.json",
                         module="Data.Char", unit="base-4.22.0.0")
        self.assertTrue(closure._valid_unified_doc(
            good, "Data.List", expected_unit="base-4.22.0.0-1a0f"))
        self.assertFalse(closure._valid_unified_doc(
            bare, "Data.Char", expected_unit="base-4.22.0.0-1a0f"))

    def test_missing_docs_with_unit_map(self) -> None:
        closure_dir = self.root / "closure"
        closure_dir.mkdir()
        unit_map = closure.exact_unit_map(self.lib1)
        names = {"base-4.22.0.0_Data.List.jstg.json",
                 "base-4.22.0.0_Data.Char.jstg.json"}
        write_doc(closure_dir / "base-4.22.0.0_Data.List.jstg.json",
                  module="Data.List", unit="base-4.22.0.0-1a0f")
        write_doc(closure_dir / "base-4.22.0.0_Data.Char.jstg.json",
                  module="Data.Char", unit="base-4.22.0.0")
        self.assertEqual(
            closure._missing_closure_docs(closure_dir, names, unit_map),
            ["base-4.22.0.0_Data.Char.jstg.json"])

    def test_companion_doc_unit_against_map(self) -> None:
        unit_map = closure.exact_unit_map(self.lib1)
        path = write_doc(
            self.root / "base-4.22.0.0_Data.List.jstg.json",
            module="Data.List", unit="base-4.22.0.0-1a0f")
        self.assertIsNotNone(jar._doc_content_problem(path))
        self.assertIsNone(jar._doc_content_problem(path, unit_map))
        wrong = write_doc(
            self.root / "sub" / "base-4.22.0.0_Data.Char.jstg.json"
            if (self.root / "sub").mkdir() is None else self.root / "x",
            module="Data.Char", unit="base-4.22.0.0-ffff")
        self.assertIsNotNone(jar._doc_content_problem(wrong, unit_map))

    def test_opt_flags_9141(self) -> None:
        self.assertEqual(
            closure._oot_opt_flags("base-4.22.0.0", is_9141=True), ["-O2"])
        self.assertEqual(
            closure._oot_opt_flags("ghc-internal", is_9141=True), ["-O2"])
        self.assertEqual(
            closure._oot_opt_flags("base-4.22.0.0", is_9141=False), ["-O1"])
        self.assertEqual(
            closure._oot_opt_flags("bytestring-0.12.2.0", is_9141=True)[0],
            "-O2")
        self.assertEqual(
            closure._oot_opt_flags("array-0.5.8.0", is_9141=True), ["-O1"])

    def test_fingerprint_binds_selected_libdir(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        fp1 = closure.unified_producer_fingerprint(exe, self.lib1)
        fp0 = closure.unified_producer_fingerprint(exe, self.lib0)
        self.assertIsNotNone(fp1)
        self.assertNotEqual(fp1, fp0)
        with mock.patch.dict(
                "os.environ", self.env1, clear=False):
            self.assertEqual(
                closure.unified_producer_fingerprint(exe), fp1)

    # --- negative / refusal -------------------------------------------
    def test_exact_unit_map_missing_conf_refuses(self) -> None:
        lib = make_libdir(self.root / "missing", bump=True,
                          skip="transformers-0.6.1.2")
        with self.assertRaises(ValueError) as ctx:
            closure.exact_unit_map(lib)
        self.assertIn("transformers-0.6.1.2", str(ctx.exception))

    def test_exact_unit_map_version_mismatch_refuses(self) -> None:
        # 9.14.1 ships process-1.6.26.1 while the pinned source recipe
        # is process-1.6.29.0: no forgiving map, fail closed by name.
        lib = make_libdir(self.root / "procmismatch", bump=True,
                          version_override={"process": "1.6.26.1"})
        with self.assertRaises(ValueError) as ctx:
            closure.exact_unit_map(lib)
        self.assertIn("process-1.6.29.0", str(ctx.exception))
        self.assertIn("1.6.26.1", str(ctx.exception))

    def test_bad_capture_override_refuses(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        with self.assertRaises(ValueError):
            closure.resolve_producer_profile(
                exe, env={"GHC_JVM_CAPTURE_LIBDIR": str(self.root / "nope")})

    def test_9141_without_matching_libdir_refuses(self) -> None:
        # No hardcoded 9.14.1 libdir: with no CAPTURE override and no
        # ghc on PATH there is nothing to select, so fail closed.
        exe = make_exe(self.root, "9.14.1")
        with mock.patch.dict("os.environ", {"PATH": ""}, clear=False):
            with self.assertRaises(ValueError):
                closure.resolve_producer_profile(exe, env={})

    # --- probe failure triad: no silent 9.14 oracle choice ----------
    def test_probe_failure_never_selects_pinned_oracle(self) -> None:
        # Regression: garbage/empty/nonzero/missing probes used to
        # yield None and silently fall through to the pinned 9.14
        # libdir. A supplied exe that cannot answer
        # --numeric-version properly must refuse instead.
        bad_exes = [
            make_raw_exe(self.root, "ghc-ambiguous",
                         "#!/bin/sh\necho 9.14.0\necho 9.14.1\n"),
            make_raw_exe(self.root, "ghc-garbage",
                         "#!/bin/sh\necho not-a-version\n"),
            make_raw_exe(self.root, "ghc-empty", "#!/bin/sh\nexit 0\n"),
            make_raw_exe(self.root, "ghc-nonzero",
                         "#!/bin/sh\necho 9.14.0\nexit 1\n"),
            self.root / "ghc-absent",
        ]
        for exe in bad_exes:
            with self.subTest(exe=exe.name):
                with self.assertRaises(ValueError):
                    closure.exe_numeric_version(exe)
                with self.assertRaises(ValueError):
                    closure.resolve_producer_profile(exe, env={})
                # A CAPTURE override must not rescue a bad probe into
                # the legacy profile either.
                with self.assertRaises(ValueError):
                    closure.resolve_producer_profile(exe, env=self.env1)

    def test_probe_success_and_no_exe_legacy_unchanged(self) -> None:
        # Positive: supported producers keep their exact selection.
        exe0 = make_exe(self.root, "9.14.0")
        self.assertEqual(closure.exe_numeric_version(exe0), "9.14.0")
        libdir, is_9141 = closure.resolve_producer_profile(exe0, env={})
        self.assertEqual(libdir, closure._pinned_ghc_libdir())
        self.assertFalse(is_9141)
        # No-exe pure legacy callers keep the historical behaviour.
        self.assertIsNone(closure.exe_numeric_version(None))
        libdir, is_9141 = closure.resolve_producer_profile(None, env={})
        self.assertEqual(libdir, closure._pinned_ghc_libdir())
        self.assertFalse(is_9141)
        libdir, is_9141 = closure.resolve_producer_profile(
            None, env={"GHC_JVM_CAPTURE_LIBDIR": str(self.lib0)})
        self.assertEqual(libdir, self.lib0)
        self.assertFalse(is_9141)

    def test_unsupported_producer_still_refuses(self) -> None:
        exe = make_exe(self.root, "9.14.2")
        self.assertEqual(closure.exe_numeric_version(exe), "9.14.2")
        with self.assertRaises(ValueError):
            closure.resolve_producer_profile(exe, env={})

    # --- legacy regression --------------------------------------------
    def test_legacy_doc_check_unchanged(self) -> None:
        path = write_doc(self.root / "Data.List.jstg.json",
                         module="Data.List", unit="anything-1")
        self.assertTrue(closure._valid_unified_doc(path, "Data.List"))
        self.assertEqual(
            closure._missing_closure_docs(
                self.root, {"Data.List.jstg.json"}), [])


class TextIoClosureTest(unittest.TestCase):
    """471-doc preflight refusal: Parsec.Text{,.Lazy} closure documents
    import ``Data.Text.IO.readFile1`` / ``Data.Text.Lazy.IO.readFile1``
    (externals in those docs; the audit's exe-refusal stem match
    misattributes it to the ``Data.Text`` prefix). The text recipe must
    register those real modules plus their same-unit import
    ``Data.Text.Internal.IO`` under both producer profiles."""

    REQUIRED = {
        "Data.Text.IO": "text-2.1.3_Data.Text.IO.jstg.json",
        "Data.Text.Lazy.IO": "text-2.1.3_Data.Text.Lazy.IO.jstg.json",
        "Data.Text.Internal.IO":
            "text-2.1.3_Data.Text.Internal.IO.jstg.json",
    }
    # Same-unit imports of the required modules, from the pinned
    # text-2.1.3 sources (Data/Text/IO.hs, Data/Text/Lazy/IO.hs,
    # Data/Text/Internal/IO.hs); every target must also be registered.
    SAME_UNIT_IMPORTS = {
        "Data.Text.IO": {"Data.Text", "Data.Text.Internal.IO"},
        "Data.Text.Lazy.IO": {
            "Data.Text.Lazy", "Data.Text.Internal.IO",
            "Data.Text.Internal.Lazy", "Data.Text.Internal.Lazy.Fusion"},
        "Data.Text.Internal.IO": {
            "Data.Text", "Data.Text.Encoding",
            "Data.Text.Internal.Fusion", "Data.Text.Internal.Fusion.Types",
            "Data.Text.Internal.Fusion.Size", "Data.Text.Unsafe"},
    }

    def _text_specs(self) -> dict[str, tuple]:
        return {s[3]: s for s in closure.CLOSURE_SPECS
                if s[1] == "text-2.1.3"}

    # --- regression (failing-first) -----------------------------------
    def test_text_io_specs_registered(self) -> None:
        specs = self._text_specs()
        for module, filename in self.REQUIRED.items():
            with self.subTest(module=module):
                self.assertIn(module, specs)
                self.assertEqual(specs[module][0], filename)
                self.assertEqual(specs[module][2], "libraries/text")

    # --- positive ------------------------------------------------------
    def test_text_io_imports_complete_both_profiles(self) -> None:
        specs = self._text_specs()
        for module, targets in self.SAME_UNIT_IMPORTS.items():
            for target in targets:
                with self.subTest(module=module, target=target):
                    self.assertIn(target, specs)
        # Both producer profiles keep the text unit and its flags.
        self.assertEqual(
            closure._oot_opt_flags("text-2.1.3", is_9141=True),
            closure._oot_opt_flags("text-2.1.3", is_9141=False))
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            for bump, want in ((False, "text-2.1.3"),
                               (True, "text-2.1.3-9141")):
                lib = make_libdir(root / f"v{bump}", bump=bump)
                with self.subTest(bump=bump):
                    self.assertEqual(
                        closure.exact_unit_map(lib)["text-2.1.3"], want)

    # --- negative / refusal -------------------------------------------
    def test_text_canary_and_uniqueness(self) -> None:
        # No duplicate text spec filenames or modules (fail closed).
        text_all = [s for s in closure.CLOSURE_SPECS
                    if s[1] == "text-2.1.3"]
        self.assertEqual(len({s[0] for s in text_all}),
                         len({s[3] for s in text_all}))
        self.assertEqual(len(text_all),
                         len({s[0] for s in text_all}))
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            # Absent new documents, and present-but-canary-less
            # documents, both trip the whole-unit text rebuild.
            self.assertIn("text-2.1.3",
                          closure._stale_batch_units(root))
            for module, filename in self.REQUIRED.items():
                (root / filename).write_text("{}", encoding="utf-8")
            self.assertIn("text-2.1.3",
                          closure._stale_batch_units(root))
            # Documents carrying the canary binders clear the unit.
            for filename, marker in closure.OOT_REQUIRED_CONTENT[
                    "text-2.1.3"]:
                (root / filename).write_text(marker, encoding="utf-8")
            self.assertNotIn("text-2.1.3",
                             closure._stale_batch_units(root))


class RtsFlagsCensus9141Test(unittest.TestCase):
    """RTS.Flags census/marker cases for the planned lowering.

    Regression: stale censuses still pinned the RTS.Flags pair as
    absent/deferred next to GHC.Stats. Positive (+): exactly the
    real defining/facade pair is spec'd (exact +2 over the
    pre-pair census, +1 per unit, +2 expected docs), carrying the
    ``getGCFlags`` freshness marker, under both producer profiles.
    Negative (-): GHC.Stats stays separately deferred (alone or
    paired with the genuine Flags rows), and RTS.Flags modules
    under the deferred ghc-9.14 unit still offend. Behaviour over
    ``CLOSURE_SPECS`` / ``expected_unified_docs`` /
    ``_stale_batch_units`` / the deferred gate; no compiler runs.
    """

    PAIR = {("base-4.22.0.0", "GHC.RTS.Flags"),
            ("ghc-internal", "GHC.Internal.RTS.Flags")}
    ROWS = {
        ("GHC.Internal.RTS.Flags.jstg.json", "ghc-internal",
         "libraries/ghc-internal/src", "GHC.Internal.RTS.Flags"),
        ("GHC.RTS.Flags.jstg.json", "base-4.22.0.0",
         "libraries/base/src", "GHC.RTS.Flags"),
    }
    DOCS = {"GHC.Internal.RTS.Flags.jstg.json", "GHC.RTS.Flags.jstg.json"}
    STATS = {("base-4.22.0.0", "GHC.Stats"),
             ("ghc-internal", "GHC.Internal.Stats")}

    # --- regression: exact increase only from the real pair ----------
    def test_regression_flags_pair_exact_census_increase(self) -> None:
        specs = closure.CLOSURE_SPECS
        without = [s for s in specs if (s[1], s[3]) not in self.PAIR]
        self.assertEqual({s for s in specs if s[3].endswith("RTS.Flags")},
                         self.ROWS)
        self.assertEqual(len(specs) - len(without), 2)
        for unit in ("base-4.22.0.0", "ghc-internal"):
            with self.subTest(unit=unit):
                self.assertEqual(
                    sum(1 for s in specs if s[1] == unit)
                    - sum(1 for s in without if s[1] == unit), 1)
        # Defining module precedes its facade; no duplicates.
        files = [s[0] for s in specs]
        self.assertLess(files.index("GHC.Internal.RTS.Flags.jstg.json"),
                        files.index("GHC.RTS.Flags.jstg.json"))
        self.assertEqual(len(files), len(set(files)))
        # Expected docs grow by exactly the pair filenames.
        docs = closure.expected_unified_docs(
            {"GHC.Internal.Types", "GHC.Internal.CString"})
        self.assertEqual({d for d in docs if "RTS.Flags" in d}, self.DOCS)
        self.assertEqual(len(docs), 507)
        # Both producer profiles map both units exactly.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            for bump, base, internal in (
                    (False, "base-4.22.0.0", "ghc-internal"),
                    (True, "base-4.22.0.0-1a0f", "ghc-internal")):
                lib = make_libdir(root / f"v{bump}", bump=bump)
                unit_map = closure.exact_unit_map(lib)
                with self.subTest(bump=bump):
                    self.assertEqual(unit_map["base-4.22.0.0"], base)
                    self.assertEqual(unit_map["ghc-internal"], internal)

    # --- positive: marker behaviour over synthetic documents ---------
    def test_positive_flags_marker_trips_stale_unit(self) -> None:
        markers = closure.OOT_REQUIRED_CONTENT["ghc-internal"]
        self.assertIn(("GHC.Internal.RTS.Flags.jstg.json",
                       '"name":"getGCFlags"'), markers)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            grouped: dict[str, list[str]] = {}
            for filename, marker in markers:
                grouped.setdefault(filename, []).append(marker)
            for filename, parts in grouped.items():
                (root / filename).write_text("\n".join(parts),
                                             encoding="utf-8")
            self.assertNotIn("ghc-internal",
                             closure._stale_batch_units(root))
            # A stale defining document lacking getGCFlags trips the
            # whole-unit internal rebuild again.
            (root / "GHC.Internal.RTS.Flags.jstg.json").write_text(
                "{}", encoding="utf-8")
            self.assertIn("ghc-internal",
                          closure._stale_batch_units(root))

    # --- negative: Stats deferral is separate; misplacement refuses --
    def test_negative_stats_stays_deferred_and_misplaced_flags(self) -> None:
        have = {(s[1], s[3]) for s in closure.CLOSURE_SPECS}
        self.assertTrue(self.PAIR <= have)
        self.assertTrue(self.PAIR.isdisjoint(
            closure.DEFERRED_CLOSURE_MODULES))
        for ident in self.STATS:
            with self.subTest(stats=ident):
                self.assertNotIn(ident, have)
                self.assertIn(ident, closure.DEFERRED_CLOSURE_MODULES)
                row = (f"{ident[1]}.jstg.json", ident[0], "src", ident[1])
                self.assertEqual(
                    closure.deferred_closure_offenders([row]), [row])
        # Pairing Stats with the genuine Flags rows cannot launder it.
        stats_row = ("GHC.Stats.jstg.json", "base-4.22.0.0",
                     "libraries/base/src", "GHC.Stats")
        self.assertEqual(
            closure.deferred_closure_offenders(
                sorted(self.ROWS) + [stats_row]), [stats_row])
        for module in ("GHC.RTS.Flags", "GHC.Internal.RTS.Flags"):
            with self.subTest(module=module):
                row = (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                       "compiler", module)
                self.assertEqual(
                    closure.deferred_closure_offenders([row]), [row])
        self.assertEqual(closure.deferred_closure_offenders(), [])


class CompilerSubset914Test(unittest.TestCase):
    """Exact 22-module ghc-9.14 compiler closure subset.

    Behavioral triad over ``CLOSURE_SPECS`` and the deferred-unit
    gate: the twenty-one plain pinned-tree compiler modules and the
    generated Config slice share one in-tree batch. The gate refuses
    all other compiler modules. Every same-unit edge must have both
    endpoints in that set.
    No compiler is invoked.
    """

    EXPECTED_MODULES = {
        "GHC.Settings.Config",
        "GHC.SysTools.Ar", "GHC.Data.FastMutInt", "GHC.Data.FastString",
        "GHC.Data.StringBuffer", "GHC.Utils.Misc",
        "GHC.Utils.Panic.Plain", "GHC.Utils.BufHandle", "GHC.Utils.Ppr",
        "GHC.Data.Strict", "GHC.Types.SrcLoc",
        "GHC.Parser.CharClass", "GHC.Parser.Errors.Types",
        "GHC.Parser.String",
        "GHC.Cmm.Dataflow.Label", "GHC.Cmm.Dataflow.Graph",
        "GHC.Cmm.Dataflow.Block", "GHC.Cmm.Dataflow",
        "GHC.Data.Word64Map.Internal",
        "GHC.Data.Word64Map.Strict.Internal", "GHC.Data.Word64Set.Internal",
        "GHC.Utils.Containers.Internal.BitUtil",
    }
    # Same-unit imports among the twenty-one, measured from the pinned
    # compiler sources (importer -> imported). SrcLoc's remaining
    # ghc-9.14 imports (Panic/Outputable/Json) are compile-time only.
    SAME_UNIT_EDGES = {
        ("GHC.Data.FastString", "GHC.Data.FastMutInt"),
        ("GHC.Data.FastString", "GHC.Utils.Misc"),
        ("GHC.Data.FastString", "GHC.Utils.Panic.Plain"),
        ("GHC.Data.StringBuffer", "GHC.Data.FastString"),
        ("GHC.Data.StringBuffer", "GHC.Utils.Panic.Plain"),
        ("GHC.Utils.Misc", "GHC.Utils.Panic.Plain"),
        ("GHC.Utils.BufHandle", "GHC.Data.FastMutInt"),
        ("GHC.Utils.BufHandle", "GHC.Data.FastString"),
        ("GHC.Utils.Ppr", "GHC.Utils.BufHandle"),
        ("GHC.Utils.Ppr", "GHC.Data.FastString"),
        ("GHC.Utils.Ppr", "GHC.Utils.Panic.Plain"),
        ("GHC.Types.SrcLoc", "GHC.Data.Strict"),
        ("GHC.Types.SrcLoc", "GHC.Utils.Misc"),
        ("GHC.Types.SrcLoc", "GHC.Data.FastString"),
        ("GHC.Cmm.Dataflow", "GHC.Cmm.Dataflow.Graph"),
        ("GHC.Cmm.Dataflow", "GHC.Cmm.Dataflow.Label"),
        ("GHC.Cmm.Dataflow", "GHC.Cmm.Dataflow.Block"),
        ("GHC.Cmm.Dataflow.Graph", "GHC.Cmm.Dataflow.Label"),
        ("GHC.Cmm.Dataflow.Graph", "GHC.Cmm.Dataflow.Block"),
        ("GHC.Cmm.Dataflow.Label", "GHC.Data.Word64Set.Internal"),
        ("GHC.Cmm.Dataflow.Label", "GHC.Data.Word64Map.Strict.Internal"),
        ("GHC.Data.Word64Map.Strict.Internal", "GHC.Data.Word64Map.Internal"),
        ("GHC.Parser.String", "GHC.Data.StringBuffer"),
        ("GHC.Parser.String", "GHC.Parser.CharClass"),
        ("GHC.Parser.String", "GHC.Parser.Errors.Types"),
        ("GHC.Parser.Errors.Types", "GHC.Data.FastString"),
        ("GHC.Parser.Errors.Types", "GHC.Types.SrcLoc"),
    }

    def _compiler_specs(self, specs=None):
        rows = closure.CLOSURE_SPECS if specs is None else specs
        return [s for s in rows if s[1] == "ghc-9.14"]

    # --- regression (failing-first) -----------------------------------
    def test_exact_compiler_specs_registered(self) -> None:
        specs = self._compiler_specs()
        self.assertEqual({s[3] for s in specs}, self.EXPECTED_MODULES)
        self.assertEqual({s[3] for s in specs},
                         set(closure.GHC_COMPILER_CLOSURE_MODULES))
        self.assertEqual(len(specs), 22)
        for out_name, _unit, src_root, mod_name in specs:
            with self.subTest(module=mod_name):
                self.assertEqual(
                    out_name, f"ghc-9.14_{mod_name}.jstg.json")
                self.assertEqual(src_root, "compiler")
        # No duplicate filenames or modules (fail closed).
        self.assertEqual(len({s[0] for s in specs}), 22)
        self.assertEqual(len({s[3] for s in specs}), 22)
        self.assertEqual(closure.deferred_closure_offenders(), [])

    # --- positive ------------------------------------------------------
    def test_subset_batch_flags_and_profiles(self) -> None:
        # One in-tree batch (same-unit binding), pinned compiler
        # language edition, and no blanket -cpp for the unit.
        self.assertIn("ghc-9.14", closure.IN_TREE_BATCH_UNITS)
        self.assertEqual(
            closure._plain_flags("ghc-9.14"),
            ["-XGHC2021", "-XNoImplicitPrelude", "-XMonoLocalBinds"])
        self.assertNotIn("-cpp",
                         closure.OOT_EXTRA_FLAGS.get("ghc-9.14", []))
        # Other units keep their historical flags.
        self.assertEqual(
            closure._plain_flags("base-4.22.0.0"),
            ["-XHaskell2010", "-XNoImplicitPrelude"])
        self.assertEqual(closure._plain_flags("ghc-boot-9.14"),
                         ["-XHaskell2010"])
        # Every same-unit edge among the twenty-one has both endpoints
        # spec'd, and every source resolves in the pinned tree.
        spec_modules = {s[3] for s in self._compiler_specs()}
        for importer, imported in self.SAME_UNIT_EDGES:
            with self.subTest(edge=(importer, imported)):
                self.assertIn(importer, spec_modules)
                self.assertIn(imported, spec_modules)
        compiler_root = closure.PINNED_SOURCE / "compiler"
        if compiler_root.is_dir():
            for mod_name in self.EXPECTED_MODULES - {"GHC.Settings.Config"}:
                with self.subTest(module=mod_name):
                    src = closure._in_tree_module_source(
                        "ghc-9.14", compiler_root, mod_name)
                    self.assertIsNotNone(src)
                    self.assertTrue(src.is_file())
            # The compiler include dir rides the generated includes.
            self.assertIn(str(compiler_root),
                          closure._oot_generated_includes("ghc-9.14"))
        # Both producer profiles map the unit exactly.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            for bump, want in ((False, "ghc-9.14"),
                               (True, "ghc-9.14.1-9141")):
                lib = make_libdir(root / f"v{bump}", bump=bump)
                with self.subTest(bump=bump):
                    self.assertEqual(
                        closure.exact_unit_map(lib)["ghc-9.14"], want)

    # --- negative / refusal -------------------------------------------
    def test_non_subset_and_missing_edge_refused(self) -> None:
        # Any ghc-9.14 module outside the subset offends, alone.
        for module in ("GHC.Parser.Errors.Basic", "GHC.Types.Name",
                       "GHC.Prelude.Basic", "GHC.Settings.Config.Extra",
                       "GHC.Utils.Constants"):
            with self.subTest(module=module):
                row = (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                       "compiler", module)
                self.assertEqual(
                    closure.deferred_closure_offenders([row]), [row])
        # Each of the 22 alone is admitted by the gate.
        for module in sorted(self.EXPECTED_MODULES):
            with self.subTest(module=module):
                row = (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                       "compiler", module)
                self.assertEqual(
                    closure.deferred_closure_offenders([row]), [])
        # Dropping a module breaks same-unit binding: its
        # importers' edges lose their target in the spec set (fail
        # closed by exact-set inequality, never silently partial).
        # Dropping Strict breaks SrcLoc's Strict edge (T19156);
        # dropping CharClass/Errors.Types breaks String's edges
        # (the parser_unit_tests shape).
        for dropped in ("GHC.Data.FastString", "GHC.Utils.Panic.Plain",
                        "GHC.Data.Strict", "GHC.Parser.CharClass",
                        "GHC.Parser.Errors.Types"):
            with self.subTest(dropped=dropped):
                rows = [s for s in self._compiler_specs()
                        if s[3] != dropped]
                spec_modules = {s[3] for s in rows}
                broken = [(a, b) for a, b in self.SAME_UNIT_EDGES
                          if b == dropped and a in spec_modules]
                self.assertTrue(broken)
                self.assertNotEqual(spec_modules, self.EXPECTED_MODULES)

    # --- regression: T19156 SrcLoc/Strict providers -------------------
    # Pre-fix (delta119): T19156's `mkRealSrcLoc` external in
    # ghc-9.14 was unknown to production lowering because neither
    # GHC.Types.SrcLoc nor its GHC.Data.Strict dependency (Strict.Just)
    # was spec'd. Both must now be exact compiler/ rows; Strict is on
    # the independent-source branch (base imports only, no Config),
    # SrcLoc on the Config-requiring branch (Misc/Panic -> Plain).
    def test_regression_t19156_srcloc_strict_specd(self) -> None:
        by_mod = {s[3]: s for s in self._compiler_specs()}
        self.assertEqual(
            by_mod["GHC.Data.Strict"],
            ("ghc-9.14_GHC.Data.Strict.jstg.json", "ghc-9.14",
             "compiler", "GHC.Data.Strict"))
        self.assertEqual(
            by_mod["GHC.Types.SrcLoc"],
            ("ghc-9.14_GHC.Types.SrcLoc.jstg.json", "ghc-9.14",
             "compiler", "GHC.Types.SrcLoc"))
        self.assertEqual(closure.deferred_closure_offenders(), [])
        for module in ("GHC.Data.Strict", "GHC.Types.SrcLoc"):
            row = (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                   "compiler", module)
            self.assertEqual(closure.deferred_closure_offenders([row]), [])
        # Pinned sources resolve plainly; neither carries a SOURCE
        # import (the knot that sank wider compiler sets).
        compiler_root = closure.PINNED_SOURCE / "compiler"
        if compiler_root.is_dir():
            for module in ("GHC.Data.Strict", "GHC.Types.SrcLoc"):
                src = closure._in_tree_module_source(
                    "ghc-9.14", compiler_root, module)
                self.assertIsNotNone(src)
                self.assertTrue(src.is_file())
                self.assertNotIn("{-# SOURCE", src.read_text(
                    encoding="utf-8", errors="ignore"))
        # Both autogen branches, against an oracle with no generated
        # Config source: Strict alone needs no Config root, SrcLoc
        # (alone or with Strict) refuses fail-closed.
        with tempfile.TemporaryDirectory() as td:
            absent = Path(td) / "bin" / "ghc"
            with mock.patch.object(closure, "PINNED_GHC", absent):
                self.assertEqual(
                    closure._batch_autogen_flags(
                        "ghc-9.14", {"GHC.Data.Strict"}), [])
                self.assertEqual(
                    closure._batch_autogen_flags(
                        "ghc-9.14",
                        {"GHC.Data.Strict", "GHC.Data.FastMutInt",
                         "GHC.SysTools.Ar"}), [])
                for modules in ({"GHC.Types.SrcLoc"},
                                {"GHC.Types.SrcLoc", "GHC.Data.Strict"},
                                {"GHC.Types.SrcLoc", "GHC.Utils.Misc"}):
                    with self.subTest(modules=modules), \
                            self.assertRaisesRegex(
                                ValueError, "needs generated source"):
                        closure._batch_autogen_flags("ghc-9.14", modules)

    # --- regression: generated Settings.Config source wiring ---------
    # Pre-fix (8332576fd producer): the in-tree batch carried only
    # `-i<pinned compiler/>`, so Panic.Plain's generated
    # GHC.Settings.Config import was unresolved and the frontend
    # refused Panic.Plain plus every transitive importer (all but
    # FastMutInt). The batch must now carry exactly the oracle
    # global-autogen `-i` root, for ghc-9.14 only, while the emitted
    # roots stay the exact 22.
    def test_generated_settings_config_autogen_wiring(self) -> None:
        self.assertEqual(
            set(closure.GHC_COMPILER_GENERATED_DEPENDENCIES),
            {"GHC.Settings.Config"})
        # Only the explicit project-name slice is emitted.
        self.assertEqual(
            {s[3] for s in self._compiler_specs()}, self.EXPECTED_MODULES)
        self.assertIn(
            "GHC.Settings.Config",
            {s[3] for s in self._compiler_specs()})
        # No other unit gets the autogen source root.
        for unit in ("ghc-heap-9.14", "base-4.22.0.0", "ghci-9.14"):
            with self.subTest(unit=unit):
                self.assertEqual(closure._compiler_autogen_flags(unit), [])
        gen = closure._ghc_compiler_global_autogen_dir()
        if gen.is_dir():
            self.assertEqual(
                closure._compiler_autogen_flags("ghc-9.14"),
                [f"-i{gen}"])
            self.assertEqual(
                closure._ghc_compiler_missing_generated(
                    closure.GHC_COMPILER_GENERATED_DEPENDENCIES), [])
        # Synthetic oracle: present generated source admits the flag.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            cfg = (root / "stage2/build/host/aarch64-apple-darwin"
                   / "ghc-9.14/build/global-autogen"
                   / "GHC/Settings/Config.hs")
            cfg.parent.mkdir(parents=True)
            cfg.write_text("module GHC.Settings.Config where\n",
                           encoding="utf-8")
            self.assertEqual(
                closure._compiler_autogen_flags("ghc-9.14", root),
                [f"-i{closure._ghc_compiler_global_autogen_dir(root)}"])
            self.assertEqual(
                closure._ghc_compiler_missing_generated(
                    {"GHC.Settings.Config"}, root), [])

    # --- negative: missing generated source refuses fail-closed -----
    def test_missing_generated_settings_config_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            # Nothing generated under this oracle root: the admitted
            # dependency is reported missing and the batch-autogen
            # flags refuse (ValueError -> skipped spec, stamp held),
            # never a silent empty flag list.
            self.assertEqual(
                closure._ghc_compiler_missing_generated(
                    closure.GHC_COMPILER_GENERATED_DEPENDENCIES, root),
                ["GHC.Settings.Config"])
            with self.assertRaises(ValueError):
                closure._compiler_autogen_flags("ghc-9.14", root)
            # Precision: modules outside the admitted generated set
            # are not demanded, even when absent.
            self.assertEqual(
                closure._ghc_compiler_missing_generated(
                    {"GHC.Platform.Constants", "GHC.Utils.Panic.Plain"},
                    root), [])
            # A directory alone is not a source: still refused.
            cfg_dir = (root / "stage2/build/host/aarch64-apple-darwin"
                       / "ghc-9.14/build/global-autogen"
                       / "GHC/Settings/Config.hs")
            cfg_dir.mkdir(parents=True)
            with self.assertRaises(ValueError):
                closure._compiler_autogen_flags("ghc-9.14", root)

    # --- regression: cProjectVersion provider (GHC.Version) ----------
    # Pre-fix (delta117 producer): Settings.Config was wired only as a
    # compile-time source root for the subset, so Panic.Plain's JSTG
    # recorded an external GHC.Version.cProjectVersion in
    # ghc-boot-9.14 that no closure spec defined, and closure-archive
    # lowering refused it as an unknown callee. The defining
    # ghc-boot documents must now be spec'd, with the 22 roots
    # and every ordinary ghc-boot row preserved exactly.
    BOOT_SIX = {
        "GHC.Utils.Encoding", "GHC.Utils.Encoding.UTF8",
        "GHC.Serialized", "GHC.Data.SizedSeq",
        "GHC.Version", "PackageInfo_ghc_boot",
    }

    def _boot_specs(self, specs=None):
        rows = closure.CLOSURE_SPECS if specs is None else specs
        return [s for s in rows if s[1] == "ghc-boot-9.14"]

    def test_regression_cprojectversion_provider_specd(self) -> None:
        specs = self._boot_specs()
        self.assertEqual({s[3] for s in specs}, self.BOOT_SIX)
        self.assertEqual(len(specs), 6)
        self.assertEqual(len({s[0] for s in specs}), 6)
        self.assertEqual(len({s[3] for s in specs}), 6)
        # Exact identity of the two new rows; ordinary rows kept.
        by_mod = {s[3]: s for s in specs}
        self.assertEqual(
            by_mod["GHC.Version"],
            ("ghc-boot-9.14_GHC.Version.jstg.json", "ghc-boot-9.14",
             "libraries/ghc-boot", "GHC.Version"))
        self.assertEqual(
            by_mod["PackageInfo_ghc_boot"],
            ("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json",
             "ghc-boot-9.14", "libraries/ghc-boot",
             "PackageInfo_ghc_boot"))
        for mod in ("GHC.Utils.Encoding", "GHC.Utils.Encoding.UTF8",
                    "GHC.Serialized", "GHC.Data.SizedSeq"):
            with self.subTest(ordinary=mod):
                self.assertEqual(
                    by_mod[mod][0], f"ghc-boot-9.14_{mod}.jstg.json")
                self.assertEqual(by_mod[mod][2], "libraries/ghc-boot")
        self.assertEqual(
            set(closure.GHC_BOOT_GENERATED_MODULES),
            {"PackageInfo_ghc_boot"})
        # The compiler slice is distinct from the ghc-boot re-export.
        self.assertEqual(
            {s[3] for s in self._compiler_specs()}, self.EXPECTED_MODULES)
        self.assertIn(
            "GHC.Settings.Config",
            {s[3] for s in self._compiler_specs()})
        self.assertEqual(closure.deferred_closure_offenders(), [])

    # --- positive: Version/PackageInfo sources resolve ---------------
    def test_positive_ghc_boot_version_wiring(self) -> None:
        boot_root = closure.PINNED_SOURCE / "libraries/ghc-boot"
        # No other unit gets the ghc-boot autogen source root.
        for unit in ("ghc-9.14", "ghc-heap-9.14", "base-4.22.0.0"):
            with self.subTest(unit=unit):
                self.assertEqual(
                    closure._ghc_boot_autogen_flags(unit), [])
        self.assertEqual(
            closure._plain_flags("ghc-boot-9.14"), ["-XHaskell2010"])
        # Synthetic oracle: present derived PackageInfo admits the
        # flag and resolves as the ghc-boot frontend source.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            pkg = (root / "stage2/build/host/aarch64-apple-darwin"
                   / "ghc-boot-9.14/build/autogen"
                   / "PackageInfo_ghc_boot.hs")
            pkg.parent.mkdir(parents=True)
            pkg.write_text(
                "module PackageInfo_ghc_boot where\n"
                "import Data.Version (Version(..))\nimport Prelude\n"
                "version :: Version\nversion = Version [9,14] []\n",
                encoding="utf-8")
            self.assertEqual(
                closure._in_tree_module_source(
                    "ghc-boot-9.14", boot_root, "PackageInfo_ghc_boot",
                    oracle_root=root), pkg)
            self.assertEqual(
                closure._ghc_boot_missing_generated(
                    closure.GHC_BOOT_GENERATED_MODULES, root), [])
            self.assertEqual(
                closure._ghc_boot_autogen_flags("ghc-boot-9.14", root),
                [f"-i{closure._ghc_boot_generated_build_dir(root)}"])
        # Pinned Version.hs: plain source, defines cProjectVersion
        # over PackageInfo_ghc_boot.version, imports no other
        # ghc-boot module.
        if boot_root.is_dir():
            src = closure._in_tree_module_source(
                "ghc-boot-9.14", boot_root, "GHC.Version")
            self.assertIsNotNone(src)
            self.assertTrue(src.is_file())
            text = src.read_text(encoding="utf-8", errors="ignore")
            self.assertIn("module GHC.Version", text)
            self.assertIn("cProjectVersion", text)
            self.assertIn("LANGUAGE CPP", text)
            self.assertNotIn("foreign import", text)
            imps = set(re.findall(
                r"^\s*import\s+(?:qualified\s+)?([A-Za-z0-9_.]+)",
                text, re.M))
            self.assertEqual(
                imps - {"PackageInfo_ghc_boot", "Data.List",
                        "Data.Maybe", "Data.Version", "Prelude"}, set())
            self.assertIn("PackageInfo_ghc_boot", imps)
        # Real oracle: derived PackageInfo present and well-formed.
        gen = closure._ghc_boot_generated_build_dir()
        if (gen / "PackageInfo_ghc_boot.hs").is_file():
            self.assertEqual(
                closure._ghc_boot_missing_generated(
                    closure.GHC_BOOT_GENERATED_MODULES), [])
            self.assertEqual(
                closure._ghc_boot_autogen_flags("ghc-boot-9.14"),
                [f"-i{gen}"])
            src = closure._in_tree_module_source(
                "ghc-boot-9.14", boot_root, "PackageInfo_ghc_boot")
            self.assertIsNotNone(src)
            ptext = src.read_text(encoding="utf-8", errors="ignore")
            self.assertIn("module PackageInfo_ghc_boot", ptext)
            self.assertIn("version :: Version", ptext)
            self.assertNotIn("foreign import", ptext)
            pimps = set(re.findall(
                r"^\s*import\s+(?:qualified\s+)?([A-Za-z0-9_.]+)",
                ptext, re.M))
            self.assertEqual(pimps, {"Data.Version", "Prelude"})

    # --- negative: missing PackageInfo refuses fail-closed -----------
    def test_negative_missing_packageinfo_refused(self) -> None:
        boot_root = closure.PINNED_SOURCE / "libraries/ghc-boot"
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            self.assertIsNone(closure._in_tree_module_source(
                "ghc-boot-9.14", boot_root, "PackageInfo_ghc_boot",
                oracle_root=root))
            self.assertEqual(
                closure._ghc_boot_missing_generated(
                    closure.GHC_BOOT_GENERATED_MODULES, root),
                ["PackageInfo_ghc_boot"])
            with self.assertRaises(ValueError):
                closure._ghc_boot_autogen_flags("ghc-boot-9.14", root)
            # Precision: ordinary ghc-boot modules are not demanded
            # from the autogen dir, even when absent there.
            self.assertEqual(
                closure._ghc_boot_missing_generated(
                    {"GHC.Version", "GHC.Utils.Encoding"}, root), [])
            # A directory alone is not a source: still refused.
            pkg_dir = (root / "stage2/build/host/aarch64-apple-darwin"
                       / "ghc-boot-9.14/build/autogen"
                       / "PackageInfo_ghc_boot.hs")
            pkg_dir.mkdir(parents=True)
            self.assertIsNone(closure._in_tree_module_source(
                "ghc-boot-9.14", boot_root, "PackageInfo_ghc_boot",
                oracle_root=root))
            with self.assertRaises(ValueError):
                closure._ghc_boot_autogen_flags("ghc-boot-9.14", root)


    # --- regression: parser_unit_tests StringLexError providers -----
    # Pre-fix (delta124): parser_unit_tests' `shouldBe` over
    # `Either StringLexError String` refused
    # `unknown callee $fShowStringLexError` because neither
    # GHC.Parser.String nor its reachable providers were spec'd.
    # 443dbdc31 spec'd Errors.Types whole-module, which then
    # refused the closure archive on `$fEqRdrName_$c==` (derived
    # `Eq ParseContext`, whole-module link planning). Positive (+):
    # the trio are exact compiler/ rows, the canary names the two
    # StringLexError DFuns plus the Errors.Types worker String
    # delegates to, and Errors.Types is the sole sliced spec with
    # exactly the three binds Parser.String references (measured
    # over closures164: sole consumer, zero foreign ghc-9.14 refs
    # in the reachable slice). Negative (-): without the generated
    # Settings.Config source the trio refuses fail-closed.
    def test_regression_parser_unit_tests_string_providers(self) -> None:
        by_mod = {s[3]: s for s in self._compiler_specs()}
        for module in ("GHC.Parser.CharClass",
                       "GHC.Parser.Errors.Types", "GHC.Parser.String"):
            with self.subTest(module=module):
                self.assertEqual(
                    by_mod[module],
                    (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                     "compiler", module))
                row = by_mod[module]
                self.assertEqual(closure.deferred_closure_offenders([row]), [])
        self.assertEqual(closure.deferred_closure_offenders(), [])
        self.assertEqual(
            closure.OOT_REQUIRED_CONTENT["ghc-9.14"],
            [("ghc-9.14_GHC.Parser.String.jstg.json",
              '"name":"$fShowStringLexError"'),
             ("ghc-9.14_GHC.Parser.String.jstg.json",
              '"name":"$fEqStringLexError"'),
             ("ghc-9.14_GHC.Parser.Errors.Types.jstg.json",
              '"name":"$w$cshowsPrec"'),
             ("ghc-9.14_GHC.Settings.Config.jstg.json", '"name":"cProjectName"'),
             ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", '"name":"mkHooplLabel"'),
             ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", '"name":"$fEqLabel"'),
             ("ghc-9.14_GHC.Cmm.Dataflow.Graph.jstg.json", '"name":"revPostorderFrom"'),
             ("ghc-9.14_GHC.Cmm.Dataflow.jstg.json", '"name":"mkFactBase"'),
             ("ghc-9.14_GHC.Cmm.Dataflow.jstg.json", '"name":"analyzeCmmFwd"'),
             ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", '"name":"mapInsert"'),
             ("ghc-9.14_GHC.Data.Word64Map.Strict.Internal.jstg.json", '"name":"insert"'),
             ("ghc-9.14_GHC.Data.Word64Map.Internal.jstg.json", '"name":"foldlWithKey"'),
             ("ghc-9.14_GHC.Data.Word64Map.Internal.jstg.json", '"name":"Nil","ns":"v"'),
             ("ghc-9.14_GHC.Data.Word64Set.Internal.jstg.json", '"name":"Nil","ns":"v"')])
        gc_exports = frozenset({
            "getGCFlags", "statsFile", "giveStats", "maxStkSize",
            "initialStkSize", "stkChunkSize", "stkChunkBufferSize", "maxHeapSize",
            "minAllocAreaSize", "largeAllocLim", "nurseryChunkSize",
            "minOldGenSize", "heapSizeSuggestion", "heapSizeSuggestionAuto",
            "oldGenFactor", "returnDecayFactor", "pcFreeHeap", "generations",
            "squeezeUpdFrames", "compact", "compactThreshold", "sweep",
            "ringBell", "idleGCDelayTime", "doIdleGC", "heapBase",
            "allocLimitGrace", "numa", "numaMask"})
        self.assertEqual(
            closure.SLICED_CLOSURE_SEEDS,
            {"GHC.Internal.RTS.Flags": gc_exports,
             "GHC.RTS.Flags": gc_exports,
             "GHC.Parser.Errors.Types": frozenset(
                {"$tcLexErr", "$w$cshowsPrec", "LexNumEscapeRange"}),
             "GHC.Settings.Config": frozenset({"cProjectName"}),
             "GHC.Cmm.Dataflow.Label": frozenset(
                 {"mkHooplLabel", "mapLookup", "mapFromList", "setEmpty",
                  "setInsert", "setMember", "$fEqLabel", "$fShowLabel",
                  "mapEmpty", "mapInsert", "mapInsertWith", "mapFindWithDefault",
                  "mapFoldlWithKey", "lookupFact"}),
             "GHC.Cmm.Dataflow": frozenset({"mkFactBase", "analyzeCmmFwd"}),
             "GHC.Cmm.Dataflow.Graph": frozenset(
                 {"revPostorderFrom", "$fNonLocalBlock"}),
             "GHC.Data.Word64Map.Strict.Internal": frozenset(
                 {"fromList", "insert", "insertWith", "findWithDefault"}),
             "GHC.Data.Word64Map.Internal": frozenset(
                 {"Nil", "lookup", "empty", "link", "nomatch", "zero",
                  "mask", "branchMask", "natFromInt", "intFromNat", "foldlWithKey"}),
             "GHC.Data.Word64Set.Internal": frozenset(
                 {"Nil", "empty", "member", "insert"}),
             "GHC.Utils.Containers.Internal.BitUtil": frozenset(
                 {"highestBitMask", "shiftLL"})})
        compiler_root = closure.PINNED_SOURCE / "compiler"
        if compiler_root.is_dir():
            for module in ("GHC.Parser.CharClass",
                           "GHC.Parser.Errors.Types", "GHC.Parser.String"):
                with self.subTest(source=module):
                    src = closure._in_tree_module_source(
                        "ghc-9.14", compiler_root, module)
                    self.assertIsNotNone(src)
                    self.assertTrue(src.is_file())
                    text = src.read_text(encoding="utf-8", errors="ignore")
                    self.assertNotIn("{-# SOURCE", text)
                    self.assertNotIn("#include", text)
                    self.assertNotIn("primop-", text)
        # Fail-closed Config branch: each of the trio reaches
        # Panic.Plain transitively, so without the generated
        # Settings.Config source the batch flags refuse.
        with tempfile.TemporaryDirectory() as td:
            absent = Path(td) / "bin" / "ghc"
            with mock.patch.object(closure, "PINNED_GHC", absent):
                for modules in ({"GHC.Parser.String"},
                                {"GHC.Parser.CharClass"},
                                {"GHC.Parser.Errors.Types"},
                                {"GHC.Parser.CharClass",
                                 "GHC.Parser.Errors.Types",
                                 "GHC.Parser.String"}):
                    with self.subTest(modules=modules), \
                            self.assertRaisesRegex(
                                ValueError, "needs generated source"):
                        closure._batch_autogen_flags("ghc-9.14", modules)

    # --- behavioral slice triad over Errors.Types-shaped documents --
    # Synthetic producer-shaped documents (bind groups + string
    # groups + externals): the reachable closure from the three
    # Parser.String seeds is kept verbatim, the irrelevant derived
    # Eq ParseContext bind (foreign $fEqRdrName_$c==) and its
    # external are dropped, constructors/tycons/interface pass
    # through, and malformed/missing-seed documents refuse (None).
    def _errors_types_doc(self) -> dict:
        own = "GHC.Parser.Errors.Types"

        def ident(name, module=own, entity="binding", unit="ghc-9.14", ns="v"):
            return {"entity": entity, "module": module, "name": name,
                    "ns": ns, "unit": unit}

        def bind(name, refs):
            return {"binder": {"id": ident(name), "reps": ["lifted"]},
                    "rhs": {"kind": "closure", "refs": refs}}

        return {
            "version": "2.3-draft", "format": "jstg",
            "module": {"name": own, "unit": "ghc-9.14"},
            "interface": {"hash": "abc", "imports": []},
            "constructors": [{"id": ident("LexError", entity="constructor",
                                          ns="d")}],
            "tycons": [{"id": ident("LexErr", entity="tycon", ns="t")}],
            "externals": [
                {"id": ident("$fEqRdrName_$c==",
                             module="GHC.Types.Name.Reader")},
                {"id": ident("unpackAppendCString#",
                             module="GHC.Internal.CString")},
                {"id": ident("TyCon", module="GHC.Internal.Types",
                             entity="tycon")},
            ],
            "bindings": [
                {"kind": "bind", "rec": False, "binds": [
                    bind("$tcLexErr", [ident("$tcLexErr1"),
                                       ident("TyCon",
                                             module="GHC.Internal.Types",
                                             entity="tycon")]),
                    bind("$fEqParseContext_$c==",
                         [ident("$fEqRdrName_$c==",
                                module="GHC.Types.Name.Reader")]),
                    bind("$w$cshowsPrec",
                         [ident("$fShowLexErr2"),
                          ident("unpackAppendCString#",
                                module="GHC.Internal.CString")]),
                    bind("LexNumEscapeRange", []),
                ]},
                {"kind": "bind", "rec": False, "binds": [
                    bind("$tcLexErr1", [ident("$tcLexErr2")]),
                ]},
                {"kind": "string",
                 "binder": {"id": ident("$tcLexErr2"), "reps": ["addr"]},
                 "bytes": "00"},
                {"kind": "string",
                 "binder": {"id": ident("$fShowLexErr2"), "reps": ["addr"]},
                 "bytes": "01"},
                {"kind": "string",
                 "binder": {"id": ident("$unusedStr"), "reps": ["addr"]},
                 "bytes": "02"},
            ],
        }

    def _binder_names(self, doc) -> set:
        names = set()
        for group in doc["bindings"]:
            if group["kind"] == "bind":
                for bind in group["binds"]:
                    names.add(bind["binder"]["id"]["name"])
            else:
                names.add(group["binder"]["id"]["name"])
        return names

    def test_slice_reachable_bindings_behavior(self) -> None:
        doc = self._errors_types_doc()
        seeds = closure.SLICED_CLOSURE_SEEDS["GHC.Parser.Errors.Types"]
        # Regression shape: the whole document carries the
        # $fEqRdrName_$c== edge that refused closures164.
        self.assertIn("$fEqParseContext_$c==", self._binder_names(doc))
        sliced = closure._slice_reachable_bindings(doc, seeds)
        self.assertIsNotNone(sliced)
        # Positive (+): exactly the reachable closure, verbatim.
        self.assertEqual(
            self._binder_names(sliced),
            {"$tcLexErr", "$w$cshowsPrec", "LexNumEscapeRange",
             "$tcLexErr1", "$tcLexErr2", "$fShowLexErr2"})
        by_name = {}
        for group in doc["bindings"]:
            if group["kind"] == "bind":
                for bind in group["binds"]:
                    by_name[bind["binder"]["id"]["name"]] = bind
        for group in sliced["bindings"]:
            if group["kind"] == "bind":
                for bind in group["binds"]:
                    self.assertEqual(
                        bind, by_name[bind["binder"]["id"]["name"]])
        self.assertEqual(sliced["constructors"], doc["constructors"])
        self.assertEqual(sliced["tycons"], doc["tycons"])
        self.assertEqual(sliced["interface"], doc["interface"])
        ext_names = {(e["id"]["module"], e["id"]["name"])
                     for e in sliced["externals"]}
        self.assertEqual(ext_names, {
            ("GHC.Internal.CString", "unpackAppendCString#"),
            ("GHC.Internal.Types", "TyCon")})
        self.assertIsNone(closure._unified_doc_header_error(
            sliced, "GHC.Parser.Errors.Types", "ghc-9.14"))
        # Idempotent: slicing the slice changes nothing.
        again = closure._slice_reachable_bindings(sliced, seeds)
        self.assertIsNotNone(again)
        self.assertEqual(again["bindings"], sliced["bindings"])
        self.assertEqual(again["externals"], sliced["externals"])

    def test_slice_refuses_malformed_documents(self) -> None:
        seeds = closure.SLICED_CLOSURE_SEEDS["GHC.Parser.Errors.Types"]
        # Negative (-): a missing seed refuses fail-closed.
        doc = self._errors_types_doc()
        doc["bindings"] = [
            g for g in doc["bindings"]
            if not (g["kind"] == "bind" and any(
                b["binder"]["id"]["name"] == "$tcLexErr"
                for b in g["binds"]))]
        self.assertIsNone(closure._slice_reachable_bindings(doc, seeds))
        # Negative (-): malformed shapes refuse, never guess.
        for bad in (None, {}, {"module": {"name": "M"}},
                    {"module": {"name": "M"}, "bindings": "nope"},
                    {"module": {"name": "M"}, "bindings": [
                        {"kind": "bind", "binds": [{"rhs": {}}]}]},
                    {"module": {"name": "M"}, "bindings": [
                        {"kind": "mystery"}]}):
            with self.subTest(bad=repr(bad)[:40]):
                self.assertIsNone(
                    closure._slice_reachable_bindings(bad, seeds))
        # Negative (-): duplicate top-level binder names refuse.
        dup = self._errors_types_doc()
        dup["bindings"].append(
            {"kind": "string",
             "binder": {"id": {"entity": "binding",
                               "module": "GHC.Parser.Errors.Types",
                               "name": "$tcLexErr2", "ns": "v",
                               "unit": "ghc-9.14"}, "reps": ["addr"]},
             "bytes": "ff"})
        self.assertIsNone(closure._slice_reachable_bindings(dup, seeds))
        # Negative (-): empty seed set refuses.
        self.assertIsNone(closure._slice_reachable_bindings(
            self._errors_types_doc(), frozenset()))

    def _settings_config_doc(self) -> dict:
        own = "GHC.Settings.Config"

        def ident(name, module=own, entity="binding",
                  unit="ghc-9.14", ns="v"):
            return {"entity": entity, "module": module, "name": name,
                    "ns": ns, "unit": unit}

        def bind(name, refs):
            return {"binder": {"id": ident(name), "reps": ["lifted"]},
                    "rhs": {"kind": "closure", "refs": refs}}

        return {
            "version": "2.3-draft", "format": "jstg",
            "module": {"name": own, "unit": "ghc-9.14"},
            "interface": {"hash": "cfg", "imports": []},
            "constructors": [],
            "tycons": [],
            "externals": [
                {"id": ident("$fShowInt", module="GHC.Internal.Show",
                             unit="ghc-internal")},
            ],
            "bindings": [
                {"kind": "bind", "rec": False, "binds": [
                    # ghcApi's consumed bind: string-literal RHS,
                    # reachable same-module string group only.
                    bind("cProjectName",
                         [ident("$cProjectNameStr")]),
                    # Unconsumed defined binds (must be pruned).
                    bind("cStage", [ident(
                        "$fShowInt", module="GHC.Internal.Show",
                        unit="ghc-internal")]),
                    bind("cBuildPlatformString", []),
                ]},
                {"kind": "string",
                 "binder": {"id": ident("$cProjectNameStr"),
                            "reps": ["addr"]},
                 "bytes": "00"},
                {"kind": "string",
                 "binder": {"id": ident("$cStageStr"),
                            "reps": ["addr"]},
                 "bytes": "01"},
            ],
        }

    def test_regression_ghcapi_cprojectname_specd(self) -> None:
        by_mod = {s[3]: s for s in self._compiler_specs()}
        row = ("ghc-9.14_GHC.Settings.Config.jstg.json", "ghc-9.14",
               "compiler", "GHC.Settings.Config")
        self.assertEqual(by_mod["GHC.Settings.Config"], row)
        self.assertEqual(closure.deferred_closure_offenders([row]), [])
        self.assertEqual(closure.deferred_closure_offenders(), [])
        self.assertIn(
            ("ghc-9.14_GHC.Settings.Config.jstg.json",
             '"name":"cProjectName"'),
            closure.OOT_REQUIRED_CONTENT["ghc-9.14"])
        self.assertEqual(
            closure.SLICED_CLOSURE_SEEDS["GHC.Settings.Config"],
            frozenset({"cProjectName"}))
        # Positive (+): source resolves verbatim from a synthetic
        # oracle global-autogen root, for ghc-9.14 only.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            cfg = (root / "stage2/build/host/aarch64-apple-darwin"
                   / "ghc-9.14/build/global-autogen"
                   / "GHC/Settings/Config.hs")
            cfg.parent.mkdir(parents=True)
            cfg.write_text(
                'module GHC.Settings.Config where\n'
                'cProjectName = "The Glorious Glasgow Haskell '
                'Compilation System"\n', encoding="utf-8")
            src_root = Path(td) / "compiler"
            self.assertEqual(
                closure._in_tree_module_source(
                    "ghc-9.14", src_root, "GHC.Settings.Config",
                    oracle_root=root),
                cfg)
            # No other unit gets the generated routing.
            for unit in ("ghc-boot-9.14", "base-4.22.0.0"):
                with self.subTest(unit=unit):
                    self.assertEqual(
                        closure._in_tree_module_source(
                            unit, src_root, "GHC.Settings.Config",
                            oracle_root=root),
                        src_root / "GHC/Settings/Config.hs")

    def test_positive_settings_config_slice_behavior(self) -> None:
        doc = self._settings_config_doc()
        seeds = closure.SLICED_CLOSURE_SEEDS["GHC.Settings.Config"]
        # Regression shape: the whole document carries the
        # unconsumed cStage/$fShowInt edge.
        self.assertIn("cStage", self._binder_names(doc))
        sliced = closure._slice_reachable_bindings(doc, seeds)
        self.assertIsNotNone(sliced)
        # Positive (+): exactly cProjectName and its string group,
        # verbatim; unconsumed binds and the $fShowInt external go.
        self.assertEqual(self._binder_names(sliced),
                         {"cProjectName", "$cProjectNameStr"})
        original = {b["binder"]["id"]["name"]: b
                    for g in doc["bindings"] if g["kind"] == "bind"
                    for b in g["binds"]}
        for g in sliced["bindings"]:
            if g["kind"] == "bind":
                for b in g["binds"]:
                    self.assertEqual(
                        b, original[b["binder"]["id"]["name"]])
        self.assertEqual(sliced["externals"], [])
        self.assertEqual(sliced["interface"], doc["interface"])
        self.assertIsNone(closure._unified_doc_header_error(
            sliced, "GHC.Settings.Config", "ghc-9.14"))

    def test_negative_settings_config_refusals(self) -> None:
        # Negative (-): the generated module under any non-compiler
        # unit offends even though its sliced ghc-9.14 row is admitted.
        for unit in ("ghc-boot-9.14", "ghc-heap-9.14", "base-4.22.0.0"):
            with self.subTest(unit=unit):
                row = ("ghc-9.14_GHC.Settings.Config.jstg.json", unit,
                       "compiler", "GHC.Settings.Config")
                self.assertEqual(
                    closure.deferred_closure_offenders([row]), [row])
        # Negative (-): without the sliced-seed admission the
        # ghc-9.14 row itself offends (generated deps stay deferred).
        row = ("ghc-9.14_GHC.Settings.Config.jstg.json", "ghc-9.14",
               "compiler", "GHC.Settings.Config")
        with mock.patch.dict(closure.SLICED_CLOSURE_SEEDS, {}, clear=True):
            self.assertEqual(
                closure.deferred_closure_offenders([row]), [row])
        # Negative (-): missing generated source fails closed.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            self.assertIsNone(closure._in_tree_module_source(
                "ghc-9.14", root / "compiler", "GHC.Settings.Config",
                oracle_root=root))
        # Negative (-): a document lacking the seed refuses to slice.
        doc = self._settings_config_doc()
        doc["bindings"] = [
            g for g in doc["bindings"]
            if not (g["kind"] == "bind" and any(
                b["binder"]["id"]["name"] == "cProjectName"
                for b in g["binds"]))]
        self.assertIsNone(closure._slice_reachable_bindings(
            doc, closure.SLICED_CLOSURE_SEEDS["GHC.Settings.Config"]))


class GeneratedInputs(unittest.TestCase):
    def test_stamp_tracks_generated_source_bytes_and_presence(self):
        with tempfile.TemporaryDirectory() as td:
            oracle = Path(td)
            ghc = oracle / "bin/ghc"
            ghc.parent.mkdir()
            ghc.write_bytes(b"compiler")
            lib = oracle / "lib"
            lib.mkdir()
            with mock.patch.object(closure, "PINNED_GHC", ghc):
                def fingerprint():
                    value = closure.unified_producer_fingerprint(ghc, lib)
                    self.assertIsNotNone(value)
                    return value

                empty = fingerprint()
                for src in (closure._ghc_boot_generated_build_dir() / "PackageInfo_ghc_boot.hs",
                            closure._ghc_compiler_global_autogen_dir() / "GHC/Settings/Config.hs"):
                    with self.subTest(src=src.name):
                        src.parent.mkdir(parents=True)
                        src.write_bytes(b"module First where")
                        first = fingerprint()
                        self.assertNotEqual(first, empty)
                        src.write_bytes(b"module Other where")
                        self.assertNotEqual(fingerprint(), first)
                        src.write_bytes(b"module First where")
                        self.assertEqual(fingerprint(), first)
                        src.unlink()
                        self.assertEqual(fingerprint(), empty)

    def test_independent_targets_do_not_require_generated_sources(self):
        with tempfile.TemporaryDirectory() as td:
            with mock.patch.object(closure, "PINNED_GHC", Path(td) / "bin/ghc"):
                for unit, independent, dependent in (
                    (closure.GHC_COMPILER_UNIT, {"GHC.Data.FastMutInt", "GHC.SysTools.Ar", "GHC.Data.Strict"},
                     {"GHC.Data.FastString"}),
                    (closure.GHC_BOOT_UNIT, {"GHC.Utils.Encoding", "GHC.Serialized"},
                     {"GHC.Version"}),
                ):
                    self.assertEqual(closure._batch_autogen_flags(unit, independent), [])
                    with self.assertRaisesRegex(ValueError, "needs generated source"):
                        closure._batch_autogen_flags(unit, independent | dependent)

    def test_generated_roots_cannot_move_between_units(self):
        for unit, name in ((closure.GHC_BOOT_UNIT, "GHC.Settings.Config"),
                           ("base-4.22.0.0", "PackageInfo_ghc_boot")):
            spec = ("x.jstg.json", unit, "src", name)
            self.assertEqual(closure.deferred_closure_offenders([spec]), [spec])
        self.assertEqual(closure.deferred_closure_offenders(), [])


if __name__ == "__main__":
    unittest.main()
