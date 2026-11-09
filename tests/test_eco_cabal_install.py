#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WT-3 verification suite for the cabal-install ecosystem target.

Fast legs (no toolchain): unit-spec shape, module-list counts, flag
sets, slice declarations, and ``.jstg.json`` validation helpers.
Slow legs (pinned toolchain required, skipped otherwise): Layer-1 and
Cabal-syntax ``.jstg.json`` emission counts through the real
``scripts/eco_cabal_install.py`` builder, plus end-to-end JVM vertical
slices compared byte-for-byte against the native GHC 9.14 oracle
(``INV-TEST-001`` differential oracle).

Run: ``python3 -m pytest tests/test_eco_cabal_install.py`` (or
``python3 -m unittest tests.test_eco_cabal_install``).
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import eco_cabal_install as eco  # noqa: E402


def workdir() -> Path:
    return eco.default_workdir()


def toolchain_present() -> bool:
    """The pinned frontend binary required by the slow legs."""
    try:
        eco.resolve_frontend(None)
        return True
    except SystemExit:
        return False


TOOLCHAIN = toolchain_present()
needs_toolchain = unittest.skipUnless(
    TOOLCHAIN, "pinned ghc-jvm-frontend absent")


class SpecShape(unittest.TestCase):
    """Static contract of the builder specs (no toolchain needed)."""

    def test_layer1_module_counts(self) -> None:
        counts = {s.unit_id: len(s.modules) for s in eco.layer1_specs()}
        self.assertEqual(counts, {
            "pretty-1.1.3.6": 6,
            "stm-2.5.3.1": 10,
            "exceptions-0.10.11": 2,
            "filepath-1.5.4.0": 11,
            "os-string-2.0.8": 11,
            "parsec-3.1.18.0": 25,
        })
        self.assertEqual(sum(counts.values()), 65)

    def test_layer1_flags_match_cabal_extensions(self) -> None:
        specs = {s.unit_id: s for s in eco.layer1_specs()}
        self.assertIn("-XCPP", specs["pretty-1.1.3.6"].flags)
        self.assertIn("-XDeriveGeneric", specs["pretty-1.1.3.6"].flags)
        # stm must NOT carry a global Safe-dialect flag: its sources have
        # per-module {-# LANGUAGE Safe #-} pragmas that collide with
        # -XTrustworthy ("Incompatible Safe Haskell flags").
        stm_flags = specs["stm-2.5.3.1"].flags
        self.assertNotIn("-XTrustworthy", stm_flags)
        self.assertNotIn("-XSafe", stm_flags)
        self.assertIn("-XPatternGuards", specs["filepath-1.5.4.0"].flags)
        self.assertIn("-XPatternGuards", specs["os-string-2.0.8"].flags)
        self.assertIn("-XPolymorphicComponents",
                      specs["parsec-3.1.18.0"].flags)

    def test_cabal_syntax_spec(self) -> None:
        spec = eco._cabal_syntax_spec()
        self.assertEqual(spec.unit_id, "Cabal-syntax-3.17.0.0")
        self.assertEqual(len(spec.modules), 139)
        # Documented deviations: TypeFamilies is unused-but-MLB-implying
        # (omitted); ExtendedDefaultRules resolves the ambiguity sites.
        self.assertNotIn("-XTypeFamilies", spec.flags)
        self.assertIn("-XExtendedDefaultRules", spec.flags)
        self.assertIn("-fno-ignore-asserts", spec.extra_flags)

    def test_cabal_spec_excludes_glob_hazard(self) -> None:
        spec = eco._cabal_spec()
        self.assertEqual(spec.unit_id, "Cabal-3.17.0.1")
        self.assertEqual(len(spec.modules) + len(spec.excluded), 150)
        for mod in eco.GLOB_CPP_HAZARD_CLOSURE:
            self.assertNotIn(mod, spec.modules)
            self.assertIn(mod, spec.excluded)
        nocpp = eco._cabal_nocpp_spec()
        self.assertEqual(nocpp.unit_id, "Cabal-3.17.0.1")
        self.assertEqual(nocpp.out_name, "Cabal-3.17.0.1-nocpp")
        self.assertEqual(
            sorted(nocpp.modules),
            sorted(set(eco.GLOB_CPP_HAZARD_CLOSURE)
                   - set(eco.GLOB_CPP_BLOCKED)))
        self.assertNotIn("-XCPP", nocpp.flags)
        # The truly blocked pair needs CPP *and* the CPP-hazardous Glob.
        self.assertEqual(sorted(eco.GLOB_CPP_BLOCKED),
                         ["Distribution.Simple.Build",
                          "Distribution.Simple.ConfigureScript"])

    def test_solver_spec(self) -> None:
        spec = eco._solver_spec()
        self.assertEqual(spec.unit_id, "cabal-install-solver-3.17.0.0")
        # 53 listed; UnitTests.* has no present source (missing_sources,
        # never synthesized). network-uri/edit-distance shadow home, so
        # no static exclusions remain; soundness is derived at build.
        self.assertEqual(len(spec.modules), 53)
        self.assertEqual(spec.excluded, [])
        self.assertEqual(eco.SOLVER_EXCLUDE, [])
        self.assertTrue(spec.prune_roots)
        # Snapshot syntax+Cabal shadow home (interface drift); no GND
        # (taints Safe inference for shadowed edit-distance).
        self.assertNotIn("-XGeneralizedNewtypeDeriving", spec.flags)
        self.assertTrue(any("Cabal-syntax" in str(d)
                            for d in spec.src_dirs))

    def test_install_spec(self) -> None:
        spec, _listed = eco._install_lib_spec()
        self.assertEqual(spec.unit_id, "cabal-install-3.17.0.0")
        # 144 unique library modules; seeds are only the statically dead
        # roots (loop-validated; guarded imports never over-exclude).
        self.assertEqual(len(spec.modules) + len(spec.excluded), 144)
        self.assertEqual(sorted(spec.excluded),
                         sorted(eco.INSTALL_SEED_EXCLUDE))
        self.assertTrue(spec.prune_roots)
        # No -optP-include header: GHC auto-provides MIN_VERSION_* for
        # the installed deps, and a second definition aborts clang
        # under -traditional.
        self.assertIsNone(spec.opt_include)

    def test_dep_shadows(self) -> None:
        # Every shadowed sdist is pinned content in /nix/store; the
        # layouts below are asserted by ensure_dep_sources.
        self.assertEqual(set(eco.DEP_SDIST),
                         {"edit-distance-0.2.2.1", "network-uri-2.6.4.2",
                          "open-browser-0.4.0.0", "safe-exceptions-0.1.7.4"})
        for name, (tarball, _subdirs) in eco.DEP_SDIST.items():
            self.assertTrue(
                (Path("/nix/store") / tarball).is_file(), name)

    def test_shadow_hide_lists(self) -> None:
        # Hidden snapshot modules resolve to the oracle twins (never
        # synthesized): Structured (renamed Compat.Prelude.Internal) and
        # the -XCPP-fatal Glob closure + Build/ConfigureScript pair.
        self.assertIn("Distribution/Utils/Structured.hs",
                      eco.SYNTAX_SHADOW_HIDE)
        for rel in eco.CABAL_SHADOW_HIDE:
            self.assertTrue(rel.endswith(".hs"), rel)
        for mod in eco.GLOB_CPP_HAZARD_CLOSURE:
            if mod == "Distribution.Simple":
                rel = "Distribution/Simple.hs"
            elif mod.startswith("Distribution.Simple."):
                rel = ("Distribution/Simple/"
                       + mod.split(".")[-1] + ".hs")
            elif mod == "Distribution.PackageDescription.Check":
                rel = "Distribution/PackageDescription/Check.hs"
            else:
                rel = ("Distribution/PackageDescription/Check/"
                       + mod.split(".")[-1] + ".hs")
            self.assertIn(rel, eco.CABAL_SHADOW_HIDE, mod)

    def test_doc_module(self) -> None:
        self.assertEqual(eco.doc_module(Path("Main.jstg.json")), "Main")
        self.assertEqual(
            eco.doc_module(Path("Distribution.Version.jstg.json")),
            "Distribution.Version")

    def test_static_home_imports(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "A.hs").write_text(
                "module A where\nimport B\nimport Data.List\n",
                encoding="utf-8")
            table = eco.static_home_imports([root])
            self.assertEqual(table["A"], {"B", "Data.List"})

    def test_slices_reference_known_units(self) -> None:
        known = {s.unit_id for s in eco.all_specs()}
        for name, (_src, units) in eco.SLICES.items():
            for unit in units:
                self.assertIn(unit, known, f"slice {name} unit {unit}")
        self.assertEqual(set(eco.SLICES),
                         {"pretty", "filepath", "parsec", "cabal-version",
                          "cabal-versionrange", "cabal-solver",
                          "cabal-version-cli"})

    def test_slice_mains_parse_as_haskell(self) -> None:
        for name, (src, _units) in eco.SLICES.items():
            self.assertIn("module Main (main) where", src, name)
            self.assertIn("main :: IO ()", src, name)
            self.assertTrue(src.endswith("\n"), name)


class DocValidation(unittest.TestCase):
    """``validate_docs`` contract on synthetic documents (no toolchain)."""

    def _doc(self, name: str) -> dict:
        return {"module": {"name": name, "unit": "u"}, "bindings": []}

    def test_ok_missing_corrupt(self) -> None:
        import tempfile
        spec = eco.UnitSpec(unit_id="u", src_dirs=[], flags=[],
                            modules=["A", "B", "C"])
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            (out / "A.jstg.json").write_text(
                json.dumps(self._doc("A")), encoding="utf-8")
            (out / "B.jstg.json").write_text("{not json",
                                             encoding="utf-8")
            rec = eco.validate_docs(out, spec)
            self.assertEqual(rec["ok"], ["A"])
            self.assertIn("B", rec["corrupt"])
            self.assertEqual(rec["missing"], ["C"])

    def test_module_name_mismatch_is_corrupt(self) -> None:
        import tempfile
        spec = eco.UnitSpec(unit_id="u", src_dirs=[], flags=[], modules=["A"])
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            (out / "A.jstg.json").write_text(
                json.dumps(self._doc("Z")), encoding="utf-8")
            rec = eco.validate_docs(out, spec)
            self.assertEqual(rec["ok"], [])
            self.assertIn("A", rec["corrupt"])


def _unit_record(unit_id: str, out_name: str | None = None) -> dict:
    """Load one unit record from the builder's results.json."""
    results = workdir() / "results.json"
    if not results.is_file():
        self_fail = f"results.json absent; run scripts/eco_cabal_install.py"
        raise unittest.SkipTest(self_fail)
    units = json.loads(results.read_text(encoding="utf-8"))["units"]
    want = out_name or unit_id
    matches = [u for u in units
               if u["unit"] == unit_id and u.get("out_dir", u["unit"]) == want]
    if not matches:
        raise unittest.SkipTest(f"unit {unit_id}/{want} not built yet")
    return matches[0]


class Layer1Build(unittest.TestCase):
    """Layer-1 emission counts through the real builder (toolchain)."""

    @needs_toolchain
    def test_pretty(self) -> None:
        rec = _unit_record("pretty-1.1.3.6")
        self.assertEqual(rec["listed_modules"], 6)
        self.assertEqual(len(rec["emitted"]), 6)
        self.assertEqual(rec["missing_sources"], [])

    @needs_toolchain
    def test_stm(self) -> None:
        rec = _unit_record("stm-2.5.3.1")
        self.assertEqual(len(rec["emitted"]), 10)

    @needs_toolchain
    def test_exceptions(self) -> None:
        rec = _unit_record("exceptions-0.10.11")
        self.assertEqual(len(rec["emitted"]), 2)

    @needs_toolchain
    def test_filepath(self) -> None:
        rec = _unit_record("filepath-1.5.4.0")
        self.assertEqual(len(rec["emitted"]), 11)

    @needs_toolchain
    def test_os_string(self) -> None:
        rec = _unit_record("os-string-2.0.8")
        self.assertEqual(len(rec["emitted"]), 11)

    @needs_toolchain
    def test_parsec(self) -> None:
        rec = _unit_record("parsec-3.1.18.0")
        self.assertEqual(len(rec["emitted"]), 25)


class Layer2Build(unittest.TestCase):
    """Layer-2 emission counts and documented blockers (toolchain)."""

    @needs_toolchain
    def test_cabal_syntax(self) -> None:
        rec = _unit_record("Cabal-syntax-3.17.0.0")
        self.assertEqual(rec["listed_modules"], 139)
        # Exactly one module is blocked: the representation-polymorphic
        # view-pattern matcher in VersionRange.Internal (frontend
        # serialization refusal, "representation not known: binder $j").
        self.assertEqual(len(rec["emitted"]), 138)
        self.assertEqual(rec.get("unemitted"),
                         ["Distribution.Types.VersionRange.Internal"])

    @needs_toolchain
    def test_cabal_split_batches(self) -> None:
        rec = _unit_record("Cabal-3.17.0.1")
        nocpp = _unit_record("Cabal-3.17.0.1", "Cabal-3.17.0.1-nocpp")
        # -XCPP batch covers everything outside the Glob-hazard closure.
        self.assertEqual(sorted(rec["excluded_modules"]),
                         sorted(eco.GLOB_CPP_HAZARD_CLOSURE))
        # No-CPP batch covers the closure minus the CPP-needing pair.
        self.assertEqual(nocpp["excluded_modules"], [])
        self.assertEqual(nocpp["listed_modules"],
                         len(eco.GLOB_CPP_HAZARD_CLOSURE)
                         - len(eco.GLOB_CPP_BLOCKED))
        # 150 listed; the only losses are the CPP-needing pair that also
        # transitively needs the CPP-hazardous Glob module.
        total = len(rec["emitted"]) + len(nocpp["emitted"])
        self.assertEqual(total + len(eco.GLOB_CPP_BLOCKED), 150)
        self.assertEqual(rec["missing_sources"], [])
        self.assertEqual(nocpp["missing_sources"], [])

    @needs_toolchain
    def test_solver(self) -> None:
        rec = _unit_record("cabal-install-solver-3.17.0.0")
        # 53 listed; network-uri/edit-distance shadow home and snapshot
        # Cabal-syntax/Cabal shadow home (interface drift), so the only
        # loss is the unshipped UnitTests.* test source (reported,
        # never synthesized) plus the contained Internal lowering
        # refusal shared with the syntax batch.
        self.assertEqual(rec["listed_modules"], 53)
        self.assertEqual(rec["missing_sources"],
                         ["UnitTests.Distribution.Solver.Modular."
                          "MessageUtils"])
        self.assertEqual(len(rec["emitted"]), 52)
        self.assertEqual(rec.get("unemitted"), rec["missing_sources"])
        self.assertEqual(rec.get("prune_extra_excluded"), [])
        # Shadowed dep docs are kept (same batch, own unit tag).
        self.assertIn("Network.URI", rec.get("extra_docs", []))
        self.assertIn("Text.EditDistance", rec.get("extra_docs", []))

    @needs_toolchain
    def test_install_lib(self) -> None:
        rec = _unit_record("cabal-install-3.17.0.0")
        # The library stanza lists 144 unique modules (repeated under
        # exposed- and other-modules, Paths_cabal_install included).
        # 111 cannot survive the batch downsweep/typecheck offline
        # (HTTP/network/tar/zlib/crypto/regex-posix/async/random have
        # no usable offline sources; each exclusion is oracle-proven).
        # 33 live, 33 emitted, nothing unaccounted for.
        self.assertEqual(rec["listed_modules"], 33)
        self.assertEqual(len(rec["excluded_modules"]), 111)
        self.assertEqual(rec["listed_modules"]
                         + len(rec["excluded_modules"]), 144)
        self.assertEqual(rec["missing_sources"], [])
        self.assertEqual(len(rec["emitted"]), 33)
        self.assertEqual(rec.get("unemitted"), [])
        self.assertIn("Distribution.Client.Version", rec["emitted"])
        self.assertIn("Paths_cabal_install", rec["emitted"])


class VerticalSlices(unittest.TestCase):
    """End-to-end JVM slices vs the native oracle (toolchain + build)."""

    def _slice(self, name: str) -> dict:
        results = workdir() / "results.json"
        if not results.is_file():
            raise unittest.SkipTest("results.json absent")
        slices = json.loads(results.read_text(encoding="utf-8"))["slices"]
        matches = [s for s in slices if s["slice"] == name]
        if not matches:
            raise unittest.SkipTest(f"slice {name} not run yet")
        return matches[0]

    @needs_toolchain
    def test_pretty_matches(self) -> None:
        rec = self._slice("pretty")
        self.assertEqual(rec["verdict"], "MATCH", rec.get("detail"))
        self.assertEqual(rec.get("lower_refused"), [])

    @needs_toolchain
    def test_filepath_matches(self) -> None:
        rec = self._slice("filepath")
        self.assertEqual(rec["verdict"], "MATCH", rec.get("detail"))

    @needs_toolchain
    def test_parsec_matches(self) -> None:
        rec = self._slice("parsec")
        self.assertEqual(rec["verdict"], "MATCH", rec.get("detail"))

    @needs_toolchain
    def test_cabal_version_matches(self) -> None:
        rec = self._slice("cabal-version")
        self.assertEqual(rec["verdict"], "MATCH", rec.get("detail"))
        stdout = rec.get("jvm_stdout", "")
        self.assertIn("3.17.0.0", stdout)
        self.assertIn("True", stdout)

    @needs_toolchain
    def test_cabal_versionrange_isolates_blocker(self) -> None:
        # withinRange needs Distribution.Types.VersionRange.Internal,
        # which the frontend cannot serialize (representation-polymorphic
        # view-pattern matcher). The oracle leg runs; the JVM leg must
        # fail with the missing module named, not with anything else.
        rec = self._slice("cabal-versionrange")
        self.assertTrue(rec["oracle_ok"])
        self.assertEqual(rec["verdict"], "JVM_FAIL", rec.get("detail"))
        blob = json.dumps(rec)
        self.assertIn("VersionRange.Internal", blob)

    @needs_toolchain
    def test_cabal_solver_matches(self) -> None:
        # Real solver constraint construction, scope matching, and
        # pretty-printing; range evaluation is deliberately avoided
        # (blocked Internal module, see the versionrange test).
        rec = self._slice("cabal-solver")
        self.assertEqual(rec["verdict"], "MATCH", rec.get("detail"))
        stdout = rec.get("jvm_stdout", "")
        self.assertIn("cabal-install", stdout)
        self.assertIn("True", stdout)

    @needs_toolchain
    def test_cabal_version_cli_matches(self) -> None:
        # The real install-lib Version module (`cabal --version` path).
        rec = self._slice("cabal-version-cli")
        self.assertEqual(rec["verdict"], "MATCH", rec.get("detail"))
        stdout = rec.get("jvm_stdout", "")
        self.assertIn("cabal-install version 3.17.0.0", stdout)


class ResultsMerge(unittest.TestCase):
    """write_results merge rules (pure; runs in a temp dir)."""

    def _write(self, tmp: Path, units: list,
               slices: list) -> dict:
        path = eco.write_results(tmp, units, slices)
        return json.loads(path.read_text(encoding="utf-8"))

    def test_skipped_never_clobbers_terminal_verdict(self) -> None:
        # A run that could not attempt the slice (no toolchain) must
        # not wipe a previous MATCH/MISMATCH/JVM_FAIL record.
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            match = {"slice": "pretty", "verdict": "MATCH",
                     "detail": "byte-identical"}
            self._write(tmp, [], [match])
            skipped = {"slice": "pretty", "verdict": "SKIPPED",
                       "detail": "no JVM toolchain: boom"}
            merged = self._write(tmp, [], [skipped])
            rec = [s for s in merged["slices"]
                   if s["slice"] == "pretty"][0]
            self.assertEqual(rec["verdict"], "MATCH")
            # ... while a real re-attempt does replace the record.
            fail = {"slice": "pretty", "verdict": "JVM_FAIL",
                    "detail": "rts rc=1"}
            merged = self._write(tmp, [], [fail])
            rec = [s for s in merged["slices"]
                   if s["slice"] == "pretty"][0]
            self.assertEqual(rec["verdict"], "JVM_FAIL")


if __name__ == "__main__":
    unittest.main()
