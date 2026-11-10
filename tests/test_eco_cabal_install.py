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
import os
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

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

    def test_refused_marker_counts_as_missing(self) -> None:
        # A per-module lowering refusal (synthetic "<mod>.refused.txt"
        # marker, no emitted document) classifies as missing/unemitted:
        # never ok, never corrupt, and the marker is ignored.
        import tempfile
        spec = eco.UnitSpec(unit_id="u", src_dirs=[], flags=[],
                            modules=["A", "B", "C"])
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            (out / "A.jstg.json").write_text(
                json.dumps(self._doc("A")), encoding="utf-8")
            (out / "B.refused.txt").write_text(
                "representation not known: binder $j", encoding="utf-8")
            rec = eco.validate_docs(out, spec)
            self.assertEqual(rec["ok"], ["A"])
            self.assertEqual(rec["corrupt"], {})
            self.assertEqual(rec["missing"], ["B", "C"])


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
        # The representation-polymorphic view-pattern matcher in
        # VersionRange.Internal used to refuse serialization
        # ("representation not known: binder $j"); the 0-argument
        # closure binder now exports lifted, so all 139 modules emit.
        self.assertEqual(len(rec["emitted"]), 139)
        self.assertEqual(rec.get("unemitted"), [])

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
        # never synthesized). The Internal lowering refusal formerly
        # shared with the syntax batch is fixed; it is not listed here.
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
    def test_cabal_versionrange_matches(self) -> None:
        # withinRange, intersectVersionRanges, and simplifyVersionRange
        # evaluate through Distribution.Types.VersionRange.Internal,
        # whose diverging join point the frontend used to refuse
        # ("representation not known: binder $j"). The $j binder now
        # exports lifted, so the JVM leg matches the oracle byte for
        # byte.
        rec = self._slice("cabal-versionrange")
        self.assertTrue(rec["oracle_ok"])
        self.assertEqual(rec["verdict"], "MATCH", rec.get("detail"))
        stdout = rec.get("jvm_stdout", "")
        self.assertIn("False", stdout)
        self.assertIn("True", stdout)

    @needs_toolchain
    def test_cabal_solver_matches(self) -> None:
        # Real solver constraint construction, scope matching, and
        # pretty-printing; range evaluation is deliberately avoided
        # (construction only by slice design, see the versionrange
        # test for range evaluation).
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


needs_sandbox_exec = unittest.skipUnless(
    shutil.which("sandbox-exec"), "sandbox-exec absent")


class SandboxEnv(unittest.TestCase):
    """Finding 1: sanitized child environments + sandboxed programs."""

    def test_sanitized_env_strips_credentials(self) -> None:
        secrets = {
            "ECO_TEST_TOKEN": "t",
            "ECO_TEST_SECRET": "s",
            "ECO_TEST_API_KEY": "k",
            "AWS_SECRET_ACCESS_KEY": "s",
            "GITHUB_TOKEN": "g",
            "MY_PASSWORD": "p",
        }
        old = dict(os.environ)
        os.environ.update(secrets)
        os.environ["ECO_TEST_PLAIN"] = "keep"
        try:
            env = eco._sanitized_process_env()
        finally:
            os.environ.clear()
            os.environ.update(old)
        for key in secrets:
            self.assertNotIn(key, env, key)
        self.assertEqual(env.get("GHC_DAEMON"), "0")
        self.assertEqual(env.get("LC_ALL"), "C")
        self.assertEqual(env.get("ECO_TEST_PLAIN"), "keep")
        if "PATH" in old:
            self.assertEqual(env.get("PATH"), old["PATH"])

    @needs_sandbox_exec
    def test_sandboxed_program_hides_env_from_child(self) -> None:
        # The sandbox runs with jvm_sandbox's fixed environment, so a
        # secret in the parent process never reaches the child. Uses
        # /usr/bin/env (a single static binary — no exec of helpers
        # outside the readable set, unlike /bin/sh or a framework
        # python).
        with tempfile.TemporaryDirectory() as td:
            work = Path(td)
            old = os.environ.get("ECO_TEST_TOKEN")
            os.environ["ECO_TEST_TOKEN"] = "leak-me-not"
            try:
                proc = eco.run_sandboxed_program(
                    ["/usr/bin/env"],
                    cwd=work, extra_ro_paths=[str(work)],
                    extra_rw_paths=[str(work)], timeout=60)
            finally:
                if old is None:
                    del os.environ["ECO_TEST_TOKEN"]
                else:
                    os.environ["ECO_TEST_TOKEN"] = old
            self.assertEqual(proc.returncode, 0)
            self.assertNotIn(b"ECO_TEST_TOKEN", proc.stdout)
            self.assertNotIn(b"leak-me-not", proc.stdout)

    @needs_sandbox_exec
    def test_sandboxed_program_timeout_raises(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            with self.assertRaises(subprocess.TimeoutExpired):
                eco.run_sandboxed_program(
                    ["/bin/sleep", "30"],
                    cwd=Path(td), extra_ro_paths=(), extra_rw_paths=(),
                    timeout=2)

    def test_sandboxed_program_delegates_to_jvm_sandbox(self) -> None:
        # run_sandboxed_program must go through jvm_sandbox.launch with
        # reads confined to the readable set (never unsandboxed Popen).
        import jvm_sandbox
        with tempfile.TemporaryDirectory() as td:
            work = Path(td)
            rec = jvm_sandbox.Record(status=0, stdout=b"ok\n", stderr=b"",
                                     fatal_error_report=None, ended=None)
            with mock.patch.object(jvm_sandbox, "launch",
                                   return_value=rec) as launch:
                with mock.patch.object(
                        jvm_sandbox, "native_inputs",
                        return_value=[Path("/bin/cat")]):
                    proc = eco.run_sandboxed_program(
                        ["/bin/cat", str(work / "f")],
                        cwd=work, extra_ro_paths=[str(work / "extra")],
                        extra_rw_paths=[str(work)], timeout=60)
            self.assertEqual(proc.returncode, 0)
            self.assertEqual(proc.stdout, b"ok\n")
            launch.assert_called_once()
            _args, kwargs = launch.call_args
            self.assertEqual(kwargs["timeout"], 60)
            self.assertEqual(kwargs["cpu_seconds"], 60)
            self.assertIsNone(kwargs["jdk"])
            readable = [str(p) for p in kwargs["readable"]]
            self.assertIn("/bin/cat", readable)
            self.assertIn(str(work / "extra"), readable)
            self.assertIn(str(work), readable)

    def test_sandboxed_program_java_branch_uses_jdk(self) -> None:
        # A java launcher resolves its JDK from argv[0] and reads the
        # named inputs (rts, jar, posi, cwd, ...) — no native probing.
        import jvm_sandbox
        with tempfile.TemporaryDirectory() as td:
            work = Path(td)
            java = work / "jdk" / "bin" / "java"
            rec = jvm_sandbox.Record(status=0, stdout=b"", stderr=b"",
                                     fatal_error_report=None, ended=None)
            with mock.patch.object(jvm_sandbox, "launch",
                                   return_value=rec) as launch:
                with mock.patch.object(
                        jvm_sandbox, "native_inputs",
                        side_effect=AssertionError("no native probe")):
                    eco.run_sandboxed_program(
                        [str(java), "-version"],
                        cwd=work, extra_ro_paths=[str(work / "rts.jar")],
                        extra_rw_paths=[str(work)], timeout=60)
            launch.assert_called_once()
            _args, kwargs = launch.call_args
            self.assertEqual(kwargs["jdk"], java.resolve().parent.parent)
            readable = [str(p) for p in kwargs["readable"]]
            self.assertIn(str(work / "rts.jar"), readable)
            self.assertIn(str(work), readable)

    @needs_sandbox_exec
    def test_sandboxed_program_confines_reads(self) -> None:
        # A file outside the readable set is unreadable under
        # sandbox-exec, even though the parent process could read it.
        with tempfile.TemporaryDirectory() as td:
            work = Path(td)
            outside = Path("/tmp/eco-cabal-install-probe-secret.txt")
            outside.write_text("topsecret-outside\n", encoding="utf-8")
            try:
                proc = eco.run_sandboxed_program(
                    ["/bin/cat", str(outside)],
                    cwd=work, extra_ro_paths=[str(work)],
                    extra_rw_paths=[str(work)], timeout=60)
            finally:
                outside.unlink(missing_ok=True)
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn(b"topsecret-outside", proc.stdout)

    def test_native_oracle_compiles_then_runs_sandboxed(self) -> None:
        # Step A compiles the slice Main to a standalone binary with
        # the oracle ghc (unsandboxed _run_compiler); step B executes
        # just that binary under run_sandboxed_program (native_inputs
        # allowlist the linked dylibs). ghc itself never runs sandboxed.
        with tempfile.TemporaryDirectory() as td:
            staging = Path(td) / "staging"
            seen_compile: dict = {}
            seen_run: dict = {}
            oracle_bin = staging / "oracle-bin"

            def fake_compile(argv, *, cwd, timeout):
                seen_compile.update(argv=list(argv), cwd=cwd,
                                    timeout=timeout)
                oracle_bin.write_bytes(b"fake-macho")
                return subprocess.CompletedProcess(argv, 0, "", "")

            def fake_run(argv, *, cwd, extra_ro_paths, extra_rw_paths,
                         timeout):
                seen_run.update(argv=list(argv), cwd=cwd,
                                extra_ro_paths=extra_ro_paths,
                                extra_rw_paths=extra_rw_paths,
                                timeout=timeout)
                return subprocess.CompletedProcess(argv, 0, b"ok\n", b"")

            with mock.patch.object(eco, "_run_compiler",
                                   side_effect=fake_compile):
                with mock.patch.object(eco, "run_sandboxed_program",
                                       side_effect=fake_run):
                    ok, out, detail = eco.native_oracle_output(
                        "main = return ()\n", staging, idirs=["/fake/idir"])
            self.assertTrue(ok)
            self.assertEqual(out, b"ok\n")
            self.assertEqual(detail, "")
            # Compile leg: oracle ghc with -outputdir/-o, no --run,
            # sanitized-env compiler timeout.
            self.assertEqual(seen_compile["argv"][0], str(eco.ORACLE_GHC))
            self.assertNotIn("--run", seen_compile["argv"])
            self.assertIn("-outputdir", seen_compile["argv"])
            self.assertIn("-o", seen_compile["argv"])
            self.assertIn(str(oracle_bin.resolve()),
                            seen_compile["argv"])
            self.assertIn("-i/fake/idir", seen_compile["argv"])
            # The standalone link carries the oracle's own Nix store
            # lib dirs (notably libiconv) on the search path.
            for libdir in eco._oracle_link_lib_dirs():
                self.assertIn(f"-L{libdir}", seen_compile["argv"])
            self.assertEqual(Path(seen_compile["cwd"]), staging.resolve())
            self.assertEqual(seen_compile["timeout"], eco.ORACLE_TIMEOUT)
            # Execute leg: only the standalone binary, sandboxed.
            self.assertEqual(seen_run["argv"],
                             [str(oracle_bin.resolve())])
            self.assertEqual(Path(seen_run["cwd"]), staging.resolve())
            self.assertEqual(seen_run["extra_ro_paths"],
                             [str(staging.resolve())])
            self.assertEqual(seen_run["timeout"], eco.ORACLE_TIMEOUT)

    def test_native_oracle_compile_failure_maps(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            staging = Path(td) / "s"

            def fail(argv, *, cwd, timeout):
                return subprocess.CompletedProcess(argv, 1, "",
                                                   "compile boom")

            def must_not_run(*args, **kwargs):
                raise AssertionError("sandbox must not run a failed build")

            with mock.patch.object(eco, "_run_compiler",
                                   side_effect=fail):
                with mock.patch.object(eco, "run_sandboxed_program",
                                       side_effect=must_not_run):
                    ok, out, detail = eco.native_oracle_output(
                        "main = return ()\n", staging)
            self.assertFalse(ok)
            self.assertEqual(out, b"")
            self.assertIn("compile rc=1", detail)
            self.assertIn("compile boom", detail)

    def test_native_oracle_timeout_maps(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            def boom(*args, **kwargs):
                raise subprocess.TimeoutExpired("ghc", 5)

            with mock.patch.object(eco, "_run_compiler",
                                   side_effect=boom):
                with mock.patch.object(eco, "run_sandboxed_program",
                                       side_effect=AssertionError(
                                           "no binary to run")):
                    ok, out, detail = eco.native_oracle_output(
                        "main = return ()\n", Path(td) / "s")
            self.assertFalse(ok)
            self.assertEqual(out, b"")
            self.assertIn("timeout", detail)

    def test_native_oracle_run_timeout_maps(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            staging = Path(td) / "s"

            def fake_compile(argv, *, cwd, timeout):
                (staging / "oracle-bin").write_bytes(b"fake-macho")
                return subprocess.CompletedProcess(argv, 0, "", "")

            def boom(*args, **kwargs):
                raise subprocess.TimeoutExpired("oracle-bin", 5)

            with mock.patch.object(eco, "_run_compiler",
                                   side_effect=fake_compile):
                with mock.patch.object(eco, "run_sandboxed_program",
                                       side_effect=boom):
                    ok, out, detail = eco.native_oracle_output(
                        "main = return ()\n", staging)
            self.assertFalse(ok)
            self.assertEqual(out, b"")
            self.assertIn("timeout", detail)

    def test_native_oracle_resolves_relative_staging(self) -> None:
        # A relative staging path (``--workdir .build/...``) must not
        # double-prefix: ``staging / \"Main.hs\"`` is relative while
        # ``_run_compiler(cwd=staging)`` runs inside staging.
        with tempfile.TemporaryDirectory() as td:
            prev = os.getcwd()
            os.chdir(td)
            try:
                rel = Path(
                    ".build/eco-cabal-install/slices/pretty/native")
                seen_compile: dict = {}
                seen_run: dict = {}

                def fake_compile(argv, *, cwd, timeout):
                    seen_compile.update(argv=list(argv), cwd=cwd,
                                        timeout=timeout)
                    args = list(argv)
                    out = Path(args[args.index("-o") + 1])
                    out.write_bytes(b"fake-macho")
                    return subprocess.CompletedProcess(argv, 0, "", "")

                def fake_run(argv, *, cwd, extra_ro_paths,
                             extra_rw_paths, timeout):
                    seen_run.update(argv=list(argv), cwd=cwd,
                                    timeout=timeout)
                    return subprocess.CompletedProcess(
                        argv, 0, b"ok\n", b"")

                with mock.patch.object(eco, "_run_compiler",
                                       side_effect=fake_compile):
                    with mock.patch.object(eco, "run_sandboxed_program",
                                           side_effect=fake_run):
                        ok, out, detail = eco.native_oracle_output(
                            "main = return ()\n", rel)
                self.assertTrue(ok, detail)
                self.assertEqual(out, b"ok\n")
                src = Path(seen_compile["argv"][-1])
                self.assertTrue(src.is_absolute(), seen_compile["argv"])
                self.assertTrue(src.is_file(), src)
                self.assertEqual(Path(seen_compile["cwd"]) / src, src)
                self.assertEqual(Path(seen_compile["cwd"]),
                                 rel.resolve())
            finally:
                os.chdir(prev)

    def test_emit_main_doc_resolves_relative_staging(self) -> None:
        # Same relative-staging contract for the frontend leg: every
        # path the frontend consumes must already be absolute.
        with tempfile.TemporaryDirectory() as td:
            prev = os.getcwd()
            os.chdir(td)
            try:
                rel = Path(".build/eco-cabal-install/slices/pretty/jvm")
                rel_idir = Path(".build/eco-cabal-install/idr")
                (rel_idir).mkdir(parents=True, exist_ok=True)
                seen: dict = {}

                def fake(argv, *, timeout):
                    seen["argv"] = list(argv)
                    args = list(argv)
                    out = Path(args[args.index("--jstg-out") + 1])
                    out.mkdir(parents=True, exist_ok=True)
                    (out / "Main.jstg.json").write_text(
                        json.dumps({"schema_version": "1.0.0",
                                    "module": "Main",
                                    "unit_id": "main",
                                    "binds": []}),
                        encoding="utf-8")
                    return subprocess.CompletedProcess(argv, 0, "", "")

                with mock.patch.object(eco, "_run_compiler",
                                       side_effect=fake):
                    doc, detail = eco.emit_main_doc(
                        Path("fake-frontend"), "main = return ()\n",
                        rel, idirs=[str(rel_idir)])
                self.assertIsNotNone(doc, detail)
                argv = seen["argv"]
                jstg_out = Path(argv[argv.index("--jstg-out") + 1])
                self.assertTrue(jstg_out.is_absolute(), argv)
                obj_dir = Path(argv[argv.index("-outputdir") + 1])
                self.assertTrue(obj_dir.is_absolute(), argv)
                main_hs = Path(argv[-1])
                self.assertTrue(main_hs.is_absolute(), argv)
                self.assertTrue(main_hs.is_file(), main_hs)
                i_args = [a[2:] for a in argv if a.startswith("-i")]
                self.assertTrue(i_args, argv)
                for idir in i_args:
                    self.assertTrue(Path(idir).is_absolute(), argv)
            finally:
                os.chdir(prev)

    def test_run_rts_uses_sandbox(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            rundir = Path(td)
            jar = rundir / "p.jar"
            jar.write_bytes(b"jar")
            seen: dict = {}

            def fake(argv, *, cwd, extra_ro_paths, extra_rw_paths,
                     timeout):
                seen.update(argv=argv, cwd=cwd, timeout=timeout)
                return subprocess.CompletedProcess(argv, 0, b"out\n", b"")

            with mock.patch.object(eco, "run_sandboxed_program",
                                   side_effect=fake):
                rc, out, err = eco.run_rts("java", "rts.jar", "bc.jar",
                                           "posi", jar, "Main.main",
                                           rundir)
            self.assertEqual((rc, out, err), (0, b"out\n", ""))
            self.assertEqual(seen["cwd"], rundir)
            self.assertIn("ghcjvm.rts.Main", seen["argv"])


class DriverSessionCleanup(unittest.TestCase):
    """Finding 2: failed startup never leaks the JVM; stop reaps the group."""

    @staticmethod
    def _sleep_proc() -> "subprocess.Popen[bytes]":
        return subprocess.Popen(
            ["sleep", "30"], stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            start_new_session=True)

    def test_stop_reaps_live_group(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            driver = eco.BatchDriver(Path(td))
            proc = self._sleep_proc()
            driver.proc = proc
            driver.stop()
            self.assertIsNone(driver.proc)
            self.assertIsNotNone(proc.poll())

    def test_stop_without_proc_is_noop(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            eco.BatchDriver(Path(td)).stop()  # must not raise

    def _start_failure_reaps(self, **readline_mock) -> None:
        real_popen = subprocess.Popen
        procs: list = []

        def fake_popen(*args, **kwargs):
            proc = real_popen(
                ["sleep", "30"], stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                start_new_session=True)
            procs.append(proc)
            return proc

        with tempfile.TemporaryDirectory() as td:
            driver = eco.BatchDriver(Path(td))
            with mock.patch.object(eco.subprocess, "Popen",
                                   side_effect=fake_popen):
                with mock.patch.object(eco.BatchDriver, "_readline",
                                       **readline_mock):
                    with self.assertRaises(RuntimeError):
                        driver.start()
            self.assertIsNone(driver.proc)
        self.assertEqual(len(procs), 1)
        self.assertIsNotNone(procs[0].poll())

    def test_failed_start_calls_stop(self) -> None:
        self._start_failure_reaps(
            side_effect=RuntimeError("driver read timed out"))

    def test_non_ready_line_calls_stop(self) -> None:
        self._start_failure_reaps(
            return_value='{"event": "oops", "message": "boom"}')

    def test_stop_kills_descendant_after_leader_exit(self) -> None:
        # A leader that spawns a background sleeper in the same session
        # and exits at once (bad READY banner) must not leak the
        # descendant: stop() reaps the whole group unconditionally.
        real_popen = subprocess.Popen
        procs: list = []

        def fake_popen(*args, **kwargs):
            proc = real_popen(
                ["bash", "-c", "sleep 300 & exit 0"],
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL, start_new_session=True)
            procs.append(proc)
            return proc

        with tempfile.TemporaryDirectory() as td:
            driver = eco.BatchDriver(Path(td))
            with mock.patch.object(eco.subprocess, "Popen",
                                   side_effect=fake_popen):
                with mock.patch.object(
                        eco.BatchDriver, "_readline",
                        return_value='{"event": "oops"}'):
                    with self.assertRaises(RuntimeError):
                        driver.start()
            self.assertIsNone(driver.proc)
        self.assertEqual(len(procs), 1)
        pgid = procs[0].pid
        deadline = time.monotonic() + 5
        while True:
            try:
                os.killpg(pgid, 0)
            except (ProcessLookupError, PermissionError):
                break
            if time.monotonic() > deadline:
                self.fail("background descendant survived stop()")
            time.sleep(0.05)
        self.assertIsNotNone(procs[0].poll())

    def test_run_compiler_timeout_kills_descendant_after_leader_exits(
            self) -> None:
        # The session leader may exit at once while a descendant holds
        # the pipe open (so the pgid cannot be resolved from the gone
        # leader pid): the timeout cleanup must still reap the whole
        # group via proc.pid.
        real_popen = subprocess.Popen
        procs: list = []

        def fake_popen(*args, **kwargs):
            proc = real_popen(*args, **kwargs)
            procs.append(proc)
            return proc

        with mock.patch.object(eco.subprocess, "Popen",
                               side_effect=fake_popen):
            with self.assertRaises(subprocess.TimeoutExpired):
                eco._run_compiler(
                    ["/bin/sh", "-c", "/bin/sleep 5 & exit 0"],
                    timeout=0.2)
        self.assertEqual(len(procs), 1)
        pgid = procs[0].pid
        deadline = time.monotonic() + 5
        while True:
            try:
                os.killpg(pgid, 0)
            except ProcessLookupError:
                break
            except PermissionError:
                break
            if time.monotonic() > deadline:
                self.fail("background descendant survived _run_compiler()")
            time.sleep(0.05)
        with self.assertRaises(ProcessLookupError):
            os.killpg(pgid, 0)
        self.assertIsNotNone(procs[0].poll())


def _legacy_doc(name: str, unit: str) -> str:
    return json.dumps({"module": {"name": name, "unit": unit},
                       "bindings": []})


class FailedRebuild(unittest.TestCase):
    """Finding 3: a failed --rebuild never retains stale docs as emitted."""

    @staticmethod
    def _spec(srcdir: Path) -> "eco.UnitSpec":
        return eco.UnitSpec(unit_id="U", src_dirs=[srcdir], flags=[],
                            modules=["A", "B"])

    def _seed(self, workdir: Path, srcdir: Path) -> None:
        srcdir.mkdir(parents=True, exist_ok=True)
        (srcdir / "A.hs").write_text("module A where\n",
                                     encoding="utf-8")
        (srcdir / "B.hs").write_text("module B where\n",
                                     encoding="utf-8")
        out = workdir / "jstg" / "U"
        out.mkdir(parents=True, exist_ok=True)
        (out / "A.jstg.json").write_text(_legacy_doc("A", "U"),
                                         encoding="utf-8")
        (out / "B.jstg.json").write_text(_legacy_doc("B", "U"),
                                         encoding="utf-8")

    def test_failed_rebuild_drops_stale_docs(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            srcdir = workdir / "src"
            self._seed(workdir, srcdir)
            fail = workdir / "fail-frontend.py"
            fail.write_text("#!/usr/bin/env python3\n"
                            "raise SystemExit(1)\n",
                            encoding="utf-8")
            fail.chmod(0o755)
            rec = eco.compile_unit(fail,
                                   self._spec(srcdir),
                                   workdir, rebuild=True)
            self.assertNotEqual(rec["rc"], 0)
            self.assertEqual(sorted(rec["emitted"]), [])  # type: ignore[arg-type]
            self.assertEqual(sorted(rec["unemitted"]),  # type: ignore[arg-type]
                             ["A", "B"])
            self.assertFalse(rec["skipped"])
            out = workdir / "jstg" / "U"
            self.assertEqual(list(out.glob("*.jstg.json")), [])
            retained = workdir / "retained-prev" / "U"
            self.assertTrue((retained / "A.jstg.json").is_file())
            self.assertTrue((retained / "B.jstg.json").is_file())
            # A subsequent build must not treat the unit as skipped.
            self.assertFalse(eco.up_to_date(out, self._spec(srcdir)))

    def test_failed_run_archives_stale_docs_without_rebuild(self) -> None:
        # An incomplete unit (rebuild=False) whose stale A.jstg.json
        # survives a failed frontend run must not report A as emitted:
        # compilation ran, so prior docs move to retained-prev first.
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            srcdir = workdir / "src"
            srcdir.mkdir(parents=True, exist_ok=True)
            (srcdir / "A.hs").write_text("module A where\n",
                                         encoding="utf-8")
            (srcdir / "B.hs").write_text("module B where\n",
                                         encoding="utf-8")
            out = workdir / "jstg" / "U"
            out.mkdir(parents=True, exist_ok=True)
            (out / "A.jstg.json").write_text(_legacy_doc("A", "U"),
                                             encoding="utf-8")
            fail = workdir / "fail-frontend.py"
            fail.write_text("#!/usr/bin/env python3\n"
                            "raise SystemExit(1)\n",
                            encoding="utf-8")
            fail.chmod(0o755)
            rec = eco.compile_unit(fail,
                                   self._spec(srcdir),
                                   workdir, rebuild=False)
            self.assertNotEqual(rec["rc"], 0)
            self.assertEqual(sorted(rec["emitted"]), [])  # type: ignore[arg-type]
            self.assertEqual(sorted(rec["unemitted"]),  # type: ignore[arg-type]
                             ["A", "B"])
            self.assertFalse(rec["skipped"])
            self.assertEqual(list(out.glob("*.jstg.json")), [])
            retained = workdir / "retained-prev" / "U"
            self.assertTrue((retained / "A.jstg.json").is_file())

    def test_successful_rebuild_publishes_fresh_docs(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            srcdir = workdir / "src"
            self._seed(workdir, srcdir)
            fake = workdir / "fake-frontend.py"
            fake.write_text(
                "#!/usr/bin/env python3\n"
                "import json,sys\n"
                "from pathlib import Path\n"
                "out = Path(sys.argv[sys.argv.index('--jstg-out') + 1])\n"
                "for mod in ('A', 'B'):\n"
                "    (out / f'{mod}.jstg.json').write_text(json.dumps(\n"
                "        {'schema_version': '1.0.0', 'module': mod,\n"
                "         'unit_id': 'U', 'binds': []}))\n",
                encoding="utf-8")
            fake.chmod(0o755)
            rec = eco.compile_unit(fake, self._spec(srcdir),
                                   workdir, rebuild=True)
            self.assertEqual(rec["rc"], 0)
            self.assertEqual(sorted(rec["emitted"]),  # type: ignore[arg-type]
                             ["A", "B"])
            self.assertEqual(sorted(rec["unemitted"]),  # type: ignore[arg-type]
                             [])
            out = workdir / "jstg" / "U"
            self.assertTrue(eco.up_to_date(out, self._spec(srcdir)))


class FreshAllUnits(unittest.TestCase):
    """Finding 4: fresh `all` runs make unit records available to slices."""

    @staticmethod
    def _rec() -> dict:
        return {"unit": "cabal-install-solver-3.17.0.0",
                "out_dir": "cabal-install-solver-3.17.0.0",
                "needs_home_sources": True,
                "src_dirs": ["/fake/solver-src"],
                "flags": ["-XFakeFlag"]}

    def test_run_slice_uses_in_memory_records(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            # A fresh sidecar matching the run provenance, so the new
            # provenance gate lets the slice reach the oracle leg.
            prov = eco.collect_provenance()
            unit_dir = workdir / "jstg" / "cabal-install-solver-3.17.0.0"
            unit_dir.mkdir(parents=True, exist_ok=True)
            (unit_dir / ".provenance.json").write_text(
                json.dumps(prov, indent=1, sort_keys=True) + "\n",
                encoding="utf-8")
            seen: dict = {}

            def fake_oracle(main_src, staging, idirs=None, flags=None):
                seen.update(idirs=list(idirs or []),
                            flags=list(flags or []))
                return True, b"hi\n", ""

            with mock.patch.object(eco, "native_oracle_output",
                                   side_effect=fake_oracle):
                with mock.patch.object(eco, "emit_main_doc",
                                       return_value=(None, "no frontend")):
                    rec = eco.run_slice(
                        Path("unused-frontend"), workdir, "s",
                        "module Main (main) where\n"
                        "main :: IO ()\n"
                        "main = return ()\n",
                        ["cabal-install-solver-3.17.0.0"], None,
                        "no driver", unit_records=[self._rec()],
                        provenance=prov)
            self.assertIn("/fake/solver-src", seen["idirs"])
            self.assertIn("-XFakeFlag", seen["flags"])
            self.assertEqual(rec["verdict"], "JVM_FAIL")

    def test_run_slices_passes_units_through(self) -> None:
        seen: dict = {}

        def fake_run_slice(frontend, workdir, name, main_src, units,
                           driver, driver_error="", unit_records=None,
                           provenance=None):
            seen[name] = unit_records
            return {"slice": name, "verdict": "SKIPPED", "detail": "x"}

        with tempfile.TemporaryDirectory() as td:
            with mock.patch.object(eco, "run_slice",
                                   side_effect=fake_run_slice):
                eco.run_slices(Path("unused-frontend"), Path(td), None,
                               only=["pretty"], units=[self._rec()])
        self.assertEqual(seen.get("pretty"), [self._rec()])

    def test_main_all_persists_units_before_slices(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            observed: dict = {}
            builds = [[self._rec()], []]

            def fake_build_all(frontend, wd, only=None, rebuild=False,
                               provenance=None, build_root=None):
                return builds.pop(0) if builds else []

            def fake_run_slices(frontend, wd, build_root, only=None,
                                units=None, provenance=None):
                observed["units_arg"] = units
                observed["results_at_entry"] = json.loads(
                    (wd / "results.json").read_text(encoding="utf-8"))
                return []

            with mock.patch.object(eco, "build_all",
                                   side_effect=fake_build_all):
                with mock.patch.object(eco, "run_slices",
                                       side_effect=fake_run_slices):
                    with mock.patch.object(eco, "resolve_frontend",
                                           return_value=Path("unused-frontend")):
                        with mock.patch.object(eco, "resolve_build_root",
                                               return_value=None):
                            rc = eco.main(["all", "--workdir",
                                           str(workdir), "--frontend",
                                           "unused-frontend"])
            self.assertEqual(rc, 0)
            self.assertEqual(observed["units_arg"], [self._rec()])
            disk_units = observed["results_at_entry"]["units"]
            self.assertEqual(len(disk_units), 1)
            self.assertEqual(disk_units[0]["unit"],
                             "cabal-install-solver-3.17.0.0")


class ProvenanceAndDocValidity(unittest.TestCase):
    """Finding 5: provenance binding + strict .jstg.json validity."""

    def _doc(self, path: Path, payload: object) -> Path:
        if isinstance(payload, str):
            path.write_text(payload, encoding="utf-8")
        else:
            path.write_text(json.dumps(payload), encoding="utf-8")
        return path

    def test_valid_schema_shape(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            path = self._doc(
                Path(td) / "A.jstg.json",
                {"schema_version": "1.0.0", "module": "A",
                 "unit_id": "U", "binds": []})
            self.assertTrue(eco._existing_jstg_valid(path, "A", "U"))
            self.assertTrue(eco._existing_jstg_valid(path, "A"))
            path2 = self._doc(
                Path(td) / "B.jstg.json",
                {"schema_version": "1.4.2", "module": "B",
                 "unit_id": "U", "binds": []})
            self.assertTrue(eco._existing_jstg_valid(path2, "B", "U"))

    def test_valid_legacy_frontend_shape(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            path = self._doc(
                Path(td) / "A.jstg.json",
                {"module": {"name": "A", "unit": "U"}, "bindings": []})
            self.assertTrue(eco._existing_jstg_valid(path, "A", "U"))

    def test_rejects_wrong_schema(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            for schema in ("2.0", "0.9", "x", "", 1, None):
                path = self._doc(
                    Path(td) / "A.jstg.json",
                    {"schema_version": schema, "module": "A",
                     "unit_id": "U", "binds": []})
                self.assertFalse(eco._existing_jstg_valid(path, "A", "U"),
                                 schema)

    def test_rejects_wrong_unit(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            path = self._doc(
                Path(td) / "A.jstg.json",
                {"schema_version": "1.0.0", "module": "A",
                 "unit_id": "OTHER", "binds": []})
            self.assertFalse(eco._existing_jstg_valid(path, "A", "U"))
            legacy = self._doc(
                Path(td) / "B.jstg.json",
                {"module": {"name": "B", "unit": "OTHER"},
                 "bindings": []})
            self.assertFalse(eco._existing_jstg_valid(legacy, "B", "U"))

    def test_rejects_missing_or_bad_binds(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            no_binds = self._doc(
                Path(td) / "A.jstg.json",
                {"schema_version": "1.0.0", "module": "A",
                 "unit_id": "U"})
            self.assertFalse(eco._existing_jstg_valid(no_binds, "A", "U"))
            bad_binds = self._doc(
                Path(td) / "B.jstg.json",
                {"schema_version": "1.0.0", "module": "B",
                 "unit_id": "U", "binds": "nope"})
            self.assertFalse(eco._existing_jstg_valid(bad_binds, "B", "U"))
            bad_legacy = self._doc(
                Path(td) / "C.jstg.json",
                {"module": {"name": "C", "unit": "U"},
                 "bindings": {"x": 1}})
            self.assertFalse(eco._existing_jstg_valid(bad_legacy, "C", "U"))

    def test_rejects_name_mismatch_and_garbage(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            wrong = self._doc(
                Path(td) / "A.jstg.json",
                {"schema_version": "1.0.0", "module": "Z",
                 "unit_id": "U", "binds": []})
            self.assertFalse(eco._existing_jstg_valid(wrong, "A", "U"))
            corrupt = self._doc(Path(td) / "B.jstg.json", "{not json")
            self.assertFalse(eco._existing_jstg_valid(corrupt, "B", "U"))
            listed = self._doc(Path(td) / "C.jstg.json", [1, 2, 3])
            self.assertFalse(eco._existing_jstg_valid(listed, "C", "U"))

    def test_collect_provenance_tuple(self) -> None:
        prov = eco.collect_provenance()
        self.assertEqual(prov["ghc_source_profile"], "ghc-9.14.1")
        self.assertEqual(prov["jstg_abi"], "1.0.0")
        self.assertEqual(prov["rts_abi"], "ghcjvm-rts-1")
        self.assertEqual(prov["jvm_version"], "25")
        self.assertEqual(prov["machine_model"], "64-bit")
        self.assertEqual(prov["platform_profile"], "native-ffm")
        for key in ("frontend_sha256", "compiler_jar_sha256",
                    "rts_jar_sha256", "compiler_classes_sha256",
                    "rts_classes_sha256", "compiler_test_classes_sha256",
                    "oracle_ghc"):
            self.assertIn(key, prov, key)
        # The BatchDriver classpath class directories must hash to real
        # digests: build_root/jvm/{compiler,rts,compiler-test}, never the
        # absent build/{compiler,rts}-classes trees.
        for key in ("compiler_classes_sha256", "rts_classes_sha256",
                    "compiler_test_classes_sha256"):
            self.assertRegex(prov[key], r"\A[0-9a-f]{64}\Z", key)
        # The JVM legs resolve java through the same helper: the
        # probed java is _java_bin() whenever that binary exists.
        if Path(eco._java_bin()).is_file():
            self.assertEqual(prov["java_path"], eco._java_bin())
        else:
            self.assertEqual(prov["java_path"],
                             shutil.which("java") or "")
        # An explicit toolchain arg is accepted (provenance is probed).
        self.assertEqual(eco.collect_provenance(object()), prov)

    def test_results_provenance_class_digests(self) -> None:
        # .build/eco-cabal-install/results.json carries the same live
        # non-empty class-directory digests (refreshed campaign record).
        path = eco.default_workdir() / "results.json"
        merged = json.loads(path.read_text(encoding="utf-8"))
        for key in ("compiler_classes_sha256", "rts_classes_sha256",
                    "compiler_test_classes_sha256"):
            self.assertRegex(merged["provenance"][key],
                             r"\A[0-9a-f]{64}\Z", key)

    def _base_prov(self) -> dict:
        return eco.collect_provenance()

    def test_write_results_invalidates_stale_verdicts(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            base = self._base_prov()
            other = dict(base)
            other["jstg_abi"] = "9.9.9-other"
            match = {"slice": "pretty", "verdict": "MATCH",
                     "detail": "byte-identical"}
            eco.write_results(tmp, [{"unit": "u", "out_dir": "u"}],
                              [match], provenance=base)
            skipped = {"slice": "pretty", "verdict": "SKIPPED",
                       "detail": "no toolchain"}
            merged = json.loads(
                eco.write_results(tmp, [], [skipped],
                                  provenance=other).read_text(
                                      encoding="utf-8"))
            by_name = {s["slice"]: s for s in merged["slices"]}
            self.assertEqual(by_name["pretty"]["verdict"], "SKIPPED")
            self.assertEqual(merged["units"], [])
            self.assertEqual(merged["provenance"]["jstg_abi"],
                             "9.9.9-other")

    def test_write_results_matching_provenance_preserves(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            base = self._base_prov()
            unit = {"unit": "u", "out_dir": "u"}
            match = {"slice": "pretty", "verdict": "MATCH",
                     "detail": "byte-identical"}
            eco.write_results(tmp, [unit], [match], provenance=base)
            skipped = {"slice": "pretty", "verdict": "SKIPPED",
                       "detail": "no toolchain"}
            merged = json.loads(
                eco.write_results(tmp, [], [skipped],
                                  provenance=dict(base)).read_text(
                                      encoding="utf-8"))
            by_name = {s["slice"]: s for s in merged["slices"]}
            self.assertEqual(by_name["pretty"]["verdict"], "MATCH")
            self.assertEqual(merged["units"], [unit])

    def test_write_results_legacy_file_dropped_not_restamped(self) -> None:
        # A legacy results.json without a provenance record is never
        # silently re-stamped: its units and slices are dropped and only
        # the current run's records are reported.
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            unit = {"unit": "u", "out_dir": "u"}
            match = {"slice": "pretty", "verdict": "MATCH",
                     "detail": "byte-identical"}
            (tmp / "results.json").write_text(
                json.dumps({"tool": eco.TOOL, "units": [unit],
                            "slices": [match]}),
                encoding="utf-8")
            base = self._base_prov()
            merged = json.loads(
                eco.write_results(tmp, [], [],
                                  provenance=base).read_text(
                                      encoding="utf-8"))
            self.assertEqual(merged["units"], [])
            self.assertEqual(merged["slices"], [])
            for field in eco.PROVENANCE_CMP_FIELDS:
                self.assertEqual(merged["provenance"][field], base[field])


class UnitProvenanceMatch(unittest.TestCase):
    """_unit_provenance_matches: missing/malformed/mismatch vetoes reuse."""

    def _prov(self) -> dict:
        prov = eco.collect_provenance()
        self.assertRegex(prov["compiler_test_classes_sha256"],
                         r"\A[0-9a-f]{64}\Z")
        return prov

    def _sidecar_dir(self, workdir: Path, payload: object | None,
                     raw: str | None = None) -> Path:
        out = workdir / "jstg" / "U"
        out.mkdir(parents=True, exist_ok=True)
        if raw is not None:
            (out / ".provenance.json").write_text(raw, encoding="utf-8")
        elif payload is not None:
            (out / ".provenance.json").write_text(
                json.dumps(payload), encoding="utf-8")
        return out

    def test_match(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            prov = self._prov()
            out = self._sidecar_dir(Path(td), prov)
            self.assertTrue(eco._unit_provenance_matches(out, prov))

    def test_missing_sidecar(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "jstg" / "U"
            out.mkdir(parents=True, exist_ok=True)
            self.assertFalse(
                eco._unit_provenance_matches(out, self._prov()))

    def test_missing_unit_dir(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            self.assertFalse(eco._unit_provenance_matches(
                Path(td) / "jstg" / "U", self._prov()))

    def test_malformed_sidecar(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            out = self._sidecar_dir(Path(td), None, raw="{not json")
            self.assertFalse(
                eco._unit_provenance_matches(out, self._prov()))

    def test_non_dict_sidecar(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            out = self._sidecar_dir(Path(td), [1, 2, 3])
            self.assertFalse(
                eco._unit_provenance_matches(out, self._prov()))

    def test_mismatched_digest(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            prov = self._prov()
            stale = dict(prov, frontend_sha256="0" * 64)
            out = self._sidecar_dir(Path(td), stale)
            self.assertFalse(eco._unit_provenance_matches(out, prov))

    def test_mismatched_test_classes(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            prov = self._prov()
            stale = dict(prov, compiler_test_classes_sha256="0" * 64)
            out = self._sidecar_dir(Path(td), stale)
            self.assertFalse(eco._unit_provenance_matches(out, prov))

    def test_non_dict_current_provenance(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            prov = self._prov()
            out = self._sidecar_dir(Path(td), prov)
            for bad in (None, "x", [], 42):
                self.assertFalse(
                    eco._unit_provenance_matches(out, bad))


class ProvenanceCacheInvalidation(unittest.TestCase):
    """compile_unit recompiles when the sidecar is absent/bad/stale."""

    @staticmethod
    def _spec(srcdir: Path) -> "eco.UnitSpec":
        return eco.UnitSpec(unit_id="U", src_dirs=[srcdir], flags=[],
                            modules=["A", "B"])

    def _seed(self, workdir: Path) -> Path:
        srcdir = workdir / "src"
        srcdir.mkdir(parents=True, exist_ok=True)
        (srcdir / "A.hs").write_text("module A where\n",
                                     encoding="utf-8")
        (srcdir / "B.hs").write_text("module B where\n",
                                     encoding="utf-8")
        out = workdir / "jstg" / "U"
        out.mkdir(parents=True, exist_ok=True)
        for mod in ("A", "B"):
            (out / f"{mod}.jstg.json").write_text(json.dumps(
                {"schema_version": "1.0.0", "module": mod,
                 "unit_id": "U", "binds": []}), encoding="utf-8")
        return srcdir

    @staticmethod
    def _fake_frontend(workdir: Path) -> Path:
        fake = workdir / "fake-frontend.py"
        fake.write_text(
            "#!/usr/bin/env python3\n"
            "import json,sys\n"
            "from pathlib import Path\n"
            "out = Path(sys.argv[sys.argv.index('--jstg-out') + 1])\n"
            "for mod in ('A', 'B'):\n"
            "    (out / f'{mod}.jstg.json').write_text(json.dumps(\n"
            "        {'schema_version': '1.0.0', 'module': mod,\n"
            "         'unit_id': 'U', 'binds': []}))\n",
            encoding="utf-8")
        fake.chmod(0o755)
        return fake

    def test_missing_sidecar_recompiles(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            srcdir = self._seed(workdir)
            prov = eco.collect_provenance()
            rec = eco.compile_unit(self._fake_frontend(workdir),
                                   self._spec(srcdir), workdir,
                                   rebuild=False, provenance=prov)
            self.assertFalse(rec["skipped"])
            self.assertEqual(sorted(rec["emitted"]), ["A", "B"])
            self.assertTrue((workdir / "jstg" / "U"
                             / ".provenance.json").is_file())

    def test_malformed_sidecar_recompiles(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            srcdir = self._seed(workdir)
            (workdir / "jstg" / "U" / ".provenance.json").write_text(
                "{not json", encoding="utf-8")
            prov = eco.collect_provenance()
            rec = eco.compile_unit(self._fake_frontend(workdir),
                                   self._spec(srcdir), workdir,
                                   rebuild=False, provenance=prov)
            self.assertFalse(rec["skipped"])
            self.assertEqual(sorted(rec["emitted"]), ["A", "B"])

    def test_mismatched_sidecar_recompiles(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            srcdir = self._seed(workdir)
            prov = eco.collect_provenance()
            stale = dict(prov, frontend_sha256="0" * 64)
            (workdir / "jstg" / "U" / ".provenance.json").write_text(
                json.dumps(stale), encoding="utf-8")
            rec = eco.compile_unit(self._fake_frontend(workdir),
                                   self._spec(srcdir), workdir,
                                   rebuild=False, provenance=prov)
            self.assertFalse(rec["skipped"])
            self.assertEqual(sorted(rec["emitted"]), ["A", "B"])

    def test_matching_sidecar_skips(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            srcdir = self._seed(workdir)
            prov = eco.collect_provenance()
            (workdir / "jstg" / "U" / ".provenance.json").write_text(
                json.dumps(prov), encoding="utf-8")
            # A frontend that cannot run: the skip path must never
            # invoke it.
            rec = eco.compile_unit(Path("/nonexistent-frontend"),
                                   self._spec(srcdir), workdir,
                                   rebuild=False, provenance=prov)
            self.assertTrue(rec["skipped"])
            self.assertEqual(rec["rc"], 0)
            self.assertEqual(sorted(rec["emitted"]), ["A", "B"])


class SliceProvenanceEnforcement(unittest.TestCase):
    """run_slice/main refuse stale unit docs before recompiling."""

    @staticmethod
    def _prov() -> dict:
        return eco.collect_provenance()

    def test_run_slice_refuses_missing_sidecar(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            (workdir / "jstg" / "U").mkdir(parents=True, exist_ok=True)
            with mock.patch.object(eco, "native_oracle_output",
                                   side_effect=AssertionError(
                                       "must not run on stale docs")):
                rec = eco.run_slice(
                    Path("unused-frontend"), workdir, "s",
                    "module Main (main) where\nmain = return ()\n",
                    ["U"], None, "no driver",
                    provenance=self._prov())
            self.assertEqual(rec["verdict"], "SKIPPED")
            self.assertIn("stale provenance", rec["detail"])
            self.assertIn("U", rec["detail"])

    def test_run_slice_refuses_mismatched_sidecar(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            prov = self._prov()
            unit_dir = workdir / "jstg" / "U"
            unit_dir.mkdir(parents=True, exist_ok=True)
            stale = dict(prov, jstg_abi="9.9.9-other")
            (unit_dir / ".provenance.json").write_text(
                json.dumps(stale), encoding="utf-8")
            with mock.patch.object(eco, "native_oracle_output",
                                   side_effect=AssertionError(
                                       "must not run on stale docs")):
                rec = eco.run_slice(
                    Path("unused-frontend"), workdir, "s",
                    "module Main (main) where\nmain = return ()\n",
                    ["U"], None, "no driver", provenance=prov)
            self.assertEqual(rec["verdict"], "SKIPPED")
            self.assertIn("stale provenance", rec["detail"])

    def test_main_slices_recompiles_stale_unit(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            prov = self._prov()
            stale = dict(prov, frontend_sha256="0" * 64)
            unit_dir = workdir / "jstg" / "pretty-1.1.3.6"
            unit_dir.mkdir(parents=True, exist_ok=True)
            (unit_dir / "Pretty.jstg.json").write_text(json.dumps(
                {"schema_version": "1.0.0", "module": "Pretty",
                 "unit_id": "pretty-1.1.3.6", "binds": []}),
                encoding="utf-8")
            (unit_dir / ".provenance.json").write_text(
                json.dumps(stale), encoding="utf-8")
            built: dict = {}

            def fake_build_all(frontend, wd, only=None, rebuild=False,
                               provenance=None, build_root=None):
                built.update(only=only, provenance=provenance)
                return []

            ran: dict = {}

            def fake_run_slices(frontend, wd, build_root, only=None,
                                units=None, provenance=None):
                ran.update(only=only, units=units)
                return []

            with mock.patch.object(eco, "resolve_frontend",
                                   return_value=Path("unused-frontend")):
                with mock.patch.object(eco, "resolve_build_root",
                                       return_value=None):
                    with mock.patch.object(eco, "build_all",
                                           side_effect=fake_build_all):
                        with mock.patch.object(eco, "run_slices",
                                               side_effect=fake_run_slices):
                            rc = eco.main(
                                ["slices", "--workdir", str(workdir),
                                 "--only", "pretty-1.1.3.6"])
            self.assertEqual(rc, 0)
            # The stale pretty sidecar forces a rebuild of exactly that
            # unit before slices run (a bare is_dir check would skip it).
            self.assertEqual(built.get("only"), {"pretty-1.1.3.6"})
            self.assertTrue(ran)

    def test_main_slices_rebuild_recompiles_even_when_sidecar_matches(
            self) -> None:
        # `slices --only pretty --rebuild` must recompile pretty-1.1.3.6
        # even when its .provenance.json sidecar already matches: --rebuild
        # forces missing_units non-empty instead of skipping build_all.
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            built: dict = {}

            def fake_build_all(frontend, wd, only=None, rebuild=False,
                               provenance=None, build_root=None):
                built.update(only=only, rebuild=rebuild)
                return []

            def fake_run_slices(frontend, wd, build_root, only=None,
                                units=None, provenance=None):
                return []

            with mock.patch.object(eco, "resolve_frontend",
                                   return_value=Path("unused-frontend")):
                with mock.patch.object(eco, "resolve_build_root",
                                       return_value=None):
                    with mock.patch.object(eco, "build_all",
                                           side_effect=fake_build_all):
                        with mock.patch.object(eco, "run_slices",
                                               side_effect=fake_run_slices):
                            with mock.patch.object(
                                    eco, "_unit_provenance_matches",
                                    return_value=True):
                                rc = eco.main(
                                    ["slices", "--only", "pretty",
                                     "--rebuild", "--workdir", str(workdir)])
            self.assertEqual(rc, 0)
            self.assertEqual(built.get("only"), {"pretty-1.1.3.6"})
            self.assertTrue(built.get("rebuild"))

    def test_main_slices_only_slice_name_builds_slice_units(self) -> None:
        # `--only pretty` (a slice name, not a unit id) must rebuild
        # just pretty-1.1.3.6 -- never all 11 slice units, and never
        # nothing via a slice/unit namespace mismatch.
        with tempfile.TemporaryDirectory() as td:
            workdir = Path(td)
            built: dict = {}

            def fake_build_all(frontend, wd, only=None, rebuild=False,
                               provenance=None, build_root=None):
                built.update(only=only)
                return []

            def fake_run_slices(frontend, wd, build_root, only=None,
                                units=None, provenance=None):
                return []

            with mock.patch.object(eco, "resolve_frontend",
                                   return_value=Path("unused-frontend")):
                with mock.patch.object(eco, "resolve_build_root",
                                       return_value=None):
                    with mock.patch.object(eco, "build_all",
                                           side_effect=fake_build_all):
                        with mock.patch.object(eco, "run_slices",
                                               side_effect=fake_run_slices):
                            rc = eco.main(
                                ["slices", "--workdir", str(workdir),
                                 "--only", "pretty"])
            self.assertEqual(rc, 0)
            self.assertEqual(built.get("only"), {"pretty-1.1.3.6"})

    def test_ghc_preprocess_reads_hspp_output_file(self) -> None:
        # Pinned GHC `-E` writes a `.hspp` file instead of stdout, so
        # `_ghc_preprocess` must pass `-o <tmp>/out.hspp` and return the
        # file contents even when stdout is empty.
        seen: dict = {}

        def fake_run_compiler(argv, *, cwd=None, timeout):
            seen.update(argv=list(argv), cwd=cwd, timeout=timeout)
            args = list(argv)
            out = Path(args[args.index("-o") + 1])
            self.assertEqual(out.name, "out.hspp")
            out.write_text("-- preprocessed\n", encoding="utf-8")
            return subprocess.CompletedProcess(args, 0, "", "")

        with mock.patch.object(eco, "_run_compiler",
                               side_effect=fake_run_compiler):
            ok, text = eco._ghc_preprocess(
                ["ghc", "-cpp"], Path("/nix/store/fake.hs"))
        self.assertTrue(ok)
        self.assertEqual(text, "-- preprocessed\n")
        argv = seen["argv"]
        self.assertIn("-E", argv)
        self.assertLess(argv.index("-E"), argv.index("-o"))
        self.assertEqual(argv[-1], "/nix/store/fake.hs")
        # The driver must run inside the temp dir holding out.hspp.
        self.assertIsNotNone(seen["cwd"])


if __name__ == "__main__":
    unittest.main()
