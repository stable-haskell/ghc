# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified:hadrian-upstream-build Phase B2 (Goal 0037).

Phase B2 wires all five codegen legs (``NCG`` / ``LLVM`` / ``JVM`` /
``CLR`` / ``WasmGC``) into one upstream-built ``ghc`` as the pure
in-process ``GHC.Driver.Backend`` library graph under
``native-hs/mstg/GHC/`` (``INV-COMP-007``), retiring the external
``jvm/compiler/`` Java subprocess split (``INV-COMP-006``).

Regression: before this slice the ``GHC.Driver.Backend`` graph did not
exist (only ``GHC.Core.Cas`` / ``GHC.Driver.DeclScc`` shipped), so no
registry rendered, no leg parsed, and no target resolved; after the
slice the registry pins its golden rendering
(``clr,jvm,llvm,ncg,wasmgc``) with exactly five legs, and the registry
agrees with the direct leaf surface on every name, triple, and managed
bit.

Positive (+): every canonical backend name parses, every documented
target spelling (``jvm25`` / ``clr10`` / ``wasmgc`` / ``llvm-phaseB`` /
``aarch64-apple-darwin`` plus short aliases) resolves, in-process
``selectBackend`` agrees with parsing on all five legs, only the
managed legs report managed, every leg pins its canonical emission
target label, all five triples are distinct, and no leg lowers through
an external subprocess (``backendEmitsSubprocess`` is ``False`` on the
registry and on every leaf; the sources import no process spawning).

Negative (-): unknown, empty, uppercased, and suffixed backend names
fail closed; unknown target spellings fail closed; managed legs refuse
``-C`` / ``-S`` (no C or assembly product) while native legs honor
them; every vanilla leg refuses ``-prof`` (separate profiling bindist);
and benign stop flags (``-O1``, ``-no-link``) still pass on every leg,
so the refusal rules cannot over-refuse.

The gate compiles with bare ``ghc --make`` plus the full strict flag
set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``) on ``PATH`` (no ``nix develop``) and takes no
arguments (default-on); object files stay in a temporary directory so
the repository tree keeps zero build artefacts.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
# Phase B2 home: the unified GHC.Driver.Backend graph lives in mstg/.
BACKEND_DIR = ROOT / "native-hs" / "mstg" / "GHC" / "Driver" / "Backend"
REGISTRY = ROOT / "native-hs" / "mstg" / "GHC" / "Driver" / "Backend.hs"
LEAVES = {
    "NCG": BACKEND_DIR / "NCG.hs",
    "LLVM": BACKEND_DIR / "LLVM.hs",
    "JVM": BACKEND_DIR / "JVM.hs",
    "CLR": BACKEND_DIR / "CLR.hs",
    "WasmGC": BACKEND_DIR / "WasmGC.hs",
}
CHECK = ROOT / "native-hs" / "mstg" / "UnifiedHadrianBackendCheck.hs"
CABAL = ROOT / "native-hs" / "mstg" / "ghc-jvm-umbrella.cabal"

GOLDEN_REGISTRY = "clr,jvm,llvm,ncg,wasmgc"

REQUIRED_LEGS = (
    "golden-registry-render-exact",
    "golden-five-backends",
    "registry-agrees-with-leaves",
    "determinism-twice-equal",
    "parse-each-name",
    "resolve-target-spellings",
    "select-in-process",
    "managed-classification",
    "triple-pins",
    "subprocess-free",
    "triples-distinct",
    "refuse-unknown-backends",
    "refuse-managed-stop-flags",
    "refuse-prof-vanilla",
    "refuse-unknown-targets",
    "benign-flags-pass",
)

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

BACKEND_MODULES = (
    "GHC.Driver.Backend",
    "GHC.Driver.Backend.NCG",
    "GHC.Driver.Backend.LLVM",
    "GHC.Driver.Backend.JVM",
    "GHC.Driver.Backend.CLR",
    "GHC.Driver.Backend.WasmGC",
)

# Tokens that would reintroduce the external-split coupling Phase B2
# retires: process spawning, the jvm/compiler/ Java subprocess tree,
# and hadrian/ build coupling. ("java25" triples and the Hadrian phase
# name itself are legitimate vocabulary and are never matched: only
# the path-coupled spellings below count.)
FORBIDDEN_TOKENS = (
    "System.Process",
    "createProcess",
    "readProcess",
    "jvm/compiler",
    "hadrian/",
    '"hadrian"',
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _ghc() -> str | None:
    return shutil.which("ghc")


class HadrianBackendFilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        self.assertTrue(REGISTRY.is_file(), "missing registry: " + str(REGISTRY))
        for leg, path in LEAVES.items():
            self.assertTrue(path.is_file(), "missing leaf %s: %s" % (leg, path))
        self.assertTrue(CHECK.is_file(), "missing gate: " + str(CHECK))

    def test_module_headers_and_export_lists(self) -> None:
        for mod, path in [("GHC.Driver.Backend", REGISTRY)] + [
            ("GHC.Driver.Backend." + leg, path) for leg, path in LEAVES.items()
        ]:
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn("module Main (main)", chk)

    def test_notes_referenced_not_redefined(self) -> None:
        registry = REGISTRY.read_text(encoding="utf-8")
        self.assertIn("Note [Unified Backend Registration]", registry)
        self.assertEqual(
            len(re.findall(r"-- Note \[", registry)), 1,
            "registry must define the Note exactly once")
        for leg, path in LEAVES.items():
            text = path.read_text(encoding="utf-8")
            self.assertIn(
                "See Note [Unified Backend Registration]", text,
                "leaf must reference the Note: " + leg)
            self.assertEqual(
                len(re.findall(r"-- Note \[", text)), 0,
                "leaf must not redefine Notes: " + leg)
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn("See Note [Unified Backend Registration]", chk)

    def test_registry_covers_all_five_legs(self) -> None:
        registry = REGISTRY.read_text(encoding="utf-8")
        for leg in LEAVES:
            self.assertIn(
                "GHC.Driver.Backend." + leg, registry,
                "registry must wire leaf: " + leg)
        for ctor in ("BackendCLR", "BackendJVM", "BackendLLVM",
                     "BackendNCG", "BackendWasmGC"):
            self.assertIn(ctor, registry, "registry must select: " + ctor)

    def test_library_stays_pure_and_in_process(self) -> None:
        for path in [REGISTRY, CHECK] + list(LEAVES.values()):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(
                    token, text,
                    "external-split coupling in %s: %s" % (path.name, token))

    def test_gate_takes_no_options(self) -> None:
        chk = CHECK.read_text(encoding="utf-8")
        for token in ("getArgs", "getEnv", "System.Environment", "--target"):
            self.assertNotIn(
                token, chk, "default-on gate takes no options: " + token)

    def test_golden_pinned_in_gate(self) -> None:
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn('"clr,jvm,llvm,ncg,wasmgc"', chk)

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots(
            [REGISTRY, CHECK] + list(LEAVES.values()))
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        for mod in BACKEND_MODULES:
            self.assertIn(mod, cabal, "cabal must carry module: " + mod)
        self.assertIn("executable unified-hadrian-backend-check", cabal)
        for flag in REQUIRED_GHC_FLAGS:
            self.assertIn(flag, cabal, "cabal must carry flag: " + flag)


class HadrianBackendBuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: backend run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="unified-hadrian-backend-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "unified-hadrian-backend-check"
        build = subprocess.run(
            [_ghc(), "--make", "-O1", *REQUIRED_GHC_FLAGS,
             "-inative-hs/mstg",
             str(CHECK),
             "-odir", str(cls._obj), "-hidir", str(cls._obj),
             "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=600)
        assert build.returncode == 0, (
            "ghc --make with strict flags failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        first = subprocess.run(
            [str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert first.returncode == 0, (
            "gate failed:\n%s\n%s" % (first.stdout, first.stderr))
        cls.stdout_a = first.stdout
        second = subprocess.run(
            [str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert second.returncode == 0, (
            "second run failed:\n%s\n%s" % (second.stdout, second.stderr))
        cls.stdout_b = second.stdout

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in (ROOT / "native-hs" / "mstg").rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])

    def test_all_legs_green_with_final_tally(self) -> None:
        for leg in REQUIRED_LEGS:
            self.assertIn("ok - " + leg, self.stdout_a,
                          "missing leg marker: " + leg)
        match = re.search(
            r"unified-hadrian-backend: (\d+)/(\d+) legs green",
            self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(REQUIRED_LEGS))

    def test_golden_registry_reported(self) -> None:
        self.assertIn("key registry-render " + GOLDEN_REGISTRY, self.stdout_a)
        self.assertIn("key registry-backends 5", self.stdout_a)

    def test_two_runs_emit_identical_output(self) -> None:
        self.assertEqual(self.stdout_a, self.stdout_b)


if __name__ == "__main__":
    unittest.main()
