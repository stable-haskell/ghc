# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 23 ``cas-ghc-lib`` (P0, Class L/M).

The lane unifies the Lane-14 qualification engine under a clean,
upstreamable namespace: ``GHC.Core.Cas.SemHash`` (canonical
``H_sem``/``H_mstg`` content hashing) and ``GHC.Driver.DeclScc``
(Tarjan SCC partitioning, Kahn layering, zero-missed-boot audit),
wired as the ``cas-ghc-lib`` Cabal library inside
``native-hs/core-sem-cas/`` with the default-on
``CasGhcLibCheck`` gate.

Regression: the golden ``H_sem`` fixture pins its exact hash
(``b8c381ba0bcf345e``) in both the gate and this test, the 2-cycle
partition pins its exact rendering (``CycA+CycB``), and two gate runs
emit byte-identical stdout (deterministic hashing and partitioning).

Positive (+): repeated hashing agrees; comment-only and
whitespace-only variants share every ``H_sem``; lambda and
equation-argument renamings share keys while a literal edit moves the
key; the diamond fixture layers validly at depth 3; the leaf
``H_mstg`` matches its formula and the full map recomputes
identically; boundary shapes (empty module, self-loop) behave.

Negative (-): empty, headerless, unclosed-comment, unclosed-string,
and NUL-byte sources fail closed; eight corrupt hash shapes (empty,
truncated, long, non-hex, uppercase, ``0x``-prefixed, newline) refuse
while the pinned golden still parses; the 2-cycle and the self-loop
are reported as cyclic (never silently linearized); a duplicated
module name stays ambiguous with no fabricated edge.

The gate compiles with bare ``ghc --make -Wall -Werror
-Wmissing-export-lists`` on ``PATH`` (no ``nix develop``) and takes no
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
CASEM = ROOT / "native-hs" / "core-sem-cas"
SEMHASH = CASEM / "GHC" / "Core" / "Cas" / "SemHash.hs"
DECLSCC = CASEM / "GHC" / "Driver" / "DeclScc.hs"
ENGINE = CASEM / "CasBoot207.hs"
CHECK = CASEM / "CasGhcLibCheck.hs"
CABAL = CASEM / "cas-ghc-lib.cabal"

GOLDEN_HSEM = "b8c381ba0bcf345e"
GOLDEN_CYCLE = "CycA+CycB"

REQUIRED_LEGS = (
    "golden-hsem-exact",
    "golden-alpha-same-key",
    "golden-cycle-partition",
    "determinism-twice-equal",
    "comment-invariant",
    "whitespace-invariant",
    "alpha-renames-share",
    "semantic-edit-moves",
    "layers-valid-diamond",
    "hmstg-leaf-formula",
    "boundary-empty-self",
    "hmstg-recompute-equal",
    "refuse-malformed-5",
    "refuse-corrupt-hashes",
    "cycles-reported-not-linearized",
    "dup-module-ambiguous",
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


class CasGhcLibFilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        for path in (SEMHASH, DECLSCC, ENGINE, CHECK, CABAL):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        sem = SEMHASH.read_text(encoding="utf-8")
        dec = DECLSCC.read_text(encoding="utf-8")
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn("module GHC.Core.Cas.SemHash", sem)
        self.assertIn("module GHC.Driver.DeclScc", dec)
        self.assertIn("module Main (main)", chk)
        for name, text in (("SemHash", sem), ("DeclScc", dec)):
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, name + " needs an explicit export list")

    def test_driver_layers_on_core(self) -> None:
        dec = DECLSCC.read_text(encoding="utf-8")
        self.assertIn("GHC.Core.Cas.SemHash", dec,
                      "driver namespace must build on the core namespace")

    def test_gate_uses_only_upstreamable_surface(self) -> None:
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn("GHC.Core.Cas.SemHash", chk)
        self.assertIn("GHC.Driver.DeclScc", chk)
        self.assertNotIn("import CasBoot207", chk,
                         "gate must use the GHC.* surface, not the engine")

    def test_notes_defined_once_and_referenced(self) -> None:
        sem = SEMHASH.read_text(encoding="utf-8")
        dec = DECLSCC.read_text(encoding="utf-8")
        chk = CHECK.read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"Note \[Cas Semantic Hashing\]", sem)), 1,
            "SemHash Note must be defined exactly once")
        self.assertEqual(
            len(re.findall(r"Note \[DeclScc Partitioning\]", dec)), 1,
            "DeclScc Note must be defined exactly once")
        for note in ("See Note [Cas Semantic Hashing]",
                     "See Note [DeclScc Partitioning]"):
            self.assertIn(note, chk, "gate must reference: " + note)

    def test_library_stays_pure_and_default_on(self) -> None:
        for path in (SEMHASH, DECLSCC):
            text = path.read_text(encoding="utf-8")
            for token in ("System.Process", "System.Environment", "getEnv",
                          "readFile", "writeFile"):
                self.assertNotIn(token, text,
                                 "library must stay pure: " + token)
        chk = CHECK.read_text(encoding="utf-8")
        for token in ("getArgs", "getEnv", "System.Process", "--corpus-root"):
            self.assertNotIn(token, chk,
                             "default-on gate takes no options: " + token)

    def test_goldens_pinned_in_gate(self) -> None:
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn('goldenHsem = "%s"' % GOLDEN_HSEM, chk)
        self.assertIn('goldenCycleRender = "%s"' % GOLDEN_CYCLE, chk)

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([SEMHASH, DECLSCC, CHECK])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               cas-ghc-lib", cabal)
        for mod in ("GHC.Core.Cas.SemHash", "GHC.Driver.DeclScc"):
            self.assertIn(mod, cabal, "cabal must expose: " + mod)
        self.assertIn("CasBoot207", cabal, "engine stays a private module")
        self.assertIn("executable cas-ghc-lib-check", cabal)
        for flag in REQUIRED_GHC_FLAGS:
            self.assertIn(flag, cabal, "cabal must carry flag: " + flag)


class CasGhcLibBuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: cas-ghc-lib run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="cas-ghc-lib-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "cas-ghc-lib-check"
        build = subprocess.run(
            [_ghc(), "--make", "-Wall", "-Werror", "-Wmissing-export-lists",
             "-inative-hs/core-sem-cas", str(CHECK),
             "-odir", str(cls._obj), "-hidir", str(cls._obj),
             "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=600)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror -Wmissing-export-lists failed:\n%s\n%s"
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
        leftovers = [p for p in CASEM.rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])

    def test_all_legs_green_with_final_tally(self) -> None:
        for leg in REQUIRED_LEGS:
            self.assertIn("ok - " + leg, self.stdout_a,
                          "missing leg marker: " + leg)
        match = re.search(r"cas-ghc-lib: (\d+)/(\d+) legs green",
                          self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(REQUIRED_LEGS))

    def test_golden_keys_reported(self) -> None:
        self.assertIn("key golden-hsem " + GOLDEN_HSEM, self.stdout_a)
        self.assertIn("key golden-cycle " + GOLDEN_CYCLE, self.stdout_a)

    def test_two_runs_emit_identical_output(self) -> None:
        self.assertEqual(self.stdout_a, self.stdout_b)


if __name__ == "__main__":
    unittest.main()
