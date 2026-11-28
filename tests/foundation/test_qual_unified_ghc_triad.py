# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 38 ``ghc-jvm-umbrella`` (P2, Class M).

The lane advances ``qual-consolidation/qual-unified`` (``INV-QUAL-001``):
one cohesive umbrella library ``GhcJvmUmbrella`` re-exports the unified
``GHC.Core.Cas.SemHash`` hashing surface and the ``GHC.Driver.DeclScc``
partitioning surface side by side, and links the ``PureTH``
(``PureThAst``), ``PkgCas`` (``PkgCasFormat``), and ``Ghcd``
(``GreenCst``) hierarchy members through total probes, all recorded in
the ``ghc-jvm-umbrella`` Cabal manifest inside ``native-hs/mstg/``
(folded there from ``native-hs/ghc-jvm-umbrella/`` by Wave-1
``qual-folds`` Slice 6, the MSTG home alongside ``PureThAst``,
``PkgCasFormat``, ``SemHash``, and ``DeclScc``) with the default-on
``GhcJvmUmbrellaCheck`` gate. No ``native-hs/`` directory moves
besides the recorded Slice 6 fold: the islands folded by Lane 37
and the ``pure-th`` fold of Slice 5 stay otherwise untouched.

Regression: the golden ``H_sem`` fixture pins its exact hash
(``b8c381ba0bcf345e``) in both the gate and this test, the 2-cycle
partition pins its exact rendering (``CycA+CycB``), the umbrella path
agrees exactly with the direct ``GHC.*`` path over the diamond
fixtures, and two gate runs emit byte-identical stdout.

Positive (+): repeated hashing agrees; comment-only variants share
every ``H_sem``; lambda renamings share keys while a literal edit moves
the key; the diamond layers validly at depth 3; the leaf ``H_mstg``
matches its formula and the full map recomputes identically; the
``PureTH`` name probe, the ``PkgCas`` magic/version/header probes, and
the ``GreenCst`` document/chunk probes pin their constants.

Negative (-): empty, headerless, and NUL-byte sources fail closed;
eight corrupt hash shapes (empty, truncated, long, non-hex, uppercase,
``0x``-prefixed, newline) refuse while the pinned golden still parses;
the 2-cycle is reported as cyclic (never silently linearized) on both
the umbrella and the direct audit; a duplicated module name stays
ambiguous with no fabricated edge.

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
# Wave-1 qual-folds Slice 6 home: the umbrella island folded into mstg/.
UMBRELLA = ROOT / "native-hs" / "mstg"
LIB = UMBRELLA / "GhcJvmUmbrella.hs"
CHECK = UMBRELLA / "GhcJvmUmbrellaCheck.hs"
CABAL = UMBRELLA / "ghc-jvm-umbrella.cabal"
SEMHASH = ROOT / "native-hs" / "mstg" / "GHC" / "Core" / "Cas" / "SemHash.hs"
DECLSCC = ROOT / "native-hs" / "mstg" / "GHC" / "Driver" / "DeclScc.hs"

GOLDEN_HSEM = "b8c381ba0bcf345e"
GOLDEN_CYCLE = "CycA+CycB"

REQUIRED_LEGS = (
    "golden-hsem-exact",
    "golden-alpha-same-key",
    "golden-cycle-partition",
    "umbrella-agrees-with-direct",
    "determinism-twice-equal",
    "comment-invariant",
    "alpha-renames-share",
    "semantic-edit-moves",
    "layers-valid-diamond",
    "hmstg-leaf-formula",
    "hmstg-recompute-equal",
    "pureth-name-probe",
    "pkgcas-magic-probe",
    "greencst-chunk-probe",
    "refuse-malformed-3",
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

INCLUDE_DIRS = (
    "native-hs/mstg",
    "native-hs/ghcd",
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


class QualUnifiedGhcFilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        for path in (LIB, CHECK, CABAL):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_no_existing_island_moves(self) -> None:
        # ``pkg-cas`` folded into ``mstg`` by the qual-folds lane
        # (``PkgCas*`` members now live under ``native-hs/mstg/``);
        # ``pure-th`` folded into ``mstg`` by qual-folds Slice 5
        # (``PureTh*`` members, ``pure-th.cabal``, and the two
        # ``check``/``live`` scripts now live under
        # ``native-hs/mstg/``); ``ghc-jvm-umbrella`` folded into
        # ``mstg`` by qual-folds Slice 6 (``GhcJvmUmbrella*`` members
        # and ``ghc-jvm-umbrella.cabal`` now live under
        # ``native-hs/mstg/``).
        self.assertFalse(
            (ROOT / "native-hs" / "ghc-jvm-umbrella").exists(),
            "retired umbrella island still present",
        )
        for sibling in ("mstg", "ghcd", "declscc"):
            self.assertTrue((ROOT / "native-hs" / sibling).is_dir(),
                            "lane must not move islands: " + sibling)

    def test_module_headers_and_export_lists(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn("module GhcJvmUmbrella", lib)
        self.assertIn("module Main (main)", chk)
        head, _, _ = lib.partition(" where")
        self.assertIn("(", head, "umbrella needs an explicit export list")

    def test_umbrella_references_every_hierarchy_member(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        for mod in ("GHC.Core.Cas.SemHash", "GHC.Driver.DeclScc",
                    "PureThAst", "PkgCasFormat", "GreenCst"):
            self.assertIn(mod, lib, "umbrella must reference: " + mod)

    def test_gate_exercises_umbrella_and_direct_paths(self) -> None:
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn("GHC.Core.Cas.SemHash", chk)
        self.assertIn("GHC.Driver.DeclScc", chk)
        self.assertIn("GhcJvmUmbrella", chk)

    def test_notes_referenced_not_redefined(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        chk = CHECK.read_text(encoding="utf-8")
        for note in ("See Note [Cas Semantic Hashing]",
                     "See Note [DeclScc Partitioning]"):
            self.assertIn(note, lib, "umbrella must reference: " + note)
            self.assertIn(note, chk, "gate must reference: " + note)
        self.assertEqual(len(re.findall(r"-- Note \[", lib)), 0,
                         "umbrella defines no new Notes")
        self.assertEqual(len(re.findall(r"-- Note \[", chk)), 0,
                         "gate defines no new Notes")

    def test_library_stays_pure_and_default_on(self) -> None:
        lib = LIB.read_text(encoding="utf-8")
        for token in ("System.Process", "System.Environment", "getEnv",
                      "readFile", "writeFile"):
            self.assertNotIn(token, lib,
                             "umbrella must stay pure: " + token)
        chk = CHECK.read_text(encoding="utf-8")
        for token in ("getArgs", "getEnv", "System.Process", "--corpus-root"):
            self.assertNotIn(token, chk,
                             "default-on gate takes no options: " + token)

    def test_goldens_pinned_in_gate(self) -> None:
        chk = CHECK.read_text(encoding="utf-8")
        self.assertIn('goldenHsem = "%s"' % GOLDEN_HSEM, chk)
        self.assertIn('goldenCycleRender = "%s"' % GOLDEN_CYCLE, chk)

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([SEMHASH, DECLSCC, LIB, CHECK])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               ghc-jvm-umbrella", cabal)
        for mod in ("GhcJvmUmbrella",
                    "GHC.Core.Cas.SemHash", "GHC.Driver.DeclScc",
                    "PureThAst", "PkgCasFormat", "GreenCst"):
            self.assertIn(mod, cabal, "cabal must carry module: " + mod)
        self.assertIn("executable ghc-jvm-umbrella-check", cabal)
        for flag in REQUIRED_GHC_FLAGS:
            self.assertIn(flag, cabal, "cabal must carry flag: " + flag)


class QualUnifiedGhcBuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: umbrella run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="ghc-jvm-umbrella-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "ghc-jvm-umbrella-check"
        include_args = []
        for inc in INCLUDE_DIRS:
            include_args.append("-i" + inc)
        build = subprocess.run(
            [_ghc(), "--make", "-O1", *REQUIRED_GHC_FLAGS, *include_args,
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
        leftovers = [p for p in UMBRELLA.rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])

    def test_all_legs_green_with_final_tally(self) -> None:
        for leg in REQUIRED_LEGS:
            self.assertIn("ok - " + leg, self.stdout_a,
                          "missing leg marker: " + leg)
        match = re.search(r"ghc-jvm-umbrella: (\d+)/(\d+) legs green",
                          self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(REQUIRED_LEGS))

    def test_golden_keys_reported(self) -> None:
        self.assertIn("key golden-hsem " + GOLDEN_HSEM, self.stdout_a)
        self.assertIn("key golden-cycle " + GOLDEN_CYCLE, self.stdout_a)

    def test_umbrella_probe_keys_reported(self) -> None:
        self.assertIn("key umbrella-pure splice", self.stdout_a)
        self.assertIn("key umbrella-magic-length 8", self.stdout_a)
        self.assertIn("key umbrella-doc Probe", self.stdout_a)
        match = re.search(r"key umbrella-chunks (\d+)", self.stdout_a)
        self.assertIsNotNone(match, "missing chunk key")
        assert match is not None
        self.assertGreaterEqual(int(match.group(1)), 1)

    def test_two_runs_emit_identical_output(self) -> None:
        self.assertEqual(self.stdout_a, self.stdout_b)


if __name__ == "__main__":
    unittest.main()
