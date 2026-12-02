#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5I: the `arm32-*` and `declscc-*` micro-islands are folded.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, the unified directories must carry every moved
module, and no code reference may point at a retired island path. Legacy
make target names (``check-arm32-ncg``), build artifact names
(``arm32-ncg-check``, ``declscc-multitarget-check``), runtime log prefixes,
temp-dir names, and the out-of-scope ``patches/ghc-9.14-arm32-ncg/`` series
are exempt -- only real path references are stale.

Wave-1 ``qual-consolidation`` Slice 7 addendum: the unified ``arm32/``
home itself is folded into ``native-hs/codegen/`` (the NCG home), so
the ``ARM32_MEMBERS`` pin below tracks the unified ``codegen/`` home
with stable module names, and the retired ``arm32/`` island directory
is gone.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/arm32-ncg",
    "native-hs/arm32-mstg-direct",
    "native-hs/decl-scc-frontend",
    "native-hs/declscc-multitarget",
)

# Every file moved flat into the unified directories (no collisions).
ARM32_MEMBERS = (
    "Arm32BinaryEncode.hs",
    "Arm32CmmAst.hs",
    "Arm32CodeGen.hs",
    "Arm32CodeGen64.hs",
    "Arm32CodeGenAtomic.hs",
    "Arm32CodeGenCall.hs",
    "Arm32CodeGenFloat.hs",
    "Arm32Cond.hs",
    "Arm32Config.hs",
    "Arm32DirectCodegenCheck.hs",
    "Arm32DirectCompilerMain.hs",
    "Arm32Dwarf.hs",
    "Arm32ElfInterwork.hs",
    "Arm32ElfRelocLoader.hs",
    "Arm32ElfSimRunner.hs",
    "Arm32FloatPack.hs",
    "Arm32GraphColorRegAlloc.hs",
    "Arm32Imm.hs",
    "Arm32Instr.hs",
    "Arm32LinearRegAlloc.hs",
    "Arm32LrAudit.hs",
    "Arm32NcgCheck.hs",
    "Arm32Peephole.hs",
    "Arm32Phase0And5LiveCheck.hs",
    "Arm32Ppr.hs",
    "Arm32Regs.hs",
    "Arm32RelocEncode.hs",
    "Arm32RelocUnwindCheck.hs",
    "Arm32SimOracle.hs",
    "Arm32Thumb2GotEval.hs",
    "Arm32ToolchainDetect.hs",
    "Arm32UnwindTables.hs",
    "Elf32Verifier.hs",
    "Elf32Writer.hs",
    "MstgToArm32Atoms.hs",
)

DECLSCC_MEMBERS = (
    "DeclSccAbiCasStore.hs",
    "DeclSccFrontendCheck.hs",
    "DeclSccGraph.hs",
    "DeclSccMultiTargetCheck.hs",
    "DeclSccMultiTargetMain.hs",
    "DeclSccTargets.hs",
    "DeclSccToMstg.hs",
    "GhcParserDeclSccCheck.hs",
    "GhcParserExtractor.hs",
    "HindleyMilnerTc.hs",
    "ParallelUnitParser.hs",
    "SurfaceSyntax.hs",
    "UnitSymbolResolver.hs",
    "WorkStealingDriver.hs",
)

# Real island *path* references: GHC `-i` include flags, repo-relative
# `native-hs/<island>/` source paths, and cabal-relative `../` source
# dirs. Bare make-target, binary, log-prefix, and temp-dir names (no path
# context) are legitimate and exempt, as is the out-of-scope
# `patches/ghc-9.14-arm32-ncg/` series (no `native-hs/` prefix here).
STALE_RES = (
    re.compile(r"-inative-hs/arm32-(?:ncg|mstg-direct)\b"),
    re.compile(r"native-hs/arm32-(?:ncg|mstg-direct)/"),
    re.compile(r"\.\./arm32-(?:ncg|mstg-direct)\b"),
    re.compile(r"-inative-hs/(?:decl-scc-frontend|declscc-multitarget)\b"),
    re.compile(r"native-hs/(?:decl-scc-frontend|declscc-multitarget)/"),
    re.compile(r"\.\./(?:decl-scc-frontend|declscc-multitarget)\b"),
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs", "jvm"):
        for suffix in (".py", ".hs", ".sh", ".java", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class Arm32DeclsccIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directories_present(self) -> None:
        expected = (
            ("codegen", ARM32_MEMBERS, 35),
            ("declscc", DECLSCC_MEMBERS, 14),
        )
        for dirname, members, count in expected:
            unified = ROOT / "native-hs" / dirname
            self.assertTrue(unified.is_dir(), f"missing native-hs/{dirname}/")
            self.assertEqual(
                len(members),
                count,
                "member list must track every folded file",
            )
            for rel in members:
                self.assertTrue(
                    (unified / rel).exists(),
                    f"missing folded member: {dirname}/{rel}",
                )

    def test_makefile_has_no_stale_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for stale_re in STALE_RES:
            self.assertNotRegex(text, stale_re)

    def test_no_stale_island_path_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == "tests/foundation/test_arm32_declscc_island_fold.py":
                continue  # this guard intentionally names the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                for stale_re in STALE_RES:
                    if stale_re.search(line):
                        stale.append(f"{rel}:{i}:{line.strip()[:100]}")
                        break
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
