#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-QUAL-ISLANDS-40-TO-30 (Lane 6C): fold MSTG pipeline micro-islands into native-hs/mstg/.

Regression guard for INV-QUAL-001 island folding: the retired pipeline
island directories must stay gone, every folded file must exist under
the unified ``native-hs/mstg/`` domain directory, the Makefile must carry
the unified ``-i`` closures and moved entry points, and no code reference
may point at a retired island path (``native-hs/<old>``, the Haddock-escaped
``native-hs\\/<old>`` form, cabal-relative ``../<old>``, or the split-string
``"native-hs" / "<old>"`` form).

Make target names (``check-stg-to-mstg``, ``check-resumable-irs``,
``native-canonical-depth-check-build``), build-product binary names
(``bin/stg-to-mstg``, ``bin/stg-to-mstg-check``), ``BUILD_ROOT`` obj/dump
directory names (``stg-to-mstg-drv-obj``, ``core-sem-cas-obj``), Haskell
module names (``ghc-stg-to-mstg``), ``/tmp`` workdir names, ``kernel:``
log prefixes, ``@...@`` bare mentions, and prose intentionally keep their
historical names and are NOT island-path references.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/canonical-depth-check",
    "native-hs/core-sem-cas",
    "native-hs/stg-to-mstg",
    "native-hs/intree-mstg-driver",
    "native-hs/unified-mstg-driver",
    "native-hs/resumable-irs",
)

# Every file moved by the fold into native-hs/mstg/ (flat, zero collisions).
REQUIRED_MEMBERS = (
    "CanonicalDepthCheck.hs",
    "CoreSemCache.hs",
    "CoreSemDriver.hs",
    "CoreSemHasher.hs",
    "CoreSemHasherCheck.hs",
    "CasBoot207.hs",
    "CasBoot207Check.hs",
    "StgMultiTargetCheck.hs",
    "StgMultiTargetDriver.hs",
    "StgMultiTargetPipeline.hs",
    "StgToMstg.hs",
    "StgToMstgCheck.hs",
    "StgToMstgDriver.hs",
    "StgToMstgThHook.hs",
    "InTreeMstgCutoverCheck.hs",
    "InTreeMstgDriverMain.hs",
    "InTreeMstgPipeline.hs",
    "UnifiedCliFlags.hs",
    "UnifiedGhcdConsolidationCheck.hs",
    "UnifiedGhcdDaemon.hs",
    "UnifiedInTreePipeline.hs",
    "UnifiedMstgDriverCheck.hs",
    "UnifiedMstgDriverMain.hs",
    "UnifiedMstgPhasePipe.hs",
    "UnifiedMultiTargetLink.hs",
    "UnifiedReuse.hs",
    "UnifiedTargetSettings.hs",
    "DualWireCodec.hs",
    "MiscompileBisector.hs",
    "PhaseIrs.hs",
    "PhaseLinter.hs",
    "PhasePipeline.hs",
    "README.md",
    "ResumableIrCheck.hs",
    "ResumableIrPipeMain.hs",
)

# Boundary members from earlier folds that must survive alongside the
# newly folded files (the merge must not clobber either generation).
BOUNDARY_MEMBERS = (
    "MstgAst.hs",
    "MstgBridge.hs",
    "MstgCodec.hs",
    "MstgLint.hs",
    "MstgOpt.hs",
    "MstgPipeMain.hs",
    "MstgOmniMain.hs",
    "mstg-omni.cabal",
)

OLD_ALTERNATION = (
    "canonical-depth-check|core-sem-cas|stg-to-mstg|"
    "intree-mstg-driver|unified-mstg-driver|resumable-irs"
)

STALE_RES = (
    re.compile(r"native-hs/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/(?:"
    + OLD_ALTERNATION
    + r")(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./(?:"
    + OLD_ALTERNATION
    + r")(?![A-Za-z0-9_-])"),
    re.compile(r'"native-hs"\s*/\s*"'
    + r"(?:"
    + OLD_ALTERNATION
    + r')"'),
)

SELF = "tests/foundation/test_mstg_pipeline_island_fold.py"
# Sibling INV-QUAL-001 guards intentionally name the retired island paths too.
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_cas_boot207_triad.py",
        "tests/foundation/test_batch22_slot1b_folds_triad.py",
    }
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal", ".c"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class MstgPipelineIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directory_carries_every_folded_file(self) -> None:
        unified = ROOT / "native-hs" / "mstg"
        self.assertTrue(unified.is_dir(), "missing unified dir: native-hs/mstg/")
        self.assertEqual(len(REQUIRED_MEMBERS), 35)
        for name in REQUIRED_MEMBERS:
            self.assertTrue(
                (unified / name).is_file(),
                f"missing folded member: native-hs/mstg/{name}",
            )

    def test_boundary_merge_kept_both_generations(self) -> None:
        for name in BOUNDARY_MEMBERS:
            self.assertTrue(
                (ROOT / "native-hs" / "mstg" / name).is_file(),
                f"earlier-fold member lost by merge: native-hs/mstg/{name}",
            )

    def test_makefile_uses_unified_includes(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/mstg", text)
        for old in (
            "canonical-depth-check",
            "core-sem-cas",
            "stg-to-mstg",
            "intree-mstg-driver",
            "unified-mstg-driver",
            "resumable-irs",
        ):
            self.assertNotRegex(text, r"-inative-hs/" + old + r"(?![A-Za-z0-9_-])")

    def test_makefile_entry_points_moved(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in (
            "native-hs/mstg/CoreSemHasherCheck.hs",
            "native-hs/mstg/CanonicalDepthCheck.hs",
            "native-hs/mstg/ResumableIrPipeMain.hs",
            "native-hs/mstg/ResumableIrCheck.hs",
            "native-hs/mstg/StgToMstgDriver.hs",
            "native-hs/mstg/StgToMstgCheck.hs",
            "native-hs/mstg/StgMultiTargetDriver.hs",
            "native-hs/mstg/StgMultiTargetCheck.hs",
            "native-hs/mstg/UnifiedMstgDriverMain.hs",
        ):
            self.assertIn(entry, text)

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel in GUARD_FILES:
                continue  # these guards intentionally name the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if any(rx.search(line) for rx in STALE_RES):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
