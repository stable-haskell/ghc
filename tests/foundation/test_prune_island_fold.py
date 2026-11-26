#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5D: the `native-hs/prune-core` and `native-hs/prune-stage` islands are folded into `native-hs/prune/`.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, the unified directory must carry every moved
module, and no code reference may point at a retired island path. Make
target names (`native-prune-stage-java-check-build`), dump prefixes, and
build-product binary names (`prune-stage-java-check`) intentionally keep
their historical names and are NOT island-path references.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/prune-core",
    "native-hs/prune-stage",
)

# Members that must exist under the unified directory after the fold.
REQUIRED_MEMBERS = (
    "PruneCore.hs",
    "PruneCoreCheck.hs",
    "PruneStage.hs",
    "PruneStageCheck.hs",
    "NativePruneStageCheck.hs",
    "PruneStageJavaCheck.hs",
)

STALE_RE = re.compile(r"native-hs/prune-(?:core|stage)\b")


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class PruneIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directory_present(self) -> None:
        unified = ROOT / "native-hs" / "prune"
        self.assertTrue(unified.is_dir(), "missing native-hs/prune/")
        for rel in REQUIRED_MEMBERS:
            self.assertTrue(
                (unified / rel).is_file(), f"missing folded member: prune/{rel}"
            )

    def test_makefile_uses_unified_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/prune", text)
        self.assertNotRegex(text, r"-inative-hs/prune-(?:core|stage)")

    def test_e2e_adapter_builds_from_unified_dir(self) -> None:
        text = (
            ROOT / "tests" / "e2e" / "test_prune_adapter_reality.py"
        ).read_text(encoding="utf-8")
        self.assertIn("-inative-hs/prune", text)
        self.assertIn("native-hs/prune/PruneCoreCheck.hs", text)

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == "tests/foundation/test_prune_island_fold.py":
                continue  # this guard intentionally names the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if STALE_RE.search(line):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
