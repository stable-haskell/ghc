#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5C: the four `native-hs/ghcd-*` micro-islands are folded into `native-hs/ghcd/`.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, the unified directory must carry every moved
module, and no code reference may point at a retired island path (legacy
binary/package names such as ``ghcd-mcp-check``, ``GhcdLspCheck``, the
``ghcd-*.cabal`` package names, and socket/temp paths are exempt — only
real path references are stale).
"""
from __future__ import annotations

import os
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/ghcd-cst",
    "native-hs/ghcd-dap",
    "native-hs/ghcd-lsp",
    "native-hs/ghcd-mcp",
)

# Every file moved flat into the unified directory (31 members, no collisions).
REQUIRED_MEMBERS = (
    "check-ghcd-mcp.sh",
    "demo-diag.ws",
    "seed-demo.ws",
    "HsDemo.hs",
    "HsHoles.hs",
    "HsBroken.hs",
    "GreenCst.hs",
    "GhcdDapCheck.hs",
    "GhcdDapEngine.hs",
    "GhcdDapJson.hs",
    "GhcdLspCheck.hs",
    "GreenCstCorpusFuzzCheck.hs",
    "IncrementalChecker.hs",
    "LspServer.hs",
    "SidecarShard.hs",
    "GhcDiagnosticsJson.hs",
    "GhcdMcpCheck.hs",
    "GhcdMcpCore.hs",
    "GhcdMcpEpoch.hs",
    "GhcdMcpHs.hs",
    "GhcdMcpJson.hs",
    "GhcdMcpJsonRpc.hs",
    "GhcdMcpMain.hs",
    "GhcdMcpTools.hs",
    "GhcdMcpTransport.hs",
    "GhcdMcpTypes.hs",
    "ghcd-cst.cabal",
    "ghcd-dap.cabal",
    "ghcd-lsp.cabal",
    "ghcd-mcp.cabal",
)

# Real island *path* references: GHC `-i` include flags, repo-relative
# file paths, and cabal-relative `../` source dirs. Bare binary, package,
# socket, and temp-dir names (no path context) are legitimate and exempt.
STALE_RES = (
    re.compile(r"-inative-hs/ghcd-(?:cst|dap|lsp|mcp)\b"),
    re.compile(r"native-hs/ghcd-(?:cst|dap|lsp|mcp)/"),
    re.compile(r"\.\./ghcd-(?:cst|dap|lsp|mcp)\b"),
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs", "jvm"):
        for suffix in (".py", ".hs", ".sh", ".java", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class GhcdIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directory_present(self) -> None:
        unified = ROOT / "native-hs" / "ghcd"
        self.assertTrue(unified.is_dir(), "missing native-hs/ghcd/")
        self.assertEqual(
            len(REQUIRED_MEMBERS),
            30,
            "member list must track every folded file",
        )
        for rel in REQUIRED_MEMBERS:
            self.assertTrue(
                (unified / rel).exists(), f"missing folded member: ghcd/{rel}"
            )

    def test_check_script_stays_executable(self) -> None:
        script = ROOT / "native-hs" / "ghcd" / "check-ghcd-mcp.sh"
        self.assertTrue(
            os.access(script, os.X_OK), "check-ghcd-mcp.sh lost +x in the fold"
        )

    def test_makefile_has_no_stale_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for stale_re in STALE_RES:
            self.assertNotRegex(text, stale_re)

    def test_no_stale_island_path_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == "tests/foundation/test_ghcd_island_fold.py":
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
