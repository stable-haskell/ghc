#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-QUAL-ISLANDS-AND-FLAGS-B12: fold writer micro-islands into domains.

Regression guard for INV-QUAL-001 island folding: the retired writer
island directories must stay gone, every folded file must exist under
its unified domain directory, the Makefile must carry the unified
`-i` closures and moved entry points, and no code reference may point
at a retired island path (`native-hs/<old>`, `../<old>`, or the
Haddock-escaped `native-hs\\/<old>` form).

Make target names (`check-llvm-bitcode`, `check-cil-writer`,
`check-wasmgc-writer`), build-product binary names
(`bin/LlvmBitcodeWriterCheck`, `bin/cil-writer-check`,
`bin/wasmgc-writer-check`), `BUILD_ROOT` obj/dump directory names
(`llvm-bitcode-check`, `cil-writer-obj`, `wasmgc-chk-obj`), Haskell
module names, and bare prose mentions intentionally keep their
historical names and are NOT island-path references.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/cil-writer",
    "native-hs/llvm-bitcode",
    "native-hs/wasmgc-writer",
)

# Every file moved by the fold, grouped by unified directory.
REQUIRED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/clr": (
        "CilAst.hs",
        "CilBlobSig.hs",
        "CilDllWriter.hs",
        "CilDllWriterCheck.hs",
        "CilSimOracle.hs",
        "GhcClrRtsGen.hs",
        "JstgToCil.hs",
        "PeCliVerifier.hs",
    ),
    "native-hs/llvm": (
        "Adr0033FastccS390xCheck.hs",
        "Bitstream.hs",
        "CmmLlvmToBitcode.hs",
        "CmmLlvmToBitcodeCheck.hs",
        "LlvmBitcodeAst.hs",
        "LlvmBitcodeDriver.hs",
        "LlvmBitcodeWriter.hs",
        "LlvmBitcodeWriterCheck.hs",
        "MstgLlvmBenchSuite.hs",
        "MstgLlvmDriver.hs",
        "MstgLlvmMultiLink.hs",
        "MstgLlvmNofibHarness.hs",
        "MstgToLlvmBitcode.hs",
        "MstgToLlvmBitcodeCheck.hs",
    ),
    "native-hs/wasmgc": (
        "MstgJsFfiSites.hs",
        "MstgToWasmGc.hs",
        "WasmGcAst.hs",
        "WasmGcBinaryWriter.hs",
        "WasmGcDriverMain.hs",
        "WasmGcLeb128.hs",
        "WasmGcPrograms.hs",
        "WasmGcSimOracle.hs",
        "WasmGcVerifier.hs",
        "WasmGcWriterCheck.hs",
    ),
}

# Boundary members from earlier folds that must survive alongside the
# newly folded files (the merge must not clobber either generation).
BOUNDARY_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/clr": ("ClrLiveMain.hs", "ClrBenchMain.hs"),
    "native-hs/llvm": ("BitcodePipeCheck.hs", "LlvmProtoCheck.hs"),
    "native-hs/wasmgc": ("WasmGcPhase2Check.hs", "WasmGcLiveMain.hs"),
}

OLD_ALTERNATION = "cil-writer|llvm-bitcode|wasmgc-writer"

STALE_RES = (
    re.compile(r"native-hs/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
)

SELF = "tests/foundation/test_writer_island_fold.py"


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal", ".c"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class WriterIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directories_carry_every_folded_file(self) -> None:
        for unified, members in REQUIRED_MEMBERS.items():
            self.assertTrue(
                (ROOT / unified).is_dir(), f"missing unified dir: {unified}/"
            )
            for name in members:
                self.assertTrue(
                    (ROOT / unified / name).is_file(),
                    f"missing folded member: {unified}/{name}",
                )

    def test_boundary_merge_kept_both_generations(self) -> None:
        for unified, members in BOUNDARY_MEMBERS.items():
            for name in members:
                self.assertTrue(
                    (ROOT / unified / name).is_file(),
                    f"earlier-fold member lost by merge: {unified}/{name}",
                )

    def test_makefile_uses_unified_includes(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in (
            "-inative-hs/clr",
            "-inative-hs/llvm",
            "-inative-hs/wasmgc",
        ):
            self.assertIn(flag, text)
        for old in (
            "cil-writer",
            "llvm-bitcode",
            "wasmgc-writer",
        ):
            self.assertNotRegex(text, r"-inative-hs/" + old + r"(?![A-Za-z0-9_-])")

    def test_makefile_entry_points_moved(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in (
            "native-hs/clr/CilDllWriterCheck.hs",
            "native-hs/llvm/LlvmBitcodeWriterCheck.hs",
            "native-hs/llvm/CmmLlvmToBitcodeCheck.hs",
            "native-hs/llvm/MstgToLlvmBitcodeCheck.hs",
            "native-hs/wasmgc/WasmGcWriterCheck.hs",
            "native-hs/wasmgc/WasmGcDriverMain.hs",
        ):
            self.assertIn(entry, text)

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == SELF:
                continue  # this guard intentionally names the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if any(rx.search(line) for rx in STALE_RES):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
