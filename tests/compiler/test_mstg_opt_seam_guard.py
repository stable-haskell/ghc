# SPDX-License-Identifier: Apache-2.0
"""Structural freeze on top-level ``*Lowering.java`` matchers.

Wave 28B introduces the principled ``opt :: MSTG -> MSTG`` (``JstgPass``:
``Doc -> Doc``) optimizer seam (see ``TODO.md``). New AST/loop/stream
rewrites (Waves 28C-28E+) must land as passes under
``jvm/compiler/src/ghcjvm/compiler/opt/`` — not as additional monolithic
``Codegen.java`` AST matchers (top-level ``*Lowering.java`` files).

This guard freezes the pre-seam set of top-level lowering files
(allowlisting every ``*Lowering.java`` already on ``master`` plus
``JvmDirectWorkerLowering.java``, reserved for in-flight Wave 24) and
fails closed on any new top-level (or non-``opt/`` subdirectory)
``*Lowering.java``.
"""
from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
COMPILER_DIR = (
    REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
)

# Frozen pre-seam lowerings: every `*Lowering.java` on `master` plus
# `JvmDirectWorkerLowering.java` (reserved for in-flight Wave 24).
FROZEN_PRE_SEAM_LOWERINGS = frozenset({
    "AddrAbiLowering.java",
    "ComprehensionSumLowering.java",
    "FloatLaneLowering.java",
    "FoldShowLowering.java",
    "ImmediateContAndTailLowering.java",
    "ImportDirectLowering.java",
    "JvmDirectWorkerLowering.java",
    "PureWorkerLowering.java",
    "RegionEscapeLowering.java",
    "SccSupermethodLowering.java",
    "SelectorThunkLowering.java",
    "SingleEntryThunkLowering.java",
    "SpeculativeIsLoopLowering.java",
    "TmcLowering.java",
})


def collect_non_opt_lowerings(compiler_dir: Path) -> set[str]:
    """Names of ``*Lowering.java`` files outside ``opt/``.

    Scans *compiler_dir* non-recursively (``*Lowering.java``) plus any
    immediate subdirectory other than ``opt/`` (recursively, so nested
    helpers cannot dodge the freeze either). Files under ``opt/`` belong
    to the Wave 28B ``opt :: MSTG -> MSTG`` seam and are exempt.
    """
    found: set[str] = set()
    if not compiler_dir.is_dir():
        return found
    for path in compiler_dir.glob("*Lowering.java"):
        if path.is_file():
            found.add(path.name)
    for sub in sorted(compiler_dir.iterdir()):
        if not sub.is_dir() or sub.name == "opt":
            continue
        for path in sub.rglob("*Lowering.java"):
            if path.is_file():
                found.add(path.name)
    return found


def lowering_violations(
    compiler_dir: Path,
    allowlist: frozenset[str] = FROZEN_PRE_SEAM_LOWERINGS,
) -> set[str]:
    """Unallowlisted ``*Lowering.java`` files outside ``opt/``."""
    return collect_non_opt_lowerings(compiler_dir) - set(allowlist)


class MstgOptSeamGuardTests(unittest.TestCase):
    def test_no_unallowlisted_lowering_outside_opt(self) -> None:
        violations = lowering_violations(COMPILER_DIR)
        self.assertEqual(
            violations,
            set(),
            "New top-level *Lowering.java outside "
            "jvm/compiler/src/ghcjvm/compiler/opt/: "
            f"{sorted(violations)}. New AST/loop/stream rewrites "
            "(Waves 28C-28E+) must implement JstgPass (Doc -> Doc, "
            "opt :: MSTG -> MSTG, Wave 28B in TODO.md) under "
            "jvm/compiler/src/ghcjvm/compiler/opt/ instead of adding "
            "monolithic Codegen.java AST matchers.",
        )

    def test_existing_master_lowerings_all_allowlisted(self) -> None:
        for name in sorted(collect_non_opt_lowerings(COMPILER_DIR)):
            self.assertIn(
                name,
                FROZEN_PRE_SEAM_LOWERINGS,
                f"existing lowering {name!r} must stay allowlisted",
            )


class LoweringHelperTests(unittest.TestCase):
    def _compiler_tree(
        self, root: Path, top: list[str], sub: dict[str, list[str]]
    ) -> Path:
        compiler_dir = root / "ghcjvm" / "compiler"
        compiler_dir.mkdir(parents=True)
        for name in top:
            (compiler_dir / name).write_text("// probe\n", encoding="utf-8")
        for dirname, names in sub.items():
            subdir = compiler_dir / dirname
            subdir.mkdir(parents=True, exist_ok=True)
            for name in names:
                (subdir / name).write_text("// probe\n", encoding="utf-8")
        return compiler_dir

    def test_unauthorized_top_level_lowering_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            compiler_dir = self._compiler_tree(
                Path(tmp), ["FooBarLowering.java"], {}
            )
            self.assertEqual(
                lowering_violations(compiler_dir), {"FooBarLowering.java"}
            )

    def test_reserved_wave24_lowering_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            compiler_dir = self._compiler_tree(
                Path(tmp), ["JvmDirectWorkerLowering.java"], {}
            )
            self.assertEqual(lowering_violations(compiler_dir), set())

    def test_opt_pass_is_exempt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            compiler_dir = self._compiler_tree(
                Path(tmp), [], {"opt": ["StreamFoldFusionPass.java"]}
            )
            self.assertEqual(lowering_violations(compiler_dir), set())


if __name__ == "__main__":
    unittest.main()
