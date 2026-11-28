#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave-1 ``qual-folds`` Slice 4 (``qual-folds``).

Fold batch (``native-hs/`` 16 -> 15 directories, flat moves, module
names unchanged):

* ``native-hs/image-writer/`` (15 ``ImageWriter*`` modules from the
  Batches 33-44 direct-image / codesign / unwind / PE-chained / RELR /
  universal / DWARF lanes) into ``native-hs/codegen/`` -- the
  image-emission home alongside ``ElfWriter``, ``MachOWriter``,
  ``PeCoffWriter``, and ``DirectImageWriterCheck``. The island had zero
  filename collisions with ``codegen/``, zero importers outside its own
  directory, zero flag-sprawl registry defining rows, and zero Cabal or
  rebase-surface references, so the move is a pure directory
  consolidation: the seven ``check-image-writer-*`` Makefile targets and
  their seven triads keep working from the unified home with the retired
  ``-inative-hs/image-writer`` closure dropped.

Defect under test: post-landing drift -- the residual-island guard
(``test_remaining_island_folds.py``) already listed ``image-writer/``
as retired, but later lanes re-created it as a live island with its own
Makefile targets and triads, turning that guard red. This slice
resolves the drift honestly by genuinely retiring the directory (not
by editing the guard to bless a live island): every live requirement
moves with it.

Regression: the retired island directory stays gone, all 15 folded
members stay present under ``native-hs/codegen/`` with stable module
names, and the flag-sprawl audit stays in sync.

Positive (+): every ``import`` of a folded module across the repo
resolves to the unified home; the Makefile carries the unified
``-inative-hs/codegen`` closures and all seven moved gate mains; and
all seven moved gates plus one production probe compile ``-Wall
-Werror`` clean from their new homes.

Negative (-): no ``Makefile``/``scripts``/``tests``/``native-hs``
source references the retired island path; every ``retire-dead``
registry row keeps zero production reads with no defining file under
the retired directory or missing from disk.
"""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED_DIRS = (
    "native-hs/image-writer",
)

# Unified home -> folded member file names (no renames, no collisions).
FOLDED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/codegen": (
        "ImageWriterCodesign.hs",
        "ImageWriterCodesignCheck.hs",
        "ImageWriterDwarfDebug.hs",
        "ImageWriterDwarfDebugCheck.hs",
        "ImageWriterDwarfSections.hs",
        "ImageWriterDwarfSectionsCheck.hs",
        "ImageWriterElfAudit.hs",
        "ImageWriterElfRelr.hs",
        "ImageWriterElfRelrCheck.hs",
        "ImageWriterPeChained.hs",
        "ImageWriterPeChainedCheck.hs",
        "ImageWriterUniversal.hs",
        "ImageWriterUniversalCheck.hs",
        "ImageWriterUnwindBuildId.hs",
        "ImageWriterUnwindBuildIdCheck.hs",
    ),
}

# Gates compiled -Wall -Werror from their new homes (include dirs, main).
WALL_WERROR_GATES = (
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterCodesignCheck.hs"),
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterUnwindBuildIdCheck.hs"),
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterPeChainedCheck.hs"),
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterElfRelrCheck.hs"),
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterUniversalCheck.hs"),
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterDwarfDebugCheck.hs"),
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterDwarfSectionsCheck.hs"),
    (("native-hs/codegen", "native-hs/jstg"),
     "native-hs/codegen/ImageWriterCodesign.hs"),
)

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

GATE_PACKAGES = (
    "base",
    "bytestring",
    "containers",
    "directory",
    "filepath",
    "process",
    "unix",
)

STALE_RES = (
    re.compile(r"native-hs/image-writer(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/image-writer(?![A-Za-z0-9_-])"),
    re.compile(r"-inative-hs/image-writer(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./image-writer(?![A-Za-z0-9_-])"),
)

# Guards that intentionally name the retired island path; skip them in
# the stale-reference sweep (this file skips itself via SELF).
GUARD_FILES = frozenset(
    {
        "tests/foundation/test_remaining_island_folds.py",
    }
)
SELF = "tests/foundation/test_qual_folds_slice4_triad.py"


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".cabal", ".c"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


def _module_name(path: Path) -> str | None:
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.strip()
        if stripped.startswith("module "):
            return stripped[len("module "):].split()[0]
    return None


def _ghc() -> str | None:
    return shutil.which("ghc")


class Slice4FoldRegressionTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED_DIRS:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    # Check mains are `module Main`; every other folded unit keeps the
    # module name matching its file name (no renames in the fold).
    MAIN_GATES = frozenset(
        {
            "ImageWriterCodesignCheck",
            "ImageWriterUnwindBuildIdCheck",
            "ImageWriterPeChainedCheck",
            "ImageWriterElfRelrCheck",
            "ImageWriterUniversalCheck",
            "ImageWriterDwarfDebugCheck",
            "ImageWriterDwarfSectionsCheck",
        }
    )

    def test_folded_members_present_with_stable_module_names(self) -> None:
        for home, members in FOLDED_MEMBERS.items():
            self.assertTrue((ROOT / home).is_dir(), f"missing unified dir: {home}/")
            for name in members:
                path = ROOT / home / name
                self.assertTrue(path.is_file(), f"missing folded member: {home}/{name}")
                if path.suffix == ".hs":
                    stem = name[: -len(".hs")]
                    self.assertEqual(
                        _module_name(path),
                        "Main" if stem in self.MAIN_GATES else stem,
                        f"module renamed by the fold: {home}/{name}",
                    )

    def test_flag_sprawl_audit_in_sync(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=600,
        )
        self.assertEqual(
            proc.returncode, 0, "audit --check failed:\n%s\n%s" % (proc.stdout, proc.stderr)
        )


class Slice4FoldPositiveTests(unittest.TestCase):
    def test_every_folded_import_resolves_to_unified_home(self) -> None:
        by_module = {
            (name[: -len(".hs")]): (home, name)
            for home, members in FOLDED_MEMBERS.items()
            for name in members
            if name.endswith(".hs")
        }
        import_re = re.compile(r"^import\s+(?:qualified\s+)?([A-Za-z0-9_.']+)")
        unresolved: list[str] = []
        for path in _code_files():
            if path.suffix != ".hs":
                continue
            for line in path.read_text(encoding="utf-8").splitlines():
                match = import_re.match(line.strip())
                if match and match.group(1) in by_module:
                    home, name = by_module[match.group(1)]
                    if not (ROOT / home / name).is_file():
                        unresolved.append(
                            "%s imports %s (missing %s/%s)"
                            % (path.relative_to(ROOT), match.group(1), home, name)
                        )
        self.assertEqual(unresolved, [])
        # The fold keeps the known cross-module readers inside the
        # unified home: every Check gate imports its production module,
        # and the universal/RELRO lanes share the codesign/unwind
        # auditors from the same directory.
        universal = (ROOT / "native-hs/codegen/ImageWriterUniversal.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("import ImageWriterUnwindBuildId", universal)
        relr = (ROOT / "native-hs/codegen/ImageWriterElfRelr.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("import ImageWriterCodesign", relr)
        self.assertIn("import ImageWriterUnwindBuildId", relr)

    def test_makefile_uses_unified_closures(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/codegen", text)
        for main in (
            "native-hs/codegen/ImageWriterCodesignCheck.hs",
            "native-hs/codegen/ImageWriterUnwindBuildIdCheck.hs",
            "native-hs/codegen/ImageWriterPeChainedCheck.hs",
            "native-hs/codegen/ImageWriterElfRelrCheck.hs",
            "native-hs/codegen/ImageWriterUniversalCheck.hs",
            "native-hs/codegen/ImageWriterDwarfDebugCheck.hs",
            "native-hs/codegen/ImageWriterDwarfSectionsCheck.hs",
        ):
            self.assertIn(main, text, "moved gate main missing from Makefile: " + main)

    def test_folded_gates_compile_wall_werror(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc on PATH: gate compile deferred")
        with tempfile.TemporaryDirectory(prefix="slice4-fold-gates-") as tmp:
            for includes, main in WALL_WERROR_GATES:
                cmd = [ghc, "--make", "-fno-code", "-O1", *STRICT_FLAGS]
                for package in GATE_PACKAGES:
                    cmd += ["-package", package]
                for inc in includes:
                    cmd += ["-i" + inc]
                cmd += [main, "-odir", tmp, "-hidir", tmp]
                proc = subprocess.run(
                    cmd,
                    cwd=str(ROOT),
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    text=True,
                    timeout=600,
                )
                self.assertEqual(
                    proc.returncode, 0,
                    "ghc -Wall -Werror failed for %s:\n%s\n%s"
                    % (main, proc.stdout, proc.stderr),
                )


class Slice4FoldNegativeTests(unittest.TestCase):
    def test_no_stale_island_path_references(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == SELF or rel in GUARD_FILES:
                continue
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                for stale_re in STALE_RES:
                    if stale_re.search(line):
                        stale.append(f"{rel}:{i}:{line.strip()[:100]}")
                        break
        self.assertEqual(stale, [])

    def test_retired_flags_fail_closed(self) -> None:
        reg = json.loads(
            (ROOT / "docs/reports/flag-sprawl-registry.json").read_text(
                encoding="utf-8"
            )
        )
        retired = [f for f in reg["flags"] if f["bucket"] == "retire-dead"]
        self.assertGreater(len(retired), 0, "expected a non-empty retire-dead set")
        violations: list[str] = []
        for flag in retired:
            if flag["production_reads"] != 0:
                violations.append(
                    "%s has %d production reads"
                    % (flag["name"], flag["production_reads"])
                )
            for row in flag["defining"]:
                rel = row["file"]
                if rel.startswith(tuple(d + "/" for d in RETIRED_DIRS)):
                    violations.append(
                        "%s still defined under retired dir: %s"
                        % (flag["name"], rel)
                    )
                elif row["role"] in ("read", "override", "set") and not (
                    ROOT / rel
                ).is_file():
                    violations.append(
                        "%s references missing file: %s" % (flag["name"], row["file"])
                    )
        self.assertEqual(violations, [])


if __name__ == "__main__":
    unittest.main()
