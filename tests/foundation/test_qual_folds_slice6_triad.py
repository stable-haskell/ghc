#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave-1 ``qual-folds`` Slice 6 (``qual-folds``).

Fold batch (``native-hs/`` 14 -> 13 directories, flat moves, module
names unchanged):

* ``native-hs/ghc-jvm-umbrella/`` (the cohesive ``GhcJvmUmbrella``
  re-export surface over the unified hierarchy:
  ``GhcJvmUmbrella.hs``, ``GhcJvmUmbrellaCheck.hs``, plus
  ``ghc-jvm-umbrella.cabal``, with zero external importers, zero
  Makefile targets, and zero flag-sprawl registry rows) into
  ``native-hs/mstg/`` -- the MSTG home alongside ``PureThAst``,
  ``PkgCasFormat``, ``GHC.Core.Cas.SemHash``, and
  ``GHC.Driver.DeclScc``, which the umbrella already re-exports (its
  only out-of-home link is ``GreenCst`` in ``ghcd/``, already carried
  as a cabal ``hs-source-dir``). The island had zero filename
  collisions with ``mstg/`` and zero module renames, so the move is a
  pure directory consolidation: the unified-GHC triad gate, the
  umbrella Cabal manifest, and every umbrella probe keep working from
  the unified home with the retired island directory dropped.

Defect under test: the S3/Slice-2 pins listed ``ghc-jvm-umbrella/``
as an immovable live island (``test_candidate_islands_present``,
``LIVE_ISLAND_FILES``, ``ISLAND_DIRS``) while ``INV-QUAL-001``
requires cohesive hierarchy members to consolidate into the unified
tree -- the ``pkg-cas`` and ``pure-th`` -> ``mstg`` precedents the
same guards already record. This slice resolves the tension honestly
by genuinely retiring the directory (updating each pin with the fold
record, not by editing a guard to bless a live island): every live
requirement moves with it.

Regression: the retired island directory stays gone, all 3 folded
members stay present under ``native-hs/mstg/`` with stable module
names, and the flag-sprawl audit stays in sync.

Positive (+): every ``import`` of a folded module across the repo
resolves to the unified home; the moved Cabal manifest carries the
unified ``hs-source-dirs`` (``.`` + ``../ghcd``) with the retired
``../mstg`` self-reference dropped; the moved gate typechecks
``-O1 -Wall -Werror`` clean from its new home.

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
    "native-hs/ghc-jvm-umbrella",
)

# Unified home -> folded member file names (no renames, no collisions).
FOLDED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/mstg": (
        "GhcJvmUmbrella.hs",
        "GhcJvmUmbrellaCheck.hs",
        "ghc-jvm-umbrella.cabal",
    ),
}

# Gate typechecked -O1 -Wall -Werror from its new home (include dirs,
# extra packages, main). Mirrors the unified-GHC triad wiring: the
# umbrella links SemHash/DeclScc/PureThAst/PkgCasFormat from mstg and
# GreenCst from ghcd.
WALL_WERROR_GATES = (
    ((("native-hs/mstg", "native-hs/ghcd"),
      ("base", "bytestring", "containers")),
     "native-hs/mstg/GhcJvmUmbrellaCheck.hs"),
    ((("native-hs/mstg", "native-hs/ghcd"),
      ("base", "bytestring", "containers")),
     "native-hs/mstg/GhcJvmUmbrella.hs"),
)

GATE_FLAGS = (
    "-O1",
    "-Wall",
    "-Werror",
)

STALE_RES = (
    re.compile(r"native-hs/ghc-jvm-umbrella(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/ghc-jvm-umbrella(?![A-Za-z0-9_-])"),
    re.compile(r"-inative-hs/ghc-jvm-umbrella(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./ghc-jvm-umbrella(?![A-Za-z0-9_-])"),
)

# Guards that intentionally name the retired island path; skip them in
# the stale-reference sweep (this file skips itself via SELF).
GUARD_FILES = frozenset(
    {
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_qual_unified_ghc_triad.py",
        "tests/foundation/test_qual_flags_retirement_s4_triad.py",
    }
)
SELF = "tests/foundation/test_qual_folds_slice6_triad.py"


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal", ".c"):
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


class Slice6FoldRegressionTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED_DIRS:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    # The check gate is `module Main`; the library keeps the module
    # name matching its file name (no renames in the fold).
    MAIN_GATES = frozenset(
        {
            "GhcJvmUmbrellaCheck",
        }
    )

    def test_folded_members_present_with_stable_module_names(self) -> None:
        for home, members in FOLDED_MEMBERS.items():
            self.assertTrue((ROOT / home).is_dir(), f"missing unified dir: {home}/")
            for name in members:
                path = ROOT / home / name
                self.assertTrue(path.is_file(), f"missing folded member: {home}/{name}")
                if path.suffix != ".hs":
                    continue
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


class Slice6FoldPositiveTests(unittest.TestCase):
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
        # The single cross-module reader resolves through the unified
        # home: the check gate imports the umbrella library from mstg.
        check = (ROOT / "native-hs/mstg/GhcJvmUmbrellaCheck.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("import GhcJvmUmbrella", check)
        self.assertTrue((ROOT / "native-hs/mstg/GhcJvmUmbrella.hs").is_file())

    def test_cabal_carries_unified_closures(self) -> None:
        cabal = (ROOT / "native-hs/mstg/ghc-jvm-umbrella.cabal").read_text(
            encoding="utf-8"
        )
        self.assertIn("../ghcd", cabal, "moved manifest lost ghcd closure")
        self.assertNotIn("../mstg", cabal, "moved manifest kept retired self-closure")
        self.assertNotIn("ghc-jvm-umbrella/", cabal, "moved manifest kept island path")
        for mod in (
            "GhcJvmUmbrella",
            "GHC.Core.Cas.SemHash",
            "GHC.Driver.DeclScc",
            "PureThAst",
            "PkgCasFormat",
            "GreenCst",
        ):
            self.assertIn(mod, cabal, "moved manifest lost module: " + mod)

    def test_folded_gates_compile_wall_werror(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc on PATH: gate compile deferred")
        with tempfile.TemporaryDirectory(prefix="slice6-fold-gates-") as tmp:
            for (includes, packages), main in WALL_WERROR_GATES:
                cmd = [ghc, "--make", "-fno-code", *GATE_FLAGS,
                       "-hide-all-packages"]
                for package in packages:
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


class Slice6FoldNegativeTests(unittest.TestCase):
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
                        % (flag["name"], row["file"])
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
