#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Lane 7 / Lane 43 (``qual-folds`` + ``qual-flags``).

Fold batch (``native-hs/`` 18 -> 15 directories, flat moves, module
names unchanged):

* ``native-hs/pkg-cas/`` (10 files) into ``native-hs/mstg/`` -- the CAS
  home (``cas-ghc-lib``, ``GHC.Core.Cas``, and ``UnifiedGhcdDaemon``
  already import ``PkgCas*``).
* Orphaned ``native-hs/ppc64-ncg/`` + ``native-hs/s390x-ncg/`` ELF64 NCG
  backends (4 files each) into ``native-hs/codegen/`` -- the NCG home
  alongside the ``Arm64``/``Rv64``/``X86_64`` atoms and
  ``multiarch-native``. Neither island had a Makefile target, a test
  reference, or an importer outside its own directory.

Flags finding (``qual-flags``): an exhaustive audit of the regenerated
``docs/reports/flag-sprawl-registry.json`` (378 flags, ``--check``
green) finds no further clean deletion batch: every remaining
``retire-dead`` entry is live harness/test scaffolding (e2e
environment inputs, auditor self-fixtures, refusal pins), an
auditor-pinned engine-ID phantom, or a concurrent-lane reservation
(Lane 37, not merged here), and every ``retire-commit-default`` entry
has a live production branch plus gate checks pinning both emission
modes. The registry work for this lane is therefore path-churn
retirement (retired island defining rows move to their unified homes)
with ``--check`` kept green, plus the fail-closed guards below. Full
per-flag evidence lives in the lane commit message.

Regression: the three retired island directories stay gone, all 18
folded members stay present under their unified homes, and the
flag-sprawl audit stays in sync.

Positive (+): every ``import`` of a folded module across the repo still
resolves to its unified home; the umbrella Cabal manifest and the moved
``pkg-cas.cabal`` keep wiring the folded members; and the previously
never-built NCG gates plus the phase hook compile ``-Wall -Werror``
clean from their new homes.

Negative (-): no ``Makefile``/``scripts``/``tests``/``native-hs`` source
references the retired island paths; every ``retire-dead`` registry row
has zero production reads and no defining file under a retired
directory or missing from disk (re-introducing either fails closed).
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
    "native-hs/pkg-cas",
    "native-hs/ppc64-ncg",
    "native-hs/s390x-ncg",
)

# Unified home -> folded member file names (no renames, no collisions).
FOLDED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/mstg": (
        "pkg-cas.cabal",
        "PkgCasCheck.hs",
        "PkgCasDynamicTooCheck.hs",
        "PkgCasFormat.hs",
        "PkgCasHash.hs",
        "PkgCasP1CutoverCheck.hs",
        "PkgCasPhaseHook.hs",
        "PkgCasReader.hs",
        "PkgCasUnitLoader.hs",
        "PkgCasWriter.hs",
    ),
    "native-hs/codegen": (
        "Ppc64BinaryEncode.hs",
        "Ppc64Elf64Writer.hs",
        "Ppc64NcgCheck.hs",
        "Ppc64SimOracle.hs",
        "S390xBinaryEncode.hs",
        "S390xElf64Writer.hs",
        "S390xNcgCheck.hs",
        "S390xSimOracle.hs",
    ),
}

# Gates compiled -Wall -Werror from their new homes (include dir, main).
WALL_WERROR_GATES = (
    ("native-hs/codegen", "native-hs/codegen/Ppc64NcgCheck.hs"),
    ("native-hs/codegen", "native-hs/codegen/S390xNcgCheck.hs"),
    ("native-hs/mstg", "native-hs/mstg/PkgCasPhaseHook.hs"),
)

STALE_RES = (
    re.compile(r"native-hs/(?:pkg-cas|ppc64-ncg|s390x-ncg)(?![A-Za-z0-9_-])"),
    re.compile(r"-inative-hs/(?:pkg-cas|ppc64-ncg|s390x-ncg)(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./pkg-cas(?![A-Za-z0-9_-])"),
)

# Guards that intentionally name the retired island paths; skip them in
# the stale-reference sweep (this file skips itself via SELF).
GUARD_FILES = frozenset(
    {
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_qual_unified_ghc_triad.py",
    }
)
SELF = "tests/foundation/test_lane07_qual_folds_flags_triad.py"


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


class Lane07FoldRegressionTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED_DIRS:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    # Check mains are `module Main`; every other folded unit keeps the
    # module name matching its file name (no renames in the fold).
    MAIN_GATES = frozenset(
        {
            "PkgCasCheck",
            "PkgCasDynamicTooCheck",
            "PkgCasP1CutoverCheck",
            "Ppc64NcgCheck",
            "S390xNcgCheck",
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


class Lane07FoldPositiveTests(unittest.TestCase):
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
        # The fold must carry at least the known cross-island readers:
        # UnifiedGhcdDaemon (mstg) imports every PkgCas production module.
        daemon = (ROOT / "native-hs/mstg/UnifiedGhcdDaemon.hs").read_text(
            encoding="utf-8"
        )
        for mod in ("PkgCasFormat", "PkgCasHash", "PkgCasReader", "PkgCasWriter"):
            self.assertIn("import " + mod, daemon)

    def test_umbrella_and_pkg_cas_cabal_wiring(self) -> None:
        # Slice 6 home: the umbrella island folded into native-hs/mstg/.
        umbrella = (ROOT / "native-hs/mstg/ghc-jvm-umbrella.cabal").read_text(
            encoding="utf-8"
        )
        self.assertNotIn("pkg-cas", umbrella)
        self.assertIn("PkgCasFormat", umbrella)
        cabal = (ROOT / "native-hs/mstg/pkg-cas.cabal").read_text(encoding="utf-8")
        for mod in ("PkgCasUnitLoader", "PkgCasDynamicTooCheck", "PkgCasP1CutoverCheck"):
            self.assertIn(mod, cabal, "moved cabal must still wire: " + mod)

    def test_makefile_uses_unified_closures(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/mstg", text)
        self.assertIn("-inative-hs/codegen", text)
        self.assertIn("native-hs/mstg/UnifiedMstgDriverMain.hs", text)
        self.assertIn("native-hs/mstg/MstgCanonicalRtsCheck.hs", text)

    def test_folded_gates_compile_wall_werror(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc on PATH: gate compile deferred")
        with tempfile.TemporaryDirectory(prefix="lane07-fold-gates-") as tmp:
            for include, main in WALL_WERROR_GATES:
                proc = subprocess.run(
                    [
                        ghc, "--make", "-fno-code", "-O1", "-Wall", "-Werror",
                        "-i" + include, main,
                        "-odir", tmp, "-hidir", tmp,
                    ],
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


class Lane07FoldNegativeTests(unittest.TestCase):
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
                        "%s references missing file: %s" % (flag["name"], rel)
                    )
        self.assertEqual(violations, [])

if __name__ == "__main__":
    unittest.main()
