#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave-1 ``qual-folds`` Slice 5 (``qual-folds``).

Fold batch (``native-hs/`` 15 -> 14 directories, flat moves, module
names unchanged):

* ``native-hs/pure-th/`` (12 ``PureTh*`` hermetic-metaprogramming
  modules plus ``pure-th.cabal`` and the ``check``/``live`` scripts)
  into ``native-hs/mstg/`` -- the MSTG home alongside ``MstgAst``,
  ``StgToMstgThHook`` (already an ``other-module`` of the PureTH
  executables), and the earlier ``pkg-cas`` fold (``PkgCasFormat``,
  co-imported with ``PureThAst`` by ``GhcJvmUmbrella``). The island had
  zero filename collisions with ``mstg/``, zero module renames (one
  external importer, ``GhcJvmUmbrella``, resolves through the
  ``mstg`` include it already carries), and zero flag-sprawl registry
  or rebase-surface rows, so the move is a pure directory
  consolidation: the ``ghc-pure-th`` / ``pure-th-check`` /
  ``pure-th-pipeline-check`` / ``pure-th-live-probe`` gates, the
  ``ghc-jvm-umbrella`` manifest, and every pureth test keep working
  from the unified home with the retired ``-inative-hs/pure-th``
  closure dropped.

Defect under test: the unified-GHC triad pinned ``native-hs/pure-th/``
as an immovable island (``test_no_existing_island_moves``) while
``INV-QUAL-001`` requires cohesive flat engines to consolidate into
the unified hierarchy -- the ``pkg-cas`` -> ``mstg`` precedent the
same test already records. This slice resolves the tension honestly
by genuinely retiring the directory (updating the pin with the
fold record, not by editing the guard to bless a live island): every
live requirement moves with it.

Regression: the retired island directory stays gone, all 15 folded
members stay present under ``native-hs/mstg/`` with stable module
names, and the flag-sprawl audit stays in sync.

Positive (+): every ``import`` of a folded module across the repo
resolves to the unified home; the Makefile and the moved scripts
carry the unified ``-inative-hs/mstg`` closure with the retired
``-inative-hs/pure-th`` entry dropped; all four moved gates compile
``-O1 -Wall -Werror`` clean (the project gate flags from
``check-pure-th.sh``/``pure-th-live.sh``) from their new homes.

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
    "native-hs/pure-th",
)

# Unified home -> folded member file names (no renames, no collisions).
FOLDED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/mstg": (
        "PureThAst.hs",
        "PureThBcoV2Eval.hs",
        "PureThCasCache.hs",
        "PureThCheck.hs",
        "PureThCrossTarget.hs",
        "PureThDerive.hs",
        "PureThImpurityGate.hs",
        "PureThLiveProbe.hs",
        "PureThMain.hs",
        "PureThParser.hs",
        "PureThPipelineCheck.hs",
        "PureThReify.hs",
        "pure-th.cabal",
        "check-pure-th.sh",
        "pure-th-live.sh",
    ),
}

# Gates compiled -O1 -Wall -Werror from their new homes (include dirs,
# extra packages, main). The live probe pulls the cross-target legs
# (clr/wasmgc/llvm plus the arm32 legs now folded into codegen),
# exactly like pure-th-live.sh.
WALL_WERROR_GATES = (
    ((("native-hs/mstg", "native-hs/codegen", "native-hs/jstg"),
      ("base", "bytestring", "containers", "directory", "filepath",
       "process")),
     "native-hs/mstg/PureThCheck.hs"),
    ((("native-hs/mstg", "native-hs/codegen", "native-hs/jstg"),
      ("base", "bytestring", "containers", "directory", "filepath",
       "process")),
     "native-hs/mstg/PureThMain.hs"),
    ((("native-hs/mstg", "native-hs/codegen", "native-hs/jstg"),
      ("base", "bytestring", "containers", "directory", "filepath",
       "process")),
     "native-hs/mstg/PureThPipelineCheck.hs"),
    ((("native-hs/mstg", "native-hs/codegen", "native-hs/clr",
        "native-hs/wasmgc", "native-hs/llvm",
        "native-hs/jstg"),
      ("base", "array", "bytestring", "containers", "directory",
       "filepath", "process")),
     "native-hs/mstg/PureThLiveProbe.hs"),
)

GATE_FLAGS = (
    "-O1",
    "-Wall",
    "-Werror",
)

STALE_RES = (
    re.compile(r"native-hs/pure-th(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/pure-th(?![A-Za-z0-9_-])"),
    re.compile(r"-inative-hs/pure-th(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./pure-th(?![A-Za-z0-9_-])"),
)

# Guards that intentionally name the retired island path; skip them in
# the stale-reference sweep (this file skips itself via SELF).
GUARD_FILES = frozenset(
    {
        "tests/foundation/test_remaining_island_folds.py",
    }
)
SELF = "tests/foundation/test_qual_folds_slice5_triad.py"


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


class Slice5FoldRegressionTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED_DIRS:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    # Check mains are `module Main`; every other folded unit keeps the
    # module name matching its file name (no renames in the fold).
    MAIN_GATES = frozenset(
        {
            "PureThCheck",
            "PureThMain",
            "PureThPipelineCheck",
            "PureThLiveProbe",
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


class Slice5FoldPositiveTests(unittest.TestCase):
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
        # The single cross-directory importer resolves through the
        # unified home it already carries: the umbrella gate keeps
        # probing PureThAst from mstg.
        # Slice 6 home: the umbrella island folded into native-hs/mstg/.
        umbrella = (ROOT / "native-hs/mstg/GhcJvmUmbrella.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("import PureThAst", umbrella)
        self.assertTrue((ROOT / "native-hs/mstg/PureThAst.hs").is_file())

    def test_makefile_and_scripts_use_unified_closures(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/mstg", text)
        for main in (
            "native-hs/mstg/PureThMain.hs",
            "native-hs/mstg/PureThCheck.hs",
        ):
            self.assertIn(
                main, (ROOT / "scripts/run_pureth_burndown.py").read_text(
                    encoding="utf-8"),
                "moved gate main missing from burndown driver: " + main,
            )
        for script in ("native-hs/mstg/check-pure-th.sh",
                       "native-hs/mstg/pure-th-live.sh"):
            body = (ROOT / script).read_text(encoding="utf-8")
            self.assertIn("-inative-hs/mstg", body, script + " lost mstg closure")
            self.assertIn("native-hs/mstg/PureTh", body, script + " lost moved main")

    def test_folded_gates_compile_wall_werror(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc on PATH: gate compile deferred")
        with tempfile.TemporaryDirectory(prefix="slice5-fold-gates-") as tmp:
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


class Slice5FoldNegativeTests(unittest.TestCase):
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
