#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``qual-consolidation`` Slice 7 (final push).

Fold batch (``native-hs/`` 13 -> 12 directories, flat moves, module
names unchanged):

* ``native-hs/arm32/`` (the ARMv7-A (A32) NCG backend: 35
  ``Arm32*``/``Elf32*``/``MstgToArm32Atoms`` modules, zero filename
  collisions with ``codegen/``, zero module renames, one in-tree reader
  -- ``PureThLiveProbe`` in ``mstg/``, whose ``pure-th.cabal`` already
  carries ``../codegen`` alongside the retired ``../arm32`` closure)
  into ``native-hs/codegen/`` -- the NCG home alongside the
  ``Arm64``/``Rv64``/``X86_64`` atoms and the earlier
  ``ppc64-ncg``/``s390x-ncg`` folds. The three ``check-arm32-*``
  Makefile targets keep working from the unified home with the retired
  ``-inative-hs/arm32`` include closure dropped, and the
  ``pure-th-live.sh``/``pure-th.cabal`` closures drop their duplicate
  island entries in favor of the unified ``codegen`` home.

Flag-sprawl retirement leg: the dead ``-inative-hs/arm32`` include
closures (three Makefile targets plus the live-probe script) and the
stale ``../arm32`` cabal source dir are retired with the island; the
full ``retire-dead`` set (215 rows) is re-audited and every row still
has live test-side defining rows on disk (harness scaffolding, auditor
fixtures, refusal pins), so zero additional safe row deletions exist --
the fail-closed guards below pin that outcome instead of inventing
deletions that would break live targets. The surviving
``retire-commit-default`` set (42 rows) and the A/B gate experiment
tokens keep resolving to live production reads.

Defect under test: the Slice-2/Slice-5/reloc guards pinned ``arm32/``
as an immovable live island (``LIVE_ISLAND_FILES``, ``WALL_WERROR_GATES``,
``ARM32`` home) while ``INV-QUAL-001`` requires cohesive hierarchy
members to consolidate into the unified tree -- the ``ppc64-ncg`` and
``s390x-ncg`` -> ``codegen`` precedents the same guards already record.
This slice resolves the tension honestly by genuinely retiring the
directory (updating each pin with the fold record, not by editing a
guard to bless a live island): every live requirement moves with it.

Regression: the retired island directory stays gone, all 35 folded
members stay present under ``native-hs/codegen/`` with stable module
names, the flag-sprawl audit stays in sync with unchanged bucket counts
(215 ``retire-dead`` = 181 env + 34 sysprop, 42
``retire-commit-default``), and every A/B gate experiment token keeps
a live production read.

Positive (+): every ``import`` of a folded module across the repo
resolves to the unified home; the Makefile carries the unified ``-i``
closures and entry points; the retired cabal/script ``arm32`` closures
are gone while ``../codegen`` keeps the cross-home reader wired; the
moved gates typecheck ``-O1 -Wall -Werror`` clean from the new home.

Negative (-): no ``Makefile``/``scripts``/``tests``/``native-hs``
source references the retired island path; every ``retire-dead``
registry row keeps zero production reads with no defining file under
the retired directory or missing from disk; synthetic mention-only
shapes stay ``retire-dead`` but leave it the moment a real production
read appears.
"""

from __future__ import annotations

import importlib.util
import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"
GATE_SCRIPT = ROOT / "scripts/run_ab_reeval.py"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_flag_sprawl")

RETIRED_DIRS = (
    "native-hs/arm32",
)

# Unified home -> folded member file names (no renames, no collisions).
FOLDED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/codegen": (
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
    ),
}

# Gates typechecked -O1 -Wall -Werror from the new home (include dirs,
# extra packages, main). The NCG suite gate is codegen-local; the
# MSTG-lowering library gate proves the cross-home reader direction
# (codegen module over mstg hierarchy modules) still resolves.
WALL_WERROR_GATES = (
    ((("native-hs/codegen",),
      ("base", "bytestring", "containers")),
     "native-hs/codegen/Arm32NcgCheck.hs"),
    ((("native-hs/codegen", "native-hs/mstg", "native-hs/jstg"),
      ("base", "bytestring", "containers")),
     "native-hs/codegen/MstgToArm32Atoms.hs"),
)

GATE_FLAGS = (
    "-O1",
    "-Wall",
    "-Werror",
)

STALE_RES = (
    re.compile(r"native-hs/arm32(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/arm32(?![A-Za-z0-9_-])"),
    re.compile(r"-inative-hs/arm32(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./arm32(?![A-Za-z0-9_-])"),
)

# Guards that intentionally name the retired island path; skip them in
# the stale-reference sweep (this file skips itself via SELF).
GUARD_FILES = frozenset(
    {
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_qual_consolidation_s8_triad.py",
    }
)
SELF = "tests/foundation/test_qual_consolidation_s7_triad.py"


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


def _gate_tokens() -> list[str]:
    """Exact driver tokens from the A/B gate script."""
    found: list[str] = []
    for line in GATE_SCRIPT.read_text(encoding="utf-8").splitlines():
        for match in re.findall(r"-D(ghcjvm\.[A-Za-z0-9_.]+)=", line):
            name = match.rstrip(".")
            if name and name != "ghcjvm" and name not in found:
                found.append(name)
    return found


def write_tree(root: Path, files: dict) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def scan_files(files: dict):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        write_tree(root, files)
        return audit.scan_root(root)


class Slice7FoldRegressionTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED_DIRS:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    # The check gates are `module Main`; the libraries keep the module
    # name matching the file name (no renames in the fold).
    MAIN_GATES = frozenset(
        {
            "Arm32NcgCheck",
            "Arm32DirectCompilerMain",
            "Arm32DirectCodegenCheck",
            "Arm32RelocUnwindCheck",
            "Arm32Phase0And5LiveCheck",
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

    def test_bucket_counts_pinned(self) -> None:
        reg = json.loads(REGISTRY.read_text(encoding="utf-8"))
        by_bucket: dict[str, int] = {}
        for flag in reg["flags"]:
            by_bucket[flag["bucket"]] = by_bucket.get(flag["bucket"], 0) + 1
        # Re-audited outcome: no safe row deletions beyond the retired
        # include closures, so the headline counts hold.
        self.assertEqual(by_bucket.get("retire-dead"), 215)
        self.assertEqual(by_bucket.get("retire-commit-default"), 42)
        kinds = [f["kind"] for f in reg["flags"] if f["bucket"] == "retire-dead"]
        self.assertEqual(sum(1 for k in kinds if k == "env"), 181)
        self.assertEqual(sum(1 for k in kinds if k == "sysprop"), 34)

    def test_gate_experiment_flags_still_live(self) -> None:
        tokens = _gate_tokens()
        self.assertGreater(len(tokens), 0, "A/B gate experiment set is empty")
        by_name = {f["name"]: f for f in json.loads(REGISTRY.read_text(encoding="utf-8"))["flags"]}
        violations: list[str] = []
        for token in tokens:
            row = by_name.get(token)
            if row is None:
                violations.append("%s missing from registry" % token)
            elif row["production_reads"] < 1:
                violations.append("%s has no production read" % token)
        self.assertEqual(violations, [])


class Slice7FoldPositiveTests(unittest.TestCase):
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
        # The cross-home reader resolves through the unified home: the
        # mstg live probe imports the folded lowering modules.
        probe = (ROOT / "native-hs/mstg/PureThLiveProbe.hs").read_text(
            encoding="utf-8"
        )
        for mod in (
            "MstgToArm32Atoms",
            "Arm32SimOracle",
            "Arm32ElfInterwork",
            "Elf32Writer",
            "Elf32Verifier",
        ):
            self.assertIn("import " + mod, probe, "live probe lost import: " + mod)
            matches = [
                home
                for home, members in FOLDED_MEMBERS.items()
                for name in members
                if name == mod + ".hs"
            ]
            self.assertEqual(matches, ["native-hs/codegen"])

    def test_makefile_carries_unified_closures(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in (
            "native-hs/codegen/Arm32NcgCheck.hs",
            "native-hs/codegen/Arm32DirectCompilerMain.hs",
            "native-hs/codegen/Arm32DirectCodegenCheck.hs",
        ):
            self.assertIn(entry, text, "Makefile entry point missing: " + entry)
        self.assertIn("-inative-hs/codegen", text)
        for stale in (
            "-inative-hs/arm32",
            "native-hs/arm32/Arm32NcgCheck.hs",
            "native-hs/arm32/Arm32DirectCompilerMain.hs",
            "native-hs/arm32/Arm32DirectCodegenCheck.hs",
        ):
            self.assertNotIn(stale, text, "retired island closure left: " + stale)

    def test_cabal_and_probe_script_drop_retired_closure(self) -> None:
        cabal = (ROOT / "native-hs/mstg/pure-th.cabal").read_text(encoding="utf-8")
        self.assertNotIn("../arm32", cabal, "moved manifest kept retired closure")
        self.assertIn("../codegen", cabal, "moved manifest lost codegen closure")
        live = (ROOT / "native-hs/mstg/pure-th-live.sh").read_text(encoding="utf-8")
        self.assertNotIn("-inative-hs/arm32", live, "live script kept retired closure")
        self.assertIn("-inative-hs/codegen", live, "live script lost codegen closure")

    def test_folded_gates_compile_wall_werror(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc on PATH: gate compile deferred")
        with tempfile.TemporaryDirectory(prefix="slice7-fold-gates-") as tmp:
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


class Slice7FoldNegativeTests(unittest.TestCase):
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
        reg = json.loads(REGISTRY.read_text(encoding="utf-8"))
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

    # Fragment-built synthetic leaf: concatenations never form an exact
    # leaf literal on one source line, so this module contributes zero
    # live-registry rows itself (mirrors the S3/Slice-2 discipline).
    _S7_LEAF = "s7synth" + "Widget"
    _S7_PROP = "ghcjvm." + _S7_LEAF

    def test_bucket_discriminates_synthetic_controls(self) -> None:
        # Mention-only shapes stay retire-dead but leave it the moment a
        # real production read appears: the bucket is not a sink.
        # Shapes mirror the S3 Java fixtures (exact read call vs bare
        # constant), with the leaf fragment-built above.
        hw = _load("audit_flag_sprawl")
        prod_read = (
            'boolean v = Boolean.getBoolean("%s");\n' % self._S7_PROP
        )
        mention_only = (
            'package fixture;\n  public static final String P = "%s";\n'
            % self._S7_PROP
        )
        prod_by_name = {
            (e.kind, e.name): e
            for e in hw.build_inventory(
                scan_files(
                    {"jvm/rts/src/fixture/rts/FixtureS7Read.java": prod_read}
                )
            )
        }
        self.assertIn(("sysprop", self._S7_PROP), prod_by_name)
        self.assertNotEqual(
            prod_by_name[("sysprop", self._S7_PROP)].bucket, "retire-dead"
        )
        mention_by_name = {
            (e.kind, e.name): e
            for e in hw.build_inventory(
                scan_files(
                    {
                        "jvm/rts/src/fixture/rts/FixtureS7Phantom.java": (
                            mention_only
                        )
                    }
                )
            )
        }
        self.assertIn(("sysprop", self._S7_PROP), mention_by_name)
        self.assertEqual(
            mention_by_name[("sysprop", self._S7_PROP)].bucket, "retire-dead"
        )


if __name__ == "__main__":
    unittest.main()
