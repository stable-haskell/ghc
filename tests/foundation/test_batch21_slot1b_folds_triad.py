#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 21 Slot 1B triad: fold `probes/` + `self-hosted/` into `driver/`.

`native-hs/probes/` (probe checks consumed by the driver/seam closures)
and `native-hs/self-hosted/` (the Stage-2 `SelfHostedCompilerMain` plus its
base-only `Data/` container/ByteString shims) move flat into
`native-hs/driver/`, taking `native-hs/` from 21 down to 19 directories.
Target, binary, and module names stay unchanged.

Two defects are repaired by this slot's fold:

1. ``SelfHostedBootstrapDriver.java`` still pointed its frontend ``-i``
   closure at islands retired long ago (``self-hosted-shims``,
   ``classfile-writer``, ``plan-model``, ``link-metadata``,
   ``metadata-reachability``) and at ``native-hs/self-hosted/`` itself.
   Failing-first evidence pre-fix: the closure resolver below reported
   the recipe's ``-i`` set as missing the directory carrying
   ``SelfHostedCompilerMain.hs``. The folded heirs are
   ``native-hs/driver/stage2-shims/`` (dormant shims only), ``codegen``,
   ``plan``, ``jstg``, and ``metadata``.
2. Landing the ``Data/`` shim tree at the ``-i driver`` root shadowed
   package ``Data.ByteString`` (``BS.hGet`` unresolvable) for every
   driver-closure recipe. Failing-first evidence pre-fix: ``-fno-code
   -Wall -Werror`` typecheck of ``StagePolicyOsProbeCheck`` failed in
   ``BoundedInput`` once the shims sat at the driver root. The shims
   nest under ``native-hs/driver/stage2-shims/`` instead, which no
   Makefile recipe puts on ``-i``.

Triad layout: regression tests fail on the pre-fix tree and pass now;
positive tests exercise valid general inputs across the repaired paths;
negative tests verify fail-closed refusal on missing roots and
unresolvable modules.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/probes",
    "native-hs/self-hosted",
)

# Every file moved by the fold, grouped by unified directory.
REQUIRED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/driver": (
        "ResourceDigestBatch.hs",
        "ResourceDigestBatchCheck.hs",
        "SchemaProbe.hs",
        "SchemaProbeCheck.hs",
        "SchemaProbeInput.hs",
        "SchemaWorkCheck.hs",
        "StagePolicyOsProbe.hs",
        "StagePolicyOsProbeCheck.hs",
        "README-resource-digest-batch.md",
        "README-schema-probe.md",
        "fixtures-stage-policy-os-probe/os-probe/StagePolicyOsProbeFixture.java",
        "SelfHostedCompilerMain.hs",
        "stage2-shims/Data/ByteString.hs",
        "stage2-shims/Data/ByteString/Builder.hs",
        "stage2-shims/Data/IntMap/Strict.hs",
        "stage2-shims/Data/IntSet.hs",
        "stage2-shims/Data/Map/Strict.hs",
        "stage2-shims/Data/Set.hs",
    ),
}

# Library modules carried by the fold (Main modules are per-binary).
MOVED_LIBRARIES = (
    "ResourceDigestBatch",
    "SchemaProbeInput",
    "StagePolicyOsProbe",
)

IMPORT_RE = re.compile(r"^import\s+(?:qualified\s+)?([A-Z][\w.']*)", re.M)
BOOT_TOPS = frozenset(
    {
        "Control",
        "Data",
        "System",
        "Text",
        "Numeric",
        "Foreign",
        "Prelude",
        "GHC",
        "Language",
    }
)

SELF = "tests/foundation/test_batch21_slot1b_folds_triad.py"
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_probes_island_fold.py",
        "tests/foundation/test_q5_domain_final_fold.py",
        "tests/foundation/test_remaining_island_folds.py",
    }
)

STALE_RES = (
    re.compile(r"native-hs/(?:probes|self-hosted)(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/(?:probes|self-hosted)(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./(?:probes|self-hosted)(?![A-Za-z0-9_-])"),
)

JAVA_DRIVER = (
    "jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java"
)


def _pinned_ghc() -> str | None:
    m = re.search(r"^PINNED_GHC\s*\?*=\s*(\S+)\s*$", (ROOT / "Makefile").read_text(), re.M)
    if m is None:
        return None
    ghc = m.group(1)
    if os.path.isfile(ghc) and os.access(ghc, os.X_OK):
        return ghc
    which = shutil.which(ghc)
    return which


def _recipe_include_dirs(target: str) -> list[list[str]]:
    """Return the ``-i`` dir list of every ``ghc --make`` command in ``target``."""
    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    pat = "^" + re.escape(target) + r":.*?\n((?:\t.*\n)+)"
    m = re.search(pat, text, re.M)
    assert m is not None, f"Makefile target missing: {target}"
    groups: list[list[str]] = []
    for line in m.group(1).splitlines():
        if "PINNED_GHC" in line:
            groups.append([])
        if groups:
            groups[-1].extend(re.findall(r"-i([^\s\\]+)", line))
    return [g for g in groups]


def _imports_of(path: Path) -> list[str]:
    return IMPORT_RE.findall(path.read_text(encoding="utf-8"))


def _module_path(dotted: str, inc_dirs: list[str]) -> Path:
    """Resolve a (possibly hierarchical) module against ``-i`` dirs.

    Fail closed with ``LookupError``: mirrors ``ghc --make`` source search
    without naming any retired island.
    """
    rel = Path(*dotted.split(".")).with_suffix(".hs")
    for inc in inc_dirs:
        cand = ROOT / inc / rel
        if cand.is_file():
            return cand
    raise LookupError(f"unresolvable module {dotted} under {inc_dirs}")


def _java_includes() -> tuple[list[str], list[str]]:
    """Parse the bootstrap driver's ``-i`` dirs and ``.hs`` entry points."""
    text = (ROOT / JAVA_DRIVER).read_text(encoding="utf-8")
    incs = [
        m.group(1)
        for m in re.finditer(r'"-i"\s*\+\s*repoRoot\.resolve\("([^"]+)"\)', text)
    ]
    entries = [
        m.group(1)
        for m in re.finditer(r'repoRoot\.resolve\("([^"]+\.hs)"\)', text)
    ]
    return incs, entries


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs", "jvm"):
        for suffix in (".py", ".hs", ".sh", ".java", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class Batch21Slot1BFoldsTriadTests(unittest.TestCase):
    # Regression: retired islands stay gone, folded members exist.
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directory_carries_every_folded_file(self) -> None:
        for unified, members in REQUIRED_MEMBERS.items():
            self.assertTrue(
                (ROOT / unified).is_dir(), f"missing unified dir: {unified}/"
            )
            for name in members:
                self.assertTrue(
                    (ROOT / unified / name).is_file(),
                    f"missing folded member: {unified}/{name}",
                )

    def test_java_bootstrap_closure_resolves(self) -> None:
        incs, entries = _java_includes()
        self.assertIn("native-hs/driver/SelfHostedCompilerMain.hs", entries)
        for inc in incs:
            self.assertTrue(
                (ROOT / inc).is_dir(), f"bootstrap -i dir missing: {inc}"
            )
            self.assertNotIn("self-hosted-shims", inc)
            self.assertNotIn("classfile-writer", inc)
            self.assertNotIn("plan-model", inc)
            self.assertNotIn("link-metadata", inc)
        entry = ROOT / "native-hs/driver/SelfHostedCompilerMain.hs"
        self.assertTrue(entry.is_file())
        # Only these container/ByteString surface modules are shimmed for
        # Stage 2; every other Data.* import is package `base`.
        shimmed = {
            "Data.ByteString",
            "Data.ByteString.Builder",
            "Data.IntMap.Strict",
            "Data.IntSet",
            "Data.Map.Strict",
            "Data.Set",
        }
        for mod in _imports_of(entry):
            top = mod.split(".")[0]
            if top in BOOT_TOPS and mod not in shimmed:
                continue
            if mod in shimmed:
                self.assertTrue(
                    (ROOT / "native-hs/driver/stage2-shims"
                     / Path(*mod.split(".")).with_suffix(".hs")).is_file(),
                    f"shim missing: {mod}",
                )
                continue
            _module_path(mod, incs)

    def test_makefile_probe_entries_moved(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in (
            "native-hs/driver/ResourceDigestBatchCheck.hs",
            "native-hs/driver/StagePolicyOsProbeCheck.hs",
            "native-hs/driver/SchemaProbe.hs",
            "native-hs/driver/SchemaProbeCheck.hs",
            "native-hs/driver/SchemaWorkCheck.hs",
        ):
            self.assertIn(entry, text)

    def test_makefile_probe_closures_cover_imports(self) -> None:
        checked = 0
        for target, entry_rel in (
            ("native-stage-policy-os-probe-check-build",
             "native-hs/driver/StagePolicyOsProbeCheck.hs"),
            ("native-resource-digest-batch-check-build",
             "native-hs/driver/ResourceDigestBatchCheck.hs"),
            ("native-schema-probecheck-build",
             "native-hs/driver/SchemaProbeCheck.hs"),
        ):
            groups = _recipe_include_dirs(target)
            self.assertTrue(groups, f"no ghc command in {target}")
            incs = groups[0]
            self.assertTrue(all((ROOT / d).is_dir() for d in incs),
                            f"recipe -i dir missing in {target}: {incs}")
            self.assertTrue((ROOT / entry_rel).is_file())
            for mod in _imports_of(ROOT / entry_rel):
                if mod.split(".")[0] in BOOT_TOPS:
                    continue
                _module_path(mod, incs)
                checked += 1
        self.assertGreater(checked, 0)

    # Positive: real GHC -Wall -Werror compilation under the new closures.
    def test_real_ghc_wall_werror_compilation(self) -> None:
        ghc = _pinned_ghc()
        self.assertIsNotNone(ghc, "PINNED_GHC not found")
        cases = (
            (
                "native-hs/driver/SchemaProbe.hs",
                ["base", "bytestring", "text"],
                ["native-hs/driver", "native-hs/jstg", "native-hs/boot"],
            ),
            (
                "native-hs/driver/StagePolicyOsProbeCheck.hs",
                ["base", "directory", "filepath", "unix", "bytestring", "text"],
                ["native-hs/driver", "native-hs/boot",
                 "native-hs/frontend-tools", "native-hs/jstg",
                 "native-hs/native-cli"],
            ),
        )
        for entry_rel, packages, incs in cases:
            with self.subTest(entry=entry_rel):
                outdir = Path("/tmp/slot1b-triad") / Path(entry_rel).stem
                outdir.mkdir(parents=True, exist_ok=True)
                cmd = [ghc, "--make", "-fno-code", "-Wall", "-Werror",
                       "-hide-all-packages"]
                for pkg in packages:
                    cmd += ["-package", pkg]
                for inc in incs:
                    cmd.append(f"-i{inc}")
                cmd += [entry_rel, "-outputdir", str(outdir)]
                proc = subprocess.run(
                    cmd, cwd=str(ROOT), capture_output=True, text=True,
                    timeout=300,
                )
                self.assertEqual(
                    proc.returncode, 0,
                    f"{entry_rel} failed:\n{proc.stderr[-3000:]}",
                )

    def test_make_target_and_binary_names_unchanged(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for target in (
            "native-schema-probe-build:",
            "native-schema-probecheck-build:",
            "native-schema-workcheck-build:",
            "native-stage-policy-os-probe-check-build:",
            "native-resource-digest-batch-check-build:",
            "native-pipeline-digest-batch-check-build:",
        ):
            self.assertIn(target, text)
        for binary in (
            "bin/schema-probe",
            "bin/schema-probecheck",
            "bin/schema-workcheck",
            "bin/stage-policy-os-probe-check",
            "bin/resource-digest-batch-check",
        ):
            self.assertIn(binary, text)

    # Negative: fail closed on missing roots; zero collisions.
    def test_retired_roots_fail_closed(self) -> None:
        with self.assertRaises(LookupError):
            _module_path("ResourceDigestBatch", ["native-hs/probes"])
        with self.assertRaises(LookupError):
            _module_path("SelfHostedCompilerMain", ["native-hs/self-hosted"])
        with self.assertRaises(LookupError):
            _module_path("NoSuchModuleXyz", ["native-hs/driver"])

    def test_zero_module_collisions_with_driver(self) -> None:
        proc = subprocess.run(
            ["git", "ls-tree", "-r", "--name-only", "HEAD", "native-hs/driver"],
            cwd=str(ROOT), capture_output=True, text=True, check=True,
        )
        preexisting = {Path(p).name for p in proc.stdout.splitlines()}
        moved = [Path(m).name for m in REQUIRED_MEMBERS["native-hs/driver"]]
        overlap = preexisting.intersection(moved)
        self.assertEqual(overlap, set())
        declared: dict[str, str] = {}
        for hs in sorted((ROOT / "native-hs/driver").rglob("*.hs")):
            m = re.search(r"^module\s+([A-Z][\w.']*)", hs.read_text(), re.M)
            if m:
                rel = str(hs.relative_to(ROOT))
                if "stage2-shims" in rel:
                    continue  # dormant shims shadow nothing on -i driver
                if m.group(1) == "Main":
                    continue  # per-binary mains are compiled separately
                self.assertNotIn(
                    m.group(1), declared,
                    f"duplicate module {m.group(1)}: {declared.get(m.group(1))} vs {rel}",
                )
                declared[m.group(1)] = rel
        for lib in MOVED_LIBRARIES:
            self.assertIn(lib, declared)

    def test_shims_shadow_no_include_root(self) -> None:
        roots = ("native-hs/driver", "native-hs/codegen", "native-hs/mstg",
                 "native-hs/boot", "native-hs/jstg", "native-hs/native-cli",
                 "native-hs/frontend-tools", "native-hs/plan")
        for root in roots:
            self.assertFalse(
                (ROOT / root / "Data" / "ByteString.hs").exists(),
                f"shim shadows -i {root}",
            )
        self.assertTrue(
            (ROOT / "native-hs/driver/stage2-shims/Data/ByteString.hs").is_file()
        )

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
