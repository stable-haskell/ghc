#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 22 Slot 1B triad: fold `core-sem-cas/` + `metadata/` + `boot/`.

`native-hs/core-sem-cas/` (the Lane 14 `cas-boot207` qualification
runner: `CasBoot207` library plus `CasBoot207Check` gate) moves flat
into `native-hs/mstg/`, where `CoreSemHasher`/`CoreSemDriver` already
live. `native-hs/metadata/` (link metadata plus the prune
transport/envelope/timing/reachability family) and `native-hs/boot/`
(boot validation/receipt/gate/policy checks) move flat into
`native-hs/driver/`, where their consumers (`SourceToJar`,
`NativeDriverMain`, `PruneCore`, `CanonicalMultibackendCompile`)
already live. The boot gate fixture tree moves with a per-source
prefix (`fixtures-boot/`). `native-hs/` goes from 20 down to 17
directories. Make-target, binary, `BUILD_ROOT` obj/dump, and Haskell
module names stay unchanged.

`native-hs/got-info-table/` holds no stale remnants: it was already
retired in an earlier fold and its `GotInfo*` members live in
`native-hs/codegen/`.

One deliberate semantic repair rides along: the boot207 runner
excluded its own sources by retired directory name
(`e == "core-sem-cas"`). The exclusion is now by runner basename
(`CasBoot207.hs` / `CasBoot207Check.hs`), so the qualified 207-module
slice is byte-identical before and after the fold and the committed
qualification report regenerates with the same corpus digest.
Failing-first evidence pre-fix: with the old directory exclusion the
moved runner sources would enter the corpus and perturb the slice.

Triad layout: regression tests fail on the pre-fix tree and pass now;
positive tests exercise valid general inputs across the repaired paths
(real GHC `-Wall -Werror` compilation of the moved entries, import
closure resolution, slice/digest preservation); negative tests verify
fail-closed refusal on retired roots, moved-module collisions, and
stale island references.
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
    "native-hs/boot",
    "native-hs/core-sem-cas",
    "native-hs/metadata",
)

# Spot members pinned by this slot (the boot, q5-domain, and
# mstg-pipeline guards pin every folded file exhaustively).
REQUIRED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/mstg": (
        "CasBoot207.hs",
        "CasBoot207Check.hs",
    ),
    "native-hs/driver": (
        "BootValidation.hs",
        "BootValidationCheck.hs",
        "BootNativeGate.hs",
        "BootNativeGateCheck.hs",
        "BootValidatorSandbox.hs",
        "CompilerFrontendPipePolicy.hs",
        "PHASEMAP.md",
        "fixtures-boot/synthetic-schema.json",
        "fixtures-boot/sample-a.json",
        "LinkMetadata.hs",
        "LinkMetadataCheck.hs",
        "Main.hs",
        "MetadataPruneTransport.hs",
        "MetadataPruneTransportCheck.hs",
        "MetadataPruneMain.hs",
        "MetadataReachability.hs",
        "MetadataReachabilityCheck.hs",
        "check_oracle.py",
        "fixtures-link-metadata/Main.link.json",
        "fixtures-metadata-prune-transport/entry.json",
        "fixtures-metadata-reachability/cases.json",
    ),
}

# Library modules carried by the fold (per-binary `Main` modules are
# compiled separately and never collide).
MOVED_LIBRARIES = (
    "CasBoot207",
    "BootValidation",
    "BootCanonicalJson",
    "BootEnvelopeCensus",
    "BootPhaseTiming",
    "BootNativeGate",
    "BootValidatorCli",
    "BootValidatorRun",
    "BootValidatorSandbox",
    "BootValidatorSnapshot",
    "BootValidatorPolicyFile",
    "CompilerFrontendPipePolicy",
    "CompilerPolicy",
    "StagePolicyIO",
    "LinkMetadata",
    "MetadataPruneCompact",
    "MetadataPruneEnvelope",
    "MetadataPruneMain",
    "MetadataPruneMemDiag",
    "MetadataPruneMemDiagPhaseAlloc",
    "MetadataPrunePlan",
    "MetadataPruneTiming",
    "MetadataPruneTransport",
    "MetadataReachability",
)

IMPORT_RE = re.compile(r"^import\s+(?:qualified\s+)?([A-Z][\w.']*)", re.M)
MODULE_RE = re.compile(r"^module\s+([A-Z][\w.']*)", re.M)

SELF = "tests/foundation/test_batch22_slot1b_folds_triad.py"
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_boot_island_fold.py",
        "tests/foundation/test_mstg_pipeline_island_fold.py",
        "tests/foundation/test_q5_domain_final_fold.py",
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_batch21_slot1b_folds_triad.py",
        "tests/foundation/test_cas_boot207_triad.py",
        "tests/foundation/test_flag_sprawl_audit.py",
    }
)

OLD_ALTERNATION = "boot|core-sem-cas|metadata"

STALE_RES = (
    re.compile(r"native-hs/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
)


def _pinned_ghc() -> str | None:
    m = re.search(r"^PINNED_GHC\s*\?*=\s*(\S+)\s*$", (ROOT / "Makefile").read_text(), re.M)
    if m is None:
        return None
    ghc = m.group(1)
    if os.path.isfile(ghc) and os.access(ghc, os.X_OK):
        return ghc
    return shutil.which(ghc)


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
            groups[-1].extend(re.findall(r"(?:^|\s)-i([^\s\\]+)", line))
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


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class Batch22Slot1BFoldsTriadTests(unittest.TestCase):
    # Regression: retired islands stay gone, folded members exist.
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directories_carry_folded_files(self) -> None:
        for unified, members in REQUIRED_MEMBERS.items():
            self.assertTrue(
                (ROOT / unified).is_dir(), f"missing unified dir: {unified}/"
            )
            for name in members:
                self.assertTrue(
                    (ROOT / unified / name).is_file(),
                    f"missing folded member: {unified}/{name}",
                )

    def test_got_info_table_holds_no_stale_remnants(self) -> None:
        self.assertFalse(
            (ROOT / "native-hs/got-info-table").exists(),
            "retired island still present: native-hs/got-info-table",
        )
        for name in (
            "GotInfoLayout.hs",
            "GotInfoLlvmEmitter.hs",
            "GotInfoMachOPatcher.hs",
            "GotSplitInfoTableCheck.hs",
        ):
            self.assertTrue(
                (ROOT / "native-hs/codegen" / name).is_file(),
                f"got-info-table heir missing: native-hs/codegen/{name}",
            )

    def test_makefile_entries_moved(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in (
            "native-hs/driver/BootValidationCheck.hs",
            "native-hs/driver/BootNativeGateCheck.hs",
            "native-hs/driver/fixtures-boot/synthetic-schema.json",
            "native-hs/driver/MetadataPruneTransportCheck.hs",
            "native-hs/driver/MetadataPruneMain.hs",
            # CasBoot207Check has no Makefile entry: test_cas_boot207_triad
            # builds it directly with bare ghc (-inative-hs/mstg).
        ):
            self.assertIn(entry, text)

    def test_makefile_closures_cover_moved_entries(self) -> None:
        for target, entry_rel in (
            ("native-boot-validation-check-build",
             "native-hs/driver/BootValidationCheck.hs"),
            ("native-metadata-prune-transport-check-build",
             "native-hs/driver/MetadataPruneTransportCheck.hs"),
        ):
            groups = _recipe_include_dirs(target)
            self.assertTrue(groups, f"no ghc command in {target}")
            incs = groups[0]
            self.assertTrue(all((ROOT / d).is_dir() for d in incs),
                            f"recipe -i dir missing in {target}: {incs}")
            self.assertTrue((ROOT / entry_rel).is_file())
            for mod in _imports_of(ROOT / entry_rel):
                if mod.split(".")[0] in ("Control", "Data", "System",
                                          "Text", "Numeric", "Foreign",
                                          "Prelude", "GHC", "Language"):
                    continue  # package modules, not island sources
                _module_path(mod, incs)

    # Positive: real GHC -Wall -Werror compilation under the new closures.
    def test_real_ghc_wall_werror_compilation(self) -> None:
        ghc = _pinned_ghc()
        self.assertIsNotNone(ghc, "PINNED_GHC not found")
        assert ghc is not None
        cases = (
            (
                "native-hs/mstg/CasBoot207Check.hs",
                [],
                ["native-hs/mstg"],
            ),
            (
                "native-hs/driver/BootValidationCheck.hs",
                ["base", "bytestring", "directory", "filepath", "text"],
                ["native-hs/driver", "native-hs/jstg"],
            ),
            (
                "native-hs/driver/MetadataPruneTransportCheck.hs",
                ["base", "bytestring", "text", "containers", "directory",
                 "filepath", "unix"],
                ["native-hs/driver", "native-hs/jstg"],
            ),
            (
                "native-hs/driver/LinkMetadataCheck.hs",
                ["base", "bytestring", "text", "containers"],
                ["native-hs/driver"],
            ),
        )
        for entry_rel, packages, incs in cases:
            with self.subTest(entry=entry_rel):
                outdir = Path("/tmp/slot22-triad") / Path(entry_rel).stem
                outdir.mkdir(parents=True, exist_ok=True)
                cmd = [ghc, "--make", "-fno-code", "-Wall", "-Werror"]
                if packages:
                    cmd += ["-hide-all-packages"]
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

    def test_moved_modules_resolve_under_new_closures(self) -> None:
        # Every moved library resolves together with its imports under the
        # unified closures (driver + mstg + jstg + native-cli mirror the real
        # Makefile recipes, e.g. BootValidatorSnapshot via PipelineTiming).
        roots = ["native-hs/driver", "native-hs/mstg", "native-hs/jstg",
                 "native-hs/native-cli"]
        checked = 0
        for lib in MOVED_LIBRARIES:
            home = next(
                (u for u in ("native-hs/mstg", "native-hs/driver")
                 if (ROOT / u / (lib + ".hs")).is_file()),
                None,
            )
            self.assertIsNotNone(home, f"moved library missing: {lib}")
            assert home is not None
            for mod in _imports_of(ROOT / home / (lib + ".hs")):
                top = mod.split(".")[0]
                if top in ("Control", "Data", "System", "Text",
                           "Numeric", "Foreign", "Prelude", "GHC",
                           "Language"):
                    continue
                _module_path(mod, roots)
                checked += 1
        self.assertGreater(checked, 0)

    def test_boot207_slice_and_digest_preserved(self) -> None:
        # The runner exclusion is basename-based now; the qualified slice
        # must equal the committed report's module list and digest.
        import json

        def walk(dir: Path) -> list[str]:
            found: list[str] = []
            for entry in sorted(p.name for p in dir.iterdir()):
                path = dir / entry
                if path.is_dir():
                    found.extend(walk(path))
                elif path.suffix == ".hs":
                    if path.name in ("CasBoot207.hs",
                                     "CasBoot207Check.hs"):
                        continue
                    found.append(str(path.relative_to(ROOT / "native-hs")))
            return found

        def fnv1a64_hex(text: str) -> str:
            state = 14695981039346656037
            for byte in text.encode("utf-8"):
                state = ((state ^ byte) * 1099511628211) % (1 << 64)
            return "%016x" % state

        paths = walk(ROOT / "native-hs")
        report = json.loads(
            (ROOT / "docs/reports/cas-boot207-qualification.json")
            .read_text(encoding="utf-8")
        )
        self.assertEqual(len(paths[:207]), 207)
        self.assertEqual([m["path"] for m in report["modules"]],
                         paths[:207])
        self.assertEqual(report["corpus"]["digest"],
                         fnv1a64_hex("\n".join(paths[:207])))

    # Negative: fail closed on retired roots and collisions.
    def test_retired_roots_fail_closed(self) -> None:
        for dead in RETIRED:
            with self.assertRaises(LookupError):
                _module_path("CasBoot207", [dead])
            with self.assertRaises(LookupError):
                _module_path("BootValidation", [dead])
            with self.assertRaises(LookupError):
                _module_path("MetadataPruneTransport", [dead])
        with self.assertRaises(LookupError):
            _module_path("NoSuchModuleXyz", ["native-hs/driver"])

    def test_zero_module_collisions(self) -> None:
        declared: dict[str, str] = {}
        for unified in ("native-hs/driver", "native-hs/mstg"):
            for hs in sorted((ROOT / unified).rglob("*.hs")):
                m = MODULE_RE.search(hs.read_text(encoding="utf-8"))
                if m is None or m.group(1) == "Main":
                    continue  # per-binary mains compile separately
                rel = str(hs.relative_to(ROOT))
                if "stage2-shims" in rel:
                    continue  # dormant shims shadow no -i root
                self.assertNotIn(
                    m.group(1), declared,
                    f"duplicate module {m.group(1)}: "
                    f"{declared.get(m.group(1))} vs {rel}",
                )
                declared[m.group(1)] = rel
        for lib in MOVED_LIBRARIES:
            self.assertIn(lib, declared)

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel in GUARD_FILES:
                continue  # these files intentionally name the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if any(rx.search(line) for rx in STALE_RES):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
