#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5H (Batch 22 Slot 1B): the `native-hs/boot/` island is folded into `native-hs/driver/`.

History: the seven `native-hs/boot-*` micro-islands were first folded
into `native-hs/boot/`; this slot folds that island into
`native-hs/driver/`, where its consumers (`SourceToJar`,
`NativeDriverMain`, `CanonicalMultibackendCompile`) already live. The
gate fixture tree moves with a per-source prefix
(`fixtures-boot/`, following the probes precedent) so a later
`native-cli/` fold cannot collide on a bare `fixtures/` name.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, the unified directory must carry every moved
module, fixture, and doc, and no code reference may point at a retired
island path. Make target names (`native-boot-validation-check-build`),
dump prefixes, and build-product binary names (`boot-validation-check`)
intentionally keep their historical names and are NOT island-path
references.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/boot-canonical-json",
    "native-hs/boot-envelope-census",
    "native-hs/boot-native-gate-fixtures",
    "native-hs/boot-phase-timing",
    "native-hs/boot-validation",
    "native-hs/boot-validator-cli",
    "native-hs/boot-validator-sandbox",
    "native-hs/boot",
)

# Members that must exist under the unified directory after the fold.
UNIFIED = "native-hs/driver"
REQUIRED_MEMBERS = (
    "BootCanonicalJson.hs",
    "BootCanonicalJsonCheck.hs",
    "BootCanonicalJsonProbe.hs",
    "BootFullValidationCheck.hs",
    "BootEnvelopeCensus.hs",
    "BootEnvelopeCensusCheck.hs",
    "BootEnvelopeCensusProbe.hs",
    "BootPhaseTiming.hs",
    "BootPhaseTimingCheck.hs",
    "BootPhaseTimingFallbackCheck.hs",
    "PHASEMAP.md",
    "BootNativeGate.hs",
    "BootNativeGateCheck.hs",
    "BootNativeMint.hs",
    "BootNativeReceipt.hs",
    "BootNativeReceiptCheck.hs",
    "BootValidation.hs",
    "BootValidationCheck.hs",
    "BootValidatorCleanupOwnedCheck.hs",
    "BootValidatorCli.hs",
    "BootValidatorCliCheck.hs",
    "BootValidatorDiagCheck.hs",
    "BootValidatorLaunch.hs",
    "BootValidatorRun.hs",
    "BootValidatorRunCheck.hs",
    "BootValidatorSnapshot.hs",
    "BootValidatorSnapshotTimingCheck.hs",
    "BootValidatorPolicyFile.hs",
    "BootValidatorPolicyFileCheck.hs",
    "BootValidatorSandbox.hs",
    "BootValidatorSandboxCheck.hs",
    "CompilerFrontendPipePolicy.hs",
    "CompilerFrontendPolicyCheck.hs",
    "CompilerPolicy.hs",
    "CompilerPolicyCheck.hs",
    "StagePolicyIO.hs",
    "StagePolicyIOCheck.hs",
    "fixtures-boot/malformed-doc.json",
    "fixtures-boot/noncanonical-doc.json",
    "fixtures-boot/valid-boot-doc.json",
    "fixtures-boot/valid-boot-schema.json",
    "fixtures-boot/sample-a.json",
    "fixtures-boot/sample-b.json",
    "fixtures-boot/synthetic-schema.json",
)

STALE_RE = re.compile(
    r"native-hs/boot(?:-(?:canonical-json|envelope-census|native-gate-fixtures"
    r"|phase-timing|validation|validator-cli|validator-sandbox))?"
    r"(?![A-Za-z0-9_-])"
)

SELF = "tests/foundation/test_boot_island_fold.py"
# Sibling INV-QUAL-001 guards intentionally name the retired island paths,
# and the flag-sprawl audit names a synthetic `native-hs/boot/FixtureEngine.hs`
# phantom path that never existed on disk.
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_batch22_slot1b_folds_triad.py",
        "tests/foundation/test_flag_sprawl_audit.py",
    }
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class BootIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directory_present(self) -> None:
        unified = ROOT / UNIFIED
        self.assertTrue(unified.is_dir(), f"missing {UNIFIED}/")
        for rel in REQUIRED_MEMBERS:
            self.assertTrue(
                (unified / rel).is_file(), f"missing folded member: driver/{rel}"
            )

    def test_makefile_uses_unified_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/driver", text)
        self.assertNotRegex(text, STALE_RE)
        self.assertIn("native-hs/driver/BootValidationCheck.hs", text)
        self.assertIn(
            "native-hs/driver/fixtures-boot/synthetic-schema.json", text
        )

    def test_gate_fixture_default_lives_under_unified_dir(self) -> None:
        text = (
            ROOT / "native-hs" / "driver" / "BootNativeGateCheck.hs"
        ).read_text(encoding="utf-8")
        self.assertIn('"native-hs/driver/fixtures-boot"', text)
        self.assertNotRegex(text, STALE_RE)

    def test_policy_tests_point_at_unified_dir(self) -> None:
        for rel, member in (
            (
                "tests/foundation/test_boot_validator_readonly_sandbox.py",
                "native-hs/driver/BootValidatorSandbox.hs",
            ),
            (
                "tests/e2e/test_boot_validator_java_readonly_pipeline.py",
                "native-hs/driver/BootValidatorSandbox.hs",
            ),
            (
                "tests/e2e/test_native_frontend_fd_policy.py",
                "native-hs/driver/CompilerFrontendPipePolicy.hs",
            ),
        ):
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(member, text)
            self.assertNotRegex(text, STALE_RE)

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel in GUARD_FILES:
                continue  # these files intentionally name the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if STALE_RE.search(line):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
