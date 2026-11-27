#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5E (Batch 21 Slot 1B): the `native-hs/probes` island is folded into `native-hs/driver/`.

History: `native-hs/schema-probe`, `native-hs/stage-policy-os-probe` and
`native-hs/resource-digest-batch` were first folded into `native-hs/probes/`;
this slot folds that island (plus `native-hs/self-hosted/`) into
`native-hs/driver/`, where its consumers (`DriverBinding`, `SourceToJar`,
`NativeDriverMain`, `PipelineDigestBatch`) already live.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, the unified directory must carry every moved
module (the two colliding READMEs live on under prefixed names), and no
code reference may point at a retired island path. Make-target and binary
names such as `native-schema-probe-build` or `resource-digest-batch-check`
are intentionally unchanged and are not stale references.

`docs/release/RELEASE-MANIFEST.json` is a periodic Goal-0019 snapshot and
still lists the pre-fold `native-hs/probes/` paths (it already carries
older pre-fold entries such as `native-hs/proc-adapter/`); the code-tree
assertions below are authoritative and the manifest refreshes under its
own release job.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/schema-probe",
    "native-hs/stage-policy-os-probe",
    "native-hs/resource-digest-batch",
    "native-hs/probes",
)

# Members that must exist under the unified directory.
UNIFIED = "native-hs/driver"
REQUIRED_MEMBERS = (
    "README-schema-probe.md",
    "README-resource-digest-batch.md",
    "SchemaProbe.hs",
    "SchemaProbeCheck.hs",
    "SchemaProbeInput.hs",
    "SchemaWorkCheck.hs",
    "StagePolicyOsProbe.hs",
    "StagePolicyOsProbeCheck.hs",
    "ResourceDigestBatch.hs",
    "ResourceDigestBatchCheck.hs",
    "fixtures-stage-policy-os-probe/os-probe/StagePolicyOsProbeFixture.java",
)

STALE_RE = re.compile(
    r"native-hs/(?:schema-probe|stage-policy-os-probe|resource-digest-batch|probes)"
    r"(?![A-Za-z0-9_-])"
)

SELF = "tests/foundation/test_probes_island_fold.py"
# Sibling INV-QUAL-001 guards intentionally name the retired island paths too.
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_q5_domain_final_fold.py",
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_batch21_slot1b_folds_triad.py",
    }
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs", "jvm"):
        for suffix in (".py", ".hs", ".sh", ".java", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class ProbesIslandFoldTests(unittest.TestCase):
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
                (unified / rel).exists(),
                f"missing folded member: driver/{rel}",
            )

    def test_makefile_uses_unified_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/driver", text)
        self.assertNotRegex(text, r"-inative-hs/probes(?![A-Za-z0-9_-])")
        self.assertNotRegex(
            text, r"-inative-hs/(?:schema-probe|stage-policy-os-probe|resource-digest-batch)"
        )
        self.assertNotRegex(
            text, r"native-hs/(?:schema-probe|stage-policy-os-probe|resource-digest-batch|probes)/"
        )
        for entry in (
            "native-hs/driver/ResourceDigestBatchCheck.hs",
            "native-hs/driver/StagePolicyOsProbeCheck.hs",
            "native-hs/driver/SchemaProbe.hs",
            "native-hs/driver/SchemaProbeCheck.hs",
            "native-hs/driver/SchemaWorkCheck.hs",
        ):
            self.assertIn(entry, text)

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel in GUARD_FILES:
                continue  # these guards intentionally name the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if STALE_RE.search(line):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
