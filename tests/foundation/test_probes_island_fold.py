#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5E: the three probe micro-islands are folded into `native-hs/probes/`.

Regression guard for INV-QUAL-001 island folding: the retired island
directories (`native-hs/schema-probe`, `native-hs/stage-policy-os-probe`,
`native-hs/resource-digest-batch`) must stay gone, the unified
`native-hs/probes/` directory must carry every moved module (the two
colliding READMEs live on under prefixed names), and no code reference may
point at a retired island path. Make-target and binary names such as
`native-schema-probe-build` or `resource-digest-batch-check` are
intentionally unchanged and are not stale references.
"""
from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/schema-probe",
    "native-hs/stage-policy-os-probe",
    "native-hs/resource-digest-batch",
)

# Members that must exist under the unified directory.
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
    r"native-hs/(?:schema-probe|stage-policy-os-probe|resource-digest-batch)"
    r"(?![A-Za-z0-9_-])"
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
        unified = ROOT / "native-hs" / "probes"
        self.assertTrue(unified.is_dir(), "missing native-hs/probes/")
        for rel in REQUIRED_MEMBERS:
            self.assertTrue(
                (unified / rel).exists(), f"missing folded member: probes/{rel}"
            )

    def test_makefile_uses_unified_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/probes", text)
        self.assertNotRegex(text, r"-inative-hs/(?:schema-probe|stage-policy-os-probe|resource-digest-batch)")
        self.assertNotRegex(
            text, r"native-hs/(?:schema-probe|stage-policy-os-probe|resource-digest-batch)/"
        )

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == "tests/foundation/test_probes_island_fold.py":
                continue  # this guard intentionally names the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if STALE_RE.search(line):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])

    def test_release_manifest_lists_unified_paths(self) -> None:
        manifest = ROOT / "docs" / "release" / "RELEASE-MANIFEST.json"
        entries = json.loads(manifest.read_text(encoding="utf-8"))
        blob = json.dumps(entries)
        for rel in RETIRED:
            self.assertNotIn(rel + "/", blob)
        for member in REQUIRED_MEMBERS:
            self.assertIn(f"native-hs/probes/{member}", blob)


if __name__ == "__main__":
    unittest.main()
