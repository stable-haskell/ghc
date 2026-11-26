#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5F: the six `native-hs/native-*` CLI/pipeline islands are folded into `native-hs/native-cli/`.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, the unified directory must carry every moved
module and fixture tree, and no code reference may point at a retired
island path (historical make-target/binary/log-prefix names such as
`native-cli-verbosity-check-build` are intentionally exempt).
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/native-cli-frontend-checks",
    "native-hs/native-cli-verbosity",
    "native-hs/native-jar-accept",
    "native-hs/native-jar-cli",
    "native-hs/native-pipeline",
    "native-hs/native-pipeline-accept",
)

# (relative path, ) members that must exist under the unified directory.
REQUIRED_MEMBERS = (
    "README.md",
    "README.jar-accept.md",
    "NativeCliFrontendChecksCheck.hs",
    "NativeCliVerbosityCheck.hs",
    "SourceToJarAutoPlanCheck.hs",
    "SourceToJarCliOutcomeCheck.hs",
    "SourceToJarCliPruneCheck.hs",
    "SourceToJarLiveCheck.hs",
    "SourceToJarLocalModuleCheck.hs",
    "SourceToJarOutcomeCheck.hs",
    "SourceToJarPairSidecarCheck.hs",
    "SourceToJarPruneCheck.hs",
    "JarMain.hs",
    "EnvelopeMain.hs",
    "NativeCliOptLevelCheck.hs",
    "NativeCliPlanPairCheck.hs",
    "NativeCliSaveJstgCheck.hs",
    "Pipeline.hs",
    "PipelineCheck.hs",
    "PipelineDigestBatch.hs",
    "PipelineDigestBatchCheck.hs",
    "PipelineTiming.hs",
    "PipelineTimingCheck.hs",
    "PipelineVerifierCheck.hs",
    "PipelineLiveCheck.hs",
    "check_runtime.py",
    "native_layout_check.py",
    "fixtures/jar-accept/Hello.hs",
    "fixtures/jar-accept/Changed.hs",
    "fixtures/jar-accept/Broken.hs",
    "fixtures/jar-accept/outcomes/cases.json",
    "fixtures/jar-accept/outcomes/check_outcomes.py",
    "fixtures/pipeline-accept/Main.hs",
    "fixtures/pipeline-accept/Broken.hs",
    "fixtures/pipeline-accept/cancel_filter.py",
    "fixtures/pipeline-accept/fault_supervisor.py",
    "fixtures/pipeline-accept/README.md",
    "fixtures/pipeline-accept/word-quot-rem/quot/Main.hs",
    "fixtures/pipeline-accept/word-quot-rem/rem/Main.hs",
)

ISLANDS = (
    "cli-frontend-checks",
    "cli-verbosity",
    "jar-accept",
    "jar-cli",
    "pipeline-accept",
    "pipeline",
)

# `native-hs/<island>` path references (`-i` flags, source paths, fixture paths).
STALE_PATH_RE = re.compile(r"native-hs/native-(?:" + "|".join(ISLANDS) + r")")
# Bare or sibling-relative `-i` flag references (`-i native-pipeline`,
# `-i../native-pipeline`) as written in module-header doc examples.
STALE_FLAG_RE = re.compile(
    r"-i\s+(?:\.\./)?native-(?:" + "|".join(ISLANDS) + r")(?![-\w])"
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs", "jvm"):
        for suffix in (".py", ".hs", ".sh", ".java", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class NativeCliIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directory_present(self) -> None:
        unified = ROOT / "native-hs" / "native-cli"
        self.assertTrue(unified.is_dir(), "missing native-hs/native-cli/")
        for rel in REQUIRED_MEMBERS:
            self.assertTrue(
                (unified / rel).exists(),
                f"missing folded member: native-cli/{rel}",
            )

    def test_makefile_uses_unified_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/native-cli", text)
        self.assertNotRegex(text, r"-inative-hs/native-(?:%s)" % "|".join(ISLANDS))

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == "tests/foundation/test_native_cli_island_fold.py":
                continue  # this guard intentionally names the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if STALE_PATH_RE.search(line) or STALE_FLAG_RE.search(line):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
