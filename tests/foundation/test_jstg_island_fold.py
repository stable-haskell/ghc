#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5B: the six `native-hs/jstg-*` micro-islands are folded into `native-hs/jstg/`.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, the unified directory must carry every moved
module, and no code reference may point at a retired island path (the
historical `jstg-reader-check` binary/make-target name is exempt).

The `native-hs/worker-encoder` island (`EncoderMain.hs`, `T1Encoder.hs`)
is folded into `native-hs/jstg/` the same way; the shipped
`--worker-encoder-bin` CLI flag contract (owned by `scripts/ghc_jvm.py`)
is exempt from the stale-reference check.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/jstg-ast",
    "native-hs/jstg-cas",
    "native-hs/jstg-input",
    "native-hs/jstg-lowerer",
    "native-hs/jstg-reader",
    "native-hs/jstg-validate",
    "native-hs/worker-encoder",
)

# (relative path, ) members that must exist under the unified directory.
REQUIRED_MEMBERS = (
    "README.md",
    "Jstg/Ast.hs",
    "Jstg/SrcLocRewrite.hs",
    "Jstg/Gate.hs",
    "Jstg/Model.hs",
    "Jstg/Json.hs",
    "AstCheck.hs",
    "GateCheck.hs",
    "Main.hs",
    "Validate.hs",
    "FullValidation.hs",
    "BoundedInput.hs",
    "BoundedInputCheck.hs",
    "Lowerer.hs",
    "EncoderMain.hs",
    "T1Encoder.hs",
    "MstgCasHasher.hs",
    "MstgCasHasherCheck.hs",
    "fixtures/vectors.tsv",
    "fixtures/check_vectors.py",
    "fixtures/case",
    "fixtures/literals",
)

STALE_RE = re.compile(r"jstg-(?:ast|cas|input|lowerer|reader|validate)\b")
WORKER_STALE_RE = re.compile(r"worker-encoder")


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs", "jvm"):
        for suffix in (".py", ".hs", ".sh", ".java", ".cabal"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class JstgIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directory_present(self) -> None:
        unified = ROOT / "native-hs" / "jstg"
        self.assertTrue(unified.is_dir(), "missing native-hs/jstg/")
        for rel in REQUIRED_MEMBERS:
            self.assertTrue(
                (unified / rel).exists(), f"missing folded member: jstg/{rel}"
            )

    def test_makefile_uses_unified_include(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-inative-hs/jstg", text)
        self.assertNotRegex(text, r"-inative-hs/jstg-(?:ast|cas|input|lowerer|reader|validate)")

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel == "tests/foundation/test_jstg_island_fold.py":
                continue  # this guard intentionally names the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if "jstg-reader-check" in line or "gate-jstg-reader" in line:
                    continue
                if STALE_RE.search(line):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
                if WORKER_STALE_RE.search(line) and "--worker-encoder-bin" not in line:
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
