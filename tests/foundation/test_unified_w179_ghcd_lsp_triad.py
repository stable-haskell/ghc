# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the ghcd LSP stdio request-position contract (w179).

Defect: ``textDocument/hover`` and ``textDocument/definition`` (and
``typeDefinition`` / ``implementation``) read only the flat legacy
``file`` / ``line`` / ``col`` fields. A standard LSP 3.17 request
(``textDocument.uri`` + ``position.{line,character}``) silently resolved at
line 0 and answered an empty success, and a corrupt position (string or
negative line) did the same instead of being refused.

Fix: ``LspServer.requestPos`` accepts both shapes and refuses malformed
fields with ``-32602`` (See Note [Stdio request positions] in
``native-hs/ghcd/LspServer.hs``).

Regression: the LSP-shape definition/hover/typeDefinition legs resolve the
use site to its defining span. Positive (+): the legacy flat shape,
out-of-document and foreign-file positions (fail closed, empty result) and
``documentSymbol`` are unchanged. Negative (-): string/negative/missing
fields, a non-object ``position``, a bad or non-string ``uri`` are refused
with ``-32602``; truncated JSON and trailing garbage get ``-32700``.

The legs live in ``native-hs/ghcd/GhcdLspPositionCheck.hs``, built here under
the strict warning flags. Prerequisite: pinned GHC 9.14 on ``PATH`` or
``PINNED_GHC``.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]
PACKAGE_FLAGS = [
    "-hide-all-packages",
    "-package", "base", "-package", "containers", "-package", "directory",
    "-package", "filepath", "-package", "time", "-package", "bytestring",
    "-package", "unix", "-package", "ghc", "-package", "ghc-boot",
]
INCLUDE_FLAGS = ["-inative-hs/ghcd", "-inative-hs/codegen", "-inative-hs/declscc"]

REGRESSION = [
    "lsp-definition-use-site", "lsp-hover-use-site", "typeDefinition-lsp-shape",
]
POSITIVE = [
    "flat-definition", "flat-hover", "documentSymbol-lists-binders",
    "lsp-position-outside-document-fails-closed", "other-file-fails-closed",
]
NEGATIVE = [
    "neg-line-string", "neg-line-negative", "neg-lsp-character-negative",
    "neg-lsp-missing-character", "neg-position-not-object", "neg-bad-uri",
    "neg-uri-not-string", "neg-truncated-json", "neg-trailing-garbage",
]


class UnifiedW179GhcdLspTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w179-ghcd-"))
        exe = cls.tmp / "GhcdLspPositionCheck"
        build = subprocess.run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS, *INCLUDE_FLAGS,
             str(GHCD / "GhcdLspPositionCheck.hs"),
             "-outputdir", str(cls.tmp / "obj"), "-o", str(exe)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            cwd=str(ROOT), timeout=900,
        )
        if build.returncode != 0:
            raise AssertionError(
                "w179 build failed:\n" + build.stderr.decode("utf-8", "replace")[-4000:]
            )
        run = subprocess.run(
            [str(exe)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            cwd=str(ROOT), timeout=300,
        )
        cls.returncode = run.returncode
        cls.output = (run.stdout + run.stderr).decode("utf-8", "replace")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _assert_legs(self, legs: list[str]) -> None:
        for leg in legs:
            self.assertIn(f"[PASS] {leg}\n", self.output + "\n")
            self.assertNotIn(f"[FAIL] {leg}", self.output)

    def test_regression_lsp_shape_resolves(self) -> None:
        self._assert_legs(REGRESSION)

    def test_positive_legacy_and_fail_closed(self) -> None:
        self._assert_legs(POSITIVE)

    def test_negative_malformed_refused(self) -> None:
        self._assert_legs(NEGATIVE)

    def test_no_leg_skipped_and_exit_clean(self) -> None:
        total = len(REGRESSION) + len(POSITIVE) + len(NEGATIVE)
        self.assertEqual(self.returncode, 0)
        self.assertIn(f"GhcdLspPositionCheck: checks: {total}", self.output)
        self.assertIn("GhcdLspPositionCheck: failures: 0", self.output)
        self.assertNotIn("[FAIL]", self.output)


if __name__ == "__main__":
    unittest.main()
