# SPDX-License-Identifier: Apache-2.0
"""Focused tests for prune-attestation parsing (structured JSON, not regex).

PrePruneValidate attests one JSON line per run; paths with spaces must
round-trip (the old `VALIDATED (\\S+)` form rejected them). Last valid
line wins; junk/non-true/bad-sha lines are ignored. No JVM, no network.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

SHA_A = "0" * 64
SHA_B = "f" * 64


class AttestationParse(unittest.TestCase):
    def test_json_with_spaces(self) -> None:
        out = ('{"validated":true,"jar":"/tmp/my dir/Main.jar",'
               f'"sha256":"{SHA_A}"}}\n')
        self.assertEqual(ghc_jvm.parse_prune_attestation(out), SHA_A)

    def test_last_valid_wins(self) -> None:
        out = (f'{{"validated":true,"jar":"/a.jar","sha256":"{SHA_A}"}}\n'
               f'{{"validated":true,"jar":"/b.jar","sha256":"{SHA_B}"}}\n')
        self.assertEqual(ghc_jvm.parse_prune_attestation(out), SHA_B)

    def test_junk_ignored(self) -> None:
        out = ("Compiling Main.hs\n"
               "not json at all\n"
               '{"validated":true,"jar":"/a.jar",\n'
               f'{{"validated":true,"jar":"/a.jar","sha256":"{SHA_A}"}}\n')
        self.assertEqual(ghc_jvm.parse_prune_attestation(out), SHA_A)

    def test_non_true_rejected(self) -> None:
        out = (f'{{"validated":false,"jar":"/a.jar","sha256":"{SHA_A}"}}\n')
        self.assertIsNone(ghc_jvm.parse_prune_attestation(out))

    def test_bad_sha_rejected(self) -> None:
        out = '{"validated":true,"jar":"/a.jar","sha256":"xyz"}\n'
        self.assertIsNone(ghc_jvm.parse_prune_attestation(out))

    def test_empty_is_none(self) -> None:
        self.assertIsNone(ghc_jvm.parse_prune_attestation(""))
        self.assertIsNone(ghc_jvm.parse_prune_attestation("no json here\n"))


if __name__ == "__main__":
    unittest.main()
