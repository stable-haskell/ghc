# SPDX-License-Identifier: Apache-2.0
"""Discriminating assertions for the default entropy-device correction.

The default deny-default profile grants read-only literals for exactly
`/dev/urandom` and `/dev/random` (measured Hello-startup seeding correction):
no `/dev` subtree, no additional writability, no exec/fork/network change.
Pure profile-text checks; no JDK, sandbox-exec, or corpus build needed.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402

EXPECTED = [
    '(allow file-read* (literal "/dev/urandom"))',
    '(allow file-read* (literal "/dev/random"))',
]


def profile(**kw) -> str:
    return jvm_sandbox.profile(Path("/w/run/work"), Path("/j/bin/java"),
                               [Path("/r/rts.jar")], Path("/j"), **kw)


class EntropyLiterals(unittest.TestCase):
    def test_both_devices_allowed_as_read_only_literals(self) -> None:
        lines = profile().splitlines()
        for rule in EXPECTED:
            self.assertIn(rule, lines)

    def test_no_other_dev_path_granted(self) -> None:
        hits = [line for line in profile().splitlines() if "/dev" in line]
        self.assertEqual(hits, EXPECTED)

    def test_denials_and_write_exec_scope_unchanged(self) -> None:
        lines = profile().splitlines()
        self.assertEqual(lines[:2], ["(version 1)", "(deny default)"])
        writes = [line for line in lines
                  if line.startswith("(allow") and "file-write" in line]
        self.assertEqual(writes, ['(allow file-write* (subpath "/w/run/work"))'])
        execs = [line for line in lines
                 if line.startswith("(allow") and "process-exec" in line]
        self.assertEqual(execs, ['(allow process-exec (literal "/j/bin/java"))'])
        self.assertIn("(deny process-fork)", lines)
        self.assertIn("(deny network*)", lines)

    def test_entropy_rules_omittable_by_name(self) -> None:
        text = profile(omit=frozenset({"entropy"}))
        self.assertNotIn("/dev/urandom", text)
        self.assertNotIn("/dev/random", text)


if __name__ == "__main__":
    unittest.main()
