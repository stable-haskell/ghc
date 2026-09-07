# SPDX-License-Identifier: Apache-2.0
"""R1.6 instrument 1 of A-prime: the exact bytes every subcommand emits.

`test_cli_surface` asks whether stdout is UTF-8 with no control bytes. Review
983's H5 showed why that is not enough: a base64-armoured encoding is pure
ASCII and passes, and the check never reads stderr at all.

This pins the bytes instead of a property of the bytes. Any second encoding
leaving the process on either stream changes a digest here, armoured or not,
because the golden is the whole output and not a predicate over it. That costs
no enumeration: there is nothing to spell around.

Bound, stated rather than implied: these inputs (the frozen corpus bundle) and
default options only. An encoding reachable only under other arguments is
outside it -- that residual is what the per-subcommand option pin addresses.

Determinism was measured before pinning: 1 distinct digest over 8 draws for
each of the seven subcommands, which bounds variation at ~3/8 and does not
establish zero. If this test ever flakes, that bound is the reason and the
golden is the instrument that found it.

Updating a golden is legitimate when output deliberately changes. It must be a
visible diff in CLI-GOLDEN.json, which is the point.
"""
from __future__ import annotations

import hashlib
import json
import pathlib
import subprocess
import sys
import unittest

HERE = pathlib.Path(__file__).resolve().parent
CLI = HERE / "cli.py"
BUNDLE = HERE.parents[0] / "corpus/observed/bundle.txt"
GOLDEN = HERE / "CLI-GOLDEN.json"

INVOCATIONS = {
    "validate": [str(BUNDLE)],
    "pretty": [str(BUNDLE)],
    "canonicalize": [str(BUNDLE)],
    "hash": [str(BUNDLE)],
    "feature-inventory": [str(BUNDLE)],
    "fuzz": [str(BUNDLE)],
    "diff": [str(BUNDLE), str(BUNDLE)],
}


class CliGoldenTests(unittest.TestCase):
    def setUp(self) -> None:
        self.golden = json.loads(GOLDEN.read_text(encoding="utf-8"))["commands"]

    def _run(self, cmd: str):
        return subprocess.run(
            [sys.executable, str(CLI), cmd, *INVOCATIONS[cmd]],
            capture_output=True, cwd=str(HERE), timeout=120)

    def test_the_golden_is_not_vacuous(self) -> None:
        """Control. An empty golden, or one of empty outputs, proves nothing."""
        self.assertEqual(set(self.golden), set(INVOCATIONS),
                         "the golden and the audited set have drifted")
        total = sum(v["stdout_bytes"] for v in self.golden.values())
        self.assertGreater(total, 500,
                           "the golden records almost no output; it would pass "
                           "against a tool that printed nothing")

    def test_every_subcommand_emits_its_GOLDEN_bytes(self) -> None:
        """The instrument. Armour is irrelevant: the bytes are pinned."""
        for cmd in sorted(INVOCATIONS):
            with self.subTest(cmd=cmd):
                p = self._run(cmd)
                g = self.golden[cmd]
                self.assertEqual(
                    p.returncode, g["returncode"],
                    f"{cmd} exit status changed")
                self.assertEqual(
                    hashlib.sha256(p.stdout).hexdigest(), g["stdout_sha256"],
                    f"{cmd} stdout changed: {len(p.stdout)} bytes now, "
                    f"{g['stdout_bytes']} in the golden. If this is a "
                    "deliberate output change, update CLI-GOLDEN.json in the "
                    "same commit; if it is not, a second encoding may be "
                    "riding on this stream.")
                self.assertEqual(
                    hashlib.sha256(p.stderr).hexdigest(), g["stderr_sha256"],
                    f"{cmd} stderr changed: {len(p.stderr)} bytes now, "
                    f"{g['stderr_bytes']} in the golden. test_cli_surface does "
                    "not read stderr at all, so this assertion is the only one "
                    "that sees a payload placed there.")

    def test_the_shipped_set_equals_the_pinned_set(self) -> None:
        import test_cli_surface
        self.assertEqual(
            set(INVOCATIONS), set(test_cli_surface.V1_SUBCOMMANDS),
            "a subcommand ships without a golden, so its bytes are unpinned")


if __name__ == "__main__":
    unittest.main()
