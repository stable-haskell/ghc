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

def _dir_state(d: pathlib.Path) -> dict:
    """Every file under `d`, with its size and content digest."""
    out = {}
    for f in sorted(d.rglob("*")):
        if f.is_file():
            b = f.read_bytes()
            out[f.relative_to(d).as_posix()] = (len(b), hashlib.sha256(b).hexdigest())
    return out

HERE = pathlib.Path(__file__).resolve().parent
CLI = HERE / "cli.py"
BUNDLE = HERE.parents[0] / "corpus/observed/bundle.txt"
GOLDEN = HERE / "CLI-GOLDEN.json"

#: Keyed by label, not subcommand: `fuzz` appears four times so that every
#: option instrument 3 pins is byte-covered here rather than merely enumerated
#: there. Between the two, the argument surface is closed for this input.
INVOCATIONS = {
    "validate": [str(BUNDLE)],
    "pretty": [str(BUNDLE)],
    "canonicalize": [str(BUNDLE)],
    "hash": [str(BUNDLE)],
    "feature-inventory": [str(BUNDLE)],
    "fuzz": [str(BUNDLE)],
    "diff": [str(BUNDLE), str(BUNDLE)],
    "fuzz --seed": [str(BUNDLE), "--seed", "20260906"],
    "fuzz --cases": [str(BUNDLE), "--cases", "5"],
    "fuzz --seed --cases": [str(BUNDLE), "--seed", "7", "--cases", "3"],
}


class CliGoldenTests(unittest.TestCase):
    def setUp(self) -> None:
        self.golden = json.loads(GOLDEN.read_text(encoding="utf-8"))["commands"]

    def _run(self, cmd: str):
        return subprocess.run(
            [sys.executable, str(CLI), cmd.split()[0], *INVOCATIONS[cmd]],
            capture_output=True, cwd=str(HERE), timeout=120)

    def test_the_golden_is_not_vacuous(self) -> None:
        """Control. An empty golden, or one of empty outputs, proves nothing."""
        self.assertEqual(set(self.golden), set(INVOCATIONS),
                         "the golden and the audited set have drifted")
        total = sum(v["stdout_bytes"] for v in self.golden.values())
        self.assertGreater(total, 500,
                           "the golden records almost no output; it would pass "
                           "against a tool that printed nothing")

    def test_no_subcommand_WRITES_A_FILE(self) -> None:
        """Adversarial round A′-1, F1: the document left by a third channel.

        This test pinned stdout, stderr and the exit status. A reviewer had
        `canonicalize` write a binary sidecar beside its input; every guard
        stayed green and the suite's own run produced the payload.

        The observation runs in an isolated directory, not the working tree.
        My first repair compared `git status` before and after, which is blind
        to a payload that ALREADY exists -- the first run creates it and every
        later run sees no change. That is the same "manufactures its own
        evidence" flaw the finding is about, one level up.
        """
        import shutil
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            box = pathlib.Path(tmp)
            target = box / BUNDLE.name
            shutil.copy2(BUNDLE, target)
            before = _dir_state(box)
            for cmd in sorted(INVOCATIONS):
                argv = [str(target) if a == str(BUNDLE) else a
                        for a in INVOCATIONS[cmd]]
                subprocess.run(
                    [sys.executable, str(CLI), cmd.split()[0], *argv],
                    capture_output=True, cwd=str(HERE), timeout=120)
            after = _dir_state(box)
        self.assertEqual(
            before, after,
            "a shipped subcommand created or changed a file. Anything written "
            "to disk is a channel the stdout and stderr goldens cannot see, "
            "and that is exactly how a binary encoding left the process while "
            "every guard stayed green.\n"
            f"appeared: {sorted(set(after) - set(before))}\n"
            f"changed:  {sorted(k for k in set(after) & set(before) if after[k] != before[k])}")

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

    def test_output_does_not_depend_on_the_ENVIRONMENT(self) -> None:
        """Adversarial round A′-1, F6: an environment variable as a trigger.

        The guards use `subprocess.run` without `env=`, so they inherit
        whatever is set. A codec behind `JSTG_WIRE=1` is caught only if that
        variable happens to be set, and nothing in the tree ever sets it.

        Scrubbing the environment would only make this test deterministic; it
        would not detect anything. Running each subcommand under TWO different
        environments and requiring identical bytes detects env-sensitivity
        itself, whatever the variable is named.
        """
        import os
        minimal = {"PATH": os.environ.get("PATH", ""),
                   "HOME": os.environ.get("HOME", "")}
        for cmd in sorted(INVOCATIONS):
            with self.subTest(cmd=cmd):
                argv = [sys.executable, str(CLI), cmd.split()[0],
                        *INVOCATIONS[cmd]]
                a = subprocess.run(argv, capture_output=True,
                                   cwd=str(HERE), timeout=120)
                b = subprocess.run(argv, capture_output=True, cwd=str(HERE),
                                   env=minimal, timeout=120)
                self.assertEqual(
                    (a.returncode, hashlib.sha256(a.stdout).hexdigest(),
                     hashlib.sha256(a.stderr).hexdigest()),
                    (b.returncode, hashlib.sha256(b.stdout).hexdigest(),
                     hashlib.sha256(b.stderr).hexdigest()),
                    f"{cmd} produces different output under a different "
                    "environment, so something in the environment reaches its "
                    "behaviour — which is a channel the goldens do not pin.")

    def test_the_shipped_set_equals_the_pinned_set(self) -> None:
        import test_cli_surface
        self.assertEqual(
            {k.split()[0] for k in INVOCATIONS},
            set(test_cli_surface.V1_SUBCOMMANDS),
            "a subcommand ships without a golden, so its bytes are unpinned")

    def test_every_PINNED_option_is_byte_covered(self) -> None:
        """Instrument 3 pins the option surface; this covers it with bytes.

        Without this, a codec behind `fuzz --seed` sits in the gap between the
        two: allowed by the surface pin, unexercised by the golden.
        """
        import test_cli_argument_surface as surf
        covered = set()
        for label, argv in INVOCATIONS.items():
            cmd = label.split()[0]
            for tok in argv:
                if tok.startswith("-"):
                    covered.add((cmd, tok))
        pinned = {(c, o) for c, spec in surf.PINNED_SURFACE.items()
                  for o in spec["options"] if o not in ("-h", "--help")}
        self.assertEqual(
            sorted(pinned - covered), [],
            "these pinned options are never exercised by a golden, so a second "
            "encoding reached through one of them is unobserved: "
            + str(sorted(pinned - covered)))


if __name__ == "__main__":
    unittest.main()
