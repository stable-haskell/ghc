#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""R1.6 at the SHIPPED SURFACE, not in the source text.

AC10 round 18, §5. Eight rounds of R1.6 findings were all beaten the same way:
the guard reads source text, and an adversary who reads the guard writes around
it. The guard file went 90 -> 663 lines across rounds 11-17 and round 18 beat
the 663-line version six ways in one sitting, none of them clever -- the
guard's own `test_` exemption, its own `*.py` extension, its own roots, the
walker's symlink semantics, and a spelling round 17 had already reported.

Whether a program computes a second representation of the document is not
decidable from its syntax, so every syntactic guard is an enumerated
approximation and round N's report is the specification for round N+1's
evasion.

**This asks a different question, and it is not about spelling.** Every
"wired into the CLI" evasion of rounds 16, 17 and 18 shares two observables
that have nothing to do with file location, name, or extension:

  1. a subcommand exists that v1 does not define, and
  2. its output is not text.

Both are properties of what the tool SHIPS. A codec in a file named
`test_wire.py`, in a namespace package, behind a directory symlink, under
`scripts/`, loaded from a `.codec` file by `SourceFileLoader` -- all of them
must still be reachable to be useful, and reaching them means a subcommand.

**Bound, and it is honest and small:** a codec reachable from no entry point
is invisible here. It is also invisible to a user, which is the point. The
file allowlist and the AST scans stay for that case; this closes the case
where the thing actually ships.

Round 18 measured this proof of concept against its own six survivals: each
produced three failures here (the subcommand set differs; `binary` emitted 18
distinct control bytes; `unbinary` emitted nothing on a text document), with
the baseline green before and after.

It also closes round 18's M2: `test_every_interpreting_command_refuses_a_non_v1_magic`
and its sibling carry HARDCODED lists of seven and four commands, so a new
subcommand is never exercised by the R1.2/R2.6 admission tests. This derives
the set instead.
"""
from __future__ import annotations

import re
import subprocess
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
CLI = HERE / "cli.py"
BUNDLE = HERE.parents[0] / "corpus/observed/bundle.txt"

#: The subcommands v1 defines. This is a PIN, not an enumeration used to
#: recognise something: a new entry here is a deliberate line in a diff, and
#: an undeclared one is a finding whatever its implementation looks like.
V1_SUBCOMMANDS = frozenset({
    "validate", "pretty", "diff", "canonicalize", "hash",
    "feature-inventory", "fuzz",
})

#: LF and TAB are the only control bytes a v1 document carries (R1.1 forbids
#: CR outright). Anything else on stdout is a binary payload by definition.
ALLOWED_CONTROL = {0x09, 0x0A}


def _shipped_subcommands() -> set[str]:
    """What `jstg --help` advertises -- the surface a user can reach."""
    out = subprocess.run(
        [sys.executable, str(CLI), "--help"],
        capture_output=True, text=True, cwd=str(HERE)).stdout
    m = re.search(r"\{([a-z0-9,\-]+)\}", out)
    if m is None:
        raise AssertionError(
            "could not read the subcommand set from `jstg --help`; this guard "
            "cannot silently pass when it has lost its grip on the surface")
    return set(m.group(1).split(","))


class CliSurfaceTests(unittest.TestCase):
    def test_the_shipped_subcommand_set_is_exactly_v1s(self) -> None:
        """A subcommand v1 does not define is a second surface.

        Every CLI-wired evasion in rounds 16-18 added one. It does not matter
        what the implementing file is called or where it lives.
        """
        shipped = _shipped_subcommands()
        self.assertGreater(
            len(shipped), 3,
            "read implausibly few subcommands; a guard over an empty set "
            "passes while checking nothing")
        self.assertEqual(
            shipped - V1_SUBCOMMANDS, set(),
            "the CLI ships a subcommand v1 does not define. R1.6 says there "
            "is one semantic model and no binary encoding; a new entry point "
            "is how every codec in rounds 16-18 was reached:\n  "
            + "\n  ".join(sorted(shipped - V1_SUBCOMMANDS)))
        self.assertEqual(
            V1_SUBCOMMANDS - shipped, set(),
            "a v1 subcommand is gone from the shipped surface; this pin would "
            "otherwise keep passing while the tool shrank:\n  "
            + "\n  ".join(sorted(V1_SUBCOMMANDS - shipped)))

    def test_no_subcommand_writes_a_BINARY_payload(self) -> None:
        """Run every shipped subcommand and look at the BYTES it emits.

        Not at its source. A binary encoding of the document is detectable
        where it leaves the process, whatever the code that produced it looks
        like, and that is the one place spelling cannot help.
        """
        self.assertTrue(BUNDLE.is_file(), f"{BUNDLE} is missing")
        offenders: list[str] = []
        checked = 0
        for cmd in sorted(_shipped_subcommands()):
            argv = [sys.executable, str(CLI), cmd, str(BUNDLE)]
            if cmd == "diff":
                argv.append(str(BUNDLE))
            r = subprocess.run(argv, capture_output=True, cwd=str(HERE))
            checked += 1
            bad = sorted({b for b in r.stdout
                          if b < 0x20 and b not in ALLOWED_CONTROL})
            if bad:
                offenders.append(
                    f"{cmd}: stdout carries control byte(s) "
                    f"{['0x%02x' % b for b in bad]}")
                continue
            try:
                r.stdout.decode("utf-8")
            except UnicodeDecodeError as exc:
                offenders.append(f"{cmd}: stdout is not UTF-8 ({exc})")

        self.assertGreater(
            checked, 3, "ran implausibly few subcommands to observe")
        self.assertEqual(
            offenders, [],
            "a shipped subcommand emits bytes that are not text; v1 defines "
            "no binary encoding (R1.6):\n  " + "\n  ".join(offenders))


if __name__ == "__main__":
    unittest.main()
