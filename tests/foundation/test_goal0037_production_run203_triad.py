#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 run203 triad: ambiguous ``--`` boundary refusal on ``--run``.

Regression: ``--run @args.rsp -- --literal`` where the response file
itself contains the first ``--`` silently moved the guest boundary
to the response file's ``--``: its tail became guest argv and the
explicit raw separator vanished (guest ran ``["injected",
"--literal"]``). Positive (+): the explicit raw ``--run ... --``
door keeps the guest tail verbatim (``@file``, ``--``, ``+RTS``,
empty tokens literal), and a response-file-only boundary (no raw
``--``) still starts literal guest argv (pinned
``expandResponse`` is single-level, so a missing ``@file`` in that
tail is never expanded). Negative (-): an injected boundary
refuses early with the ambiguous-boundary error, no stdout, no jar,
even when the raw guest tail itself starts with a literal ``--``.
Harness reused from the run188 module by delegation (no subclassing
its TestCase, so discovery does not duplicate run188 tests).
Temp writes only.
"""
from __future__ import annotations
import unittest
import tests.foundation.test_goal0037_production_run188_triad as run188

OPAQUE = run188.OPAQUE


class Run203TriadTest(run188.InstalledCompilerFixture):
    """Installed fixture from run188, reusing its harness by delegation."""

    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        h = run188.Run188TriadTest("test_regression_runmode_hello")
        for a in ("ghc", "cwd", "child", "hits"):
            setattr(h, a, getattr(cls, a))
        cls.harness = h

    def land(self, name, files):
        return self.harness.land(name, files)

    def run_ghc(self, args, cwd, env=None):
        return self.harness.run_ghc(args, cwd, env=env)

    def test_regression_injected_boundary_refused(self):
        # Response file carries the first --; raw argv carries its
        # own explicit --. Before the fix the guest silently ran
        # ["injected", "--literal"]; now expansion refuses early.
        d = self.land("inject", {"Main.hs": OPAQUE,
                                 "args.rsp": "Main.hs\n--\ninjected\n"})
        r = self.run_ghc(["--run", "@args.rsp", "--", "--literal"], d)
        self.assertNotEqual(r.returncode, 0, r.stdout[-500:])
        self.assertEqual(r.stdout, b"")
        self.assertIn(b"--run", r.stderr); self.assertIn(b"ambiguous", r.stderr)
        self.assertEqual(list(d.rglob("*.jar")), [])

    def test_positive_explicit_raw_boundary_verbatim(self):
        # Compiler-only response expansion (no -- inside); the raw
        # guest tail stays byte-for-byte literal.
        d = self.land("explicit", {"Main.hs": OPAQUE, "resp.txt": "INJECTED\n",
                                   "opts.rsp": "-ignore-dot-ghci\n"})
        r = self.run_ghc(["--run", "@opts.rsp", "Main.hs", "--", "@resp.txt",
                          "--", "+RTS", "--literal", ""], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(r.stdout, b'["@resp.txt","--","+RTS","--literal",""]\n')

    def test_positive_response_supplied_boundary_literal(self):
        # No raw --: the response file's -- is the only candidate
        # boundary, and its tail is literal (single-level expansion:
        # the missing @literalfile must not be expanded or fail).
        d = self.land("rsponly", {"Main.hs": OPAQUE,
                                  "args.rsp": "Main.hs\n--\nrspguest\n@literalfile\n"})
        r = self.run_ghc(["--run", "@args.rsp"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(r.stdout, b'["rspguest","@literalfile"]\n')

    def test_negative_injected_boundary_with_literal_guest_dashes(self):
        d = self.land("inject2", {"Main.hs": OPAQUE,
                                  "args.rsp": "Main.hs\n--\ninjected\n"})
        r = self.run_ghc(["--run", "@args.rsp", "--", "--", "x"], d)
        self.assertNotEqual(r.returncode, 0, r.stdout[-500:])
        self.assertEqual(r.stdout, b"")
        self.assertIn(b"ambiguous", r.stderr)
        self.assertEqual(list(d.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
