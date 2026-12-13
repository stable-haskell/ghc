#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 run204 triad: stop expanding at a response-file ``--``.

Regression: ``--run @args.rsp @guestfile`` where ``args.rsp`` ends
``Main.hs --`` used to expand the whole pre-separator argv at once,
so the second raw ``@guestfile`` was spliced in as compiler tokens
and its contents (``INJECTED``) became guest argv. Expansion now
proceeds token-by-token (pinned ``expandResponse`` is a per-token
concat) and stops at the first ``--``, including one supplied by
the first response file; every following raw token is verbatim.
Positive (+): compiler response files before the boundary still
expand, raw tokens after a response-file boundary stay literal
(existing file unexpanded, missing file not an error), and
``--run`` supplied entirely by a leading ``@rsp`` (first expanded
token) gets the same boundary. The regression additionally shields
its literal guest ``+RTS`` from the *host* RTS with a raw ``--RTS``
(see the test body). Negative (-): a response-file
``--`` plus any later raw ``--`` still refuses early as ambiguous
(run203 unchanged), on both the raw and response-supplied door.
Harness reused from the run188 module by delegation. Temp writes only.
"""
from __future__ import annotations
import unittest
import tests.foundation.test_goal0037_production_run188_triad as run188

OPAQUE = run188.OPAQUE
ARGS_RSP = "-ignore-dot-ghci\nMain.hs\n--\n"
RUN_RSP = "--run\n-ignore-dot-ghci\nMain.hs\n--\n"


class Run204TriadTest(run188.InstalledCompilerFixture):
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

    def test_regression_second_token_literal_after_rsp_boundary(self):
        # Before the fix @guestfile expanded to INJECTED guest argv.
        # Raw --RTS shields the guest tail from the HOST RTS: real
        # GHC (rts/RtsFlags.c parseRtsFlags) consumes a bare +RTS
        # (and its options) before main/getArgs ever runs, whereas
        # --RTS disables all further +RTS processing, is itself
        # consumed (arg++ break), and passes every later token to
        # the program verbatim -- so the host program argv, the
        # repro tokens and the stdout oracle below are unchanged.
        # (A raw -- cannot shield here: the host passes -- through,
        # and a second -- beside the rsp boundary is the ambiguous
        # case refused by the negative tests.) The guest --run path
        # already inserts its own --RTS sentinel (runGuestJava), so
        # no production change is due; this was a fixture omission.
        d = self.land("second", {"Main.hs": OPAQUE, "args.rsp": ARGS_RSP,
                                 "guestfile": "INJECTED\n"})
        r = self.run_ghc(["--run", "@args.rsp", "--RTS", "@guestfile",
                          "--literal", "+RTS"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(r.stdout, b'["@guestfile","--literal","+RTS"]\n')

    def test_positive_compiler_rsps_expand_until_boundary(self):
        # Both compiler response files expand; the missing guest
        # @file after the response-file boundary stays literal.
        d = self.land("compiler", {"Main.hs": OPAQUE, "args.rsp": ARGS_RSP,
                                   "opts.rsp": "-ignore-dot-ghci\n"})
        r = self.run_ghc(["--run", "@opts.rsp", "@args.rsp", "@missing"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(r.stdout, b'["@missing"]\n')

    def test_positive_run_supplied_by_leading_rsp(self):
        # First expanded token is --run; following raw @guestfile
        # is guest argv verbatim, never expanded.
        d = self.land("rsprun", {"Main.hs": OPAQUE, "run.rsp": RUN_RSP,
                                 "guestfile": "INJECTED\n"})
        r = self.run_ghc(["@run.rsp", "@guestfile", "plain"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(r.stdout, b'["@guestfile","plain"]\n')

    def test_negative_rsp_boundary_plus_raw_boundary_refused(self):
        d = self.land("ambig", {"Main.hs": OPAQUE, "args.rsp": ARGS_RSP,
                                "guestfile": "INJECTED\n"})
        r = self.run_ghc(["--run", "@args.rsp", "@guestfile", "--",
                          "--literal"], d)
        self.assertNotEqual(r.returncode, 0, r.stdout[-500:])
        self.assertEqual(r.stdout, b"")
        self.assertIn(b"--run", r.stderr); self.assertIn(b"ambiguous", r.stderr)
        self.assertEqual(list(d.rglob("*.jar")), [])

    def test_negative_rsp_supplied_door_ambiguous_refused(self):
        d = self.land("ambig2", {"Main.hs": OPAQUE, "run.rsp": RUN_RSP,
                                 "guestfile": "INJECTED\n"})
        r = self.run_ghc(["@run.rsp", "@guestfile", "--", "x"], d)
        self.assertNotEqual(r.returncode, 0, r.stdout[-500:])
        self.assertEqual(r.stdout, b"")
        self.assertIn(b"ambiguous", r.stderr)
        self.assertEqual(list(d.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
