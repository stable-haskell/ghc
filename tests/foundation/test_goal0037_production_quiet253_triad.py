#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 quiet253 triad: ``--run`` carries no GHC progress.

Regression: installed ``ghc --run Main.hs -- +RTS`` leaked the
``--make`` link lane's ``Compiling`` progress herald on stdout
(pinned GHC progress channel; stock oracle252 agrees).
Pinned ``ghc/Main.hs`` ``main'`` defaults ``DoRun`` verbosity to
0 before ``parseDynamicFlags`` (explicit ``-v`` restates it), so
the synthesised ``--make`` argv now carries ``-v0`` ahead of the
forwarded options: it overrides the lane's prepended ``-v1``,
an explicit user level still wins last, and ordinary ``--make``
synthesises nothing and keeps its progress. The guest ``+RTS``
token stays literal behind the jar door's ``--RTS`` sentinel
(run204 shielding unchanged) and verbosity 0 (errors and
warnings only) never filters diagnostics. Negative (-):
out-of-grammar verbosity spellings still refuse on ``--run``
and a compile error still reports with no stdout and no jar.
Harness reused from the run188 module by delegation. Temp
writes only; coordinator runs against the installed compiler.
"""
from __future__ import annotations
import unittest
import tests.foundation.test_goal0037_production_run188_triad as run188

OPAQUE = run188.OPAQUE
BAD = "module Main where\nmain :: IO ()\nmain = print undefinedThingXYZ\n"


class Quiet253TriadTest(run188.InstalledCompilerFixture):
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

    def test_regression_run_is_quiet_and_guest_rts_literal(self):
        # Before the fix the synthesised --make inherited the
        # link lane's -v1 progress herald on stdout. The guest
        # +RTS after -- stays literal (runGuestJava --RTS
        # sentinel), exactly as pinned DoRun delivers argv.
        d = self.land("quiet", {"Main.hs": OPAQUE})
        r = self.run_ghc(["--run", "Main.hs", "--", "+RTS"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(r.stdout, b'["+RTS"]\n')
        self.assertNotIn(b"Compiling", r.stderr)

    def test_positive_explicit_v1_wins_over_synthesised_v0(self):
        # Explicit -v1 wins last over the synthesised -v0; pinned
        # GHC progress rides stdout (oracle252), guest output last.
        d = self.land("loud", {"Main.hs": OPAQUE})
        r = self.run_ghc(["--run", "-v1", "Main.hs", "--", "hello"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertTrue(r.stdout.startswith(b"[1 of 1] Compiling Main"), r.stdout)
        self.assertEqual(r.stdout.splitlines()[-1], b'["hello"]')
        self.assertNotIn(b"Compiling", r.stderr)

    def test_positive_ordinary_make_keeps_progress(self):
        # Ordinary --make synthesises no -v0: the link lane's
        # default -v1 herald still reaches stdout, not stderr.
        d = self.land("makeloud", {"Main.hs": OPAQUE})
        r = self.run_ghc(["--make", "--target=jvm", "Main.hs",
                          "-o", "out.jar"], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"Compiling", r.stdout)
        self.assertNotIn(b"Compiling", r.stderr)
        self.assertTrue((d / "out.jar").is_file())

    def test_negative_diagnostics_survive_quiet_default(self):
        d = self.land("bad", {"Bad.hs": BAD})
        r = self.run_ghc(["--run", "Bad.hs", "--", "hello"], d)
        self.assertNotEqual(r.returncode, 0, r.stdout[-500:])
        self.assertEqual(r.stdout, b"")
        self.assertIn(b"not in scope", r.stderr.lower())
        self.assertNotIn(b"Compiling", r.stderr)
        self.assertEqual(list(d.rglob("*.jar")), [])

    def test_negative_verbosity_spellings_refused(self):
        d = self.land("verbs", {"Main.hs": OPAQUE})
        for v in ("-v4", "-v00", "-v=1"):
            with self.subTest(v=v):
                r = self.run_ghc(["--run", v, "Main.hs", "--", "hello"], d)
                self.assertNotEqual(r.returncode, 0, r.stdout[-500:])
                self.assertEqual(r.stdout, b"")
                self.assertIn(b"--run", r.stderr)
                self.assertEqual(list(d.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
