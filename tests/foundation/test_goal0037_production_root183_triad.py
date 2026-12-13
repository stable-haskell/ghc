#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Direct-main lazy ErrorCall is forced by the adjustor terminal lane.

Regression: a direct ``main = error ("boom-" ++ show 4175)`` reaches the
Java outcome lane with the ``[Char]`` field unevaluated, so the report
carried only the ``ErrorCall`` type line and the computed message was
lost. Root183 publishes the existing adjustor terminal code as a fresh
root after the snapshot and post-main flush, forcing the spine as
scheduled work and printing exactly once.

Positive (+): a raise during forcing (``error ("a" ++ error
"inner-boom")``) is adopted by the terminal handler: the inner message
is reported once, exit 1, no stdout.

Negative (-): an explicit ``exitWith (ExitFailure 9)`` from direct main
is unaffected by the fork gate (typed exit code present): silent exit 9,
no Uncaught report, no stdout.
"""
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)


def program(body, imports=""):
    return (
        "module Main where\n"
        + imports
        + "main :: IO ()\nmain = "
        + body
        + "\n"
    )


class Root183TriadTest(InstalledCompilerFixture):
    def jar(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                self.libexec / "boot.jar", "--entry", "main", "-o", "app.jar",
                "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return self.run_jar(land / "app.jar")

    def test_regression_direct_main_computed_message_forced(self):
        r = self.jar("computed", program('error ("boom-" ++ show 4175)'))
        self.assertEqual(r.returncode, 1, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertEqual(r.stderr.count(b"Uncaught exception"), 1, r.stderr[-1500:])
        self.assertIn(b"boom-4175", r.stderr)

    def test_positive_raise_during_forcing_reports_inner(self):
        r = self.jar("inner", program('error ("a" ++ error "inner-boom")'))
        self.assertEqual(r.returncode, 1, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertEqual(r.stderr.count(b"Uncaught exception"), 1, r.stderr[-1500:])
        self.assertIn(b"inner-boom", r.stderr)

    def test_negative_explicit_exit_unaffected(self):
        src = program("exitWith (ExitFailure 9)",
                      "import System.Exit (ExitCode(..), exitWith)\n")
        r = self.jar("exit9", src)
        self.assertEqual(r.returncode, 9, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertNotIn(b"Uncaught exception", r.stderr)
