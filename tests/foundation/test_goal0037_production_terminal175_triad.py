#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Arbitrary finite adjustor-callback rethrow chains keep their exit code.

Regression (astra174 item 3): ``AdjustorTerminalCode.unwind`` armed its
fallback after two catches, so ``e0=ExitFailure 9``,
``e1=ExitFailure (throw e0)``, ``e2=ExitFailure (throw e1)``,
``e3=ExitFailure (throw e2)`` and a callback ``throwIO e3`` published
reported exit 1 instead of silently exiting 9 when forcing the lazy
fields rethrew twice more. Pinned ``TopHandler`` re-handles exceptions
from the handler recursively, with no such count.

Positive (+): a direct ``ExitFailure 5`` and a six-deep chain ending in
``ExitFailure 23`` each exit silently with their own code.

Negative (-): chains whose innermost field/payload throws a non-exit
exception (``error`` / ``userError`` after the same depth of rethrows)
still publish reported exit 1 with an Uncaught report, no stdout, and
the caller's ``try``/``after`` never runs.
"""
import subprocess
import zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

HEADER = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Control.Exception (SomeException, throw, throwIO, try)
import Foreign
import System.Exit (ExitCode(..))
type Cb = Int -> IO Int
foreign import ccall "wrapper" wrap_cb :: Cb -> IO (FunPtr Cb)
foreign import ccall safe "dynamic" dyn_cb :: FunPtr Cb -> Cb
"""


def chain(depth, leaf):
    lines = [f"e0 :: ExitCode\ne0 = {leaf}"]
    for i in range(1, depth + 1):
        lines.append(f"e{i} = ExitFailure (throw e{i - 1})")
    defs = "\n".join(lines)
    return HEADER + defs + f"""
boom :: Cb
boom _ = throwIO e{depth}
main :: IO ()
main = do
  fp <- wrap_cb boom
  r <- (try (dyn_cb fp 1) :: IO (Either SomeException Int))
  case r of
    Left _ -> putStrLn "caught"
    Right v -> print v
  putStrLn "after"
"""


class Terminal175TriadTest(InstalledCompilerFixture):
    def jar(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                self.libexec / "boot.jar", "--entry", "main", "-o", "app.jar",
                "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        jar = land / "app.jar"
        with zipfile.ZipFile(jar) as z:
            self.assertIn("hs/main/Main.class", z.namelist())
            self.assertIn(b"requestAdjustor", z.read("hs/main/Main.class"))
        (land / "LoaderProbe.java").write_text(PROBE)
        rts = self.libexec / "rts-classes"
        subprocess.run([self.jdk / "javac", "-cp", rts, "LoaderProbe.java"],
                       cwd=land, timeout=120, check=True)
        probe = self.run_program([self.jdk / "java", "-Xmx256m",
                                  "-XX:-UsePerfData", "-cp", f"{rts}:{land}:{jar}",
                                  "LoaderProbe", jar, "hs/main/Main"])
        self.assertEqual(probe.returncode, 0, probe.stderr)
        self.assertIn(b"LOADER-OK hs/main/Main", probe.stdout)
        return self.run_jar(jar)

    def test_regression_three_chain_exits_silently_9(self):
        r = self.jar("chain3", chain(3, "ExitFailure 9"))
        self.assertEqual(r.returncode, 9, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertNotIn(b"Uncaught exception", r.stderr)

    def test_positive_direct_and_longer_chain_keep_codes(self):
        r = self.jar("direct", chain(0, "ExitFailure 5"))
        self.assertEqual((r.returncode, r.stdout), (5, b""), r.stderr[-1500:])
        self.assertNotIn(b"Uncaught exception", r.stderr)
        r = self.jar("chain6", chain(6, "ExitFailure 23"))
        self.assertEqual((r.returncode, r.stdout), (23, b""), r.stderr[-1500:])
        self.assertNotIn(b"Uncaught exception", r.stderr)

    def test_negative_bad_field_and_bad_payload_report_exit_1(self):
        for name, leaf in (
            ("badfield", 'ExitFailure (error "bad-field")'),
            ("badpayload", 'throw (userError "bad-exit")'),
        ):
            with self.subTest(name=name):
                r = self.jar(name, chain(3, leaf))
                self.assertEqual(r.returncode, 1, r.stderr[-1500:])
                self.assertEqual(r.stdout, b"")
                self.assertIn(b"Uncaught exception", r.stderr)
