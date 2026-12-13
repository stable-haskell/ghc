#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Direct-main lazy ErrorCall (via throwIO) is forced and reported once.

Regression: ``throwIO (ErrorCall site)`` reaches the Java outcome
lane with the message field unevaluated. Computing it runs an
``unsafePerformIO`` marker on explicitly block-buffered stdout, so the
computed message lands on stderr only if reporting is driven as
Haskell work, and the marker reaches stdout only if that reporting
runs before the final compiled ``flushStdHandles``.

Discriminator: every control executes the *unwrapped* action via
``ghcjvm.rts.Main --profile native --boot-jar boot.jar --io app.jar
Main.main boom-4175``. ``--io`` links ``Main.main`` itself (no
``runMainIO`` wrapper), so only the Java Root183 lane can force and
report the lazy message. Installed ``ghc --target=jvm
--rts-abi=production --boot-archive --boot-jar ...`` compiles a
classes-only jar, run headless from the installed classes dir with
the published posi library in the fixture sandbox (cold, no network).

Positive (+): forcing raises (``"a" ++ error "inner-boom"``): inner
message reported once, exit 1. Negative (-): ``exitWith
(ExitFailure 9)`` keeps typed mapping: silent exit 9. Packaged
control: runnable ``java -jar`` still reports once via the compiled
Haskell handler, kept separate from the --io discriminator.
"""
from __future__ import annotations
import hashlib, json, platform, sys, zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ENTRY_JSON = "META-INF/ghcjvm/entry.json"
HEADER = """module Main where
import Control.Exception (ErrorCall(..), throwIO)
import System.Environment (getArgs)
import System.IO (BufferMode(BlockBuffering), hSetBuffering, putStr, stdout)
import System.IO.Unsafe (unsafePerformIO)
main :: IO ()
main = do
  hSetBuffering stdout (BlockBuffering Nothing)
  xs <- getArgs
"""
# Direct --io: message is exactly the program argument (boom-4175).
REGRESSION_SRC = HEADER + """  let site = unsafePerformIO (putStr "marker-4175" >> pure (concat xs))
  throwIO (ErrorCall site)
"""
# Packaged control: message gains the historical "boom-" prefix.
PACKAGED_SRC = HEADER + """  let site = unsafePerformIO (putStr "marker-4175" >> pure ("boom-" ++ concat xs))
  throwIO (ErrorCall site)
"""


def program(body, imports=""):
    return "module Main where\n" + imports + "main :: IO ()\nmain = " + body + "\n"


def posi_relative():
    if sys.platform == "darwin":
        return "native/darwin64/libposixsignal.dylib"
    arch = {"amd64": "x86_64", "arm64": "aarch64"}.get(platform.machine(), platform.machine())
    return f"native/linux-{arch}/libposixsignal.so"


class DirectIoFixture(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        native = cls.libexec / "nativedir"
        rel = posi_relative()
        rows = [a for a in json.loads((native / "native.json").read_bytes())["assets"]
                if a.get("role") == "signal" and a.get("path") == rel]
        if len(rows) != 1 or not (native / rel).is_file():
            raise AssertionError(f"published posi asset missing: {rel}")
        cls.posi = native / rel
        if hashlib.sha256(cls.posi.read_bytes()).hexdigest() != rows[0]["sha256"]:
            raise AssertionError("published posi library hash mismatch")
        cls.classes = cls.libexec / "rts-classes"
        if not (cls.classes / "ghcjvm/rts/Main.class").is_file():
            raise AssertionError(f"installed RTS classes missing Main: {cls.classes}")

    def build(self, name, src, packaged=False):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        boot = str(self.libexec / "boot.jar")
        if packaged:
            cli = ["--make", "--target=jvm", "--rts-abi=production",
                   "--boot-jar", boot, "--entry", "main", "-o", "app.jar",
                   "Main.hs"]
        else:
            cli = ["--target=jvm", "--rts-abi=production", "--boot-archive",
                   "--boot-jar", boot, "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, cli, "app.jar", land)
        jar = land / "app.jar"
        with zipfile.ZipFile(jar) as z:
            names = z.namelist()
        self.assertIn("hs/main/Main.class", names)
        self.assertEqual(ENTRY_JSON in names, packaged, names)
        return jar

    def io(self, jar, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-Xrs",
               "-Djava.awt.headless=true",
               f"-Dghcjvm.posi.lib={self.posi}",
               "-cp", str(self.classes), "ghcjvm.rts.Main",
               "--profile", "native", "--boot-jar",
               str(self.libexec / "boot.jar"),
               "--io", str(jar), "Main.main", *args]
        return self.run_program(cmd)

class LazyErrorCallTriadTest(DirectIoFixture):
    def test_regression_throwio_computed_message_and_marker_flushed(self):
        r = self.io(self.build("computed", REGRESSION_SRC), "boom-4175")
        self.assertEqual(r.returncode, 1, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"marker-4175", r.stderr[-1500:])
        self.assertEqual(r.stderr.count(b"Uncaught exception"), 1, r.stderr[-1500:])
        self.assertIn(b"boom-4175", r.stderr)

    def test_positive_raise_during_forcing_reports_inner(self):
        src = program(
            'throwIO (ErrorCall ("a" ++ error "inner-boom"))',
            "import Control.Exception (ErrorCall(..), throwIO)\n",
        )
        r = self.io(self.build("inner", src))
        self.assertEqual(r.returncode, 1, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertEqual(r.stderr.count(b"Uncaught exception"), 1, r.stderr[-1500:])
        self.assertIn(b"inner-boom", r.stderr)

    def test_negative_explicit_exit_unaffected(self):
        src = program(
            "exitWith (ExitFailure 9)",
            "import System.Exit (ExitCode(..), exitWith)\n",
        )
        r = self.io(self.build("exit9", src))
        self.assertEqual(r.returncode, 9, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertNotIn(b"Uncaught exception", r.stderr)

    def test_packaged_control_reports_once_via_wrapper(self):
        r = self.run_jar(self.build("packaged", PACKAGED_SRC, packaged=True),
                         "4175")
        self.assertEqual(r.returncode, 1, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"marker-4175", r.stderr[-1500:])
        self.assertEqual(r.stderr.count(b"Uncaught exception"), 1, r.stderr[-1500:])
        self.assertIn(b"boom-4175", r.stderr)
