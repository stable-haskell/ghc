#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""ffi008 uncaught ErrorCall HasCallStack rendering, installed exact.

Regression: tem264probe ffi008 [bad stderr] -- the JVM record carried
``ffi008: Uncaught exception ...ErrorCall:\\n\\nthis is an error\\n``
and dropped the upstream ``\\nHasCallStack backtrace:\\n  error,
called at ffi008.hs:12:12 in main:Main\\n\\n`` tail (exit 1, no stdout).

No stripping/wrapping/normalising: the pinned source is written under
its pinned filename ``ffi008.hs`` (never Main.hs) and launched as
``java -jar ffi008.jar``, so the RTS program name is the actual launch
jar base ``ffi008`` and stderr is compared byte-for-byte with the
pinned ``ffi008.stderr`` oracle.  The combined boot jar comes from
``GHC_JVM_TESTSUITE_BOOT_JAR`` (dynword115 routing); missing = skip.

Positive (+): a named-module variant at different source lines/column
with a different message and launch jar name renders its own exact
record.  Negative (-): ``errorWithoutStackTrace`` renders the same
type/message shape with no HasCallStack tail, ``exitWith
(ExitFailure 7)`` in the callback stays silent with code 7, and a
broken source is refused at compile time leaving no jar.
"""
import os
import unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(os.environ["GHC_SRC"]) / "testsuite/tests/ffi/should_run" if os.environ.get("GHC_SRC") else None
VARIANT = """{-# LANGUAGE ForeignFunctionInterface #-}
module Variant280 where
import Foreign
import System.Exit
type IOF = IO ()
foreign import ccall "wrapper" wrap_f_io :: IOF -> IO (FunPtr IOF)
foreign import ccall "dynamic" call_io :: FunPtr IOF -> IOF
-- variant280 padding line one
-- variant280 padding line two
mk_error280 :: IO ()
mk_error280 = error "variant280 boom"
main :: IO ()
main = do f <- wrap_f_io mk_error280; call_io f
"""
# mk_error280 = error ... -> line 11, error at column 15 (counted).
VARIANT_STDERR = (b"variant280: Uncaught exception ghc-internal:GHC.Internal.Exception.ErrorCall:\n"
                  b"\nvariant280 boom\n\nHasCallStack backtrace:\n"
                  b"  error, called at Variant280.hs:11:15 in main:Variant280\n\n")


def callback_src(module, action):
    return ("{-# LANGUAGE ForeignFunctionInterface #-}\n"
            f"module {module} where\n"
            "import Foreign\n"
            "import System.Exit (ExitCode (..), exitWith)\n"
            "type IOF = IO ()\n"
            'foreign import ccall "wrapper" wrap_f_io :: IOF -> IO (FunPtr IOF)\n'
            'foreign import ccall "dynamic" call_io :: FunPtr IOF -> IOF\n'
            "mk280 :: IO ()\n"
            f"mk280 = {action}\n"
            "main :: IO ()\n"
            "main = do f <- wrap_f_io mk280; call_io f\n")


NOSTACK = callback_src("Nostack280", 'errorWithoutStackTrace "variant280 silent boom"')
NOSTACK_STDERR = (b"nostack280: Uncaught exception ghc-internal:GHC.Internal.Exception.ErrorCall:\n"
                  b"\nvariant280 silent boom\n")
EXITFAIL = callback_src("Exitfail280", "exitWith (ExitFailure 7)")
BROKEN = 'module Nostack280 where\nmain :: IO ()\nmain = error "unterminated\n'


class AnnotTest280TriadTest(InstalledCompilerFixture):
    def combined(self):
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file(): self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the real combined production-boot-closure jar")
        return boot

    def build_run(self, name, filename, src, jar):
        land = self.workdir(name)
        (land / filename).write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", self.combined(),
                "--entry", "main", "-o", jar, filename]
        if filename != "ffi008.hs":
            args[1:1] = ["-main-is", Path(filename).stem + ".main"]
        self.compile(self.ghc, args, jar, land)
        return self.run_jar(land / jar)

    def test_regression_exact_upstream_ffi008(self):
        if ROOT is None: self.skipTest("set GHC_SRC to the pinned GHC tree")
        result = self.build_run("ffi008", "ffi008.hs", (ROOT / "ffi008.hs").read_text(), "ffi008.jar")
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"")
        self.assertEqual(result.stderr, (ROOT / "ffi008.stderr").read_bytes())

    def test_positive_variant280_different_module_lines_message(self):
        lines = VARIANT.splitlines()
        self.assertEqual(lines[10].rindex("error") + 1, 15)
        self.assertIn("module Variant280 where", lines[1])
        result = self.build_run("variant280", "Variant280.hs", VARIANT, "variant280.jar")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (1, b"", VARIANT_STDERR))

    def test_negative_errorwithoutstacktrace_no_callstack_exact(self):
        result = self.build_run("nostack280", "Nostack280.hs", NOSTACK, "nostack280.jar")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (1, b"", NOSTACK_STDERR))
        self.assertNotIn(b"HasCallStack", result.stderr)

    def test_negative_exitfailure_silent_exact_code(self):
        result = self.build_run("exitfail280", "Exitfail280.hs", EXITFAIL, "exitfail280.jar")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (7, b"", b""))

    def test_negative_broken_source_refused_no_jar(self):
        land = self.workdir("broken280")
        (land / "Nostack280.hs").write_text(BROKEN)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", self.combined(),
                "--entry", "main", "-o", "broken280.jar", "Nostack280.hs"]
        self.compile(self.ghc, args, "broken280.jar", land, ok=False)


if __name__ == "__main__":
    unittest.main()
