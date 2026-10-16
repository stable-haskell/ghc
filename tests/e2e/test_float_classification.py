#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Float classifier boundary lattice, native and installed packaged JVM.

RED-UNVERIFIED: source-only slice; the coordinator builds and runs these
legs in the integration batch; no run result is claimed here.

Native -O0/-O1 and JVM -O1 use the same original fixture. JVM -O0 needs
a separate explicit opt-in after JVM -O1 qualification; missing selectors
skip loudly and never establish acceptance. Reuses the maintained
demo/sandbox helpers. No oracle normalization or changes: legs assert the
pinned lattice bytes below, and the diff leg asserts JVM stdout is
byte-identical to native stdout.

The fixture builds Float values with castWord32ToFloat from raw bit
patterns and classifies them through five Float -> Int foreign imports.
The native leg compiles the fixture with the pinned native GHC only, so
the imports link against the real pinned-base RTS classifiers (GHC.Float
isFloatNaN/isFloatInfinite/isDenormalized/isNegativeZero/isFloatFinite).
No test-owned C helper exists or is linked.

Coordinator follow-up (not implemented here): the JVM leg needs lowering
and metadata for the five foreign imports (rawbits (J)J convention).
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_floatclass",
    ROOT / "tests/e2e/test_source_to_jar_demo.py",
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

FLOATCLASS_FIXTURE = (
    ROOT / "tests" / "e2e" / "fixtures" / "float-classification"
    / "FloatClassify.hs"
)
FLOATCLASS_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Float classifier fixture: prints one line per boundary-lattice value.
-- Each line is 8 lowercase hex digits, a space, then 5 digits in fixed
-- order: NaN Infinite Denormalized NegativeZero Finite ('?' if a call
-- returns anything other than 0 or 1). Lattice values are built with
-- 'castWord32ToFloat' from raw bit patterns; the five classifiers are
-- 'Float -> Int' foreign imports. Compiled with the pinned native GHC
-- these imports link against the real pinned-base RTS classifiers
-- ('GHC.Float' 'isFloatNaN', 'isFloatInfinite', 'isFloatDenormalized',
-- 'isFloatNegativeZero', 'isFloatFinite'); on the JVM they lower to the
-- rawbits (J)J RTS ops. RED-UNVERIFIED: source-only slice; the
-- coordinator builds and runs the e2e legs; no run result is claimed.
module Main (main) where

import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)
import Numeric (showHex)

foreign import ccall unsafe "isFloatNaN" c_isFloatNaN :: Float -> Int
foreign import ccall unsafe "isFloatInfinite" c_isFloatInfinite :: Float -> Int
foreign import ccall unsafe "isFloatDenormalized" c_isFloatDenormalized :: Float -> Int
foreign import ccall unsafe "isFloatNegativeZero" c_isFloatNegativeZero :: Float -> Int
foreign import ccall unsafe "isFloatFinite" c_isFloatFinite :: Float -> Int

lattice :: [Word32]
lattice =
  [ 0x00000000 -- +0
  , 0x80000000 -- -0
  , 0x00000001 -- min subnormal
  , 0x007FFFFF -- max subnormal
  , 0x80000001 -- min subnormal, negative
  , 0x807FFFFF -- max subnormal, negative
  , 0x00800000 -- min normal
  , 0x80800000 -- min normal, negative
  , 0x7F7FFFFF -- max finite
  , 0xFF7FFFFF -- max finite, negative
  , 0x7F800000 -- +inf
  , 0xFF800000 -- -inf
  , 0x7FC00000 -- quiet NaN
  , 0xFFC00000 -- quiet NaN, negative
  , 0x7FA00000 -- signaling NaN (quiet bit clear)
  , 0xFFA00000 -- signaling NaN, negative
  , 0x3F800000 -- 1.0
  , 0xBF800000 -- -1.0
  , 0x40200000 -- 2.5
  , 0x3F000000 -- 0.5
  ]

hex8 :: Word32 -> String
hex8 w = let s = showHex w "" in replicate (8 - length s) '0' ++ s

digit :: Int -> Char
digit 0 = '0'
digit 1 = '1'
digit _ = '?'

row :: Word32 -> String
row w =
  let x = castWord32ToFloat w
  in hex8 w ++ " "
    ++ [ digit (c_isFloatNaN x)
       , digit (c_isFloatInfinite x)
       , digit (c_isFloatDenormalized x)
       , digit (c_isFloatNegativeZero x)
       , digit (c_isFloatFinite x)
       ]

main :: IO ()
main = mapM_ (putStrLn . row) lattice
"""
FLOATCLASS_OUT = (
    b"00000000 00001\n"
    b"80000000 00011\n"
    b"00000001 00101\n"
    b"007fffff 00101\n"
    b"80000001 00101\n"
    b"807fffff 00101\n"
    b"00800000 00001\n"
    b"80800000 00001\n"
    b"7f7fffff 00001\n"
    b"ff7fffff 00001\n"
    b"7f800000 01000\n"
    b"ff800000 01000\n"
    b"7fc00000 10000\n"
    b"ffc00000 10000\n"
    b"7fa00000 10000\n"
    b"ffa00000 10000\n"
    b"3f800000 00001\n"
    b"bf800000 00001\n"
    b"40200000 00001\n"
    b"3f000000 00001\n"
)
assert len(FLOATCLASS_OUT) == 300


class PackagedHaskellFloatClassification(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_FLOATCLASS_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_FLOATCLASS_INSTALL_HOME "
                "to an install refreshed with the current float-classify "
                "RTS/compiler"
            )
        home = Path(raw).resolve()
        cmd = home / "bin/jvm-unknown-java25-ghc"
        libexec = home / "libexec/ghc-jvm"
        driver = libexec / "ghc_jvm.py"
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        self.assertTrue(driver.is_file(), f"missing installed driver: {driver}")
        self.assertEqual(driver.resolve().parent, libexec.resolve())
        self.assertEqual(
            hashlib.sha256(driver.read_bytes()).digest(),
            hashlib.sha256((ROOT / "scripts/ghc_jvm.py").read_bytes()).digest(),
            "prepared install driver is stale relative to this source tree",
        )
        jdk = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(jdk) / "bin/java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, cmd, java

    def _native_ghc(self) -> Path:
        raw = os.environ.get("GHC_JVM_FLOATCLASS_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_FLOATCLASS_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        return ghc

    def _run_installed(self, opt: str) -> bytes:
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "floatclass-src-")
        tmp = demo.fresh_work(self, "floatclass-tmp-")
        owned_home = demo.fresh_work(self, "floatclass-home-")
        demo.install_fixture(self, FLOATCLASS_FIXTURE, work / "Main.hs",
                             FLOATCLASS_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "FloatClassify.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"FloatClassify.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "floatclass-run-")
        shutil.copy2(jar, elsewhere / "FloatClassify.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "FloatClassify.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")
        return run.stdout

    def _run_native(self, opt: str) -> bytes:
        ghc = self._native_ghc()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "floatclass-native-src-")
        tmp = demo.fresh_work(self, "floatclass-native-tmp-")
        owned_home = demo.fresh_work(self, "floatclass-native-home-")
        demo.install_fixture(self, FLOATCLASS_FIXTURE, work / "Main.hs",
                             FLOATCLASS_SRC)
        binary = work / "floatclass-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [str(ghc), opt, "Main.hs",
             "-o", str(binary)], work,
            demo.COMPILE_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        demo.retain_build(logdir, "native-compile", work / "Main.hs", binary)
        self.assertEqual(cpl.returncode, 0, f"native compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        observed: dict[str, Path] = {}

        def retain_launch(proc, sandbox_work: Path) -> None:
            observed["cwd"] = sandbox_work
            shutil.copy2(sandbox_work.parent / "profile.sb", logdir / "native-run.sb")
            (logdir / "native-run.owned-process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\n"
                f"cwd={sandbox_work}\n", encoding="utf-8",
            )
            print(f"[floatclass] native pid={proc.pid} pgid={os.getpgid(proc.pid)}",
                  flush=True)

        argv = [str(binary)]
        rec = jvm_sandbox.launch(
            argv, readable=jvm_sandbox.native_inputs(binary), jdk=None,
            timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
            env_extra={"HOME": str(owned_home)}, started=retain_launch,
        )
        demo.write_run_log(
            logdir, "native-run", argv=argv, cwd=observed["cwd"],
            returncode=rec.status, stdout=rec.stdout, stderr=rec.stderr,
        )
        (logdir / "native-run.status.txt").write_text(
            f"ended={rec.ended}\nfatal_error_report={rec.fatal_error_report!r}\n",
            encoding="utf-8",
        )
        self.assertIsNone(rec.ended, f"native run ended: {rec.ended}\nlog: {logdir}")
        self.assertEqual(rec.status, 0, f"native run status={rec.status}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")
        return rec.stdout

    def test_01_installed_O1(self) -> None:
        self.assertEqual(self._run_installed("-O1"), FLOATCLASS_OUT)

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_FLOATCLASS_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_FLOATCLASS_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self.assertEqual(self._run_installed("-O0"), FLOATCLASS_OUT)

    def test_native_O0(self) -> None:
        self.assertEqual(self._run_native("-O0"), FLOATCLASS_OUT)

    def test_native_O1(self) -> None:
        self.assertEqual(self._run_native("-O1"), FLOATCLASS_OUT)

    def test_jvm_matches_native_O1(self) -> None:
        # True native-diff leg: both selectors required, byte-identical stdout.
        jvm_out = self._run_installed("-O1")
        native_out = self._run_native("-O1")
        self.assertEqual(jvm_out, native_out, "JVM stdout differs from native stdout")


if __name__ == "__main__":
    unittest.main()
