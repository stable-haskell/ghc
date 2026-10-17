#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native-vs-installed-JVM memcpy check at -O0 and -O1.

Every leg is opt-in and skips loudly as NOT ACCEPTANCE when its explicit
toolchain selector is absent. Native runs use the existing deny-default JVM
sandbox helper (network and child processes denied); installed jar runs use
the source-to-jar demo harness's isolated clean environment and sandbox.

The installed-JVM legs additionally require the explicit lease variable
GHC_JVM_MEMCPY_LEASE. Our compiler currently refuses the memcpy foreign
import (Admission.java admits memmove only); a refusal surfaces as an
explicit BLOCKED-ON-SHARED failure, never as a pass or a quiet skip.
Shared admission/Codegen/Loader wiring is integrator-owned.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import shutil
import sys
import unittest
import uuid
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEMO_TEST = ROOT / "tests" / "e2e" / "test_source_to_jar_demo.py"
DEMO_SPEC = importlib.util.spec_from_file_location("source_to_jar_demo_for_memcpy", DEMO_TEST)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

FIXTURE = ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo" / "memcpy" / "Main.hs"
SOURCE = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "import Data.Word (Word8)\n"
    "import Foreign.C.Types (CSize (..))\n"
    "import Foreign.Marshal.Alloc (allocaBytes)\n"
    "import Foreign.Marshal.Array (peekArray, pokeArray)\n"
    "import Foreign.Ptr (Ptr, castPtr)\n"
    "import System.IO (hSetEncoding, stdout, utf8)\n"
    "\n"
    "-- Exact mirror of the pinned GHC declaration in\n"
    "-- libraries/ghc-internal/src/GHC/Internal/IO/Handle/Text.hs:1181:\n"
    "--   foreign import ccall unsafe \"memcpy\"\n"
    "--      memcpy :: Ptr a -> Ptr a -> CSize -> IO (Ptr ())\n"
    "-- (GHC.Internal.Event.Array:324 declares the same symbol as\n"
    "-- \"string.h memcpy\" returning Ptr a.)\n"
    "foreign import ccall unsafe \"memcpy\"\n"
    "  memcpy :: Ptr a -> Ptr a -> CSize -> IO (Ptr ())\n"
    "\n"
    "-- Keep the copy dynamic at the foreign operation so the compiler cannot\n"
    "-- fold the fixed-length copy away.\n"
    "{-# NOINLINE copyFive #-}\n"
    "copyFive :: Ptr Word8 -> Ptr Word8 -> IO ()\n"
    "copyFive dst src = do\n"
    "  _ <- memcpy (castPtr dst) (castPtr src) 5\n"
    "  return ()\n"
    "\n"
    "main :: IO ()\n"
    "main = do\n"
    "  hSetEncoding stdout utf8\n"
    "  allocaBytes 5 $ \\dst ->\n"
    "    allocaBytes 5 $ \\src -> do\n"
    "      -- Spell \"hello\" as explicit numeric bytes; primitive buffers are\n"
    "      -- byte-valued, never raw non-ASCII.\n"
    "      pokeArray src [104, 101, 108, 108, 111 :: Word8]\n"
    "      copyFive dst src\n"
    "      bytes <- peekArray 5 dst\n"
    "      -- These Handle/Text IO writes route through the same C memcpy\n"
    "      -- (Handle copyToRawBuffer) on native GHC.\n"
    "      putStrLn (map (toEnum . fromIntegral) bytes)\n"
    "      print (sum (map fromIntegral bytes :: [Int]))\n"
    "  putStrLn \"memcpy-ok\"\n"
)
EXPECTED = b"hello\n532\nmemcpy-ok\n"
PINNED_NATIVE_GHC_SHA256 = "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483"


class PackagedHaskellMemcpy(unittest.TestCase):
    maxDiff = 4096

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        raw = os.environ.get("GHC_JVM_MEMCPY_RESULTDIR")
        cls.resultdir = None if raw is None else Path(raw).resolve() / uuid.uuid4().hex
        if cls.resultdir is not None:
            cls.resultdir.mkdir(parents=True)

    def _resultdir(self) -> Path | None:
        return self.resultdir

    def test_00_source_matches_fixture(self) -> None:
        self.assertTrue(FIXTURE.is_file(), f"fixture missing: {FIXTURE}")
        self.assertEqual(FIXTURE.read_bytes().decode("utf-8"), SOURCE)

    def test_00_expected_bytes(self) -> None:
        self.assertEqual(EXPECTED, b"hello\n532\nmemcpy-ok\n")

    def test_00_pinned_ghc_identity(self) -> None:
        self.assertTrue(re.fullmatch(r"[0-9a-f]{64}", PINNED_NATIVE_GHC_SHA256) is not None)
        self.assertEqual(
            PINNED_NATIVE_GHC_SHA256,
            "4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483",
        )

    def _require_lease(self) -> None:
        if not os.environ.get("GHC_JVM_MEMCPY_LEASE"):
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_MEMCPY_LEASE "
                "to the lease token owning GHC/javac/java execution"
            )

    def _native(self, opt: str) -> bytes:
        self._require_lease()
        raw = os.environ.get("GHC_JVM_MEMCPY_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_MEMCPY_NATIVE_GHC "
                "to the pinned native GHC for differential legs"
            )
        ghc = shutil.which(raw) or raw
        self.assertTrue(Path(ghc).is_file(), f"native GHC missing: {raw}")
        ghc_path = Path(ghc).resolve()
        ghc_sha256 = hashlib.sha256(ghc_path.read_bytes()).hexdigest()
        self.assertEqual(
            ghc_sha256,
            PINNED_NATIVE_GHC_SHA256,
            f"native GHC pin mismatch: {ghc_path} sha256={ghc_sha256}; "
            f"expected {PINNED_NATIVE_GHC_SHA256}; native compiler leg refused",
        )
        ghc = str(ghc_path)
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "memcpy-native-src-")
        tmp = demo.fresh_work(self, "memcpy-native-tmp-")
        home = demo.fresh_work(self, "memcpy-native-home-")
        demo.install_fixture(self, FIXTURE, work / "Main.hs", SOURCE)
        env = demo.clean_env(tmpdir=tmp, homedir=home)
        binary = work / "memcpy-native"
        compile_result = demo.run_child(
            self, logdir, "native-compile",
            [ghc, "--make", opt, "-fforce-recomp", "Main.hs", "-o", str(binary)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "native-compile", work / "Main.hs", binary)
        self.assertEqual(compile_result.returncode, 0,
                         f"native compile rc={compile_result.returncode}\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")

        import jvm_sandbox  # noqa: E402 -- existing bounded no-network process sandbox
        record = jvm_sandbox.launch(
            [str(binary)], readable=jvm_sandbox.native_inputs(binary),
            timeout=demo.RUN_TIMEOUT, cpu_seconds=120, jdk=None,
        )
        runtime_record = {
            "argv": [str(binary)],
            "tool_sha256": hashlib.sha256(binary.read_bytes()).hexdigest(),
            "status": record.status,
            "ended": record.ended,
            "fatal_error_report": record.fatal_error_report,
        }
        (logdir / "native-runtime.json").write_text(
            json.dumps(runtime_record, indent=2) + "\n", encoding="utf-8"
        )
        (logdir / "native-runtime.stdout").write_bytes(record.stdout)
        (logdir / "native-runtime.stderr").write_bytes(record.stderr)
        self.assertIsNone(record.ended, f"native run ended={record.ended}\nlog: {logdir}")
        self.assertEqual(record.status, 0,
                         f"native run rc={record.status}, stderr={record.stderr!r}\nlog: {logdir}")
        self.assertEqual(record.stdout, EXPECTED,
                         f"native output={record.stdout!r}\nlog: {logdir}")
        self.assertEqual(record.stderr, b"", f"native stderr={record.stderr!r}\nlog: {logdir}")
        resultdir = self._resultdir()
        if resultdir is not None:
            (resultdir / f"native-{opt[1:]}.out").write_bytes(record.stdout)
        return record.stdout

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_MEMCPY_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_MEMCPY_INSTALL_HOME "
                "to an already prepared source-to-JAR install"
            )
        home = Path(raw).resolve()
        cmd = home / "bin" / "jvm-unknown-java25-ghc"
        libexec = home / "libexec" / "ghc-jvm"
        driver = libexec / "ghc_jvm.py"
        self.assertTrue(cmd.is_file(), f"installed compiler command missing: {cmd}")
        self.assertTrue(driver.is_file(), f"installed driver missing: {driver}")
        self.assertEqual(
            hashlib.sha256(driver.read_bytes()).digest(),
            hashlib.sha256((ROOT / "scripts" / "ghc_jvm.py").read_bytes()).digest(),
            "prepared install driver is stale",
        )
        jdk = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(jdk) / "bin" / "java")
        self.assertTrue(Path(java).is_file(), f"installed Java missing: {java}")
        return home, cmd, java

    def _installed(self, opt: str) -> bytes:
        self._require_lease()
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "memcpy-jvm-src-")
        tmp = demo.fresh_work(self, "memcpy-jvm-tmp-")
        owned_home = demo.fresh_work(self, "memcpy-jvm-home-")
        demo.install_fixture(self, FIXTURE, work / "Main.hs", SOURCE)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Memcpy.jar"
        compile_result = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        if compile_result.returncode != 0:
            logs = ""
            for child in sorted(logdir.iterdir()):
                if child.is_file():
                    try:
                        logs += child.read_text(encoding="utf-8", errors="replace")
                    except OSError:
                        pass
            if "memcpy" in logs.lower():
                self.fail(
                    "BLOCKED-ON-SHARED: installed compiler refuses the memcpy "
                    f"foreign import (rc={compile_result.returncode}); needs "
                    f"integrator-owned memcpy admission\nlog: {logdir}"
                )
            self.assertEqual(compile_result.returncode, 0,
                             f"JVM compile rc={compile_result.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"compiled jar missing\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "memcpy-jvm-run-")
        copied = elsewhere / "Memcpy.jar"
        shutil.copy2(jar, copied)
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", copied.name], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0,
                         f"JVM run rc={run.returncode}, stderr={run.stderr!r}\nlog: {logdir}")
        self.assertEqual(run.stdout, EXPECTED, f"JVM output={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"JVM stderr={run.stderr!r}\nlog: {logdir}")
        resultdir = self._resultdir()
        if resultdir is not None:
            (resultdir / f"jvm-{opt[1:]}.out").write_bytes(run.stdout)
        return run.stdout

    def test_01_native_O0(self) -> None:
        self._native("-O0")

    def test_02_native_O1(self) -> None:
        self._native("-O1")

    def test_03_installed_O0(self) -> None:
        self._installed("-O0")

    def test_04_installed_O1(self) -> None:
        self._installed("-O1")

    def test_05_differential(self) -> None:
        resultdir = self._resultdir()
        if resultdir is None:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_MEMCPY_RESULTDIR "
                "and run the full module in order"
            )
        for opt in ("O0", "O1"):
            native = resultdir / f"native-{opt}.out"
            jvm = resultdir / f"jvm-{opt}.out"
            self.assertTrue(native.is_file() and jvm.is_file(),
                            f"missing {opt} leg output(s): {native} {jvm}")
            native_out = native.read_bytes()
            jvm_out = jvm.read_bytes()
            self.assertEqual(native_out, jvm_out,
                             f"native/JVM {opt} divergence: {native_out!r} != {jvm_out!r}")
            self.assertEqual(native_out, EXPECTED)


if __name__ == "__main__":
    unittest.main()
