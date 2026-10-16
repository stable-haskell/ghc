#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fresh compiled Haskell compact empty-region predicates, native and installed packaged JVM.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run.
Native -O0/-O1 and JVM -O1 use the same original fixture. JVM -O0 needs
a separate explicit opt-in after JVM -O1 qualification; missing selectors skip loudly
and never establish acceptance. Reuses the maintained demo/sandbox helpers.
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
    "source_to_jar_demo_for_compact", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

COMPACT_FIXTURE = demo.FIXTURES / "compact-region" / "Main.hs"
COMPACT_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))

-- Empty-region compact predicates through the real primops (the
-- CompactRegionEntry discipline in tests/primops/fixtures/compact-region/):
-- NOINLINE helpers plus literal Word# sizes keep every size a runtime
-- compactNew#/compactResize#/compactSize# call at -O0 and -O1. Only the
-- three empty-region primops appear here; graph operations
-- (add/contains/fixup/sharing, block walks, allocation) are outside
-- this acceptance (their own compact-graph slice) and not exercised here.
{-# NOINLINE newSize #-}
newSize :: Word# -> IO Int
newSize req = IO $ \\s0 -> case compactNew# req s0 of
  (# s1, c #) -> case compactSize# c s1 of
    (# s2, w #) -> (# s2, I# (word2Int# w) #)

-- Size after one resize of a fresh new0 region.
{-# NOINLINE resizeSize #-}
resizeSize :: Word# -> IO Int
resizeSize req = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactResize# c req s1 of
    s2 -> case compactSize# c s2 of
      (# s3, w #) -> (# s3, I# (word2Int# w) #)

-- Pinned chain: new0 -> resize0 -> resize0.
{-# NOINLINE chainSize #-}
chainSize :: IO Int
chainSize = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactResize# c 0## s1 of
    s2 -> case compactResize# c 0## s2 of
      s3 -> case compactSize# c s3 of
        (# s4, w #) -> (# s4, I# (word2Int# w) #)

-- Independence: two fresh regions, resize the first, size both.
{-# NOINLINE indepSizes #-}
indepSizes :: IO (Int, Int)
indepSizes = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, a #) -> case compactNew# 0## s1 of
    (# s2, b #) -> case compactResize# a 0## s2 of
      s3 -> case compactSize# a s3 of
        (# s4, wa #) -> case compactSize# b s4 of
          (# s5, wb #) -> (# s5, (I# (word2Int# wa), I# (word2Int# wb)) #)

-- Shrink still appends: a clamped region plus one 2-block group.
{-# NOINLINE shrinkSize #-}
shrinkSize :: IO Int
shrinkSize = IO $ \\s0 -> case compactNew# 10000000## s0 of
  (# s1, c #) -> case compactResize# c 4073## s1 of
    s2 -> case compactSize# c s2 of
      (# s3, w #) -> (# s3, I# (word2Int# w) #)

main :: IO ()
main = do
  sNew0 <- newSize 0##
  sResize0 <- resizeSize 0##
  sChain <- chainSize
  (sIndepA, sIndepB) <- indepSizes
  sNewDown <- newSize 3992##
  sNewUp <- newSize 3993##
  sResizeDown <- resizeSize 4072##
  sResizeUp <- resizeSize 4073##
  sClampNew <- newSize 10000000##
  sClampResize <- resizeSize 50000000##
  sShrink <- shrinkSize
  sUnused <- newSize 100##
  -- Pinned empty-region values: the CompactRegionCheck chain and the
  -- differential CompactRegionEntry arms. Each failed predicate has a
  -- distinct error label and must fail the run.
  if sNew0 /= 4096
    then error "compact:new0-size"
    else if sResize0 /= 8192
      then error "compact:resize0-size"
      else if sChain /= 12288
        then error "compact:chain-size"
        else if sIndepA /= 8192
          then error "compact:indep-resized"
          else if sIndepB /= 4096
            then error "compact:indep-untouched"
            else if sNewDown /= 4096
              then error "compact:new-round-down"
              else if sNewUp /= 8192
                then error "compact:new-round-up"
                else if sResizeDown /= 8192
                  then error "compact:resize-round-down"
                  else if sResizeUp /= 12288
                    then error "compact:resize-round-up"
                    else if sClampNew /= 1032192
                      then error "compact:new-clamp"
                      else if sClampResize /= 1036288
                        then error "compact:resize-clamp"
                        else if sShrink /= 1040384
                          then error "compact:shrink-appends"
                          else if sUnused /= 4096
                            then error "compact:allocator-not-used"
                            else putStrLn "compact:ok"
"""
COMPACT_OUT = b"compact:ok\n"
assert len(COMPACT_OUT) == 11


class PackagedHaskellCompact(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_COMPACT_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_INSTALL_HOME "
                "to an install refreshed with the current compact RTS/compiler"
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

    def _installed(self, opt: str) -> None:
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "compact-src-")
        tmp = demo.fresh_work(self, "compact-tmp-")
        owned_home = demo.fresh_work(self, "compact-home-")
        demo.install_fixture(self, COMPACT_FIXTURE, work / "Main.hs", COMPACT_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Compact.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"Compact.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "compact-run-")
        shutil.copy2(jar, elsewhere / "Compact.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Compact.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, COMPACT_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_COMPACT_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_COMPACT_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "compact-native-src-")
        tmp = demo.fresh_work(self, "compact-native-tmp-")
        owned_home = demo.fresh_work(self, "compact-native-home-")
        demo.install_fixture(self, COMPACT_FIXTURE, work / "Main.hs", COMPACT_SRC)
        binary = work / "compact-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [str(ghc), opt, "Main.hs", "-o", str(binary)], work,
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
            print(f"[compact] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, COMPACT_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
