#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fresh compiled Haskell compact-autogrow predicates, native and installed packaged JVM.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run.
Native -O0/-O1 and JVM -O1 use the same original fixture. JVM -O0 needs
a separate explicit opt-in after JVM -O1 qualification; missing selectors skip loudly
and never establish acceptance. Reuses the maintained demo/sandbox helpers.

Failing-first: the growth and fragmentation legs FAIL on the current
runtime (capacity exhaustion always REFUSED, never auto-grows) and PASS
only after the auto-growth family implementation lands.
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
    "source_to_jar_demo_for_compact_autogrow", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

COMPACT_AUTOGROW_FIXTURE = demo.FIXTURES / "compact-autogrow" / "Main.hs"
COMPACT_AUTOGROW_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))

-- Compact-autogrow predicates through the real primops (the NOINLINE
-- discipline of the compact-region/compact-graph fixtures):
-- NOINLINE helpers plus literal sizes keep every primop a runtime
-- call at -O0 and -O1. Graphs are as-pattern-bound post-case so no
-- thunk reaches a copy or membership test. This slice drives
-- auto-growth: compactAdd#, compactAddWithSharing#, compactContains#,
-- and compactSize# over evaluated constructor graphs that exceed the
-- first group's usable capacity. compactNew# appears only as region
-- scaffolding (new0). Block walks, import allocation, fixup, thunks,
-- cycles, static elision beyond End, and serialization are out of
-- this slice.
data Chain = End | Node Int# Chain
data Wide = Wide Int# Int# Int# Int# Int# Int# Int#

{-# NOINLINE mkChain #-}
mkChain :: Int# -> Chain
mkChain n = case n ==# 0# of
  1# -> End
  _ -> case mkChain (n -# 1#) of
    t@End -> Node n t
    t@(Node _ _) -> Node n t

{-# NOINLINE chainLen #-}
chainLen :: Chain -> Int#
chainLen c = case c of
  End -> 0#
  Node _ t -> 1# +# chainLen t

{-# NOINLINE chainSum #-}
chainSum :: Chain -> Int#
chainSum c = case c of
  End -> 0#
  Node n t -> n +# chainSum t

{-# NOINLINE mkWide #-}
mkWide :: Int# -> Wide
mkWide n = Wide n (n +# 1#) (n +# 2#) (n +# 3#) (n +# 4#) (n +# 5#) (n +# 6#)

-- Single Wide add in State# form (Compact# is an explicit parameter,
-- never bound from IO since it is unlifted).
{-# NOINLINE addOneWideS #-}
addOneWideS :: Compact# -> Int# -> State# RealWorld -> (# State# RealWorld, Wide #)
addOneWideS c n s0 = case mkWide n of
  w@(Wide _ _ _ _ _ _ _) -> case compactAdd# c w s0 of
    (# s1, cp #) -> (# s1, cp #)

-- Sequential Wide adds [lo..hi] in State# form.
{-# NOINLINE addWideRangeS #-}
addWideRangeS :: Compact# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, () #)
addWideRangeS c lo hi s0 = case lo ==# hi of
  1# -> case addOneWideS c lo s0 of
    (# s1, _ #) -> (# s1, () #)
  _ -> case addOneWideS c lo s0 of
    (# s1, _ #) -> addWideRangeS c (lo +# 1#) hi s1

-- Fit leg: Chain166 (498 words) in a fresh new0 region, no growth.
-- Returns (size, len, sum, copy member, original outside).
{-# NOINLINE fit166Bits #-}
fit166Bits :: IO (Int, Int, Int, Int, Int)
fit166Bits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkChain 166# of
      root@(Node _ _) ->
        case compactAdd# c root s1 of
          (# s2, cp #) -> case cp of
            cp@(Node _ _) ->
              case compactSize# c s2 of
                (# s3, w #) -> case compactContains# c cp s3 of
                  (# s4, b1 #) -> case compactContains# c root s4 of
                    (# s5, b2 #) ->
                      (# s5, (I# (word2Int# w), I# (chainLen cp), I# (chainSum cp), I# b1, I# b2) #)

-- Growth leg via add: Chain167 (501 words) needs a second group.
{-# NOINLINE grow167Bits #-}
grow167Bits :: IO (Int, Int, Int, Int, Int)
grow167Bits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkChain 167# of
      root@(Node _ _) ->
        case compactAdd# c root s1 of
          (# s2, cp #) -> case cp of
            cp@(Node _ _) ->
              case compactSize# c s2 of
                (# s3, w #) -> case compactContains# c cp s3 of
                  (# s4, b1 #) -> case compactContains# c root s4 of
                    (# s5, b2 #) ->
                      (# s5, (I# (word2Int# w), I# (chainLen cp), I# (chainSum cp), I# b1, I# b2) #)

-- Growth leg via sharing: Chain200 (600 words) needs a second group.
{-# NOINLINE grow200Bits #-}
grow200Bits :: IO (Int, Int, Int, Int, Int)
grow200Bits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkChain 200# of
      root@(Node _ _) ->
        case compactAddWithSharing# c root s1 of
          (# s2, cp #) -> case cp of
            cp@(Node _ _) ->
              case compactSize# c s2 of
                (# s3, w #) -> case compactContains# c cp s3 of
                  (# s4, b1 #) -> case compactContains# c root s4 of
                    (# s5, b2 #) ->
                      (# s5, (I# (word2Int# w), I# (chainLen cp), I# (chainSum cp), I# b1, I# b2) #)

-- Fragmentation leg: 125 sequential fresh Wides (8 words each) fill
-- two groups (62 + 63); the 126th needs a third. Returns (size125,
-- size126, last-copy fields equal).
{-# NOINLINE fragBits #-}
fragBits :: IO (Int, Int, Int)
fragBits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case addWideRangeS c 1# 125# s1 of
    (# s2, _ #) -> case compactSize# c s2 of
      (# s3, w1 #) -> case addOneWideS c 126# s3 of
        (# s4, cp #) -> case cp of
          cp@(Wide a b d e f g h) -> case compactSize# c s4 of
            (# s5, w2 #) ->
              (# s5, (I# (word2Int# w1), I# (word2Int# w2), I# (wideOk a b d e f g h)) #)

-- Last Wide copy fields equal mkWide 126#: 126..132.
{-# NOINLINE wideOk #-}
wideOk :: Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
wideOk a b d e f g h = case a ==# 126# of
  0# -> 0#
  _ -> case b ==# 127# of
    0# -> 0#
    _ -> case d ==# 128# of
      0# -> 0#
      _ -> case e ==# 129# of
        0# -> 0#
        _ -> case f ==# 130# of
          0# -> 0#
          _ -> case g ==# 131# of
            0# -> 0#
            _ -> case h ==# 132# of
              0# -> 0#
              _ -> 1#

main :: IO ()
main = do
  (sFit, lFit, sumFit, mFitCp, mFitOrig) <- fit166Bits
  (sGrow, lGrow, sumGrow, mGrowCp, mGrowOrig) <- grow167Bits
  (sShare, lShare, sumShare, mShareCp, mShareOrig) <- grow200Bits
  (sFrag125, sFrag126, wOk) <- fragBits
  -- Pinned autogrow values derived from the native header model
  -- (104B first / 24B later): fit stays 4096, growth legs reach 8192,
  -- fragmentation reaches 8192 then 12288; copies equal originals with
  -- membership 1 inside and 0 outside. Each failed predicate has a
  -- distinct error label and must fail the run.
  if sFit /= 4096
    then error "a:fit166-size"
    else if lFit /= 166
      then error "a:fit166-len"
      else if sumFit /= 13861
        then error "a:fit166-sum"
        else if mFitCp /= 1
          then error "a:fit166-contains"
          else if mFitOrig /= 0
            then error "a:fit166-original-outside"
            else if sGrow /= 8192
              then error "a:grow167-size"
              else if lGrow /= 167
                then error "a:grow167-len"
                else if sumGrow /= 14028
                  then error "a:grow167-sum"
                  else if mGrowCp /= 1
                    then error "a:grow167-contains"
                    else if mGrowOrig /= 0
                      then error "a:grow167-original-outside"
                      else if sShare /= 8192
                        then error "a:grow200-size"
                        else if lShare /= 200
                          then error "a:grow200-len"
                          else if sumShare /= 20100
                            then error "a:grow200-sum"
                            else if mShareCp /= 1
                              then error "a:grow200-contains"
                              else if mShareOrig /= 0
                                then error "a:grow200-original-outside"
                                else if sFrag125 /= 8192
                                  then error "a:frag125-size"
                                  else if sFrag126 /= 12288
                                    then error "a:frag126-size"
                                    else if wOk /= 1
                                      then error "a:frag-wide-equal"
                                      else putStrLn "compact-autogrow:ok"
"""
COMPACT_AUTOGROW_OUT = b"compact-autogrow:ok\n"
assert len(COMPACT_AUTOGROW_OUT) == 20


class PackagedHaskellCompactAutogrow(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_COMPACT_AUTOGROW_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_AUTOGROW_INSTALL_HOME "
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
        work = demo.fresh_work(self, "compact-autogrow-src-")
        tmp = demo.fresh_work(self, "compact-autogrow-tmp-")
        owned_home = demo.fresh_work(self, "compact-autogrow-home-")
        demo.install_fixture(self, COMPACT_AUTOGROW_FIXTURE, work / "Main.hs", COMPACT_AUTOGROW_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "CompactAutogrow.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"CompactAutogrow.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "compact-autogrow-run-")
        shutil.copy2(jar, elsewhere / "CompactAutogrow.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "CompactAutogrow.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, COMPACT_AUTOGROW_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_COMPACT_AUTOGROW_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_AUTOGROW_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_COMPACT_AUTOGROW_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_AUTOGROW_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "compact-autogrow-native-src-")
        tmp = demo.fresh_work(self, "compact-autogrow-native-tmp-")
        owned_home = demo.fresh_work(self, "compact-autogrow-native-home-")
        demo.install_fixture(self, COMPACT_AUTOGROW_FIXTURE, work / "Main.hs", COMPACT_AUTOGROW_SRC)
        binary = work / "compact-autogrow-native"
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
            print(f"[compact-autogrow] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, COMPACT_AUTOGROW_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
