#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fresh compiled Haskell unpackClosure# predicates, native and installed packaged JVM.

Prep-only, UNVERIFIED until the integrator's leased qualification window
runs it: this file was written without any build or test run (source-only
authoring at HEAD d67e8374).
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
    "source_to_jar_demo_for_unpack", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

UNPACK_FIXTURE = demo.FIXTURES / "unpack-closure" / "Main.hs"
UNPACK_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts (Array#, ByteArray#, Double(D#), Double#,
                 Int(I#), Int#, Word(W#), Word#,
                 indexWord64Array#, sizeofArray#, sizeofByteArray#,
                 unpackClosure#, word64ToWord#)

-- Admitted carriers: pointer-free NONEMPTY full-word Int#/Word#/Double#
-- constructors only (the UnpackClosureOps first slice). P/S1/S2 mirror
-- the UnpackClosureCheck positive legs; pointer, Addr#, narrow, and
-- nullary shapes are NOT in this corpus -- the JVM slice refuses them
-- loudly by design while native succeeds, so they cannot appear in a
-- differential (see README).
data P = P Int# Word# Double#
data S1 = S1 Int#
data S2 = S2 Word# Double#

-- NOINLINE runtime producers: every application is genuinely heap-built
-- at runtime, never constant-folded. The caller still seqs each value
-- to WHNF before unpacking: unpackClosure# never evaluates its
-- argument (default topDmd strictness, no evalDmd), so without the seq
-- it would observe the thunk closure -- and fault on the JVM slice.
{-# NOINLINE mkP #-}
mkP :: Int -> Word -> Double -> P
mkP (I# i) (W# w) (D# d) = P i w d

{-# NOINLINE mkS1 #-}
mkS1 :: Int -> S1
mkS1 (I# i) = S1 i

{-# NOINLINE mkS2 #-}
mkS2 :: Word -> Double -> S2
mkS2 (W# w) (D# d) = S2 w d

-- One 8-byte payload word as an unsigned decimal. The 9.14 index primop
-- returns a narrow word, converted explicitly. Index 0 is the header
-- word -- run-varying natively, a stable per-image ordinal on the JVM --
-- and is never compared (see README).
w64 :: ByteArray# -> Int# -> Word
w64 ba i = W# (word64ToWord# (indexWord64Array# ba i))

main :: IO ()
main = do
  let p = mkP (-1234567890123456789) maxBound 1.5
      s1 = mkS1 42
      s2 = mkS2 7 (-2.5)
  p `seq` (s1 `seq` (s2 `seq` (case unpackClosure# p of
    (# _, pDat, pPtrs #) -> case unpackClosure# s1 of
      (# _, s1Dat, s1Ptrs #) -> case unpackClosure# s2 of
        (# _, s2Dat, s2Ptrs #) ->
          if not (I# (sizeofByteArray# pDat) == 32)
            then error "unpack:sizeof-P"
            else if not (I# (sizeofArray# pPtrs) == 0)
              then error "unpack:ptrs-P"
              else if not (w64 pDat 1# == 17212176183586094827)
                then error "unpack:word-P0"
                else if not (w64 pDat 2# == 18446744073709551615)
                  then error "unpack:word-P1"
                  else if not (w64 pDat 3# == 4609434218613702656)
                    then error "unpack:word-P2"
                    else if not (I# (sizeofByteArray# s1Dat) == 16)
                      then error "unpack:sizeof-S1"
                      else if not (I# (sizeofArray# s1Ptrs) == 0)
                        then error "unpack:ptrs-S1"
                        else if not (w64 s1Dat 1# == 42)
                          then error "unpack:word-S1"
                          else if not (I# (sizeofByteArray# s2Dat) == 24)
                            then error "unpack:sizeof-S2"
                            else if not (I# (sizeofArray# s2Ptrs) == 0)
                              then error "unpack:ptrs-S2"
                              else if not (w64 s2Dat 1# == 7)
                                then error "unpack:word-S2-0"
                                else if not (w64 s2Dat 2# == 13836183955189006336)
                                  then error "unpack:word-S2-1"
                                  else putStrLn "unpack:ok")))
"""
UNPACK_OUT = b"unpack:ok\n"
assert len(UNPACK_OUT) == 10


class PackagedHaskellUnpackClosure(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_UNPACK_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_UNPACK_INSTALL_HOME "
                "to an install refreshed with the current unpackClosure RTS/compiler"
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
        work = demo.fresh_work(self, "unpack-src-")
        tmp = demo.fresh_work(self, "unpack-tmp-")
        owned_home = demo.fresh_work(self, "unpack-home-")
        demo.install_fixture(self, UNPACK_FIXTURE, work / "Main.hs", UNPACK_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Unpack.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"Unpack.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "unpack-run-")
        shutil.copy2(jar, elsewhere / "Unpack.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Unpack.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, UNPACK_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_UNPACK_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_UNPACK_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_UNPACK_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_UNPACK_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "unpack-native-src-")
        tmp = demo.fresh_work(self, "unpack-native-tmp-")
        owned_home = demo.fresh_work(self, "unpack-native-home-")
        demo.install_fixture(self, UNPACK_FIXTURE, work / "Main.hs", UNPACK_SRC)
        binary = work / "unpack-native"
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
            print(f"[unpack] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, UNPACK_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
