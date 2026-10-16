#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compiled Haskell IO-manager-thread store acceptance, native and packaged JVM.

Qualified 2026-10-16 (all 4 legs): native -O0/-O1 2/2 plus installed
JVM -O1 1/1 plus explicit JVM -O0 1/1 (exact 9B/empty/0 each;
scope/pins in io-manager-thread-store/README.md).
Native -O0/-O1 and JVM -O1 use the same original fixture. JVM -O0 needs a
separate explicit opt-in after JVM -O1; missing selectors skip loudly and
never establish acceptance. Reuses the maintained demo/sandbox helpers.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import sys
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_io_manager_store", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

sys.path.insert(0, str(ROOT / "tests/e2e/fixtures/jarhello"))
import jar_builder as jb  # noqa: E402 -- existing executable-entry validators

STORE_FIXTURE = demo.FIXTURES / "io-manager-thread-store" / "Main.hs"
STORE_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Control.Concurrent (ThreadId)
import Control.Concurrent.MVar (MVar, newMVar, readMVar)
import Control.Exception (mask_)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.StablePtr (StablePtr, newStablePtr, deRefStablePtr,
                          freeStablePtr, castStablePtrToPtr)

foreign import ccall unsafe "getOrSetSystemEventThreadIOManagerThreadStore"
  eventThread :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "getOrSetSystemTimerThreadIOManagerThreadStore"
  timerThread :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "getOrSetSystemEventThreadEventManagerStore"
  eventManager :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "getOrSetSystemTimerThreadEventManagerStore"
  timerManager :: Ptr () -> IO (Ptr ())

preserved :: Ptr () -> Ptr () -> Bool
preserved before after = before == nullPtr || before == after

distinct :: [Ptr ()] -> Bool
distinct [] = True
distinct (p:ps) = p /= nullPtr && all (/= p) ps && distinct ps

probe :: (Ptr () -> IO (Ptr ())) -> StablePtr a -> StablePtr a
      -> IO (Ptr (), Bool)
probe store a b = do
  before <- store nullPtr
  first <- store (castStablePtrToPtr a)
  second <- store (castStablePtrToPtr b)
  got <- store nullPtr
  again <- store (castStablePtrToPtr a)
  return (first, first /= nullPtr && preserved before first &&
                 second == first && got == first && again == first)

loserLive :: Ptr () -> (a -> Bool) -> StablePtr (MVar a) -> IO Bool
loserLive winner matches candidate
  | castStablePtrToPtr candidate == winner = return True
  | otherwise = do
      value <- deRefStablePtr candidate >>= readMVar
      return (matches value)

freeLoser :: Ptr () -> StablePtr a -> IO ()
freeLoser winner candidate
  | castStablePtrToPtr candidate == winner = return ()
  | otherwise = freeStablePtr candidate

isNothing :: Maybe a -> Bool
isNothing Nothing = True
isNothing _ = False

main :: IO ()
main = mask_ $ do
  e1 <- newMVar () >>= newStablePtr
  e2 <- newMVar () >>= newStablePtr
  t1 <- newMVar (Nothing :: Maybe ThreadId) >>= newStablePtr
  t2 <- newMVar (Nothing :: Maybe ThreadId) >>= newStablePtr
  em0 <- eventManager nullPtr
  tm0 <- timerManager nullPtr
  t0 <- timerThread nullPtr
  (ew, eventOK) <- probe eventThread e1 e2
  tAfterEvent <- timerThread nullPtr
  (tw, timerOK) <- probe timerThread t1 t2
  eAfterTimer <- eventThread nullPtr
  em1 <- eventManager nullPtr
  tm1 <- timerManager nullPtr
  liveE1 <- loserLive ew (== ()) e1
  liveE2 <- loserLive ew (== ()) e2
  liveT1 <- loserLive tw isNothing t1
  liveT2 <- loserLive tw isNothing t2
  let ok = eventOK && timerOK &&
           distinct (map castStablePtrToPtr [e1,e2]) &&
           distinct (map castStablePtrToPtr [t1,t2]) &&
           castStablePtrToPtr e1 /= castStablePtrToPtr t1 &&
           castStablePtrToPtr e1 /= castStablePtrToPtr t2 &&
           castStablePtrToPtr e2 /= castStablePtrToPtr t1 &&
           castStablePtrToPtr e2 /= castStablePtrToPtr t2 &&
           ew /= tw && ew /= em1 && ew /= tm1 &&
           tw /= em1 && tw /= tm1 &&
           preserved t0 tAfterEvent && eAfterTimer == ew &&
           preserved em0 em1 && preserved tm0 tm1 &&
           liveE1 && liveE2 && liveT1 && liveT2
      cleanup = do
        freeLoser ew e1
        freeLoser ew e2
        freeLoser tw t1
        freeLoser tw t2
  if ok
    then cleanup >> putStrLn "store:ok"
    else cleanup >> error "store:failed"
"""
STORE_OUT = b"store:ok\n"
assert len(STORE_OUT) == 9


class PackagedIOManagerThreadStore(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_IO_MANAGER_STORE_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_IO_MANAGER_STORE_INSTALL_HOME "
                "to an install refreshed with the current IO-manager-thread store RTS/compiler"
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
        work = demo.fresh_work(self, "io-manager-store-src-")
        tmp = demo.fresh_work(self, "io-manager-store-tmp-")
        owned_home = demo.fresh_work(self, "io-manager-store-home-")
        demo.install_fixture(self, STORE_FIXTURE, work / "Main.hs", STORE_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "IOManagerThreadStore.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"IOManagerThreadStore.jar missing after rc 0\nlog: {logdir}")
        with zipfile.ZipFile(jar) as packaged:
            manifest = packaged.read(jb.MANIFEST_PATH)
            entry = packaged.read(jb.ENTRY_PATH)
        (logdir / "run.manifest.mf").write_bytes(manifest)
        (logdir / "run.entry.json").write_bytes(entry)
        self.assertEqual(jb.validate_manifest(manifest), [], f"manifest refused\nlog: {logdir}")
        self.assertEqual(jb.validate_entry_json(entry), [], f"entry refused\nlog: {logdir}")
        self.assertEqual(json.loads(entry)["declaring_module"], "Main")
        elsewhere = demo.fresh_work(self, "io-manager-store-run-")
        shutil.copy2(jar, elsewhere / "IOManagerThreadStore.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "IOManagerThreadStore.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, STORE_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_IO_MANAGER_STORE_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_IO_MANAGER_STORE_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_IO_MANAGER_STORE_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_IO_MANAGER_STORE_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "io-manager-store-native-src-")
        tmp = demo.fresh_work(self, "io-manager-store-native-tmp-")
        owned_home = demo.fresh_work(self, "io-manager-store-native-home-")
        demo.install_fixture(self, STORE_FIXTURE, work / "Main.hs", STORE_SRC)
        binary = work / "io-manager-store-native"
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
            print(f"[io-manager-store] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, STORE_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
