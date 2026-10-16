#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fresh compiled Haskell wherefrom predicates, native and installed packaged JVM.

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
    "source_to_jar_demo_for_wherefrom", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

WHEREFROM_FIXTURE = demo.FIXTURES / "where-from" / "Main.hs"
WHEREFROM_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Internal.InfoProv.Types (InfoProv (..), InfoProvEnt, getIPE, ipeProv, peekInfoProv)
import GHC.Internal.Ptr (Ptr (..))
import GHC.IO (IO (..))
import GHC.Prim (whereFrom#)

-- Single-word probe constructor. The NOINLINE builder plus literal
-- selectors keep the values runtime-shaped at -O0 and -O1 (the
-- WhereFromEntry discipline in tests/primops/fixtures/wherefrom/).
data Probe = Probe Int#

{-# NOINLINE mkProbe #-}
mkProbe :: Int# -> Probe
mkProbe n = Probe n

-- Typed view of a caller-owned entry buffer. The phantom parameter is
-- InfoProvEnt by construction; the Ptr must never outlive the MBA below.
asEnt :: Addr# -> Ptr InfoProvEnt
asEnt a = Ptr a

-- Raw whereFrom# over a caller-owned 72-byte pinned buffer (InfoProvEnt
-- layout: info @0, provenance @8; rts/include/rts/IPE.h). The buffer stays
-- mutable: pattern-filled, handed to the primop via mutableByteArrayContents#,
-- then snapshotted with readWord8Array# threading State# through all 72
-- reads, so the Addr# write is State#-ordered before the snapshot (the
-- UnpackClosureNativeMain.whereFromDesc recipe, kept mutable).
--
-- On a hit the entry is decoded to a typed InfoProv INSIDE the pinned MBA
-- lifetime via ipeProv/peekInfoProv, with keepAlive# on the MBA covering the
-- whole IO action (the pinned allocaBytes Alloc135-141 precedent); no Ptr
-- is returned for decoding after its owner drops. On a miss no decode is
-- attempted (sentinel bytes are not a valid entry) and the decode is
-- Nothing by construction.
{-# NOINLINE rawEntry #-}
rawEntry :: Probe -> IO (Int, [Word], Maybe InfoProv)
rawEntry p = IO $ \\s0 ->
  case newPinnedByteArray# 72# s0 of
    (# s1, mba #) -> keepAlive# mba s1 (body mba)
  where
    body :: MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, (Int, [Word], Maybe InfoProv) #)
    body mba s = case fill mba 0# s of
      s2 -> case whereFrom# p (mutableByteArrayContents# mba) s2 of
        (# s3, flag #)
          | I# flag == 1 ->
              case peekInfoProv (ipeProv (asEnt (mutableByteArrayContents# mba))) of
                IO k -> case k s3 of
                  (# s4, prov #) -> case snap mba 0# s4 of
                    (# s5, ws #) -> (# s5, (I# flag, ws, Just prov) #)
          | otherwise -> case snap mba 0# s3 of
              (# s4, ws #) -> (# s4, (I# flag, ws, Nothing) #)
    fill :: MutableByteArray# s -> Int# -> State# s -> State# s
    fill mba i s
      | I# i >= 72 = s
      | otherwise = fill mba (i +# 1#) (writeWord8Array# mba i pat s)
      where
        pat = wordToWord8# 0x5A##
    snap :: MutableByteArray# s -> Int# -> State# s -> (# State# s, [Word] #)
    snap mba i s
      | I# i >= 72 = (# s, [] #)
      | otherwise = case readWord8Array# mba i s of
          (# s', w8 #) -> case snap mba (i +# 1#) s' of
            (# s'', ws #) -> (# s'', W# (word8ToWord# w8) : ws #)

-- The getIPE core of pinned GHC.Internal.InfoProv.whereFrom (getIPE obj
-- Nothing $ \\ent -> Just <$> peekInfoProv (ipeProv ent)): the same primop
-- path, provenance observed as a typed value. Nothing is the correct
-- default HERE: getIPE returns it without firing the continuation on miss.
{-# NOINLINE provInfo #-}
provInfo :: Probe -> IO (Maybe InfoProv)
provInfo p = getIPE p Nothing (\\ent -> Just <$> peekInfoProv (ipeProv ent))

sentinel :: [Word]
sentinel = replicate 72 0x5A

isJ :: Maybe a -> Bool
isJ (Just _) = True
isJ Nothing = False

main :: IO ()
main = case mkProbe 41# of
  p@(Probe _) -> do
    (f1, img1, d1) <- rawEntry p
    (f2, img2, d2) <- rawEntry p
    w <- provInfo p
    if (f1 /= 0 && f1 /= 1) || (f2 /= 0 && f2 /= 1)
      then error "wherefrom:flag-domain"
      else if f1 /= f2
        then error "wherefrom:flag-unstable"
        else if d1 /= d2
          then error "wherefrom:decoded-unstable"
          else if d1 /= w
            then error "wherefrom:raw-wrapper-decoded-disagree"
            else if (f1 == 1) /= isJ d1 || (f1 == 1) /= isJ d2 || (f1 == 1) /= isJ w
              then error "wherefrom:presence-flag-disagree"
              else if f1 == 0 && (img1 /= sentinel || img2 /= sentinel)
                then error "wherefrom:miss-clobbered"
                else if f1 == 1 && (img1 == sentinel || img2 == sentinel)
                  then error "wherefrom:hit-empty"
                  else putStrLn "wherefrom:ok"
"""
WHEREFROM_OUT = b"wherefrom:ok\n"
assert len(WHEREFROM_OUT) == 13


class PackagedHaskellWherefrom(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_WHEREFROM_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_WHEREFROM_INSTALL_HOME "
                "to an install refreshed with the current wherefrom RTS/compiler"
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
        work = demo.fresh_work(self, "wherefrom-src-")
        tmp = demo.fresh_work(self, "wherefrom-tmp-")
        owned_home = demo.fresh_work(self, "wherefrom-home-")
        demo.install_fixture(self, WHEREFROM_FIXTURE, work / "Main.hs", WHEREFROM_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Wherefrom.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"Wherefrom.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "wherefrom-run-")
        shutil.copy2(jar, elsewhere / "Wherefrom.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Wherefrom.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, WHEREFROM_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_WHEREFROM_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_WHEREFROM_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_WHEREFROM_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_WHEREFROM_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "wherefrom-native-src-")
        tmp = demo.fresh_work(self, "wherefrom-native-tmp-")
        owned_home = demo.fresh_work(self, "wherefrom-native-home-")
        demo.install_fixture(self, WHEREFROM_FIXTURE, work / "Main.hs", WHEREFROM_SRC)
        binary = work / "wherefrom-native"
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
            print(f"[wherefrom] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, WHEREFROM_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
