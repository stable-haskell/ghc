#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fresh compiled Haskell THUNK/PAP observation predicates, native and installed packaged JVM.

Prep-only, UNVERIFIED until the integrator's leased qualification window
runs it: this file was written without any build or test run (source-only
authoring at HEAD bc2f6a27). All JVM legs are OWED until the integrator's
THUNK/PAP wiring batch lands (Thunk.caf+cafThunk, Info.thunkBlock+proof,
Code.markTrusted+Linker.instance, imageForThunk/Pap, lazy attach/publish,
gate widening, Codegen CAF/proof sites); native -O0/-O1 legs validate the
fixture itself (always with -finfo-table-map for native HIT). JVM -O1 runs
all four modes; JVM -O0 needs a separate explicit opt-in after JVM -O1
qualification; missing selectors skip loudly and never establish
acceptance. Reuses the maintained demo/sandbox helpers.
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
    "source_to_jar_demo_for_thunkobs", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

THUNKOBS_FIXTURE = demo.FIXTURES / "thunk-observation" / "Main.hs"
THUNKOBS_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))
import GHC.Prim (whereFrom#)
import System.Environment (getArgs)

-- Opaque runtime producers. NOINLINE keeps the simplifier from seeing the
-- literals: without opacity, -O1 could case-of-known-constructor and
-- constant-fold the observed thunks into Cons. The observed thunks are
-- local lets over case binders and local lets, so they can neither fold
-- nor float to top level (their free variables never leave scope).
{-# NOINLINE opaqueI #-}
opaqueI :: Int
opaqueI = -1234567890123456789

{-# NOINLINE opaqueW #-}
opaqueW :: Word
opaqueW = maxBound

{-# NOINLINE opaqueB #-}
opaqueB :: Int
opaqueB = 42

-- Application-thunk producers. NOINLINE keeps every application a genuine
-- heap suspension with exactly the argument payload: the bodies are never
-- entered (observation strictly precedes any forcing -- nothing in this
-- program ever forces an observed thunk), so only the argument shape
-- matters. t1/t2 below map to (1,1)/(0,2) THUNKs on both backends.
{-# NOINLINE mkT1 #-}
mkT1 :: Int# -> Int -> Int
mkT1 i b = case b of I# x -> I# (i +# x)

{-# NOINLINE mkT2 #-}
mkT2 :: Int# -> Word# -> Int
mkT2 i w = I# (i +# word2Int# w)

-- Non-trivial local box. `let box = mkBox opaqueB` can neither inline
-- (NOINLINE) nor vanish (an application), so t1 captures exactly one
-- lifted free variable. Binding box directly to the top-level id would
-- let the simplifier substitute the static id and shrink t1 to (0,1).
{-# NOINLINE mkBox #-}
mkBox :: Int -> Int
mkBox x = x

-- A genuine top-level CAF: nullary, NOINLINE producer application, and
-- the CAF id itself NOINLINE so use sites cannot inline the application
-- and observe a dynamic thunk instead. Never forced before observation:
-- the refusal mode references it only from unpackClosure#, which never
-- evaluates its argument.
{-# NOINLINE mkCaf #-}
mkCaf :: Int# -> Int
mkCaf n = I# (n +# 1#)

{-# NOINLINE caf #-}
caf :: Int
caf = mkCaf 41#

-- Distinct PAP-body operators (NOINLINE, distinct code). The PAP legs
-- observe fun-values (lambdas), which allocate directly as Pap objects;
-- forced under-application suspensions would IND on JVM, and IND
-- observation is not claimed, so the fixture never forces for PAPs.
{-# NOINLINE addC #-}
addC :: Int -> Int -> Int
addC (I# a) (I# b) = I# (a +# b)

{-# NOINLINE mulC #-}
mulC :: Int -> Int -> Int
mulC (I# a) (I# b) = I# (a *# b)

-- One 8-byte word as an unsigned decimal. The 9.14 index primop returns
-- a narrow word, converted explicitly.
w64 :: ByteArray# -> Int# -> Word
w64 ba i = W# (word64ToWord# (indexWord64Array# ba i))

-- Raw whereFrom# over a caller-owned 72-byte pinned buffer (InfoProvEnt
-- layout: info @0, table_name @8, closure_desc u32 @16, label @32;
-- rts/include/rts/IPE.h, IpeOps.java OFF_*). Frozen-alias recipe
-- (UnpackClosureNativeMain.whereFromDesc): flag, desc, info echo
-- (word 0), table_name pointer (word 1), label pointer (word 4).
-- Pointer words are compared for equality within a run only
-- (shared-image pins), never across runs and never dereferenced:
-- literal entry bytes stay pinned by WhereFromThunkPapCheck (README).
whereFromEntry :: a -> IO (Int, Word, Word, Word, Word)
whereFromEntry x = IO $ \\s0 ->
  case newPinnedByteArray# 72# s0 of
    (# s1, mba #) ->
      case unsafeFreezeByteArray# mba s1 of
        (# s2, ba #) ->
          case whereFrom# x (byteArrayContents# ba) s2 of
            (# s3, ok #) ->
              (# s3, (I# ok, desc ba, w64 ba 0#, w64 ba 1#, w64 ba 4#) #)
  where
    byteAt :: ByteArray# -> Int# -> Word#
    byteAt ba i = word8ToWord# (indexWord8Array# ba i)
    desc :: ByteArray# -> Word
    desc ba =
      let b0 = byteAt ba 16#
          b1 = uncheckedShiftL# (byteAt ba 17#) 8#
          b2 = uncheckedShiftL# (byteAt ba 18#) 16#
          b3 = uncheckedShiftL# (byteAt ba 19#) 24#
      in W# (b0 `or#` (b1 `or#` (b2 `or#` b3)))

-- Shared legs (native -O0/-O1 with -finfo-table-map; JVM -O1/-O0):
-- whereFrom HIT on both thunks, the THUNK native-type shape rule
-- (19 for (1,1), 20 for (0,2)), and the pointer counts (1, 0). The
-- specialized descs pin the full (ptrs, nonptrs) shape on both backends
-- without touching backend-defined header words, sizes, or offsets.
-- Both thunks are observed before any forcing (nothing here ever forces
-- them), so both backends observe dynamic UNEVALUATED suspensions.
shared :: IO ()
shared = case opaqueI of
  I# i -> case opaqueW of
    W# w -> let box = mkBox opaqueB
                t1 = mkT1 i box
                t2 = mkT2 i w
            in do
              (f1, d1, _, _, _) <- whereFromEntry t1
              (f2, d2, _, _, _) <- whereFromEntry t2
              case unpackClosure# t1 of
                (# _, _, ptrs1 #) -> case unpackClosure# t2 of
                  (# _, _, ptrs2 #) ->
                    if f1 /= 1
                      then error "thunkobs:wherefrom-t1-miss"
                      else if f2 /= 1
                        then error "thunkobs:wherefrom-t2-miss"
                        else if d1 /= 19
                          then error "thunkobs:desc-t1"
                          else if d2 /= 20
                            then error "thunkobs:desc-t2"
                            else if I# (sizeofArray# ptrs1) /= 1
                              then error "thunkobs:ptrs-t1"
                              else if I# (sizeofArray# ptrs2) /= 0
                                then error "thunkobs:ptrs-t2"
                                else putStrLn "thunkobs:ok"

-- JVM-only admits (never run natively; all target-defined): THUNK
-- data-image layout -- two-word header, stable per-image ordinals,
-- reserved zero, zero ptr slots, exact full-word payload at the numeric
-- base, repeat stability, distinct ordinals across code sites -- and PAP
-- whereFrom -- flag, desc 25, ONE shared image echo plus shared
-- table_name/label pointers across two differently-sourced fun-values.
-- Expected payload words are pure functions of the opaque bodies above
-- (same derivation as the unpack-closure fixture). t2's two word lanes
-- are asserted as a set: capture order follows an implementation-keyed
-- sort the source cannot pin, so no lane order is asserted.
jvmAdmit :: IO ()
jvmAdmit = case opaqueI of
  I# i -> case opaqueW of
    W# w -> let box = mkBox opaqueB
                t1 = mkT1 i box
                t2 = mkT2 i w
                x = mkBox opaqueB
                pap1 = \\a b -> addC a (addC b x)
                pap2 = \\a b -> mulC a (mulC b x)
            in case unpackClosure# t1 of
              (# _, d1a, p1a #) -> case unpackClosure# t1 of
                (# _, d1b, _ #) -> case unpackClosure# t2 of
                  (# _, d2, p2 #) -> do
                    (g1, n1, e1, tn1, lb1) <- whereFromEntry pap1
                    (g2, n2, e2, tn2, lb2) <- whereFromEntry pap2
                    let o1a = w64 d1a 0#
                        o1b = w64 d1b 0#
                        o2 = w64 d2 0#
                        u2 = w64 d2 2#
                        v2 = w64 d2 3#
                    if I# (sizeofByteArray# d1a) /= 32
                      then error "thunkobs:jvm-size-t1"
                      else if I# (sizeofByteArray# d2) /= 32
                        then error "thunkobs:jvm-size-t2"
                        else if I# (sizeofArray# p1a) /= 1
                          then error "thunkobs:jvm-ptrs-t1"
                          else if I# (sizeofArray# p2) /= 0
                            then error "thunkobs:jvm-ptrs-t2"
                            else if o1a == 0 || o2 == 0
                              then error "thunkobs:jvm-ordinal-zero"
                              else if o1a /= o1b
                                then error "thunkobs:jvm-ordinal-unstable"
                                else if o1a == o2
                                  then error "thunkobs:jvm-ordinal-shared"
                                  else if w64 d1a 1# /= 0 || w64 d2 1# /= 0
                                    then error "thunkobs:jvm-reserved"
                                    else if w64 d1a 2# /= 0
                                      then error "thunkobs:jvm-ptr-slot"
                                      else if w64 d1a 3# /= 17212176183586094827
                                        then error "thunkobs:jvm-word-t1"
                                        else if (u2 /= 17212176183586094827 || v2 /= 18446744073709551615)
                                              && (u2 /= 18446744073709551615 || v2 /= 17212176183586094827)
                                          then error "thunkobs:jvm-words-t2"
                                          else if g1 /= 1 || g2 /= 1
                                            then error "thunkobs:jvm-pap-miss"
                                            else if n1 /= 25 || n2 /= 25
                                              then error "thunkobs:jvm-pap-desc"
                                              else if e1 == 0 || e1 /= e2
                                                then error "thunkobs:jvm-pap-image"
                                                else if tn1 == 0 || tn1 /= tn2
                                                  then error "thunkobs:jvm-pap-table"
                                                  else if lb1 == 0 || lb1 /= lb2
                                                    then error "thunkobs:jvm-pap-label"
                                                    else putStrLn "thunkobs:jvm-admit-ok"

-- JVM-only refusal: unpacking the (never forced) CAF dies with the named
-- CAF diagnostic. Never run natively (native unpacks CAFs fine). The
-- fallback marker exists only to fail the run-admit check loudly if the
-- refusal ever stops firing.
jvmRefuseCaf :: IO ()
jvmRefuseCaf = case unpackClosure# caf of
  (# _, _, _ #) -> putStrLn "thunkobs:caf-admitted"

-- JVM-only refusal: unpacking a PAP (fun-value) dies with the named
-- fun-descriptor diagnostic. Never run natively (native unpacks PAPs
-- fine, including the fun pointer the JVM cannot honestly map).
jvmRefusePap :: IO ()
jvmRefusePap =
  let x = mkBox opaqueB
      pap = \\a b -> addC a (addC b x)
  in case unpackClosure# pap of
    (# _, _, _ #) -> putStrLn "thunkobs:pap-unpack-admitted"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("jvm-admit" : _) -> jvmAdmit
    ("jvm-refuse-caf" : _) -> jvmRefuseCaf
    ("jvm-refuse-pap" : _) -> jvmRefusePap
    _ -> shared
"""
THUNKOBS_OUT = b"thunkobs:ok\n"
assert len(THUNKOBS_OUT) == 12
THUNKOBS_JVM_ADMIT_OUT = b"thunkobs:jvm-admit-ok\n"
assert len(THUNKOBS_JVM_ADMIT_OUT) == 22
# Named refusal needles, verbatim from WhereFromThunkPapCheck /
# UnpackThunkPapCheck (CAF_NEEDLE) and UnpackThunkPapCheck's PAP legs.
THUNKOBS_CAF_NEEDLE = b"CAF/static thunk: THUNK_STATIC semantics outstanding"
THUNKOBS_PAP_NEEDLES = (b"PAP", b"descriptor, not a closure")
THUNKOBS_FAULT_FRAMING = (b"REFUSED", b"unpackClosure#")


class PackagedHaskellThunkObservation(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_THUNKOBS_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_THUNKOBS_INSTALL_HOME "
                "to an install refreshed with the current thunk/PAP RTS/compiler"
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
        work = demo.fresh_work(self, "thunkobs-src-")
        tmp = demo.fresh_work(self, "thunkobs-tmp-")
        owned_home = demo.fresh_work(self, "thunkobs-home-")
        demo.install_fixture(self, THUNKOBS_FIXTURE, work / "Main.hs", THUNKOBS_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "ThunkObs.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"ThunkObs.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "thunkobs-run-")
        shutil.copy2(jar, elsewhere / "ThunkObs.jar")
        run_env = demo.clean_env(tmpdir=tmp, homedir=owned_home)

        shared = demo.run_child(
            self, logdir, "run-shared", [java, "-jar", "ThunkObs.jar"], elsewhere,
            demo.RUN_TIMEOUT, run_env,
        )
        self.assertEqual(shared.returncode, 0, f"shared rc={shared.returncode}\nlog: {logdir}")
        self.assertEqual(shared.stdout, THUNKOBS_OUT, f"shared stdout={shared.stdout!r}\nlog: {logdir}")
        self.assertEqual(shared.stderr, b"", f"shared stderr={shared.stderr!r}\nlog: {logdir}")

        admit = demo.run_child(
            self, logdir, "run-jvm-admit", [java, "-jar", "ThunkObs.jar", "jvm-admit"],
            elsewhere, demo.RUN_TIMEOUT, run_env,
        )
        self.assertEqual(admit.returncode, 0, f"admit rc={admit.returncode}\nlog: {logdir}")
        self.assertEqual(
            admit.stdout, THUNKOBS_JVM_ADMIT_OUT, f"admit stdout={admit.stdout!r}\nlog: {logdir}"
        )
        self.assertEqual(admit.stderr, b"", f"admit stderr={admit.stderr!r}\nlog: {logdir}")

        # Refusal legs: nonzero exit plus the named needles on stderr.
        # Stdout is explicitly unchecked (the fault path prints nothing;
        # the fallback admit marker would surface via the rc check).
        caf = demo.run_child(
            self, logdir, "run-refuse-caf",
            [java, "-jar", "ThunkObs.jar", "jvm-refuse-caf"],
            elsewhere, demo.RUN_TIMEOUT, run_env,
        )
        self.assertNotEqual(caf.returncode, 0, f"CAF unpack admitted\nlog: {logdir}")
        for needle in (*THUNKOBS_FAULT_FRAMING, THUNKOBS_CAF_NEEDLE):
            self.assertIn(needle, caf.stderr, f"missing {needle!r}\nlog: {logdir}")

        pap = demo.run_child(
            self, logdir, "run-refuse-pap",
            [java, "-jar", "ThunkObs.jar", "jvm-refuse-pap"],
            elsewhere, demo.RUN_TIMEOUT, run_env,
        )
        self.assertNotEqual(pap.returncode, 0, f"PAP unpack admitted\nlog: {logdir}")
        for needle in (*THUNKOBS_FAULT_FRAMING, *THUNKOBS_PAP_NEEDLES):
            self.assertIn(needle, pap.stderr, f"missing {needle!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_THUNKOBS_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_THUNKOBS_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_THUNKOBS_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_THUNKOBS_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "thunkobs-native-src-")
        tmp = demo.fresh_work(self, "thunkobs-native-tmp-")
        owned_home = demo.fresh_work(self, "thunkobs-native-home-")
        demo.install_fixture(self, THUNKOBS_FIXTURE, work / "Main.hs", THUNKOBS_SRC)
        binary = work / "thunkobs-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [str(ghc), opt, "-finfo-table-map", "Main.hs", "-o", str(binary)], work,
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
            print(f"[thunkobs] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

        # No arguments: native always executes the shared mode. The
        # JVM-only modes are never run natively (native would admit what
        # the JVM target-defines or refuses).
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
        self.assertEqual(rec.stdout, THUNKOBS_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
