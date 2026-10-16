#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fresh compiled Haskell compact-graph predicates, native and installed packaged JVM.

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
    "source_to_jar_demo_for_compact_graph", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

COMPACT_GRAPH_FIXTURE = demo.FIXTURES / "compact-graph" / "Main.hs"
COMPACT_GRAPH_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))

-- Compact-graph predicates through the real primops (the NOINLINE
-- discipline of the compact-region/unpack-closure fixtures):
-- NOINLINE helpers plus literal sizes keep every primop a runtime
-- call at -O0 and -O1. Graphs are as-pattern-bound post-case so no
-- thunk reaches a copy or membership test. This slice drives the six
-- genuinely implemented graph/block primops: compactAdd#,
-- compactAddWithSharing#, compactContains#, compactContainsAny#,
-- compactGetFirstBlock#, and compactGetNextBlock#.
-- compactNew#/compactResize# appear only as region scaffolding.
-- compactFixupPointers# always refuses (no positive predicate
-- exists) and stays out of this slice, as do import allocation
-- (compactAllocateBlock#), thunks, cycles, static elision, and
-- over-capacity negatives.
data Leaf = Leaf Int#
data Pair = Pair Leaf Leaf

{-# NOINLINE mkLeaf #-}
mkLeaf :: Int# -> Leaf
mkLeaf n = Leaf n

{-# NOINLINE mkPair #-}
mkPair :: Leaf -> Leaf -> Pair
mkPair a b = Pair a b

-- Membership of a never-added leaf in a fresh region: 0.
{-# NOINLINE freshContains #-}
freshContains :: IO Int
freshContains = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 11# of
      l@(Leaf _) ->
        case compactContains# c l s1 of
          (# s2, b #) -> (# s2, I# b #)

-- Any-region membership of a never-added leaf: 0.
{-# NOINLINE freshContainsAny #-}
freshContainsAny :: IO Int
freshContainsAny = IO $ \\s0 ->
  case mkLeaf 11# of
    l@(Leaf _) ->
      case compactContainsAny# l s0 of
        (# s1, b #) -> (# s1, I# b #)

-- Add a leaf: (copy equals, copy member, copy any-member, original outside).
{-# NOINLINE addLeafBits #-}
addLeafBits :: IO (Int, Int, Int, Int)
addLeafBits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 11# of
      l@(Leaf _) ->
        case compactAdd# c l s1 of
          (# s2, cp #) -> case cp of
            cp@(Leaf n) ->
              case compactContains# c cp s2 of
                (# s3, b1 #) -> case compactContainsAny# cp s3 of
                  (# s4, b2 #) -> case compactContains# c l s4 of
                    (# s5, b3 #) ->
                      (# s5, (I# (n ==# 11#), I# b1, I# b2, I# b3) #)

-- Add a pair: (left equals, right equals, copy member, left-child
-- member, right-child member).
{-# NOINLINE addPairBits #-}
addPairBits :: IO (Int, Int, Int, Int, Int)
addPairBits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 11# of
      a@(Leaf _) ->
        case mkLeaf 22# of
          b@(Leaf _) ->
            case mkPair a b of
              p@(Pair _ _) ->
                case compactAdd# c p s1 of
                  (# s2, cp #) -> case cp of
                    cp@(Pair x y) ->
                      case x of
                        x@(Leaf m) -> case y of
                          y@(Leaf n) ->
                            case compactContains# c cp s2 of
                              (# s3, bit #) -> case compactContains# c x s3 of
                                (# s4, bitL #) -> case compactContains# c y s4 of
                                  (# s5, bitR #) ->
                                    (# s5, (I# (m ==# 11#), I# (n ==# 22#), I# bit, I# bitL, I# bitR) #)

-- Add a shared dag with sharing: (left, right, member, any-member,
-- identity).
{-# NOINLINE sharingBits #-}
sharingBits :: IO (Int, Int, Int, Int, Int)
sharingBits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 7# of
      sh@(Leaf _) ->
        case mkPair sh sh of
          d@(Pair _ _) ->
            case compactAddWithSharing# c d s1 of
              (# s2, cp #) -> case cp of
                cp@(Pair x y) ->
                  case x of
                    x@(Leaf m) -> case y of
                      y@(Leaf n) ->
                        case compactContains# c cp s2 of
                          (# s3, b1 #) -> case compactContainsAny# cp s3 of
                            (# s4, b2 #) -> case makeStableName# x s4 of
                              (# s5, snx #) -> case makeStableName# y s5 of
                                (# s6, sny #) ->
                                  (# s6, (I# (m ==# 7#), I# (n ==# 7#), I# b1, I# b2, I# (eqStableName# snx sny)) #)

-- A copy owned by A reads outside a fresh B: 0.
{-# NOINLINE crossBits #-}
crossBits :: IO Int
crossBits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, a #) -> case compactNew# 0## s1 of
    (# s2, b #) ->
      case mkLeaf 11# of
        l@(Leaf _) ->
          case compactAdd# a l s2 of
            (# s3, cp #) -> case compactContains# b cp s3 of
              (# s4, bit #) -> (# s4, I# bit #)

-- First-block walk on a fresh region: (utilized, repeated-handle stable).
{-# NOINLINE walkFirstBits #-}
walkFirstBits :: IO (Int, Int)
walkFirstBits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactGetFirstBlock# c s1 of
    (# s2, h1, w1 #) -> case compactGetFirstBlock# c s2 of
      (# s3, h2, _ #) -> (# s3, (I# (word2Int# w1), I# (eqAddr# h1 h2)) #)

-- Next-block walk on a resized region: (second utilized, second
-- non-null, past-last size, past-last null).
{-# NOINLINE walkNextBits #-}
walkNextBits :: IO (Int, Int, Int, Int)
walkNextBits = IO $ \\s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactResize# c 0## s1 of
    s2 -> case compactGetFirstBlock# c s2 of
      (# s3, h1, _ #) -> case compactGetNextBlock# c h1 s3 of
        (# s4, h2, w2 #) -> case compactGetNextBlock# c h2 s4 of
          (# s5, h3, w3 #) ->
            (# s5, ( I# (word2Int# w2)
                   , I# (eqAddr# h2 nullAddr# ==# 0#)
                   , I# (word2Int# w3)
                   , I# (eqAddr# h3 nullAddr#)) #)

main :: IO ()
main = do
  bFresh <- freshContains
  bFreshAny <- freshContainsAny
  (bLeafEq, bLeafIn, bLeafAny, bLeafOut) <- addLeafBits
  (bPairL, bPairR, bPairIn, bPairLIn, bPairRIn) <- addPairBits
  (bShL, bShR, bShIn, bShAny, bShId) <- sharingBits
  bCross <- crossBits
  (bFirstSize, bFirstStable) <- walkFirstBits
  (bSecondSize, bSecondNN, bLastSize, bLastNull) <- walkNextBits
  -- Pinned graph values: copies equal their originals, membership
  -- bits read 1 inside and 0 outside (roots and both pair children),
  -- shared children keep their identity, and walks report 104/24/0
  -- with a null terminator.
  -- Each failed predicate has a distinct error label and must fail
  -- the run.
  if bFresh /= 0
    then error "g:contains-fresh"
    else if bFreshAny /= 0
      then error "g:contains-any-fresh"
      else if bLeafEq /= 1
        then error "g:add-leaf-equal"
        else if bLeafIn /= 1
          then error "g:add-leaf-contains"
          else if bLeafAny /= 1
            then error "g:add-leaf-contains-any"
            else if bLeafOut /= 0
              then error "g:add-leaf-original-outside"
              else if bPairL /= 1
                then error "g:add-pair-left"
                else if bPairR /= 1
                  then error "g:add-pair-right"
                  else if bPairIn /= 1
                    then error "g:add-pair-contains"
                    else if bPairLIn /= 1
                      then error "g:add-pair-left-contains"
                      else if bPairRIn /= 1
                        then error "g:add-pair-right-contains"
                        else if bShL /= 1
                          then error "g:sharing-left"
                          else if bShR /= 1
                            then error "g:sharing-right"
                            else if bShIn /= 1
                              then error "g:sharing-contains"
                              else if bShAny /= 1
                                then error "g:sharing-contains-any"
                                else if bShId /= 1
                                  then error "g:sharing-identity"
                                  else if bCross /= 0
                                    then error "g:cross-region-outside"
                                    else if bFirstSize /= 104
                                      then error "g:walk-first-size"
                                      else if bFirstStable /= 1
                                        then error "g:walk-first-stable"
                                        else if bSecondSize /= 24
                                          then error "g:walk-second-size"
                                          else if bSecondNN /= 1
                                            then error "g:walk-second-nonnull"
                                            else if bLastSize /= 0
                                              then error "g:walk-past-last-size"
                                              else if bLastNull /= 1
                                                then error "g:walk-past-last-null"
                                                else putStrLn "compact-graph:ok"
"""
COMPACT_GRAPH_OUT = b"compact-graph:ok\n"
assert len(COMPACT_GRAPH_OUT) == 17


class PackagedHaskellCompactGraph(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_COMPACT_GRAPH_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_GRAPH_INSTALL_HOME "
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
        work = demo.fresh_work(self, "compact-graph-src-")
        tmp = demo.fresh_work(self, "compact-graph-tmp-")
        owned_home = demo.fresh_work(self, "compact-graph-home-")
        demo.install_fixture(self, COMPACT_GRAPH_FIXTURE, work / "Main.hs", COMPACT_GRAPH_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "CompactGraph.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"CompactGraph.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "compact-graph-run-")
        shutil.copy2(jar, elsewhere / "CompactGraph.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "CompactGraph.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, COMPACT_GRAPH_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_COMPACT_GRAPH_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_GRAPH_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_COMPACT_GRAPH_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_COMPACT_GRAPH_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "compact-graph-native-src-")
        tmp = demo.fresh_work(self, "compact-graph-native-tmp-")
        owned_home = demo.fresh_work(self, "compact-graph-native-home-")
        demo.install_fixture(self, COMPACT_GRAPH_FIXTURE, work / "Main.hs", COMPACT_GRAPH_SRC)
        binary = work / "compact-graph-native"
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
            print(f"[compact-graph] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, COMPACT_GRAPH_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
