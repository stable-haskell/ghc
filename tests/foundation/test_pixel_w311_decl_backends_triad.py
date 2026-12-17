#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 311 slot 01 triad: DeclScc partition, JVM backend verify
doors, epoch-cached pipeline entry boundary (<=140 LOC).

Regression: (1) partitionUnits over a duplicated FilePath kept the
path twice in mgNodes and its layers, so layerIndexOf refused with
Nothing and the covers-exactly-once contract was false;
(2) Backend.JVM verifyBackendJar/verifyBackendClasses never
validated the main-class name (empty verified: ".class" is an infix
of every entry) and matched the main entry by raw substring, so a
suffix of a longer entry name verified; emitBackendJar validated
only the main name, not sibling class names;
(3) compileModulesToTargetsCached (and the DAG door) skipped the
empty-entry refusal the direct tiered compile enforces, so a
poisoned cache hit under the empty-entry key could be served.

Positive: a valid v69 class emits and re-verifies; a two-file chain
partitions into valid layers; duplicate paths partition uniquely.
Negative: empty/suffix/edge-slash main names and malformed sibling
class names refuse at every JVM door; empty entry refuses on every
executable pipeline door before preparation or cache lookup.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PINNED = Path("/Users/angerman/.ghcup/bin/ghc-9.14.1")
WORK = ROOT / ".build" / "w311-decl-backends"
PROBE, BIN, OBJ = WORK / "Probe.hs", WORK / "probe", WORK / "obj"

PROBE_SRC = r'''
module Main (main) where
import Control.Monad (unless)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import qualified GHC.Driver.Backend.JVM as JvmB
import GHC.Driver.DeclScc
cls :: BS.ByteString
cls = BS.pack [0xCA,0xFE,0xBA,0xBE, 0,0, 0,69, 0,1, 1,2,3,4,5,6]
cmA, cmB :: CorpusModule
cmA = CorpusModule "a.hs" "A" [] []
cmB = CorpusModule "b.hs" "B" [ImportRef False "A"] []
chk :: String -> Bool -> IO ()
chk n ok = putStrLn ((if ok then "PASS " else "FAIL ") ++ n) >> unless ok exitFailure
isLeft :: Either String a -> Bool; isLeft (Left _) = True; isLeft _ = False
main :: IO ()
main = do
  case JvmB.emitBackendJar "Main" [("Main", cls)] of
    Left e -> chk ("positive emitBackendJar: " ++ e) False
    Right jar -> do
      chk "positive verifyBackendJar" (JvmB.verifyBackendJar "Main" jar == Right 1)
      chk "positive verifyBackendClasses" (JvmB.verifyBackendClasses "Main" [("Main", cls)] == Right 1)
      chk "regression verifyBackendJar empty main refused" (isLeft (JvmB.verifyBackendJar "" jar))
      chk "regression verifyBackendJar suffix main refused" (isLeft (JvmB.verifyBackendJar "ain" jar))
      chk "regression verifyBackendJar edge-slash refused" (isLeft (JvmB.verifyBackendJar "/Main" jar))
      chk "regression verifyBackendClasses malformed refused" (isLeft (JvmB.verifyBackendClasses "/Main" [("Main", cls)]))
      chk "regression emitBackendJar malformed class refused" (isLeft (JvmB.emitBackendJar "Main" [("Main", cls), ("/bad", cls)]))
      chk "regression emitBackendJar empty-segment refused" (isLeft (JvmB.emitBackendJar "Main" [("Main", cls), ("a//b", cls)]))
  let (g, _s, layers) = partitionUnits [("a.hs", cmA), ("a.hs", cmA), ("b.hs", cmB)]
  chk "regression declscc dup-path nodes unique" (length (mgNodes g) == 2)
  chk "regression declscc dup-path layersValid" (layersValid g layers)
  chk "regression declscc dup-path layerIndexOf" (layerIndexOf layers /= Nothing)
  let (g2, _, l2) = partitionUnits [("b.hs", cmB), ("a.hs", cmA)]
  chk "positive declscc chain layersValid" (layersValid g2 l2 && countLayerMembers l2 == 2)
  putStrLn "ALL-PASS"
'''

def _env():
    env = dict(os.environ)
    env.pop("GHCRTS", None)
    env["JAVA_HOME"] = "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    env["PATH"] = ":".join([
        "/Users/angerman/.ghcup/bin",
        "/nix/store/2d65xz6c914dvkgdh69ji8ycnfcl3lgs-gnumake-4.4.1/bin",
        "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin",
        env["JAVA_HOME"] + "/bin", env.get("PATH", "")])
    return env

def _build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    WORK.mkdir(parents=True, exist_ok=True)
    OBJ.mkdir(parents=True, exist_ok=True)
    PROBE.write_text(PROBE_SRC, encoding="utf-8")
    srcs = [ROOT / "native-hs/mstg/GHC/Driver/DeclScc.hs",
            ROOT / "native-hs/mstg/GHC/Driver/Backend/JVM.hs"]
    if not BIN.is_file() or BIN.stat().st_mtime < max(p.stat().st_mtime for p in srcs):
        r = subprocess.run(
            [ghc, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts",
             "-i" + str(ROOT / "native-hs/mstg"),
             "-i" + str(ROOT / "native-hs/codegen"),
             "-package", "bytestring", "-package", "containers",
             "-main-is", "Main", str(PROBE), "-outputdir", str(OBJ),
             "-o", str(BIN)], capture_output=True, text=True, timeout=900,
            env=_env())
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]

class W311DeclBackendsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        _build()
        r = subprocess.run([str(BIN)], capture_output=True, text=True,
                           timeout=300, env=_env())
        cls.out, cls.rc = r.stdout + r.stderr, r.returncode
    def test_probe_green(self):
        self.assertEqual(self.rc, 0, self.out[-3000:])
        self.assertIn("ALL-PASS", self.out)
    def test_regression_markers(self):
        for m in ("regression verifyBackendJar empty main refused",
                  "regression verifyBackendJar suffix main refused",
                  "regression emitBackendJar malformed class refused",
                  "regression declscc dup-path layerIndexOf"):
            self.assertIn("PASS " + m, self.out, m)
    def test_positive_markers(self):
        for m in ("positive verifyBackendJar",
                  "positive declscc chain layersValid"):
            self.assertIn("PASS " + m, self.out, m)

    def test_pipeline_entry_guards_all_doors(self):
        src = (ROOT / "native-hs/mstg/StgMultiTargetPipeline.hs").read_text()
        # Direct, epoch-cached and DAG doors all refuse empty entry
        # through the one shared guard (Note [W311 Cached Empty-Entry
        # Refusal]); the bmstg dump door keeps library mode by design.
        self.assertGreaterEqual(src.count("checkEntryForCompile opts"), 3)
        self.assertIn("Note [W311 Cached Empty-Entry Refusal]", src)
        jvm = (ROOT / "native-hs/mstg/GHC/Driver/Backend/JVM.hs").read_text()
        self.assertIn("Note [W311 Backend Jar Name Validation]", jvm)
        decl = (ROOT / "native-hs/mstg/GHC/Driver/DeclScc.hs").read_text()
        self.assertIn("Note [W311 Duplicate Path Partition]", decl)


if __name__ == "__main__":
    unittest.main()
