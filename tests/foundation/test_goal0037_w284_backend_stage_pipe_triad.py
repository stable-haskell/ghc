#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w284-s7a backend-stage pipe triad (INV-QUAL-007).

Regression: UnifiedMstgPhasePipe stored --to-target raw (validated, if
at all, by an unrelated module) and targetProfileFor silently defaults
unknown spellings to jvm25Profile, so a stage could misroute a backend.
Positive (+): jvm/clr/llvm/wasmgc spellings (canonical, backend name,
-f flag, llvm-bc alias) resolve to leg+profile+artifact; intermediate
stages (no --to-target) plan Nothing; matching modules agree.
Negative (-): empty/all/unknown/-fasm/ncg spellings, cross-leg and
unknown-target modules fail closed.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w284-s7a/harness"
OBJ = ROOT / ".build/w284-s7a/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import GHC.Driver.Backend (UnifiedBackend(..))
import MstgAst (MstgModule(..), TargetProfile(..), targetProfileFor)
import UnifiedMstgPhasePipe (BackendStage(..), checkStageModuleBackend, parseStagePipeArgs, planStageBackend, resolveStageBackend, spoToTarget)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
chk :: String -> Bool -> IO (); chk name ok = if ok then putStrLn ("OK " ++ name) else failWith ("FAIL " ++ name)
mod1 :: String -> MstgModule; mod1 tgt = MstgModule "probe" "Main" tgt "3.0" [] [] [] [] [] []
legOf :: String -> Either String UnifiedBackend; legOf s = fmap bsBackend (resolveStageBackend s)
main :: IO (); main = do
  chk "jvm-spellings" (all (\s -> legOf s == Right BackendJVM) ["jvm25", "jvm", "-fjvm"])
  chk "clr-spellings" (all (\s -> legOf s == Right BackendCLR) ["clr10", "clr", "-fclr"])
  chk "llvm-spellings" (all (\s -> legOf s == Right BackendLLVM) ["llvm-phaseB", "llvm", "llvm-bc", "-fllvm"])
  chk "wasmgc-spellings" (all (\s -> legOf s == Right BackendWasmGC) ["wasmgc", "-fwasmgc"])
  let prof s = fmap (tpName . bsProfile) (resolveStageBackend s)
      art s = fmap bsArtifact (resolveStageBackend s)
  chk "profiles-exact" (prof "jvm" == Right "jvm25" && prof "clr" == Right "clr10" && prof "llvm-bc" == Right "llvm-phaseB" && prof "wasmgc" == Right "wasmgc")
  chk "artifacts" (art "jvm" == Right "jar" && art "clr" == Right "dll" && art "llvm" == Right "bc" && art "wasmgc" == Right "wasm")
  chk "profile-default-trap" (tpName (targetProfileFor "bogus") == "jvm25")
  case parseStagePipeArgs ["--from-mstg", "-", "--opt"] of
    Right (spo, _) -> chk "intermediate-stage" (spoToTarget spo == Nothing && planStageBackend spo == Right Nothing)
    Left e -> failWith ("intermediate-stage: " ++ e)
  case parseStagePipeArgs ["--from-mstg", "-", "--target=jvm"] of
    Right (spo, _) -> do
      chk "raw-spelling-kept" (spoToTarget spo == Just "jvm")
      case planStageBackend spo of
        Right (Just st) -> chk "planned-backend" (bsBackend st == BackendJVM && bsSpelling st == "jvm25")
        other -> failWith ("planned-backend: " ++ show other)
    Left e -> failWith ("planned: " ++ e)
  case resolveStageBackend "jvm" of
    Right st -> do
      chk "module-agrees" (checkStageModuleBackend st (mod1 "jvm25") == Right ())
      chk "module-cross-leg-refused" (isLeft (checkStageModuleBackend st (mod1 "clr10")))
      chk "module-unknown-target-refused" (isLeft (checkStageModuleBackend st (mod1 "bogus")))
    Left e -> failWith ("resolve jvm: " ++ e)
  mapM_ (\s -> chk ("refused:" ++ s) (isLeft (resolveStageBackend s))) ["", "all", "bogus", "JVM", "-fprof", "jvm25x"]
  mapM_ (\s -> chk ("ncg-refused:" ++ s) (isLeft (resolveStageBackend s))) ["ncg", "-fasm", "aarch64-apple-darwin"]
  where isLeft (Left _) = True; isLeft (Right _) = False
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("UnifiedMstgPhasePipe.hs", "UnifiedBackendPipeline.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-threaded", "-hide-all-packages", *pkgs,
             *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class BackendStagePipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_positive_leg_profile_artifact_resolution(self):
        for n in ("jvm-spellings", "clr-spellings", "llvm-spellings", "wasmgc-spellings",
                  "profiles-exact", "artifacts", "intermediate-stage", "planned-backend",
                  "module-agrees"):
            self.assertIn("OK " + n, self.out, n)
    def test_regression_raw_spelling_and_default_trap(self):
        self.assertIn("OK raw-spelling-kept", self.out)
        self.assertIn("OK profile-default-trap", self.out)  # trap exists, door refuses it
        pipe = (MSTG / "UnifiedMstgPhasePipe.hs").read_text(encoding="utf-8")
        for n in ("import UnifiedBackendPipeline", "resolveStageBackend", "planStageBackend",
                  "checkStageModuleBackend", "Note [W284 Backend Stage Binding]"):
            self.assertIn(n, pipe)
        bp = (MSTG / "UnifiedBackendPipeline.hs").read_text(encoding="utf-8")
        self.assertIn("UnifiedMstgPhasePipe", bp)
        self.assertNotIn("rawSystem", pipe + bp)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
    def test_negative_refusals_fail_closed(self):
        for n in ("module-cross-leg-refused", "module-unknown-target-refused",
                  "refused:", "ncg-refused:"):
            self.assertIn(n, self.out, n)
if __name__ == "__main__":
    unittest.main()
