#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w285 INV-QUAL-007 triad: BootValidation/CompilerPolicy/pipe bounds (+ valid, - fail-closed, regression byte/order)."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = r'''
module Main (main) where
import BootValidation (BootFailure (..), maxBootBatchCount, maxBootDocBytes,
                       validateBootTexts)
import CompilerFrontendPipePolicy (frontendPipeFdReadRule,
  frontendPipeFdReadRuleFor, matchesFrontendPipeFdPath, validFrontendPipeFd)
import CompilerPolicy (StageInputs (..), compilerPolicy,
  compilerPolicyWithDarwinFrontend, compilerPolicyWithDarwinFrontendFd,
  compilerPolicyWithDarwinRuntime, withinRoot, wrapStageArgv)
import Data.List (isInfixOf)
import Jstg.Json (JVal (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
schema :: JVal
schema = JObj [("const", JNull)]
stageOf :: Either BootFailure () -> String
stageOf (Left (BootSemantic _ s _)) = s
stageOf _ = "none"
pathOf :: Either BootFailure () -> String
pathOf (Left (BootSemantic p _ _)) = p
pathOf _ = "none"
denyOnly :: String
denyOnly = "(version 1)\n(deny default)\n(deny network*)\n"
good :: StageInputs
good = StageInputs ["/nix/store/compiler"] ["/private/tmp/compiler stage"]
  ["/usr/bin/env", "/usr/bin/sandbox-exec", "/nix/store/ghc/bin/ghc"]
  [("PATH", "/usr/bin:/bin"), ("LC_ALL", "C"),
   ("HOME", "/private/tmp/compiler stage/home"),
   ("TMPDIR", "/private/tmp/compiler stage/tmp")]
badExec :: StageInputs
badExec = good { writableRoots = ["/usr/bin"], readablePaths = ["/nix/store/compiler", "/private/tmp/compiler stage"], pinnedEnv = [("PATH", "/usr/bin:/bin"), ("LC_ALL", "C"), ("HOME", "/private/tmp/compiler stage/home"), ("TMPDIR", "/usr/bin/tmp")] }
isLeft :: Either String [String] -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
pos :: [(String, Bool)]
pos =
  [ ("empty batch passes", case validateBootTexts schema [] of Right () -> True; _ -> False)
  , ("small doc reaches pipeline, not bounds",
      stageOf (validateBootTexts schema [("a", "0")]) /= "bounds"
      && stageOf (validateBootTexts schema [("a", "0")]) /= "none")
  , ("fd renderer exact tail",
      compilerPolicyWithDarwinFrontendFd 63 good ==
        compilerPolicyWithDarwinRuntime good ++ "(allow process-fork)\n"
        ++ "(allow file-read-data (regex #\"^/dev/fd/63$\"))\n")
  , ("fd matcher accepts bounds",
      matchesFrontendPipeFdPath "/dev/fd/3" && matchesFrontendPipeFdPath "/dev/fd/4095"
      && validFrontendPipeFd 4095 && not (validFrontendPipeFd 4096))
  , ("root contains absolute paths", withinRoot "/etc/x" "/")
  ]
neg :: [(String, Bool)]
neg =
  [ ("empty path bounds", stageOf (validateBootTexts schema [("", "0")]) == "bounds")
  , ("control path bounds", stageOf (validateBootTexts schema [("a\nb", "0")]) == "bounds")
  , ("oversize text bounds", stageOf (validateBootTexts schema [("a", replicate (fromInteger (maxBootDocBytes + 1)) 'x')]) == "bounds")
  , ("oversize batch bounds", stageOf (validateBootTexts schema (map (\i -> ("p" ++ show i, "0")) [1 .. maxBootBatchCount + 1])) == "bounds")
  , ("pinned launcher under writable refuses",
      isLeft (wrapStageArgv badExec "/private/tmp/policy.sb" ["/nix/store/ghc/bin/ghc"])
      && compilerPolicy badExec == denyOnly
      && compilerPolicyWithDarwinFrontendFd 63 badExec == denyOnly
      && not ("/dev/fd/" `isInfixOf` compilerPolicyWithDarwinFrontendFd 63 badExec))
  , ("control argv refuses",
      isLeft (wrapStageArgv good "/private/tmp/policy.sb" ["/nix/store/ghc/bin/ghc", "a\nb"]))
  , ("fd matcher rejects non-canonical/out-of-range",
      not (any matchesFrontendPipeFdPath
        ["/dev/fd/2", "/dev/fd/4096", "/dev/fd/063", "/dev/fd/", "/dev/fd/63x",
         "/dev/fd/-63", "/dev/fd/+63", "/dev//fd/63", ""]))
  , ("fd rule generator bounds", frontendPipeFdReadRuleFor 4096 == Nothing
      && frontendPipeFdReadRuleFor 2 == Nothing
      && frontendPipeFdReadRuleFor (-1) == Nothing
      && frontendPipeFdReadRuleFor 63 ==
           Just ["(allow file-read-data (regex #\"^/dev/fd/63$\"))"])
  , ("fd renderer fails closed on bad fd",
      compilerPolicyWithDarwinFrontendFd 2 good == denyOnly)
  ]
reg :: [(String, Bool)]
reg =
  [ ("generic pipe rule byte-identical",
      frontendPipeFdReadRule == ["(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"])
  , ("frontend composition unchanged",
      compilerPolicyWithDarwinFrontend good ==
        compilerPolicyWithDarwinRuntime good ++ "(allow process-fork)\n"
        ++ unlines frontendPipeFdReadRule)
  , ("first refusal wins",
      pathOf (validateBootTexts schema [("a", "nul"), ("b", "null")]) == "a"
      && stageOf (validateBootTexts schema [("a", "nul"), ("b", "null")]) == "canonical")
  , ("duplicate refusal unchanged",
      stageOf (validateBootTexts schema [("a", "0"), ("a", "0")]) == "duplicate")
  ]
main :: IO ()
main = do
  (mode : _) <- getArgs
  let checks = case mode of "pos" -> pos; "neg" -> neg; _ -> reg
      run (label, ok) = putStrLn ((if ok then "PASS " else "FAIL ") ++ label) >> pure ok
  results <- mapM run checks
  if and results then pure () else exitFailure
'''
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
def ghc():
    return os.environ.get("GHC") or shutil.which("ghc") or str(Path.home() / ".ghcup/bin/ghc-9.14.1")
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        src = Path(cls.tmp.name) / "Probe.hs"; src.write_text(PROBE)
        cls.bin = Path(cls.tmp.name) / "probe"
        cmd = [ghc(), "--make", *STRICT, "-hide-all-packages", "-package", "base",
               "-package", "containers", "-package", "directory", "-package",
               "filepath", "-package", "text", "-package", "bytestring",
               "-package", "unix", "-i" + str(ROOT / "native-hs/driver"),
               "-i" + str(ROOT / "native-hs/jstg"), "-outputdir", cls.tmp.name,
               str(src), "-o", str(cls.bin)]
        r = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=600)
        assert r.returncode == 0, r.stdout + r.stderr
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def run_mode(self, mode):
        r = subprocess.run([str(self.bin), mode], capture_output=True, text=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr); self.assertNotIn("FAIL", r.stdout)
    def test_positive(self): self.run_mode("pos")
    def test_negative(self): self.run_mode("neg")
    def test_regression(self): self.run_mode("reg")
    def test_no_hadrian_or_python_runtime(self):
        for f in ["BootValidation.hs", "CompilerPolicy.hs", "CompilerFrontendPipePolicy.hs"]:
            t = (ROOT / "native-hs/driver" / f).read_text()
            self.assertNotIn("hadrian", t.lower()); self.assertNotIn("python", t.lower())
if __name__ == "__main__": unittest.main()
