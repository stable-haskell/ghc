#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w287-g05: unified CLI flags + resumable phase selection.

Regression: -E/-c/-C/-S were last-wins (distinct stops silently
overrode), parseStagePipeArgs silently took the last --to-target and
the last dump format, and the stage pipe refused the unified
-fbackend=/--backend= spellings that UnifiedCliFlags accepts.
Positive (+): every backend spelling (-fbackend=jvm|ncg|llvm|clr|
wasmgc, --backend=, -f switches, target spellings) resolves to one
leg; --daemon/--lsp/--dap/--mcp exclusivity holds; -ddump-mstg and
--phase=<stop> select/resume phases; a cached_javac probe compiles.
Negative (-): empty/uppercase/unknown backend and phase spellings,
distinct stop/target/dump conflicts, and --backend=ncg at a pipe
stage all fail closed.
"""
from __future__ import annotations
import glob, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w287-g05/harness"
OBJ = ROOT / ".build/w287-g05/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import GHC.Driver.Backend (UnifiedBackend(..))
import UnifiedCliFlags
import UnifiedTargetSettings
import UnifiedMstgPhasePipe (BackendStage(..), parseStagePipeArgs, planStageBackend, resolveStageBackend, spoToTarget)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
chk :: String -> Bool -> IO (); chk name ok = if ok then putStrLn ("OK " ++ name) else failWith ("FAIL " ++ name)
isLeft :: Either a b -> Bool; isLeft (Left _) = True; isLeft (Right _) = False
stopOf :: [String] -> Either String (Maybe StopPhase); stopOf args = fmap flagStop (parseCliFlags args)
main :: IO (); main = do
  chk "backend-selection-door" (all (\(s,l) -> parseBackendSelection s == Right l)
    [("jvm",LegJVM),("-fbackend=llvm",LegLLVM),("--backend=clr",LegCLR),("-fasm",LegNCG),
     ("-fwasmgc",LegWasmGC),("jvm25",LegJVM),("aarch64-apple-darwin",LegNCG),("ncg",LegNCG)])
  chk "backend-selection-refused" (all (\s -> isLeft (parseBackendSelection s))
    ["","JVM","-fbackend=","--backend=","-fbackend","--backend","bogus","-fjvmx","--backend=jvmx","-Fbackend=jvm"])
  case parseCliFlags ["-fbackend=jvm","--lsp","-ddump-mstg","Main.hs"] of
    Right f -> chk "cli-backend-lsp-dump" (flagBackend f == Just "jvm" && flagLsp f && flagDumpMstg f && flagInputs f == ["Main.hs"])
    Left e -> failWith ("cli-backend-lsp-dump: " ++ e)
  chk "cli-ddump-long" (fmap flagDumpMstg (parseCliFlags ["--ddump-mstg"]) == Right True)
  chk "cli-phase-eq" (stopOf ["--phase=compile"] == Right (Just StopCompile))
  chk "cli-phase-space" (stopOf ["--stop-phase","asm"] == Right (Just StopAsm))
  chk "cli-phase-repeat-benign" (stopOf ["-c","--phase=compile","--phase","compile"] == Right (Just StopCompile))
  chk "cli-phase-names" (all (\(s,p) -> parseStopPhaseName s == Right p && stopPhaseName p == s)
    [("preprocess",StopPreprocess),("compile",StopCompile),("c",StopC),("asm",StopAsm)]
    && parseStopPhaseName "E" == Right StopPreprocess && parseStopPhaseName "C" == Right StopC
    && parseStopPhaseName "S" == Right StopAsm)
  chk "cli-stop-conflict" (isLeft (parseCliFlags ["-E","-c"]) && isLeft (parseCliFlags ["--phase=asm","-c"]))
  chk "cli-phase-refused" (all (\a -> isLeft (parseCliFlags a))
    [["--phase="],["--phase"],["--phase=bogus"],["--stop-phase="],["-fbackend=JVM"],["-fbackend=jvm","--backend=clr"]])
  chk "cli-phase-name-refused" (all (\s -> isLeft (parseStopPhaseName s)) ["","bogus","COMPILE","mstg","-c"])
  chk "cli-protocol-exclusivity" (isLeft (parseCliFlags ["--daemon","--lsp"])
    && isLeft (parseCliFlags ["--lsp","--dap"]) && isLeft (parseCliFlags ["--lsp","--mcp"])
    && not (isLeft (parseCliFlags ["--no-daemon","--mcp"])))
  case parseStagePipeArgs ["--from-mstg","-","-fbackend=jvm"] of
    Right (spo,_) -> chk "stage-fbackend" (spoToTarget spo == Just "jvm"
      && fmap (fmap bsBackend) (planStageBackend spo) == Right (Just BackendJVM))
    Left e -> failWith ("stage-fbackend: " ++ e)
  case parseStagePipeArgs ["--backend=wasmgc"] of
    Right (spo,_) -> chk "stage-backend-eq" (fmap (fmap bsBackend) (planStageBackend spo) == Right (Just BackendWasmGC))
    Left e -> failWith ("stage-backend-eq: " ++ e)
  case parseStagePipeArgs ["--backend","clr","--to-target=clr"] of
    Right (spo,_) -> chk "stage-target-repeat-benign" (spoToTarget spo == Just "clr")
    Left e -> failWith ("stage-target-repeat-benign: " ++ e)
  chk "stage-target-conflict" (isLeft (parseStagePipeArgs ["--to-target=jvm","--to-target=clr"])
    && isLeft (parseStagePipeArgs ["-fbackend=jvm","--backend=llvm"]))
  chk "stage-dump-conflict" (isLeft (parseStagePipeArgs ["--dump-bmstg","-","--dump-mstg","-"])
    && not (isLeft (parseStagePipeArgs ["--dump-mstg","-","-ddump-mstg"])))
  chk "stage-backend-refused" (all (\a -> isLeft (parseStagePipeArgs a))
    [["-fbackend="],["--backend="],["-fbackend"],["--backend"]])
  chk "stage-ncg-refused" (isLeft (resolveStageBackend "ncg") && isLeft (resolveStageBackend "-fbackend=ncg"))
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("UnifiedCliFlags.hs", "UnifiedTargetSettings.hs", "UnifiedMstgPhasePipe.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "driver", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    ic = next((str(Path(p).parent) for p in sorted(glob.glob("/nix/store/*libiconv*/lib/libiconv.dylib"))), None)
    extra = ["-L" + ic] if ic else []
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs, *extra,
             *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class W287CliPhasePipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_positive_backend_phase_and_stage_resolution(self):
        for n in ("backend-selection-door", "cli-backend-lsp-dump", "cli-ddump-long",
                  "cli-phase-eq", "cli-phase-space", "cli-phase-repeat-benign",
                  "cli-phase-names", "cli-protocol-exclusivity", "stage-fbackend",
                  "stage-backend-eq", "stage-target-repeat-benign"):
            self.assertIn("OK " + n, self.out, n)
    def test_regression_conflicts_fail_closed(self):
        for n in ("cli-stop-conflict", "stage-target-conflict", "stage-dump-conflict"):
            self.assertIn("OK " + n, self.out, n)
        for f, n in (("UnifiedCliFlags.hs", "Note [W287 Resumable Stop-Phase Selection]"),
                     ("UnifiedMstgPhasePipe.hs", "Note [W287 Stage Backend Spelling Parity]"),
                     ("UnifiedTargetSettings.hs", "parseBackendSelection")):
            self.assertIn(n, (MSTG / f).read_text(encoding="utf-8"), f)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_negative_refusals_and_javac_probe(self):
        for n in ("backend-selection-refused", "cli-phase-refused",
                  "cli-phase-name-refused", "stage-backend-refused", "stage-ncg-refused"):
            self.assertIn("OK " + n, self.out, n)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "W287Probe.java"
            src.write_text("public final class W287Probe { public static int answer() { return 287; } }\n", encoding="utf-8")
            classes = cached_javac([src])
            cls_file = classes / "W287Probe.class"
            self.assertTrue(cls_file.is_file())
            self.assertEqual(cls_file.read_bytes()[:4], b"\xca\xfe\xba\xbe")
if __name__ == "__main__":
    unittest.main()
