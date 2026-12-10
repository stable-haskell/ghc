#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275 phase-pipe + boot-linker determinism triad (INV-QUAL-007).
Regression: `--emit-bmstg -> --opt -> --target` were refused (only
--dump-bmstg/--opt-mstg/--to-target parsed). Positive (+): that pipe is
bit-identical to single-shot OptFull for jvm/clr/llvm-bc/wasmgc; the linker
links Lib+BootProbeLib+Main to byte-identical jars under reversed order
and it runs -Xverify:all printing 177. Negative (-): empty/missing pipe
operands, bad .bmstg streams, dup boot module, missing entry fail closed.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG, DRV = ROOT / "native-hs/mstg", ROOT / "native-hs/driver"
BUILD, BIN, OBJ = ROOT / ".build/w275-s8d/harness", ROOT / ".build/w275-s8d/harness-bin", ROOT / ".build/w275-s8d/obj"
LIB = ("module Lib where\nimport Data.List (foldl')\n{-# NOINLINE fib #-}\nfib :: Int -> Int\n"
       "fib 0 = 0\nfib 1 = 1\nfib n = fib (n - 1) + fib (n - 2)\n{-# NOINLINE total #-}\n"
       "total :: [Int] -> Int\ntotal xs = foldl' (+) 0 xs\n")
BOOT = ("{-# LANGUAGE MagicHash #-}\nmodule BootProbeLib where\nimport GHC.Exts\n"
        "{-# NOINLINE probeAdd #-}\nprobeAdd :: Int# -> Int# -> Int#\nprobeAdd x y = x +# y\n")
MAIN = ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib (fib, total)\n"
        "import BootProbeLib (probeAdd)\n{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = I# (probeAdd 100# 7#) + fib 10 + total [1, 2, 3, 4, 5]\nmain :: IO ()\nmain = print entry\n")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary)
import PureJvmBootLinker (compileHsToMstg, defaultBootLinkSpec, GhcToolchain(..), linkWorkloadJar)
import StgMultiTargetPipeline
import UnifiedMstgPhasePipe (PipeOptions(..), StagePipeOpts(..), decodeBmstgStreamChecked, encodeBmstgBytes, parsePipeArgs, parseStagePipeArgs, runMstgOptPhase)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeFileName)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
entryB :: MstgBinder; entryB = MstgBinder (MstgIdent (Just "probe") (Just "Main") "v" "entry" Nothing Nothing) [MstgRep "int"] (Just False)
mod1 :: MstgModule; mod1 = MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind entryB (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
tgts :: [MultiTarget]; tgts = [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc]
optsF, optsN :: PipelineOpts; optsF = PipelineOpts "entry" tgts True True; optsN = PipelineOpts "entry" tgts False True
writeArts :: FilePath -> [TargetArtifact] -> IO (); writeArts dir arts = mapM_ (\(TargetArtifact t b _) -> BS.writeFile (dir </> ("a" ++ targetSuffix t)) b) arts
check :: String -> Bool -> IO (); check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "single" -> do arts <- both "single" (compileModulesToTargetsTiered OptFull optsF [mod1]); writeArts (args !! 0) arts
    "pipe" -> do
      bm <- both "emit" (dumpBmstgStdout optsF [mod1])
      mm <- both "decode" (decodeBmstgStreamChecked bm)
      opt <- both "opt" (runMstgOptPhase (targetProfileFor (mstgTarget mm)) Nothing mm)
      let bm2 = encodeBmstgBytes opt
      arts <- mapM (\t -> TargetArtifact t <$> both "target" (compileBmstgStreamToTarget optsN t bm2) <*> pure opt) tgts
      writeArts (args !! 0) arts; BS.writeFile (args !! 0 </> "pipe.bmstg") bm2
    "link" -> do
      contents <- mapM (\p -> do c <- readFile p; pure (takeFileName p, c)) (drop 4 args)
      pairs <- both "ghc" =<< compileHsToMstg (GhcToolchain (args !! 0) "-O1") (args !! 1) contents
      let boot = [m | (n, m) <- pairs, n == "BootProbeLib"]; user = [m | (n, m) <- pairs, n /= "BootProbeLib"]
          spec = defaultBootLinkSpec "Main.entry"
      (j1, _) <- both "link1" (linkWorkloadJar spec user boot)
      (j2, _) <- both "link2" (linkWorkloadJar spec (reverse user) (reverse boot))
      BS.writeFile (args !! 2) j1; BS.writeFile (args !! 3) j2; check "link-reversed-identical" (j1 == j2)
      check "dup-boot-refused" (isL (linkWorkloadJar spec user (boot ++ boot)))
      check "missing-entry-refused" (isL (linkWorkloadJar (defaultBootLinkSpec "Main.nope") user boot))
    "neg" -> do
      case parseStagePipeArgs ["--emit-bmstg", "-", "--from-mstg", "-", "--target=jvm"] of
        Right (s, ps) -> check "emit-target-aliases" (spoDumpBinary s && spoFromMstgStdout s && spoToTarget s == Just "jvm" && null ps)
        Left e -> failWith ("emit-target-aliases: " ++ e)
      case parseStagePipeArgs ["--target", "llvm-bc", "--emit-bmstg=-"] of
        Right (s, _) -> check "target-separate-operand" (spoToTarget s == Just "llvm-bc" && spoDumpBinary s)
        Left e -> failWith ("target-separate-operand: " ++ e)
      check "opt-alias" (either (const False) (\(p,_) -> poOptSel p == Just Nothing) (parsePipeArgs ["--opt"])
        && either (const False) (\(p,_) -> poOptSel p == Just (Just ["none"])) (parsePipeArgs ["--opt=none"])
        && either (const False) (\(p,_) -> poOptSel p == Just (Just ["dce"])) (parsePipeArgs ["--opt=dce"]))
      check "empty-operands-refused" (all isL [parseStagePipeArgs ["--target="], parseStagePipeArgs ["--target"],
        parseStagePipeArgs ["--emit-bmstg="], parseStagePipeArgs ["--emit-bmstg=x"]] && isL (parsePipeArgs ["--opt="]))
      let bm = freezeBinary mod1
      check "bad-streams-refused" (isL (decodeBmstgStreamChecked BS.empty)
        && isL (compileBmstgStreamToTarget optsN TargetJvmJar (BS.take (BS.length bm - 3) bm))
        && isL (compileBmstgStreamToTarget optsN TargetJvmJar (bm `BS.append` BS.pack [0]))
        && isL (compileBmstgStreamToTarget optsN TargetLlvmBc (BS.pack [0x58] `BS.append` BS.drop 1 bm)))
      check "unknown-target-refused" (isL (parsePipeTarget "bogus"))
    _ -> failWith ("unknown mode " ++ mode)
'''
def run(cmd, timeout=1200, inp=None, env=None): return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp, env=env)
def pinned_ghc() -> str:
    if os.environ.get("PINNED_GHC"): return os.environ["PINNED_GHC"]
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return hits[-1] if hits else shutil.which("ghc") or ""
def build() -> str:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], 60).stdout.decode().strip()
    owned = [MSTG / "UnifiedMstgPhasePipe.hs", MSTG / "StgMultiTargetPipeline.hs", DRV / "PureJvmBootLinker.hs", Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return libdir
    BUILD.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("driver", "mstg", "clr", "codegen", "declscc", "frontend-tools", "ghcd", "jstg", "llvm", "native-cli", "plan", "wasmgc")] + [ROOT / "frontend/src"]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "process", "unix", "ghc", "ghc-boot", "time") for x in ("-package", p)]
    r = run([ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wno-error=pattern-namespace-specifier", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
             "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs],
             "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
    return libdir
class PhasePipeDeterminismTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.libdir = build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s8d-")); cls.java = shutil.which("java") or ""; assert cls.java
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def harness(self, *a, inp=None):
        r = run([str(BIN), *a], 900, inp=inp); self.assertEqual(r.returncode, 0, r.stderr[-2000:]); return r
    def test_regression_pipe_aliases_bitidentical(self):
        magic = {"a.jar": b"PK\x03\x04", "a.dll": b"MZ", "a.bc": b"BC\xc0\xde", "a.wasm": b"\x00asm"}
        for mode in ("single", "pipe"):
            d = self.tmp / mode; d.mkdir(); self.harness(mode, str(d))
            for name, m in magic.items(): self.assertEqual((d / name).read_bytes()[:len(m)], m, name)
        for name in magic: self.assertEqual((self.tmp / "single" / name).read_bytes(), (self.tmp / "pipe" / name).read_bytes(), name)
        out = self.harness("neg")
        for marker in (b"emit-target-aliases", b"target-separate-operand", b"opt-alias"): self.assertIn(b"OK " + marker, out.stdout)
    def test_positive_linker_deterministic_and_runnable(self):
        src = self.tmp / "src"; src.mkdir(exist_ok=True)
        for name, text in (("Lib.hs", LIB), ("BootProbeLib.hs", BOOT), ("Main.hs", MAIN)): (src / name).write_text(text, encoding="utf-8")
        j1, j2 = self.tmp / "a.jar", self.tmp / "b.jar"
        out = self.harness("link", self.libdir, str(self.tmp / "mstg"), str(j1), str(j2),
                           str(src / "Lib.hs"), str(src / "BootProbeLib.hs"), str(src / "Main.hs"))
        self.assertIn(b"OK link-reversed-identical", out.stdout)
        self.assertEqual(j1.read_bytes(), j2.read_bytes())
        runj = run([self.java, "-Xverify:all", "-jar", str(j1)], 300); self.assertEqual(runj.returncode, 0, runj.stderr[-2000:])
        self.assertEqual(runj.stdout.decode().strip(), "177")
    def test_negative_fail_closed(self):
        out = self.harness("neg"); (self.tmp / "src").mkdir(exist_ok=True); [(self.tmp / "src" / n).write_text(t, encoding="utf-8") for n, t in (("Lib.hs", LIB), ("BootProbeLib.hs", BOOT), ("Main.hs", MAIN))]
        for marker in (b"empty-operands-refused", b"bad-streams-refused", b"unknown-target-refused"): self.assertIn(b"OK " + marker, out.stdout)
        src = (MSTG / "UnifiedMstgPhasePipe.hs").read_text(encoding="utf-8"); src2=src
        for n in ("--emit-bmstg", "--opt=", "--target=", "spoToTarget"): self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        linkout = run([str(BIN), "link", self.libdir, str(self.tmp / "mstg-neg"), str(self.tmp / "x.jar"), str(self.tmp / "y.jar"),
                       str(self.tmp / "src/Lib.hs"), str(self.tmp / "src/BootProbeLib.hs"), str(self.tmp / "src/Main.hs")], 900)
        self.assertEqual(linkout.returncode, 0, linkout.stderr[-2000:])
        for marker in (b"dup-boot-refused", b"missing-entry-refused"): self.assertIn(b"OK " + marker, linkout.stdout)
if __name__ == "__main__": unittest.main()
