#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s6d: composable opt pipe == one-shot -O2.

Regression: ``DriverIncrementalBuild.optTierOfArgv`` ignored the long
pipe spellings, so ``--opt-O2`` scanned as untagged default
(explicit=False, untagged-reuse leak), ``--opt-O0``/``--opt-O``/``--opt-O3``
scanned as (BuildO2,False) instead of O0/O1/refused -- the
``--emit-bmstg | --opt-O2 | --target`` stage was not tier-identical to
one-shot ``-O2`` through the driver. Fix: long spellings select the
same tiers as ``optTierForArg``; other ``--opt-O...`` refuse.
Positive (+): Suite-37-style arithmetic shapes (const-fold, let-bound
``*#``, var-chain ``x+#x``, wide literals) lower byte-identically via
pipe (emit-bmstg -> decode -> --opt-O2 opt phase -> encode -> target)
and one-shot OptFull, and the jars run 42/126/84/1234567.
Negative (-): --opt-O3/--opt-Ox/truncated/empty-target refuse.
Build uses -Wall -Werror strict set; -Wno-error=
pattern-namespace-specifier only for the pre-existing frontend
adapter deprecation (outside allowed files). No Java compiled here.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
PIPE = ROOT / "native-hs/mstg/UnifiedMstgPhasePipe.hs"
DRV = ROOT / "native-hs/driver/DriverIncrementalBuild.hs"
BUILD = ROOT / ".build/w280-s6d"; BIN = BUILD / "bin/harness"; OBJ = BUILD / "obj"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hSetBinaryMode, stderr, stdout)
import MstgAst
import MstgCodec (freezeBinary)
import StgMultiTargetPipeline
import UnifiedMstgPhasePipe
import DriverIncrementalBuild (optTierOfArgv)
g :: String -> MstgIdent; g n = MstgIdent (Just "test") (Just "W280") "v" n Nothing Nothing
loc :: String -> MstgIdent; loc n = MstgIdent Nothing Nothing "v" n Nothing Nothing
lit :: String -> MstgArg; lit n = MLitArg (NumberLit "int" n)
op :: String -> [MstgArg] -> MstgExpr; op o as = MOp (MPrimOp o) as [MstgRep "int"] Nothing
bindE :: String -> MstgExpr -> MstgBind
bindE n e = MstgBind (MstgBinder (loc n) [MstgRep "int"] (Just False)) (MThunk e)
modE :: MstgExpr -> MstgModule
modE e = MstgModule "test" "W280" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (MstgBinder (g "entry") [MstgRep "int"] (Just False)) (MClosure "updatable" "dont-care" [] [] e (Just [MstgRep "int"]) Nothing)]]
shapes :: [(String, MstgExpr)]
shapes =
  [ ("constFold", op "+#" [lit "40", lit "2"])
  , ("nestedLet", MLet False [bindE "x" (op "+#" [lit "40", lit "2"])] (op "*#" [MVarArg (loc "x"), lit "3"]))
  , ("varChain", MLet False [bindE "x" (op "+#" [lit "40", lit "2"])] (op "+#" [MVarArg (loc "x"), MVarArg (loc "x")]))
  , ("wideOps", op "+#" [lit "1000000", lit "234567"]) ]
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
opts :: PipelineOpts; opts = PipelineOpts "entry" [TargetJvmJar] True True
optsN :: PipelineOpts; optsN = PipelineOpts "entry" [TargetJvmJar] False True
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
ck :: String -> Bool -> IO (); ck n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
main :: IO (); main = do
  hSetBinaryMode stdout True; args <- getArgs
  case args of
    ["tier", a] -> print (optTierOfArgv [a])
    ["oneshot", nm] -> case lookup nm shapes of
      Just e -> do arts <- both "oneshot" (compileModulesToTargetsTiered OptFull opts [modE e])
                   case arts of [TargetArtifact _ b _] -> BS.hPut stdout b; _ -> failWith "arts"
      _ -> failWith "shape"
    ["pipe", nm] -> case lookup nm shapes of
      Just e -> do bm0 <- both "emit" (dumpBmstgStdout opts [modE e])
                   mm <- both "decode" (decodeBmstgStreamChecked bm0)
                   (spo, paths) <- either failWith return (parseStagePipeArgs ["--from-mstg", "-", "--opt-O2", "--emit-bmstg", "-"])
                   if not (null paths) then failWith "paths" else return ()
                   let sel = case poOptSel (spoPipeOpts spo) of Just s -> s; Nothing -> Nothing
                   opt <- both "opt" (runMstgOptPhase jvm25Profile sel mm)
                   b <- both "target" (compileBmstgStreamToTarget optsN TargetJvmJar (encodeBmstgBytes opt))
                   BS.hPut stdout b
      _ -> failWith "shape"
    ["neg"] -> do let bm = freezeBinary (modE (op "+#" [lit "40", lit "2"]))
                  ck "bad-tier-refused" (isL (optTierOfArgv ["--opt-O3"]) && isL (optTierOfArgv ["--opt-Ox"]) && isL (parsePipeArgs ["--opt-O3"]))
                  ck "truncated-refused" (isL (decodeBmstgStreamChecked (BS.take 3 bm)) && isL (decodeBmstgStreamChecked BS.empty))
                  ck "empty-target-refused" (isL (parseStagePipeArgs ["--target="]))
    _ -> failWith "mode"
'''
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wno-error=pattern-namespace-specifier",
          "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
DIRS = ("driver", "mstg", "clr", "codegen", "declscc", "frontend-tools", "ghcd", "jstg", "llvm", "native-cli", "plan", "wasmgc")
PKGS = sum([["-package", p] for p in ("base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array", "ghc", "ghc-boot", "time")], [])
EXPECT = {"constFold": b"42\n", "nestedLet": b"126\n", "varChain": b"84\n", "wideOps": b"1234567\n"}
def run(cmd, data=None, timeout=1200):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc):
    owned = [PIPE, DRV, Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    srcroot = BUILD / "src"; shutil.rmtree(srcroot, ignore_errors=True); srcroot.mkdir(parents=True, exist_ok=True)
    arc = subprocess.run(["git", "archive", "HEAD", "native-hs", "frontend/src"], cwd=str(ROOT), capture_output=True, timeout=300)
    assert arc.returncode == 0, arc.stderr.decode(errors="ignore")[-2000:]
    subprocess.run(["tar", "-x", "-C", str(srcroot)], input=arc.stdout, check=True, timeout=300)
    shutil.copy(PIPE, srcroot / "native-hs/mstg/UnifiedMstgPhasePipe.hs")
    shutil.copy(DRV, srcroot / "native-hs/driver/DriverIncrementalBuild.hs")
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    OBJ.mkdir(parents=True, exist_ok=True); BIN.parent.mkdir(parents=True, exist_ok=True)
    incs = [f"-i{srcroot/'native-hs'/d}" for d in DIRS] + [f"-i{srcroot/'frontend/src'}"]
    r = run([ghc, "--make", "-j2", "-O1", *STRICT, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
             *incs, "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=2700)
    assert r.returncode == 0, (r.stdout + r.stderr).decode(errors="ignore")[-3000:]
class PipeOptBenchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
        cls.java = shutil.which("java"); assert cls.java, "java not on PATH"
        build(ghc); cls.tmp = Path(tempfile.mkdtemp(prefix="w280-s6d-"))
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def jar(self, mode, shape):
        r = run([str(BIN), mode, shape], timeout=600)
        self.assertEqual(r.returncode, 0, (mode, shape, r.stderr[-1000:]))
        p = self.tmp / f"{mode}-{shape}.jar"; p.write_bytes(r.stdout); return p
    def test_regression_driver_tier_long_spelling(self):
        for a in ("-O2", "--opt-O2"): self.assertIn("Right (BuildO2,True)", run([str(BIN), "tier", a]).stdout.decode(), a)
        for a, want in (("--opt-O0", "BuildO0"), ("--opt-O1", "BuildO1"), ("--opt-O", "BuildO1")):
            self.assertIn(f"Right ({want},True)", run([str(BIN), "tier", a]).stdout.decode(), a)
        for a in ("--opt-O3", "--opt-Ox"):
            out = run([str(BIN), "tier", a]).stdout.decode(); self.assertTrue(out.startswith("Left"), a)
        drv = DRV.read_text(encoding="utf-8"); pipe = PIPE.read_text(encoding="utf-8")
        for n in ('"--opt-O2"', "tier-long-spelling-parity", "tier-long-spelling-unsupported-refuses"): self.assertIn(n, drv, n)
        for n in ("optTierForArg", '"--opt-O2"'): self.assertIn(n, pipe, n)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_pipe_eq_oneshot_and_runs(self):
        for shape, want in EXPECT.items():
            one, pip = self.jar("oneshot", shape), self.jar("pipe", shape)
            self.assertEqual(one.read_bytes(), pip.read_bytes(), shape)
            for p in (one, pip):
                r = run([self.java, "-jar", str(p)], timeout=300)
                self.assertEqual((r.returncode, r.stdout), (0, want), (shape, r.stderr[-800:]))
    def test_negative_fail_closed(self):
        r = run([str(BIN), "neg"], timeout=300); self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        for m in (b"bad-tier-refused", b"truncated-refused", b"empty-target-refused"): self.assertIn(b"OK " + m, r.stdout)
if __name__ == "__main__": unittest.main()
