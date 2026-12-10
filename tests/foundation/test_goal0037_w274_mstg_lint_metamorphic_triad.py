#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s8c: -O0/-O1/-O2 MSTG metamorphic semantics preservation.

Regression: the multi-target pipeline had only a Boolean opt switch,
so -O1/-O2 tiers could not be distinguished or differentially checked
(order/regression: any tier divergence would silently change runtime
behaviour while each tier looked lint-clean in isolation).
Positive (+): all three tiers lint clean (-dmstg-lint), MstgEval and
live JVM jar stdout agree byte-for-byte, -O1/-O2 fold while -O0 does
not, and the legacy Boolean path matches OptNone/OptFull bytes.
Negative (-): unknown levels (-O3, pass lists, empty), shadowed
malformed modules, and missing entries all fail closed.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
MULTI = ROOT / "native-hs/mstg/StgMultiTargetPipeline.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import MstgEval (evalModule)
import MstgLint (lintModule)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import qualified StgMultiTargetPipeline as Multi
gI :: String -> MstgIdent
gI n = MstgIdent (Just "test") (Just "Meta") "v" n Nothing Nothing
lit :: String -> MstgArg
lit n = MLitArg (NumberLit "int" n)
intR :: MstgRep
intR = MstgRep "int"
vB :: MstgBinder
vB = MstgBinder (localIdent "v" 0) [intR] Nothing
op :: String -> [MstgArg] -> MstgExpr
op o a = MOp (MPrimOp o) a [intR] Nothing
-- entry = case 6*7 of v -> v+0  == 42 (peephole-foldable, eval-stable)
entryBody :: MstgExpr
entryBody = MCase (op "*#" [lit "6", lit "7"]) vB (MPrimAlt intR) [MstgAlt MDefaultAlt [] (op "+#" [MVarArg (localIdent "v" 0), lit "0"])]
kernel :: MstgModule
kernel = MstgModule "test" "Meta" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (MstgBinder (gI "entry") [intR] (Just False)) (MClosure "reentrant" "current" [] [] entryBody (Just [intR]) Nothing)]]
shadowMod :: MstgModule
shadowMod = MstgModule "test" "Meta" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (MstgBinder (gI "f") [intR] (Just False)) (MThunk (MLet False [MstgBind (MstgBinder (localIdent "x" 0) [intR] Nothing) (MThunk (MLit (NumberLit "int" "1")))] (MLet False [MstgBind (MstgBinder (localIdent "x" 0) [intR] Nothing) (MThunk (MLit (NumberLit "int" "2")))] (MVar (localIdent "x" 0)))))]]
opts0 :: Multi.PipelineOpts
opts0 = Multi.defaultPipelineOpts {Multi.poEntry = "entry", Multi.poTargets = [Multi.TargetJvmJar], Multi.poLint = True}
isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
runTier :: Multi.MstgOptTier -> String -> IO ()
runTier tier lab = case Multi.compileModulesToTargetsTiered tier opts0 [kernel] of
  Left e -> putStrLn (lab ++ ":LEFT:" ++ take 80 e)
  Right [art] -> do
    BS.writeFile (lab ++ ".jar") (Multi.taBytes art)
    (code, out, _err) <- readProcessWithExitCode "java" ["-jar", lab ++ ".jar"] ""
    let live = case (code, reads out :: [(Integer, String)]) of (ExitSuccess, [(n, xs)]) | all (== '\n') xs -> show n; _ -> "BAD"
        modShow = show (Multi.taModule art)
    putStrLn (lab ++ "-eval:" ++ show (evalModule (Multi.taModule art) (gI "entry") []))
    putStrLn (lab ++ "-lint:" ++ show (lintModule (Multi.taModule art) == Right ()))
    putStrLn (lab ++ "-jar:" ++ show (BS.take 2 (Multi.taBytes art) == BS.pack [0x50, 0x4B]))
    putStrLn (lab ++ "-fold:" ++ show ("\"42\"" `isInfixOf` modShow))
    putStrLn (lab ++ "-live:" ++ live)
  Right _ -> putStrLn (lab ++ ":ARITY")
main :: IO ()
main = do
  let tiers = [Multi.OptNone, Multi.OptSafe, Multi.OptFull]
  putStrLn ("levels:" ++ show (map Multi.optTierLevel tiers))
  putStrLn ("passcounts:" ++ show (map (length . Multi.optTierPasses) tiers))
  putStrLn ("parse-alias:" ++ show (Multi.parseOptTier "-O" == Right Multi.OptSafe && Multi.parseOptTier "--opt-mstg" == Right Multi.OptFull && Multi.parseOptTier "--opt-mstg=none" == Right Multi.OptNone))
  putStrLn ("parse-bad:" ++ show (all (isLeft . Multi.parseOptTier) ["-O3", "--opt-mstg=peephole", "", "O1", "-O9"]))
  mapM_ (uncurry runTier) [(Multi.OptNone, "o0"), (Multi.OptSafe, "o1"), (Multi.OptFull, "o2")]
  let bytesOf r = case r of Right [a] -> Just (Multi.taBytes a); _ -> Nothing
      leg0 = bytesOf (Multi.compileModulesToTargets opts0 [kernel])
      leg2 = bytesOf (Multi.compileModulesToTargets opts0 {Multi.poOptMstg = True} [kernel])
      tierBytes tier = bytesOf (Multi.compileModulesToTargetsTiered tier opts0 [kernel])
  putStrLn ("legacy-o0:" ++ show (leg0 == tierBytes Multi.OptNone))
  putStrLn ("legacy-o2:" ++ show (leg2 == tierBytes Multi.OptFull))
  putStrLn ("bool-tier:" ++ show (Multi.pipelineOptTier opts0 == Multi.OptNone && Multi.pipelineOptTier opts0 {Multi.poOptMstg = True} == Multi.OptFull))
  putStrLn ("shadow-safe:" ++ show (isLeft (Multi.runMstgOptTier Multi.OptSafe jvm25Profile shadowMod)))
  putStrLn ("shadow-full:" ++ show (isLeft (Multi.runMstgOptTier Multi.OptFull jvm25Profile shadowMod)))
  putStrLn ("bad-entry:" ++ show (isLeft (Multi.compileModulesToTargetsTiered Multi.OptFull opts0 {Multi.poEntry = "nope"} [kernel])))
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    assert shutil.which("java"), "pinned java not on PATH"
    with tempfile.TemporaryDirectory(prefix="w274-s8c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm", "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}" for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base",
            "-package", "containers", "-package", "bytestring", "-package", "directory", "-package", "unix", "-package", "filepath", "-package", "process",
            *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(w), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], cwd=str(w), capture_output=True, text=True, timeout=300)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
    return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        m = MULTI.read_text()
        for n in ("MstgOptTier", "parseOptTier", "optTierPasses", "runMstgOptTier", "compileModulesToTargetsTiered", "pipelineOptTier"):
            self.assertGreaterEqual(m.count(n), 2, n)
        self.assertGreaterEqual(m.count("compileOneTarget"), 3)
        self.assertIn("defaultPipeline", m)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive_parse_and_counts(self):
        self.assertEqual(self.o.get("levels"), "[0,1,2]")
        self.assertEqual(self.o.get("passcounts"), "[0,2,12]")
        self.assertEqual(self.o.get("parse-alias"), "True")
    def test_positive_identical_runtime(self):
        for t in ("o0", "o1", "o2"):
            self.assertEqual(self.o.get(t + "-eval"), "Right (VInt 42)", t)
            self.assertEqual(self.o.get(t + "-live"), "42", t)
            self.assertEqual(self.o.get(t + "-lint"), "True", t)
            self.assertEqual(self.o.get(t + "-jar"), "True", t)
        self.assertEqual(len({self.o[t + "-live"] for t in ("o0", "o1", "o2")}), 1)
    def test_positive_tiers_distinct_but_legacy_parity(self):
        self.assertEqual(self.o.get("o0-fold"), "False")
        self.assertEqual(self.o.get("o1-fold"), "True")
        self.assertEqual(self.o.get("o2-fold"), "True")
        for k in ("legacy-o0", "legacy-o2", "bool-tier"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_negative_fail_closed(self):
        self.assertEqual(self.o.get("parse-bad"), "True")
        for k in ("shadow-safe", "shadow-full", "bad-entry"):
            self.assertEqual(self.o.get(k), "True", k)
if __name__ == "__main__": unittest.main()
