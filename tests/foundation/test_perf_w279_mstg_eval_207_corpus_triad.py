#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w279-s6c: boot-corpus MstgEval/MstgCheck metamorphic sweep triad.
Regression: global CAFs were re-allocated/re-forced per reference, so
nested shared globals (boot-module shape) evaluated exponentially and
no bounded -O0==-O2 harness existed. Fix: memoized global thunks +
'nullaryEntries' in MstgEval; -O0/-O1/-O2 lint + 100k-fuel -O0==-O2
eval sweep in MstgCheck. Positive (+): diamond forces each CAF once,
tiers agree, real corpus clean. Negative (-): 0/-1 budgets, unknown
entry, managed slice, diverging loop all fail closed at both tiers.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EVAL = ROOT / "native-hs/mstg/MstgEval.hs"; CHECK = ROOT / "native-hs/mstg/MstgCheck.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
CANDS = [ROOT / ".build/boot-archive/docs", Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/docs"), Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/testsuite-closure")]
PROBE = r"""module Main where
import qualified Data.ByteString as BS
import Control.Exception (evaluate)
import Data.List (isInfixOf, isSuffixOf, sort)
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import MstgAst; import MstgBridge (fromJstgDoc); import MstgCodec (utf8ToString)
import MstgEval; import MstgLint (lintModule); import MstgOpt
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs); import System.IO (BufferMode (..), hSetBuffering, stdout)
gI :: String -> MstgIdent; gI n = MstgIdent (Just "test") (Just "Boot") "v" n Nothing Nothing
lit :: String -> MstgArg; lit n = MLitArg (NumberLit "int" n)
intR :: MstgRep; intR = MstgRep "int"
vB :: MstgBinder; vB = MstgBinder (localIdent "v" 0) [intR] Nothing
nB :: MstgBinder; nB = MstgBinder (localIdent "n" 0) [intR] Nothing
op :: String -> [MstgArg] -> MstgExpr; op o a = MOp (MPrimOp o) a [intR] Nothing
modOf :: String -> [MstgBind] -> MstgModule; modOf nm binds = MstgModule "test" nm "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [b] | b <- binds]
nullary :: String -> MstgExpr -> MstgBind; nullary nm body = MstgBind (MstgBinder (gI nm) [intR] (Just False)) (MClosure "reentrant" "current" [] [] body (Just [intR]) Nothing)
thunkB :: String -> MstgExpr -> MstgBind; thunkB nm body = MstgBind (MstgBinder (gI nm) [intR] (Just False)) (MThunk body)
add2 :: String -> String -> MstgExpr; add2 a b = op "+#" [MVarArg (gI a), MVarArg (gI b)]
diaMod :: MstgModule; diaMod = modOf "Dia" [thunkB "d0" (op "+#" [lit "10", lit "10"]), thunkB "d1" (add2 "d0" "d0"), thunkB "d2" (add2 "d1" "d1"), nullary "entry" (add2 "d2" "d2")]
infBody :: MstgExpr; infBody = MCase (op "==#" [MVarArg (localIdent "n" 0), lit "0"]) vB (MPrimAlt intR)
  [ MstgAlt (MLitAlt (NumberLit "int" "999")) [] (MLit (NumberLit "int" "0"))
  , MstgAlt MDefaultAlt [] (MLet False [MstgBind (MstgBinder (localIdent "t" 2) [intR] Nothing) (MThunk (op "+#" [MVarArg (localIdent "n" 0), lit "1"]))] (MApp (gI "f") [MVarArg (localIdent "t" 2)])) ]
loopMod :: MstgModule; loopMod = modOf "Inf" [MstgBind (MstgBinder (gI "f") [intR] (Just False)) (MClosure "reentrant" "current" [] [nB] infBody Nothing Nothing), nullary "entry" (MApp (gI "f") [lit "1"])]
sliceMod :: MstgModule; sliceMod = modOf "Slice" [nullary "entry" (MManagedSlice (lit "0") (lit "0") (lit "1"))]
o1Pipe :: [MstgToDo]; o1Pipe = [passPeephole, passLocalCse, passSingleEntrySelector, passVirtualCon, passChargeCoalesce]
pipeOf :: OptLevel -> [MstgToDo]
pipeOf Opt0 = []; pipeOf Opt1 = o1Pipe; pipeOf Opt2 = defaultPipeline
ev :: Int -> MstgModule -> String -> Either EvalError (EvalValue, Int, Int); ev b mm nm = evalModuleBoundedCount b mm (gI nm) []
tierEval :: MstgModule -> String -> OptLevel -> Either String (EvalValue, Int, Int)
tierEval mm nm lvl = case runMstgPipeline (defaultOptEnv jvm25Profile) (pipeOf lvl) mm of
  Left e -> Left ("lint:" ++ show (take 1 e))
  Right m2 -> case ev 20000 m2 nm of { Left err -> Left ("eval:" ++ show err); Right r -> if lintModule m2 == Right () then Right r else Left "post-lint" }
isL :: Either a b -> Bool; isL (Left _) = True; isL _ = False
agreeR :: Either EvalError (EvalValue, Int, Int) -> Either EvalError (EvalValue, Int, Int) -> Bool
agreeR (Right (v, _, _)) (Right (w, _, _)) = v == w; agreeR (Right _) (Left _) = False
agreeR (Left (EvalError m)) (Right _) = "fuel exhausted" `isInfixOf` m; agreeR (Left _) (Left _) = True
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; args <- getArgs
  putStrLn ("dia:" ++ show (fmap (\(v, f, s) -> (v, f, s <= 20000)) (ev 20000 diaMod "entry")))
  putStrLn ("agree:" ++ show (case map (tierEval diaMod "entry") allOptLevels of [Right (v, _, _), Right (a, _, _), Right (b, _, _)] -> v == a && v == b; _ -> False))
  putStrLn ("entries:" ++ show (map miName (nullaryEntries diaMod)))
  putStrLn ("neg:" ++ show (all isL [ev b diaMod "entry" | b <- [0, -1]] && isL (ev 20000 diaMod "nope") && isL (ev 20000 sliceMod "entry")))
  putStrLn ("inf:" ++ show (all isL [tierEval loopMod "entry" lvl | lvl <- allOptLevels]))
  case args of { (dir : _) -> corpus dir; [] -> putStrLn "corpus:none" }
corpus :: FilePath -> IO ()
corpus dir = do
  ok <- doesDirectoryExist dir
  if not ok then putStrLn "corpus:none" else do
    names <- fmap (take 207 . sort . filter (".jstg.json" `isSuffixOf`)) (listDirectory dir)
    loaded <- mapM load names; let mods = [mm | Right mm <- map liftIt loaded]
    tiers <- mapM (evaluate . tierBad) mods; evals <- mapM (evaluate . evalBad) mods
    putStrLn ("corpus:" ++ show (length mods) ++ ":" ++ show (length (filter id tiers)) ++ ":" ++ show (length [() | (_, b, _) <- evals, b > 0]) ++ ":" ++ show (sum [o | (_, _, o) <- evals]) ++ ":" ++ show (sum [t | (t, _, _) <- evals]))
  where
    load nm = do { bs <- BS.readFile (dir ++ "/" ++ nm); _ <- evaluate (BS.length bs); return (utf8ToString bs >>= parseJson >>= readAstDoc) }
    liftIt (Right doc) = fromJstgDoc jvm25Profile doc; liftIt (Left _) = Left "parse"
    tierBad mm = lintModule mm == Right () && any isL [tierLint lvl mm | lvl <- allOptLevels]
    tierLint Opt0 m = if lintModule m == Right () then Right () else Left ()
    tierLint lvl m = case runMstgPipeline (defaultOptEnv jvm25Profile) (pipeOf lvl) m of { Left _ -> Left (); Right m2 -> if lintModule m2 == Right () then Right () else Left () }
    evalBad mm = (length res, length bad, length oks)
      where
        o2 = case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm of { Right m2 -> m2; Left _ -> mm }
        res = [(evalModuleBoundedCount 100000 mm e [], evalModuleBoundedCount 100000 o2 e []) | e <- take 3 (nullaryEntries mm)]
        isR (Right _) = True; isR (Left _) = False
        bad = [() | (r0, r2) <- res, not (agreeR r0 r2)]; oks = [() | (r0, r2) <- res, isR r0, agreeR r0 r2]
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    corpus = next((str(c) for c in CANDS if any(c.glob("*.jstg.json"))), "")
    with tempfile.TemporaryDirectory(prefix="w279-s6c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm", "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}" for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base", "-package", "containers", "-package", "bytestring", "-package", "directory", *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")], cwd=str(w), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p"), corpus], cwd=str(w), capture_output=True, text=True, timeout=1800)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l); return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        e, c = EVAL.read_text(), CHECK.read_text()
        for n in ("stGlobals", "globalThunkAddr", "nullaryEntries"): self.assertGreaterEqual(e.count(n), 2, n)
        for n in ("checkBootMetamorphic", "bootMetaBudget", "bootMetaAgree", "evalModuleBoundedCount"): self.assertGreaterEqual(c.count(n), 2, n)
        self.assertGreaterEqual(c.count("nullaryEntries"), 1)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_global_diamond_forces_once(self):
        self.assertEqual(self.o.get("dia"), "Right (VInt 160,3,True)")
        self.assertEqual(self.o.get("entries"), '["d0","d1","d2","entry"]')
    def test_positive_tiers_agree_and_negative_fail_closed(self):
        self.assertEqual(self.o.get("agree"), "True"); self.assertEqual(self.o.get("neg"), "True"); self.assertEqual(self.o.get("inf"), "True")
    def test_positive_corpus_207(self):
        if self.o.get("corpus") in (None, "none"): self.skipTest("no boot-archive corpus on this host")
        lifted, lintbad, evalbad, evalok, tried = (int(x) for x in self.o["corpus"].split(":"))
        self.assertGreaterEqual(lifted, 25); self.assertEqual((lintbad, evalbad), (0, 0)); self.assertGreaterEqual(tried, 1)
if __name__ == "__main__": unittest.main()
