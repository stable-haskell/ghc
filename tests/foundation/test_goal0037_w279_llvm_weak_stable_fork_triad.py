#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w279-s10a triad: fork#/yield#/delay#/mkWeak#/makeStablePtr#
RTS hooks in MstgToLlvm (RtsHookPrimop shape table + delayTimespec +
weakCell layout) lowered in MstgToLlvmBitcode (pthread_create fork,
sched_yield yield, nanosleep delay, 3-slot weak cell, stable identity).
Regression: delay#/mkWeak# were "unsupported primop" and yield# was a
no-op (harness fails to build pre-fix: RtsHookPrimop absent).
Positive (+): five docs lower to deterministic .bc passing opt verify
+ llvm-bcanalyzer; linked exes run (yield/stable/fork=43, weak
roundtrip flag+7=7, delay sleeps ~200ms then 43).
Negative (-): arity/rep drift, int payloads for mkWeak#/deRefWeak#/
makeStablePtr#, unknown fork action all refuse with pinned messages;
truncated/garbage .bc fails the LLVM tools. No Java; ghc --make build."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, time, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w279-s10a"
HARNESS_HS = r'''
module Main (main) where
import Jstg.Ast
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvm (RtsHookPrimop (..), delayTimespec, rtsHookPrimopArity, rtsHookPrimopByName, rtsHookPrimopResultReps, validateRtsHookPrimop, weakCellBytes, weakCellSlot)
import MstgToLlvmBitcode (lowerDocWith)
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure); import System.FilePath ((</>))
intRep, liftedRep :: AstRep; intRep = AstRep "int"; liftedRep = AstRep "lifted"
topIdent :: String -> String -> AstIdent; topIdent m n = AstIdent BindingEntity (Just "Test") (Just m) "" n Nothing Nothing
localIdent :: Integer -> String -> AstIdent; localIdent o n = AstIdent BindingEntity Nothing Nothing "" n Nothing (Just o)
topBinder :: String -> AstBinder; topBinder n = AstBinder (topIdent "Main" n) [] Nothing
mkFunRhs :: [AstBinder] -> AstExpr -> [AstRep] -> AstRhs; mkFunRhs args body reps = AstClosure "static" "" [] args body (Just reps) Nothing
litInt :: Integer -> AstArg; litInt n = AstLitArg (NumberLiteral "int" (show n)); nullArg :: AstArg; nullArg = AstLitArg NullAddrLiteral
mkDoc :: [AstBind] -> AstDoc; mkDoc binds = AstDoc { astVersion = "2.2-draft", astUnit = "Test", astModule = "Main", astHeader = []
  , astItems = [AstBindGroup False [b] | b <- binds], astConstructors = [], astTycons = [], astExternals = [] }
sB :: AstBinder; sArg :: AstArg
sB = AstBinder (localIdent 2 "s") [] Nothing; sArg = AstVar (localIdent 2 "s")
lit43 :: AstExpr; lit43 = AstLit (NumberLiteral "int" "43")
opCase :: String -> [AstArg] -> [AstRep] -> [(Integer, String, [AstRep])] -> AstExpr -> AstExpr; opCase name args reps alts body = AstCase (AstOp (PrimOp name) args reps Nothing)
  (AstBinder (localIdent 3 "scr") reps Nothing) (MultiAlt (fromIntegral (length alts)))
  [AstAlt DefaultAlt [AstBinder (localIdent n nm) rp Nothing | (n, nm, rp) <- alts] body]
mainDoc :: AstExpr -> AstDoc; mainDoc body = mkDoc [AstBind (topBinder "main") (mkFunRhs [sB] body [intRep])]
yieldDoc :: AstDoc; yieldDoc = mainDoc (opCase "yield#" [sArg] [] [] lit43)
delayDoc :: AstDoc; delayDoc = mainDoc (opCase "delay#" [litInt 200000, sArg] [] [] lit43)
weakDoc :: AstDoc; weakDoc = mainDoc (opCase "mkWeak#" [nullArg, nullArg, nullArg, sArg] [liftedRep] [(4, "w", [liftedRep])]
  (opCase "deRefWeak#" [AstVar (localIdent 4 "w"), sArg] [intRep, liftedRep] [(5, "flag", [intRep]), (6, "val", [liftedRep])]
    (AstOp (PrimOp "+#") [AstVar (localIdent 5 "flag"), litInt 7] [intRep] Nothing)))
stableDoc :: AstDoc; stableDoc = mainDoc (opCase "makeStablePtr#" [nullArg, sArg] [liftedRep] [(4, "sp", [liftedRep])] lit43)
forkDoc :: AstDoc; forkDoc = mkDoc [AstBind (topBinder "worker") (mkFunRhs [sB] (AstOp (PrimOp "yield#") [sArg] [] Nothing) [])
  , AstBind (topBinder "main") (mkFunRhs [sB] (opCase "fork#" [AstVar (topIdent "Main" "worker"), sArg] [liftedRep] [(4, "tid", [liftedRep])] lit43) [intRep])]
negDocs :: [(String, AstDoc)]; negDocs =
  [ ("nDelayArity", mainDoc (opCase "delay#" [litInt 1] [] [] lit43))
  , ("nDelayReps", mainDoc (opCase "delay#" [litInt 1, sArg] [intRep] [(4, "x", [intRep])] lit43))
  , ("nYieldArity", mainDoc (opCase "yield#" [sArg, sArg] [] [] lit43))
  , ("nWeakArity", mainDoc (opCase "mkWeak#" [nullArg, nullArg, sArg] [liftedRep] [(4, "w", [liftedRep])] lit43))
  , ("nWeakInt", mainDoc (opCase "mkWeak#" [litInt 1, nullArg, nullArg, sArg] [liftedRep] [(4, "w", [liftedRep])] lit43))
  , ("nStableInt", mainDoc (opCase "makeStablePtr#" [litInt 1, sArg] [liftedRep] [(4, "sp", [liftedRep])] lit43))
  , ("nDerefInt", mainDoc (opCase "deRefWeak#" [litInt 1, sArg] [intRep, liftedRep] [(4, "f", [intRep]), (5, "v", [liftedRep])] lit43))
  , ("nForkUnknown", mainDoc (opCase "fork#" [AstVar (localIdent 99 "nope"), sArg] [liftedRep] [(4, "t", [liftedRep])] lit43)) ]
emitOne :: FilePath -> String -> AstDoc -> IO (); emitOne dir name doc = case lowerDocWith Nothing doc of
  Left e -> putStrLn ("EMITFAIL " ++ name ++ ": " ++ e) >> exitFailure
  Right m -> BS.writeFile (dir </> name) (encodeModule m)
probe :: IO (); probe = do
  mapM_ (\(n, d) -> putStrLn (n ++ ": " ++ either id (const "RIGHT") (lowerDocWith Nothing d))) negDocs
  putStrLn ("HOOKS: " ++ show [(rtsHookPrimopByName n, fmap rtsHookPrimopArity (rtsHookPrimopByName n), fmap rtsHookPrimopResultReps (rtsHookPrimopByName n)) | n <- ["fork#", "yield#", "delay#", "mkWeak#", "deRefWeak#", "makeStablePtr#", "par#"]])
  putStrLn ("VALID: " ++ show [validateRtsHookPrimop "delay#" 2 0, validateRtsHookPrimop "delay#" 1 0, validateRtsHookPrimop "mkWeak#" 4 2, validateRtsHookPrimop "bogus#" 0 0])
  putStrLn ("TIMESPEC: " ++ show (map delayTimespec [-5, 0, 999, 200000, 1500000]))
  putStrLn ("WEAKCELL: " ++ show (weakCellBytes, map weakCellSlot [-1, 0, 1, 2, 3]))
  putStrLn ("ENUM: " ++ show [RtsFork, RtsYield, RtsDelay, RtsMkWeak, RtsDeRefWeak, RtsMakeStablePtr])
main :: IO (); main = do { args <- getArgs; case args of
  ["emit", dir] -> mapM_ (uncurry (emitOne dir)) [("yield.bc", yieldDoc), ("delay.bc", delayDoc), ("weak.bc", weakDoc), ("stable.bc", stableDoc), ("fork.bc", forkDoc)]
  ["probe"] -> probe; _ -> putStrLn "usage: emit <dir>|probe" >> exitFailure }'''
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build() -> Path:
    if "low" not in _BUILT:
        CACHE.mkdir(parents=True, exist_ok=True); (CACHE / "obj").mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS); out = CACHE / "bin" / "low"
        p = _run([_ghc(), "--make", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-package", "bytestring", "-package", "filepath", "-inative-hs/llvm", "-inative-hs/jstg", "-main-is", "Main", "-outputdir", str(CACHE / "obj"), "-o", str(out), str(src)], 1500)
        assert p.returncode == 0, f"harness build failed:\n{p.stdout.decode()[-3000:]}"
        _BUILT["low"] = str(out)
    return Path(_BUILT["low"])
class W279LlvmWeakStableForkTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.low = _build(); cls._td = tempfile.TemporaryDirectory(prefix="w279-s10a-"); cls.addClassCleanup(cls._td.cleanup)
        cls.work = Path(cls._td.name)
        p = _run([str(cls.low), "emit", str(cls.work)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def _dis(self, n: str) -> str:
        p = _run([_tool("llvm-dis"), str(self.work / n), "-o", "-"], 120); self.assertEqual(p.returncode, 0, p.stdout.decode()[-1500:]); return p.stdout.decode()
    def test_regression_delay_weak_yield_sites(self):
        for n in ("yield.bc", "delay.bc", "weak.bc", "stable.bc", "fork.bc"):
            bc = (self.work / n).read_bytes(); self.assertTrue(bc.startswith(b"BC\xc0\xde"), n); self.assertGreater(len(bc), 100, n)
        for needle in ("@nanosleep(ptr", "sdiv i64", "srem i64", "mul i64", "select i1"): self.assertIn(needle, self._dis("delay.bc"))
        self.assertIn("@sched_yield()", self._dis("yield.bc")); self.assertIn("@pthread_create(ptr", self._dis("fork.bc"))
        weak = self._dis("weak.bc"); self.assertIn("@mstg.alloc(i64 24)", weak); self.assertGreaterEqual(weak.count("store ptr"), 3)
    def test_positive_verify_determinism_and_run(self):
        for n in ("yield.bc", "delay.bc", "weak.bc", "stable.bc", "fork.bc"):
            for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
                p = _run(argv + [str(self.work / n)], 180); self.assertEqual(p.returncode, 0, f"{n} {argv}:\n{p.stdout.decode()[-1500:]}")
        again = self.work / "again"; again.mkdir()
        self.assertEqual(_run([str(self.low), "emit", str(again)], 300).returncode, 0)
        for n in ("delay.bc", "weak.bc"): self.assertEqual((again / n).read_bytes(), (self.work / n).read_bytes(), f"{n} not deterministic")
        clang = shutil.which("clang") or self.skipTest("no clang")
        want = {"yield": (43, b"43\n"), "weak": (7, b"7\n"), "stable": (43, b"43\n"), "fork": (43, b"43\n"), "delay": (43, b"43\n")}
        elapsed = {}
        for name, (rc, out) in want.items():
            exe = self.work / name
            p = _run([clang, "-O0", "-w", str(self.work / f"{name}.bc"), "-o", str(exe)], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-1500:])
            t0 = time.monotonic(); got = _run([str(exe)], 60); elapsed[name] = time.monotonic() - t0
            self.assertEqual((got.returncode, got.stdout), (rc, out), name)
        self.assertGreaterEqual(elapsed["delay"], 0.17); self.assertGreater(elapsed["delay"], elapsed["yield"] + 0.08)
    def test_negative_refusals(self):
        p = _run([str(self.low), "probe"], 300).stdout.decode()
        for needle in ("nDelayArity: MstgToLlvm: delay# needs 2 args, got 1", "nDelayReps: MstgToLlvm: delay# needs 0 result reps, got 1",
                       "nYieldArity: MstgToLlvm: yield# needs 1 args, got 2", "nWeakArity: MstgToLlvm: mkWeak# needs 4 args, got 3",
                       "nWeakInt: MstgToLlvmBitcode: mkWeak# needs lifted (pointer) key, value and finalizer",
                       "nStableInt: MstgToLlvmBitcode: makeStablePtr# needs a lifted (pointer) payload",
                       "nDerefInt: MstgToLlvmBitcode: deRefWeak# needs a lifted (pointer) weak cell",
                       "nForkUnknown: MstgToLlvmBitcode: fork# needs a known function action",
                       "(Just RtsDelay,Just 2,Just 0)", "(Just RtsMkWeak,Just 4,Just 1)", "(Nothing,Nothing,Nothing)",
                       "TIMESPEC: [(0,0),(0,0),(0,999000),(0,200000000),(1,500000000)]",
                       "WEAKCELL: (24,[Nothing,Just 0,Just 8,Just 16,Nothing])", "unknown RTS hook primop: bogus#"): self.assertIn(needle, p)
        bad = self.work / "trunc.bc"; bad.write_bytes((self.work / "delay.bc").read_bytes()[:64])
        self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all")
        self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
if __name__ == "__main__": unittest.main()
