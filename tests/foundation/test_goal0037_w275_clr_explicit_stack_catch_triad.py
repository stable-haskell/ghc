#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s7b triad (INV-QUAL-007): CLR explicit Haskell stack catch#.

Regression: catch# surfaced no pending throwTo# at safe points, unmask never
unmasked, mask exit dropped queued payloads on raise, oracle frames were
counters with no leak audit, mask/unmask pure arms returned structs not
carriers. Positive (+): JSTG -> CilSimOracle 77/77/55/77/77/7, no IThrow.
Negative (-): arity refusals; empty-pop and leaked-frame oracle failures."""
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def find_ghc():
    try: cached_javac()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", ""); hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return env if env and Path(env).is_file() else (hits[0] if hits else shutil.which("ghc"))
PROBE_HS = r"""{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Data.List (isInfixOf, isSuffixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hSetBuffering, stderr, stdout, BufferMode (LineBuffering))
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000)
import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import qualified GhcClrRtsGen as Rts
import Jstg.Ast
import qualified JstgToCil as CLR
import PeCliVerifier (verifyDll)
import Data.IORef ( modifyIORef', newIORef, readIORef)
gIdent n = AstIdent BindingEntity (Just "w275") (Just "Parity") "v" n Nothing Nothing
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)
intBinder n o = AstBinder (lIdent n o) [AstRep "int"] Nothing
objBinder n o = AstBinder (lIdent n o) [AstRep "lifted"] Nothing
stateBinder n o = AstBinder (lIdent n o) [AstRep "unlifted"] Nothing
intArg k = AstLitArg (NumberLiteral "int" (show k))
nullState = AstLitArg NullAddrLiteral
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing
cIdent n = AstIdent ConstructorEntity (Just "w275") (Just "Parity") "d" n Nothing Nothing
tIdent n = AstIdent TyconEntity (Just "w275") (Just "Parity") "t" n Nothing Nothing
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")
conExpr c args = AstCon (cIdent c) args []
multiCase scrut nm o lanes body = AstCase scrut (stateBinder nm o) (MultiAlt (fromIntegral (length lanes))) [AstAlt DefaultAlt lanes body]
pairLit k o = AstLet False [AstBind (intBinder "z" o) (AstClosure "reentrant" "dont-care" [] [] (AstLit (NumberLiteral "int" (show k))) Nothing Nothing)] (conExpr "(#,#)" [AstLitArg NullAddrLiteral, AstVar (lIdent "z" o)])
funB nm o frees params body = AstBind (AstBinder (lIdent nm o) [AstRep "lifted"] Nothing) (AstClosure "reentrant" "current" frees params body (Just [AstRep "lifted"]) Nothing)
throwerB = funB "thrower" 1000 [] [stateBinder "s" 1003] body
  where body = multiCase (primOpR "myThreadId#" [nullState] ["lifted"]) "a" 1004 [stateBinder "s2" 1005, objBinder "tid" 1006]
          (multiCase (primOpR "killThread#" [AstVar (lIdent "tid" 1006), intArg 77, nullState] ["lifted"]) "b" 1007 [stateBinder "s3" 1008, objBinder "u" 1009] (pairLit 0 1010))
enqRaiseB = funB "enqRaise" 1090 [] [stateBinder "s" 1091] body
  where body = multiCase (primOpR "myThreadId#" [nullState] ["lifted"]) "a" 1092 [stateBinder "s2" 1093, objBinder "tid" 1094]
          (multiCase (primOpR "killThread#" [AstVar (lIdent "tid" 1094), intArg 77, nullState] ["lifted"]) "b" 1095 [stateBinder "s3" 1096, objBinder "u" 1097]
            (primOpR "raise#" [intArg 55] ["lifted"]))
pure7B = funB "pure7" 1011 [] [stateBinder "s" 1012] (pairLit 7 1013)
hdlEB = funB "hdlE" 1020 [] [objBinder "e" 1021, stateBinder "s" 1022] (conExpr "(#,#)" [AstLitArg NullAddrLiteral, AstVar (lIdent "e" 1021)])
hdl0B = funB "hdl0" 1030 [] [objBinder "e" 1031, stateBinder "s" 1032] (pairLit 0 1033)
hdl55B = funB "hdl55" 1065 [] [objBinder "e" 1066, stateBinder "s" 1067] (pairLit 55 1068)
catchE a h = primOpR "catch#" [AstVar a, AstVar h, nullState] ["lifted"]
maskE a = primOpR "maskAsyncExceptions#" [AstVar a, nullState] ["lifted"]
unmaskE a = primOpR "unmaskAsyncExceptions#" [AstVar a, nullState] ["lifted"]
vOf o = AstVar (lIdent "v" o)
fin o = primOpR "+#" [vOf o, intArg 0] ["int"]
seqThrower o body = multiCase (primOpR "runRW#" [AstVar (lIdent "thrower" 1000), nullState] ["lifted"]) "seq" o [stateBinder "ss" (o+1), intBinder "sv" (o+2)] body
catchFin a o = multiCase (catchE a (lIdent "hdlE" 1020)) "st" o [stateBinder "s1" (o+1), intBinder "v" (o+2)] (fin (o+2))
mkDoc nm binds body = AstDoc "2.2-draft" "w275" "Parity" [] [AstBindGroup False [AstBind (topBinder nm) rhs]] [tupDecl] [] []
  where rhs = AstClosure "reentrant" "current" [] [] (AstLet False binds body) (Just [AstRep "int"]) Nothing
miniDoc nm prim args = AstDoc "2.2-draft" "w275" "Parity" [] [AstBindGroup False [AstBind (topBinder nm) rhs]] [] [] []
  where rhs = AstClosure "reentrant" "current" [] [] (primOpR prim args ["lifted"]) (Just [AstRep "lifted"]) Nothing
docCatchEntry = mkDoc "w275CatchEntry" [throwerB, pure7B, hdlEB] (seqThrower 1040 (catchFin (lIdent "pure7" 1011) 1050))
enq7B = funB "enq7" 1160 [] [stateBinder "s" 1161] body7
  where body7 = multiCase (primOpR "myThreadId#" [nullState] ["lifted"]) "a" 1162 [stateBinder "s2" 1163, objBinder "tid" 1164]
          (multiCase (primOpR "killThread#" [AstVar (lIdent "tid" 1164), intArg 77, nullState] ["lifted"]) "b" 1165 [stateBinder "s3" 1166, objBinder "u" 1167] (pairLit 7 1168))
catcherB = funB "catcher" 1060 [lIdent "enq7" 1160, lIdent "hdl55" 1065] [stateBinder "s" 1061] (catchE (lIdent "enq7" 1160) (lIdent "hdl55" 1065))
unmaskActB = funB "unmaskAct" 1070 [lIdent "catcher" 1060] [stateBinder "s" 1071] (unmaskE (lIdent "catcher" 1060))
unmaskPureB = funB "unmaskAct" 1070 [lIdent "pure7" 1011] [stateBinder "s" 1071] (unmaskE (lIdent "pure7" 1011))
maskedActB = funB "maskedAct" 1080 [lIdent "unmaskAct" 1070] [stateBinder "s" 1081] (maskE (lIdent "unmaskAct" 1070))
docUnmaskInner = mkDoc "w275UnmaskInner" [enq7B, hdlEB, hdl55B, catcherB, unmaskActB, maskedActB] (catchFin (lIdent "maskedAct" 1080) 1120)
docUnmaskEntry = mkDoc "w275UnmaskEntry" [throwerB, pure7B, hdlEB, unmaskPureB] (seqThrower 1110 (catchFin (lIdent "unmaskAct" 1070) 1120))
maskedThrowerB = funB "maskedAct" 1080 [lIdent "thrower" 1000] [stateBinder "s" 1081] (maskE (lIdent "thrower" 1000))
docMaskKill = mkDoc "w275MaskKill" [throwerB, hdlEB, maskedThrowerB] (catchFin (lIdent "maskedAct" 1080) 1130)
maskedRaiseB = funB "maskedAct" 1080 [lIdent "enqRaise" 1090] [stateBinder "s" 1081] (maskE (lIdent "enqRaise" 1090))
maskedPureB = funB "maskedAct" 1080 [lIdent "pure7" 1011] [stateBinder "s" 1081] (maskE (lIdent "pure7" 1011))
docMaskPure = mkDoc "w275MaskPure" [pure7B, hdlEB, maskedPureB] (catchFin (lIdent "maskedAct" 1080) 1190)
docMaskSurvive = mkDoc "w275MaskSurvive" [enqRaiseB, hdl0B, pure7B, hdlEB, maskedRaiseB] (multiCase (catchE (lIdent "maskedAct" 1080) (lIdent "hdl0" 1030)) "st" 1140 [stateBinder "s1" 1141, intBinder "v1" 1142] (multiCase (catchE (lIdent "pure7" 1011) (lIdent "hdlE" 1020)) "st" 1150 [stateBinder "s2" 1151, intBinder "v" 1152] (fin 1152)))
report ref nm ok detail = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W275 " ++ nm ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
expectVal ref nm want res = report ref nm (res == Right want) (show res)
expectLeftSub ref nm sub res = case res of { Left e -> report ref nm (sub `isInfixOf` e) e; Right v -> report ref nm False (show v) }
evalDoc ref nm want doc entry = case CLR.lowerDoc doc of { Left e -> report ref nm False ("lower: " ++ e); Right asm -> case writeDll asm of { Left e -> report ref nm False ("write: " ++ e); Right bs -> case verifyDll bs of { Left e -> report ref nm False ("verify: " ++ e); Right _ -> expectVal ref nm want (evalMethod bs entry []) } } }
codeInstrs asm = case asm of CilAssembly _ _ defs _ -> [i | d <- defs, "$Code" `isSuffixOf` tdName d, m <- tdMethods d, i <- metBody m]
hasCall nm asm = any (\i -> case i of { ICall cs -> csMethod cs == nm; _ -> False }) (codeInstrs asm)
hasThrow asm = any (\i -> case i of { IThrow -> True; _ -> False }) (codeInstrs asm)
catchRef = CilTypeRef Nothing Rts.rtsAssemblyName "CatchFrame"
maskRef = CilTypeRef Nothing Rts.rtsAssemblyName "MaskFrame"
csCatchPush = CallSite catchRef "CatchPush" False [] TVoid []
csCatchPop = CallSite catchRef "CatchPop" False [] TVoid []
csMaskPush = CallSite maskRef "MaskPush" False [] TVoid []
csMaskPop = CallSite maskRef "MaskPop" False [] TObject []
mkM n body = CilMethod n TInt64 [] True True False True [] Nothing body Nothing False
handAsm = CilAssembly "w275hand" version0000 (Rts.rtsTypeDefs ++ [CilTypeDef Rts.rtsAssemblyName "W275Code" True True False sysObject [] [mCatchPop, mMaskPop, mCatchPushOnly, mMaskPushOnly]]) Nothing
mCatchPop = mkM "CatchPopOnly" [ICall csCatchPop, ILdcI8 1, IRet]
mMaskPop = mkM "MaskPopOnly" [ICall csMaskPop, IPop, ILdcI8 1, IRet]
mCatchPushOnly = mkM "CatchPushOnly" [ICall csCatchPush, ILdcI8 1, IRet]
mMaskPushOnly = mkM "MaskPushOnly" [ICall csMaskPush, ILdcI8 1, IRet]
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  mapM_ (\(nm, want, doc, entry) -> evalDoc ref nm want doc entry)
    [ ("r-mask-kill-77", VInt 77, docMaskKill, "w275MaskKill"), ("r-catch-entry-77", VInt 77, docCatchEntry, "w275CatchEntry"), ("r-unmask-inner-55", VInt 55, docUnmaskInner, "w275UnmaskInner"), ("r-unmask-entry-77", VInt 77, docUnmaskEntry, "w275UnmaskEntry"), ("r-mask-survive-77", VInt 77, docMaskSurvive, "w275MaskSurvive"), ("r-mask-pure-7", VInt 7, docMaskPure, "w275MaskPure") ]
  case CLR.lowerDoc docUnmaskEntry of { Left e -> report ref "p-structural-unmask" False e; Right asm -> report ref "p-structural-unmask" (hasCall "MaskDepth" asm && hasCall "MaskPush" asm && hasCall "MaskPop" asm && hasCall "CatchPush" asm && not (hasThrow asm)) "sites/no-throw" }
  expectLeftSub ref "n-catch-arity" "primop arity mismatch: catch#" (CLR.lowerDoc (miniDoc "w275Neg1" "catch#" [intArg 1]))
  expectLeftSub ref "n-unmask-arity" "primop arity mismatch: unmaskAsyncExceptions#" (CLR.lowerDoc (miniDoc "w275Neg2" "unmaskAsyncExceptions#" []))
  expectLeftSub ref "n-mask-arity" "primop arity mismatch: maskAsyncExceptions#" (CLR.lowerDoc (miniDoc "w275Neg3" "maskAsyncExceptions#" []))
  case writeDll handAsm of { Left e -> report ref "n-hand-dll" False e; Right bs -> mapM_ (\(nm, sub, mth) -> expectLeftSub ref nm sub (evalMethod bs mth [])) [ ("n-catchpop-empty", "no catch frame", "CatchPopOnly"), ("n-maskpop-empty", "no mask frame", "MaskPopOnly"), ("n-catchpush-unbalanced", "unbalanced explicit Haskell stack", "CatchPushOnly"), ("n-maskpush-unbalanced", "unbalanced explicit Haskell stack", "MaskPushOnly") ] }
  fails <- readIORef ref; putStrLn ("W275 SUMMARY failures=" ++ show fails)
  if fails /= 0 then hPutStrLn stderr "w275-probe: FAILURES" >> exitFailure else return ()
"""
EXPECTED = ["r-mask-kill-77", "r-catch-entry-77", "r-unmask-inner-55", "r-unmask-entry-77", "r-mask-survive-77", "r-mask-pure-7", "p-structural-unmask", "n-catch-arity", "n-unmask-arity", "n-mask-arity", "n-catchpop-empty", "n-maskpop-empty", "n-catchpush-unbalanced", "n-maskpush-unbalanced"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_explicit_stack_wiring(self):
        src = (CLR / "JstgToCil.hs").read_text(encoding="utf-8") + (CLR / "CilSimOracle.hs").read_text(encoding="utf-8")
        for n in ("peekPending ::", "unmask$pop", "catch$run", "catch$after", "mask$keep", "Note [Explicit-Stack Async Delivery]", "rtsCatchStack", "rtsMaskStack", "unbalanced explicit Haskell stack", "pairBoxed [ILdLoc r, ILdFld valueTuple2Item2]"):
            with self.subTest(needle=n): self.assertIn(n, src)
        self.assertNotIn("IBrFalse noExn\n                , ILdLoc r, IBr done, ILabel noExn", src); self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "JstgToCil.hs", CLR / "CilSimOracle.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275s7b-")); (cls.tmp / "obj").mkdir()
        probe = cls.tmp / "W275Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file()); cls.bin = cls.tmp / "w275-probe"
        cls.build = _run([str(ghc), "--make", "-O0", *FLAGS, "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package", "containers", "-inative-hs/clr", "-inative-hs/jstg", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.bin)], cls.env, 900) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin)], cls.env, 300).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:])
        self.assertIn("W275 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W275 {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
if __name__ == "__main__":
    unittest.main()
