#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s10a: LLVM MutVar#/Array#/ByteArray# + explicit-stack catch# triad.
Regression: boxed Array# primops refused as unsupported; catch# frames were a
bare depth counter, no linked frame stack in IR.
Positive (+): array round-trip -> 43 (ptrEq*40 + sizeof 3), MutVar -> 42,
nested catch# -> inner 55; opt -passes=verify + llvm-bcanalyzer + clang run.
Negative (-): array/MutVar arity failures fail closed; corrupt .bc fails opt."""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
import test_mb_w168_llvm_suite35_triad as base
from test_mb_w168_llvm_suite35_triad import (LOWERER, ROOT, RUN_TIMEOUT,  # noqa: E402
    assert_pinned_ghc, disassemble, find_ghc, link_and_run_exit, run_capture)
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402
FIXTURE = r"""
intRep, liftedRep :: AstRep
intRep = AstRep "int"
liftedRep = AstRep "lifted"
opE :: String -> [AstArg] -> [AstRep] -> AstExpr
opE nm as reps = AstOp (PrimOp nm) as reps Nothing
tIdent :: String -> AstIdent
tIdent nm = AstIdent BindingEntity (Just "Test") (Just "Main") "" nm Nothing Nothing
sBind :: AstBinder
sBind = AstBinder (localIdent 70 "s") [] Nothing
sVar :: AstArg
sVar = AstVar (localIdent 70 "s")
funBind :: String -> [AstBinder] -> AstExpr -> AstBind
funBind nm bs body = AstBind (topBinder "Main" nm) (AstClosure "static" "" [] bs body (Just [intRep]) Nothing)
litB :: String -> AstArg
litB h = AstLitArg (StringLiteral h)
actThrow, h55, h66, actNest :: AstBind
actThrow = funBind "actThrow" [sBind] (opE "raiseIO#" [litB "626f6f6d", sVar] [intRep])
mkHandler :: String -> Integer -> AstBind
mkHandler nm n = funBind nm [AstBinder (localIdent 71 "e") [liftedRep] Nothing, sBind] (AstLit (NumberLiteral "int" (show n)))
h55 = mkHandler "h55" 55
h66 = mkHandler "h66" 66
catchE :: AstIdent -> AstIdent -> AstExpr
catchE act hdl = opE "catch#" [AstVar act, AstVar hdl, sVar] [intRep]
actNest = funBind "actNest" [sBind] (catchE (tIdent "actThrow") (tIdent "h55"))
arrBody, mvBody, badArr, badMv, badIdx :: AstExpr
arrBody =
  caseUnboxed liftedRep (AstLit (StringLiteral "62")) 84 $ \v ->
  caseUnboxed unliftedRep (opE "newArray#" [litInt 3, litB "61", sVar] [unliftedRep]) 80 $ \arr ->
  caseState0 (opE "writeArray#" [arr, litInt 1, v, sVar] []) 81 $ \_ ->
  caseUnboxed unliftedRep (opE "unsafeFreezeArray#" [arr, sVar] [unliftedRep]) 86 $ \farr ->
  caseUnboxed liftedRep (opE "indexArray#" [farr, litInt 1] [liftedRep]) 82 $ \el ->
  caseUnboxed intRep (opE "reallyUnsafePtrEquality#" [el, v] [intRep]) 85 $ \eq ->
  caseUnboxed intRep (opE "sizeofArray#" [farr] [intRep]) 83 $ \sz ->
  caseUnboxed intRep (opE "*#" [eq, litInt 40] [intRep]) 87 $ \prod ->
  opE "+#" [prod, sz] [intRep]
mvBody =
  caseUnboxed unliftedRep (opE "newMutVar#" [litInt 41, sVar] [unliftedRep]) 90 $ \cell ->
  caseState0 (opE "writeMutVar#" [cell, litInt 42, sVar] []) 91 $ \_ ->
  caseUnboxed intRep (opE "readMutVar#" [cell, sVar] [intRep]) 92 $ \val ->
  opE "+#" [val, litInt 0] [intRep]
badArr = opE "writeArray#" [sVar, litInt 1, sVar] []
badMv = opE "readMutVar#" [sVar] [intRep]
badIdx = opE "indexArray#" [sVar] [liftedRep]
wrap :: AstExpr -> AstExpr
wrap e = caseUnboxed intRep e 10 $ \v -> case v of { AstVar i -> AstApp i []; _ -> AstLit (NumberLiteral "int" "0") }
scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "array" -> Just (mkDoc "Main" [funBind "main" [sBind] (wrap arrBody)])
  "mutvar" -> Just (mkDoc "Main" [funBind "main" [sBind] (wrap mvBody)])
  "nested" -> Just (mkDoc "Main" [actThrow, actNest, h55, h66, funBind "main" [sBind] (wrap (catchE (tIdent "actNest") (tIdent "h66")))])
  "bad_array_arity" -> Just (mkDoc "Main" [funBind "main" [sBind] (wrap badArr)])
  "bad_mutvar_arity" -> Just (mkDoc "Main" [funBind "main" [sBind] (wrap badMv)])
  "bad_index_arity" -> Just (mkDoc "Main" [funBind "main" [sBind] (wrap badIdx)])
  _ -> Nothing
"""
PROBE_SRC = ("{-# OPTIONS_GHC -Wno-unused-top-binds -Wno-type-defaults #-}\n"
             + base.PROBE_SRC.split("newArr :: Integer -> AstExpr")[0] + FIXTURE
             + "\nlowerAndWrite" + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1])
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
SCEN = {"array": 43, "mutvar": 42, "nested": 55}
_state = {}
def tool(name):
    return base.llvm_tool(name)
def probe(test):
    if "bin" not in _state:
        o = tool("opt")
        if o: os.environ["LLVM_BIN"] = str(Path(o).parent)
        ghc = find_ghc(); assert_pinned_ghc(test, ghc)
        libs = sorted(Path("/nix/store").glob("*libiconv*/lib"))
        cur = os.environ.get("LIBRARY_PATH", "")
        if libs and str(libs[0]) not in cur.split(os.pathsep):
            os.environ["LIBRARY_PATH"] = str(libs[0]) + (os.pathsep + cur if cur else "")
        td = tempfile.TemporaryDirectory(prefix="w275-s10a-")
        test.addClassCleanup(td.cleanup)
        work = Path(td.name); src = work / "Probe.hs"; src.write_text(PROBE_SRC, encoding="utf-8")
        out = run_capture([ghc, "--make", "-O1", *STRICT, "-threaded", "-rtsopts", "-inative-hs/llvm",
                           "-inative-hs/jstg", "-main-is", "Main", str(src),
                           "-outputdir", str(work / "obj"), "-o", str(work / "probe")], 1500, cwd=ROOT)
        test.assertEqual(out.returncode, 0, (out.stderr or b"").decode(errors="ignore")[-3000:])
        _state.update(bin=str(work / "probe"), work=work)
    return _state["bin"], _state["work"]
def lower(test, scen):
    b, work = probe(test); od = work / scen; od.mkdir(exist_ok=True)
    return run_capture([b, scen, str(od)], RUN_TIMEOUT), od
class MutVarCatchTriad(unittest.TestCase):
    def test_regression_new_array_and_frames_wired(self):
        text = LOWERER.read_text(encoding="utf-8")
        for n in ('"newArray#" -> newArray', '"indexArray#" -> indexArray', '"unsafeFreezeArray#" -> freezeArray',
                  "exceptionFrameHeadName", "Note [Explicit Handler Frames]", "handlerFrameType",
                  "validateCellType t", "lowerArrayStore"):
            self.assertIn(n, text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        r, od = lower(self, "array")
        self.assertEqual(r.returncode, 0, (r.stderr or b"").decode(errors="ignore")[-1000:])
        self.assertTrue((od / "main.bc").is_file())
    def test_positive_runs_and_verifies(self):
        opt = tool("opt"); self.assertIsNotNone(opt); self.assertIsNotNone(tool("llvm-dis"))
        for scen, want in SCEN.items():
            r, od = lower(self, scen); self.assertEqual(r.returncode, 0, scen)
            v = run_capture([opt, "-passes=verify", "-disable-output", str(od / "main.bc")], RUN_TIMEOUT)
            self.assertEqual(v.returncode, 0, (v.stderr or b"").decode(errors="ignore")[-1000:])
            ana = tool("llvm-bcanalyzer")
            if ana:
                a = run_capture([ana, str(od / "main.bc")], RUN_TIMEOUT); self.assertEqual(a.returncode, 0, scen)
            got, _ = link_and_run_exit(self, od / "main.bc", od, scen); self.assertEqual(got, want, scen)
        txt = disassemble(self, (probe(self)[1] / "nested" / "main.bc"))
        self.assertIn("@mstg.exnFrameHead", txt); self.assertIn("alloca", txt)
    def test_negative_fail_closed(self):
        for scen in ("bad_array_arity", "bad_mutvar_arity", "bad_index_arity"):
            r, _ = lower(self, scen)
            self.assertNotEqual(r.returncode, 0, scen); self.assertIn(b"LOWER-LEFT", r.stderr or b"", scen)
        _, od = lower(self, "array"); bad = od / "corrupt.bc"; bad.write_bytes(b"BC garbage not bitcode")
        v = run_capture([tool("opt"), "-passes=verify", "-disable-output", str(bad)], RUN_TIMEOUT)
        self.assertNotEqual(v.returncode, 0)
if __name__ == "__main__":
    unittest.main()
