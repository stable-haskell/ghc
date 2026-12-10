#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s10d: LLVM catch#/throw# status-return triad.
Regression: catch# discarded its handler and raise# trapped always.
Positive (+): caught -> handler 99, clean -> 41, nested -> inner 55;
all pass opt -passes=verify + native clang run.
Negative (-): uncaught aborts nonzero; arity failures fail closed."""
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
funBind nm bs body = AstBind (topBinder "Main" nm)
  (AstClosure "static" "" [] bs body (Just [intRep]) Nothing)
throwBody :: AstExpr
throwBody = opE "raiseIO#" [AstLitArg (StringLiteral "626f6f6d"), sVar] [intRep]
actThrow, actOk, actNest, h99, h55, h66, hBad :: AstBind
actThrow = funBind "actThrow" [sBind] throwBody
actOk = funBind "actOk" [sBind] (opE "+#" [litInt 40, litInt 1] [intRep])
mkHandler :: String -> Integer -> AstBind
mkHandler nm n = funBind nm
  [AstBinder (localIdent 71 "e") [liftedRep] Nothing, sBind]
  (AstLit (NumberLiteral "int" (show n)))
h99 = mkHandler "h99" 99
h55 = mkHandler "h55" 55
h66 = mkHandler "h66" 66
catchE :: AstIdent -> AstIdent -> AstExpr
catchE act hdl = opE "catch#" [AstVar act, AstVar hdl, sVar] [intRep]
actNest = funBind "actNest" [sBind] (catchE (tIdent "actThrow") (tIdent "h55"))
hBad = funBind "hBad" [AstBinder (localIdent 71 "e") [liftedRep] Nothing]
  (AstLit (NumberLiteral "int" "3"))
mainDoc :: [AstBind] -> AstExpr -> AstDoc
mainDoc extra body = mkDoc "Main" (extra ++ [funBind "main" [sBind] body])
wrap :: AstExpr -> AstExpr
wrap e = caseUnboxed intRep e 10 $ \v -> case v of
  AstVar i -> AstApp i []
  _ -> AstLit (NumberLiteral "int" "0")
scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "caught" -> Just (mainDoc [actThrow, h99] (wrap (catchE (tIdent "actThrow") (tIdent "h99"))))
  "ok" -> Just (mainDoc [actOk, h99] (wrap (catchE (tIdent "actOk") (tIdent "h99"))))
  "nested" -> Just (mainDoc [actThrow, actNest, h55, h66] (wrap (catchE (tIdent "actNest") (tIdent "h66"))))
  "uncaught" -> Just (mainDoc [actThrow] (AstApp (tIdent "actThrow") [sVar]))
  "bad_catch_arity" -> Just (mainDoc [actThrow, h99]
    (wrap (opE "catch#" [AstVar (tIdent "actThrow"), sVar] [intRep])))
  "bad_handler_arity" -> Just (mainDoc [actThrow, hBad] (wrap (catchE (tIdent "actThrow") (tIdent "hBad"))))
  "bad_raise_arity" -> Just (mainDoc [funBind "actBad" [sBind] (opE "raiseIO#" [] [intRep]), h99]
    (wrap (catchE (tIdent "actBad") (tIdent "h99"))))
  _ -> Nothing
"""
PROBE_SRC = ("{-# OPTIONS_GHC -Wno-unused-top-binds -Wno-type-defaults #-}\n"
             + base.PROBE_SRC.split("newArr :: Integer -> AstExpr")[0] + FIXTURE
             + "\nlowerAndWrite" + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1])
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
SCEN = {"caught": 99, "ok": 41, "nested": 55}
_state = {}

def tool(name):
    return base.llvm_tool(name)

def probe(test):
    if "bin" not in _state:
        o = tool("opt")
        if o:
            os.environ["LLVM_BIN"] = str(Path(o).parent)
        ghc = find_ghc(); assert_pinned_ghc(test, ghc)
        libs = sorted(Path("/nix/store").glob("*libiconv*/lib"))
        cur = os.environ.get("LIBRARY_PATH", "")
        if libs and str(libs[0]) not in cur.split(os.pathsep):
            os.environ["LIBRARY_PATH"] = str(libs[0]) + (os.pathsep + cur if cur else "")
        td = tempfile.TemporaryDirectory(prefix="w273-s10d-")
        test.addClassCleanup(td.cleanup)
        work = Path(td.name); src = work / "Probe.hs"
        src.write_text(PROBE_SRC, encoding="utf-8")
        out = run_capture([ghc, "--make", "-O1", *STRICT, "-threaded", "-rtsopts",
                           "-inative-hs/llvm", "-inative-hs/jstg", "-main-is", "Main",
                           str(src), "-outputdir", str(work / "obj"),
                           "-o", str(work / "probe")], 1500, cwd=ROOT)
        test.assertEqual(out.returncode, 0, (out.stderr or b"").decode(errors="ignore")[-3000:])
        _state.update(bin=str(work / "probe"), work=work)
    return _state["bin"], _state["work"]

def lower(test, scen):
    b, work = probe(test); od = work / scen; od.mkdir(exist_ok=True)
    return run_capture([b, scen, str(od)], RUN_TIMEOUT), od

class ExnTriad(unittest.TestCase):
    def test_regression_handler_wired(self):
        text = LOWERER.read_text(encoding="utf-8")
        for n in ("exceptionGlobalName", "exceptionDepthName",
                  "Note [Status-Return Exception Lowering]", '"throw#" -> raisePrim'):
            self.assertIn(n, text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        r, od = lower(self, "caught")
        self.assertEqual(r.returncode, 0, (r.stderr or b"").decode(errors="ignore")[-1000:])
        self.assertTrue((od / "main.bc").is_file())

    def test_positive_runs_and_verifies(self):
        opt, dis = tool("opt"), tool("llvm-dis")
        self.assertIsNotNone(opt); self.assertIsNotNone(dis)
        for scen, want in SCEN.items():
            r, od = lower(self, scen)
            self.assertEqual(r.returncode, 0, scen)
            v = run_capture([opt, "-passes=verify", "-disable-output",
                             str(od / "main.bc")], RUN_TIMEOUT)
            self.assertEqual(v.returncode, 0, (v.stderr or b"").decode(errors="ignore")[-1000:])
            got, _ = link_and_run_exit(self, od / "main.bc", od, scen)
            self.assertEqual(got, want, scen)
            txt = disassemble(self, od / "main.bc")
            self.assertIn("@mstg.exception", txt); self.assertIn("phi", txt)

    def test_negative_fail_closed(self):
        for scen in ("bad_catch_arity", "bad_handler_arity", "bad_raise_arity"):
            r, _ = lower(self, scen)
            self.assertNotEqual(r.returncode, 0, scen)
            self.assertIn(b"LOWER-LEFT", r.stderr or b"", scen)
        r, od = lower(self, "uncaught")
        self.assertEqual(r.returncode, 0, (r.stderr or b"").decode(errors="ignore")[-1000:])
        got, _ = link_and_run_exit(self, od / "main.bc", od, "uncaught")
        self.assertNotEqual(got, 0)

if __name__ == "__main__":
    unittest.main()
