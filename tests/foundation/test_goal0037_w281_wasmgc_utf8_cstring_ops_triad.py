#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w281-s9a triad (INV-QUAL-007): WasmGC static CString#/Addr#
segments, indexCharOffAddr# and UTF-8 write primitives.
Regression: indexCharOffAddr# on a StringLit segment refused before.
(+): constant-offset static read folds to byte 195; dynamic-offset read
over a case-bound segment returns 169; mutableByteArrayContents# +
plusAddr# + writeWord8OffAddr# UTF-8 write/readback returns 65;
plusAddr# offset read returns 195. All verified + wasmtime-run.
(-): write to a direct static segment, externref Addr# index/plusAddr,
malformed hex all refuse; out-of-range static read traps in wasmtime."""
from __future__ import annotations
import glob, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-threaded", "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package",
         "containers", "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg", "-main-is", "Main"]
PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import System.Environment (getArgs)
import qualified Data.ByteString as BS
import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst (Instr (..), WasmModule (..), WasmFunc (..))
import WasmGcBinaryWriter (writeWasmDeterministic)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
intR = MstgRep "int"; addrR = MstgRep "addr"; unlR = MstgRep "unlifted"
gV n = MstgIdent (Just "wo37") (Just "W281") "v" n Nothing Nothing
lR n o r = MstgBinder (localIdent n o) [r] Nothing
cB n o = MstgBinder (localIdent n o) [addrR] Nothing
num :: Integer -> MstgArg; num n = MLitArg (NumberLit "int" (show n)); var = MVarArg
stateV = MstgIdent (Just "ghc-prim") (Just "GHC.Prim") "v" "realWorld#" Nothing Nothing
seg = MLitArg (StringLit "68c3a900")
prim name args res = MOp (MPrimOp name) args res Nothing
idxC a o = prim "indexCharOffAddr#" [a, o] [intR]
gFnRes n res args body = MstgBind (MstgBinder (gV n) [intR] Nothing) (MClosure "updatable" "dont-care" [] args body (Just res) Nothing)
modOf binds = MstgModule { mstgUnit = "wo37", mstgName = "W281", mstgTarget = "wasmgc", mstgJstgVersion = mstgVersion, mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = [], mstgItems = map (MBindGroup False . (: [])) binds }
foldMain = gFnRes "main" [intR] [] (idxC seg (num 1))
dynMain = gFnRes "main" [intR] [lR "off" 1 intR]
  (MCase (MLit (StringLit "68c3a900")) (cB "a1" 1) MPolyAlt [MstgAlt MDefaultAlt [] (idxC (var (localIdent "a1" 1)) (var (localIdent "off" 1)))])
let1 n o r rhs body = MLet False [MstgBind (lR n o r) rhs] body
utf8Body = let1 "arr" 1 unlR (MThunk (prim "newByteArray#" [num 4, var stateV] [unlR]))
  (let1 "a" 2 addrR (MThunk (prim "mutableByteArrayContents#" [var (localIdent "arr" 1)] [addrR]))
  (let1 "a1" 3 addrR (MThunk (prim "plusAddr#" [var (localIdent "a" 2), num 1] [addrR]))
  (let1 "s1" 4 intR (MThunk (prim "writeWord8OffAddr#" [var (localIdent "a1" 3), num 0, num 65, var stateV] [intR]))
  (prim "indexWord8OffAddr#" [var (localIdent "a" 2), num 1] [intR]))))
utf8Main = gFnRes "main" [intR] [] utf8Body
plusBody = let1 "p" 1 addrR (MThunk (prim "plusAddr#" [seg, num 1] [addrR])) (idxC (var (localIdent "p" 1)) (num 0))
plusMain = gFnRes "main" [intR] [] plusBody
oobMain = gFnRes "main" [intR] [] (idxC seg (num 9))
negWriteStatic = gFnRes "main" [intR] [] (prim "writeWord8OffAddr#" [seg, num 0, num 65, var stateV] [intR])
negExternIdx = gFnRes "main" [intR] [lR "a1" 1 addrR, lR "o1" 2 intR] (idxC (var (localIdent "a1" 1)) (var (localIdent "o1" 2)))
negExternPlus = gFnRes "main" [intR] [lR "a1" 1 addrR, lR "o1" 2 intR] (prim "plusAddr#" [var (localIdent "a1" 1), var (localIdent "o1" 2)] [addrR])
negBadHex = gFnRes "main" [intR] [] (idxC (MLitArg (StringLit "zz")) (num 0))
built binds = case compileModule wasmGcProfile (modOf binds) (gV "main") of
  Left e -> Left e; Right wm -> case (verifyWasmModule wm, writeWasmDeterministic wm) of
    (Right _, Right bs) -> case verifyWasmGcBytes bs of { Right _ -> Right (wm, bs); Left e -> Left e }
    (Left e, _) -> Left e; (_, Left e) -> Left e
check name binds ok = case built binds of
  Right (wm, _) | ok wm -> putStrLn ("PASS " ++ name)
  other -> putStrLn ("FAIL " ++ name ++ ": " ++ either id (const "shape") other)
refuse name binds = case built binds of
  Left _ -> putStrLn ("PASS " ++ name); Right _ -> putStrLn ("FAIL " ++ name ++ ": compiled")
hasConst n wm = any (\(WasmFunc _ _ body _) -> I_I64Const n `elem` body) (wmFuncs wm)
main = do
  (outDir : _) <- getArgs
  mapM_ (\(f, b) -> case built [b] of { Right (_, bs) -> BS.writeFile (outDir ++ "/" ++ f) bs; Left e -> putStrLn ("FAIL write " ++ f ++ ": " ++ e) })
    [("fold.wasm", foldMain), ("dyn.wasm", dynMain), ("utf8.wasm", utf8Main), ("plus.wasm", plusMain), ("oob.wasm", oobMain)]
  check "regression/static-fold-index" [foldMain] (hasConst 195)
  check "positive/dynamic-static-index" [dynMain] (const True)
  check "positive/utf8-write-readback" [utf8Main] (const True)
  check "positive/plusaddr-offset-read" [plusMain] (const True)
  refuse "negative/write-static-segment" [negWriteStatic]
  refuse "negative/extern-addr-index" [negExternIdx]
  refuse "negative/extern-plusaddr" [negExternPlus]
  refuse "negative/malformed-hex" [negBadHex]
'''
class W281Utf8CStringTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which("ghc")
        if cls.ghc is None: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281-"); td = Path(cls.tmp.name)
        (td / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [cls.ghc, "--make", *FLAGS, "-outputdir", str(td / "obj"), "-o", str(td / "probe"), str(td / "Probe.hs")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        if proc.returncode != 0: raise AssertionError("probe build failed:\n" + proc.stderr[-4000:])
        cls.out = subprocess.run([str(td / "probe"), str(td)], capture_output=True, text=True, timeout=300)
        cls.td = td
    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()
    def test_probe_legs(self) -> None:
        legs = ("regression/static-fold-index", "positive/dynamic-static-index", "positive/utf8-write-readback",
                "positive/plusaddr-offset-read", "negative/write-static-segment", "negative/extern-addr-index",
                "negative/extern-plusaddr", "negative/malformed-hex")
        for leg in legs:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.out.stdout, self.out.stdout + self.out.stderr)
        self.assertNotIn("FAIL ", self.out.stdout)
    def test_wasmtime_execution(self) -> None:
        cands = sorted(glob.glob("/nix/store/*wasmtime*/bin/wasmtime"))
        tool = shutil.which("wasmtime") or (cands[0] if cands else None)
        if tool is None: self.skipTest("wasmtime not on PATH")
        def run(f, *a):
            return subprocess.run([tool, "run", "-W", "gc=y,function-references=y,tail-call=y", "--invoke", "main", str(self.td / f), *a],
                                  capture_output=True, text=True, timeout=300)
        for f, args, want in (("fold.wasm", (), "195"), ("dyn.wasm", ("2",), "169"), ("utf8.wasm", (), "65"), ("plus.wasm", (), "195")):
            r = run(f, *args)
            self.assertEqual(r.returncode, 0, f + r.stderr)
            self.assertIn(want, r.stdout)
        c = subprocess.run([tool, "compile", "-W", "gc=y,function-references=y,tail-call=y", "-o", str(self.td / "x.cwasm"), str(self.td / "utf8.wasm")],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(c.returncode, 0, c.stderr)
        self.assertNotEqual(run("oob.wasm").returncode, 0)
if __name__ == "__main__": unittest.main()
