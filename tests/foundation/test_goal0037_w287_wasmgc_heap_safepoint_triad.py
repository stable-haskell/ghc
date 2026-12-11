#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w287-g12: WasmGC array/cast/throw-tag gates, exn dispatch
and safepoint decode admission triad.
Regression: array/cast/null/throw uses naming struct, function,
out-of-range or undeclared types/tags passed (no gate existed); an
empty try_table and a duplicate-arm cast dispatch admitted; a
safepoint table with duplicate ids/slots, out-of-range slots, or an
unspilled underflow frame decoded Right.
Positive (+): valid array/cast/throw uses, the canonical probe under
all three gates, non-empty try decode, distinct-arm dispatch,
in-range throw tags, a well-formed safepoint round-trip, and polled
backedges all admit. Negative (-): every malformed shape, nested or
on the wire, refuses fail-closed. Harness links the real owned
modules; a temp cabal package also builds them -Wall -Werror."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w287g12/harness"
FILES = ("WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcAbiImport.hs", "WasmGcExnDispatch.hs", "WasmGcRtsSafepoint.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs", "WasmGcHeapLowering.hs")
HARNESS = r'''
module Main (main) where
import Data.Word (Word32)
import qualified Data.ByteString as BS
import WasmGcAst
import WasmGcHeapLowering
import qualified WasmGcExnDispatch as D
import WasmGcRtsSafepoint
e2s :: Either String () -> String; e2s (Left e) = "Left " ++ e; e2s (Right ()) = "Right ok"
flat :: [SubType]; flat = flattenTypes [closureRecGroup, RecGroup [SubType True [] (CT_Array (FieldType True (ST_Val VT_I32)))]]
arrIdx :: Word32; arrIdx = 5
modOf :: [Instr] -> WasmModule
modOf body = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] body "f"], wmGlobals = [], wmTags = [WasmTag tailSigIdx] }
tryDec :: D.TryTable -> String
tryDec t = case D.decodeTryTableAt 8 2 3 (BS.pack (D.encodeTryTable t)) 0 of
  Left e -> "Left " ++ e; Right (t', _) -> "Right " ++ show (D.ttCatches t')
decTab :: SafepointTable -> String
decTab t = case decodeSafepointTable (BS.pack (encodeSafepointTable t)) of
  Left e -> "Left " ++ e; Right t' -> "Right " ++ show (length (stFrames t') + length (stPolls t'))
gf :: Word32 -> StackFrame; gf i = StackFrame i FrUpdate [1] 0 True
main :: IO ()
main = mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
  [ ("arr-on-struct", e2s (checkArrayAccess flat (modOf [I_ArrayNew conStructIdx])))
  , ("throw-notag", e2s (checkThrowTags ((modOf [I_Throw 0]) { wmTags = [] })))
  , ("cast-oob", e2s (checkCastIndices flat (modOf [I_RefCast (RefType False (HT_Var 99))])))
  , ("exn-empty-try", tryDec (D.TryTable D.TryNoResult []))
  , ("exn-dup-arm", e2s (D.checkCastDispatch 8 3 (D.CastDispatch 1 [D.CastArm 2 0, D.CastArm 2 1] 2)))
  , ("sp-dup-frame", decTab (SafepointTable [PollPoint 0 16] [gf 7, gf 7]))
  , ("sp-dup-poll", decTab (SafepointTable [PollPoint 0 16, PollPoint 0 32] [gf 1]))
  , ("arr-good", e2s (checkArrayAccess flat (modOf [I_ArrayNew arrIdx, I_ArrayGetS arrIdx, I_ArraySet arrIdx])))
  , ("cast-good", e2s (checkCastIndices flat (modOf [I_RefTest (RefType True HT_Any), I_BrOnCast 0 (RefType True HT_Any) (RefType False (HT_Var arrIdx))])))
  , ("throw-good", e2s (checkThrowTags (modOf [I_Throw 0, I_TryTable BT_Empty [CatchTag 0 0, CatchAll 1] [I_Throw 0]])))
  , ("probe-gates", e2s (checkArrayAccess flat probeHeapModule >> checkCastIndices flat probeHeapModule >> checkThrowTags probeHeapModule))
  , ("exn-good-try", tryDec (D.TryTable D.TryNoResult [D.CatchTag 0 0, D.CatchAll 1]))
  , ("exn-good-dispatch", e2s (D.checkCastDispatch 8 3 (D.CastDispatch 1 [D.CastArm 2 0, D.CastArm 3 1] 2)))
  , ("exn-throwtag-ok", e2s (D.checkThrowTag 2 1))
  , ("sp-good", decTab (SafepointTable [PollPoint 0 16] [gf 1, StackFrame 2 FrCatch [3] 1 True]))
  , ("sp-loopolls-good", e2s (checkLoopPolls [PollPoint 4 100] [LoopEdge 4 True]))
  , ("arr-oob", e2s (checkArrayAccess flat (modOf [I_ArrayGet 99])))
  , ("arr-on-func", e2s (checkArrayAccess flat (modOf [I_ArraySet tailSigIdx])))
  , ("arr-nested-bad", e2s (checkArrayAccess flat (modOf [I_Block BT_Empty [I_ArrayNewDefault conStructIdx]])))
  , ("cast-null-oob", e2s (checkCastIndices flat (modOf [I_RefNull (HT_Var 42)])))
  , ("throw-oob", e2s (checkThrowTags (modOf [I_Throw 7])))
  , ("catch-oob", e2s (checkThrowTags (modOf [I_TryTable BT_Empty [CatchTagRef 3 0] []])))
  , ("exn-throwtag-oob", e2s (D.checkThrowTag 2 5))
  , ("exn-throw-decode-oob", case D.decodeThrowAt 2 (BS.pack (D.encodeThrow 5)) 0 of Left e -> "Left " ++ e; Right _ -> "Right bad")
  , ("sp-bigslot", decTab (SafepointTable [] [StackFrame 1 FrUpdate [9999] 0 True]))
  , ("sp-dupslot", decTab (SafepointTable [] [StackFrame 1 FrUpdate [3, 3] 0 True]))
  , ("sp-unspilled-underflow", decTab (SafepointTable [] [StackFrame 1 FrUnderflow [] 0 False]))
  , ("sp-loopolls-missing", e2s (checkLoopPolls [] [LoopEdge 4 True]))
  ]
'''
def run(cmd, cwd, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=900, env=env)
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def build_harness(work: Path) -> Path:
    ghc = shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [W / n for n in FILES] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); src = work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers".split() for x in ("-package", p)]
    proc = run([ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, f"-i{W}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"), str(src)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def cabal_build(work: Path) -> None:
    cabal = shutil.which("cabal"); assert cabal, "cabal not on PATH"
    src = work / "cabal-src"; src.mkdir(parents=True, exist_ok=True)
    for n in FILES: shutil.copy(W / n, src / n)
    mods = ", ".join(n[:-3] for n in FILES)
    (src / "w287g12.cabal").write_text("cabal-version: 3.0\nname: w287g12\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
      f"library\n  exposed-modules: {mods}\n  hs-source-dirs: .\n"
      "  ghc-options: " + " ".join(FLAGS) + "\n  build-depends: base, bytestring, containers\n  default-language: Haskell2010\n", encoding="utf-8")
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:w287g12", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class HeapSafepointTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287g12-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        proc = run([str(cls.bin)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_malformed_shapes_refused(self) -> None:
        o = self.out
        for key in ("arr-on-struct", "throw-notag", "cast-oob"):
            self.assertTrue(o[key].startswith("Left heap-lowering: "), key + ": " + o[key])
        self.assertIn("array access on struct type", o["arr-on-struct"])
        self.assertIn("throw tag index out of range", o["throw-notag"])
        self.assertIn("cast heap type index out of range", o["cast-oob"])
        self.assertTrue(o["exn-empty-try"].startswith("Left exn-dispatch: "), o["exn-empty-try"])
        self.assertIn("unbalanced try_table", o["exn-empty-try"])
        self.assertIn("duplicate dispatch arm type", o["exn-dup-arm"])
        self.assertIn("duplicate frame id", o["sp-dup-frame"]); self.assertIn("duplicate poll loop id", o["sp-dup-poll"])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_valid_uses_admit(self) -> None:
        o = self.out
        for key in ("arr-good", "cast-good", "throw-good", "probe-gates", "exn-good-dispatch", "exn-throwtag-ok", "sp-loopolls-good"):
            self.assertEqual(o[key], "Right ok", key)
        self.assertEqual(o["exn-good-try"], "Right [CatchTag 0 0,CatchAll 1]")
        self.assertEqual(o["sp-good"], "Right 3")
    def test_3_negative_malformed_inputs_fail_closed(self) -> None:
        o = self.out
        for key in ("arr-oob", "arr-on-func", "arr-nested-bad", "cast-null-oob", "throw-oob", "catch-oob"):
            self.assertTrue(o[key].startswith("Left heap-lowering: "), key + ": " + o[key])
        self.assertIn("array type index out of range", o["arr-oob"])
        self.assertIn("array access on function type", o["arr-on-func"])
        self.assertIn("catch tag index out of range", o["catch-oob"])
        self.assertIn("throw tag index out of range", o["exn-throwtag-oob"])
        self.assertIn("throw tag index out of range", o["exn-throw-decode-oob"])
        self.assertIn("live slot out of range", o["sp-bigslot"])
        self.assertIn("duplicate live slot", o["sp-dupslot"])
        self.assertIn("unspilled underflow guard frame", o["sp-unspilled-underflow"])
        self.assertIn("without safepoint poll", o["sp-loopolls-missing"])
if __name__ == "__main__":
    unittest.main()
