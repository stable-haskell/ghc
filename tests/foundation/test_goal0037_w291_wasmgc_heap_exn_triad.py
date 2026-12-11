#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w291-g08: canonical WasmGC struct/array GC lowering, exception dispatch, RTS safepoint validation (<=140 LOC).
Regression (pre-fix, all admitted RIGHT by W290 gates): drifted closure prefix group, forward/final supertype, supertype field-prefix break, packed get_s/u on unpacked field/elem, BT_Type naming struct, non-tail return_call, general-arm-first dispatch shadowing, scrutinee-arm dispatch, TrySig naming struct/param sig, TryOne concrete ref out of range, catch tag outside RTS sync/async routing, unsorted polls/frames/live slots, unregistered declared root, cyclic finalizer graph ignored. Positive (+): canonical probe/prefix extension/packed accesses/block sig/tail call, specific-before-general dispatch, TrySig []->[] and exnref results, sorted registered spilled table admitted. Negative (-): every non-canonical shape refused fail-closed with heap-lowering:/exn-dispatch:/rts-safepoint: prefix."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w291-g08", ROOT / ".build/w291-g08/harness", ROOT / ".build/w291-g08/obj"
OWNED = [ROOT / f"native-hs/wasmgc/{n}" for n in ("WasmGcHeapLowering.hs", "WasmGcExnDispatch.hs", "WasmGcRtsSafepoint.hs")]
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WasmGcAst
import WasmGcHeapLowering (checkCanonicalHeapW290, checkCanonicalHeapW291, closureRecGroup, conStructIdx, emitProbeBytes, probeHeapModule, tailSigIdx)
import WasmGcExnDispatch (CastArm (..), CastDispatch (..), ExnHeap (..), ExnRef (..), ExnVal (..), MaskState (..), TryResult (..), TryTable (..), checkCanonicalExnDispatchW291, checkCastDispatch, checkCastDispatchSubtype, checkCatchRoutableW291, checkTryTable)
import qualified WasmGcExnDispatch as E
import WasmGcRtsSafepoint (FinalizerEdge (..), FrameKind (..), LoopEdge (..), PollPoint (..), RootDesc (..), RootKind (..), SafepointTable (..), StackFrame (..), checkCanonicalSafepointW290, checkCanonicalSafepointW291)
failWith m = do hPutStrLn stderr m; exitFailure
showRes (Left e) = "LEFT " ++ e; showRes (Right v) = "RIGHT " ++ show v
reportAll rs = mapM_ (\(n, r) -> putStrLn (n ++ " " ++ showRes r)) rs
fI32 = FieldType False (ST_Val VT_I32); fI64 = FieldType False (ST_Val VT_I64)
modWith body = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] body "x"] }
extMod grp body = probeHeapModule { wmTypes = wmTypes probeHeapModule ++ [grp], wmFuncs = [WasmFunc tailSigIdx [] body "x"] }
driftGrp = case closureRecGroup of RecGroup [h, c, p, _, s] -> RecGroup [h, c, p, SubType True [0] (CT_Struct [fI32, FieldType False (ST_Val (VT_Ref (RefType True HT_Any)))]), s]; _ -> closureRecGroup
driftMod = probeHeapModule { wmTypes = [driftGrp], wmFuncs = [WasmFunc tailSigIdx [] [] "x"] }
superGood = extMod (RecGroup [SubType True [0] (CT_Struct [fI32, fI64])]) []
superFwd = extMod (RecGroup [SubType True [6] (CT_Struct [fI32]), SubType False [] (CT_Struct [fI32])]) []
superFinal = extMod (RecGroup [SubType True [1] (CT_Struct [fI32, FieldType False (ST_Val (VT_Ref (RefType True HT_Any)))])]) []
superPrefix = extMod (RecGroup [SubType True [0] (CT_Struct [fI64])]) []
packedStruct = extMod (RecGroup [SubType True [] (CT_Struct [FieldType False ST_Pack16])]) [I_StructGetS 5 0]
packedArr = extMod (RecGroup [SubType True [] (CT_Array (FieldType False ST_Pack8))]) [I_ArrayGetS 5]
plainArr = extMod (RecGroup [SubType True [] (CT_Array (FieldType False (ST_Val VT_I32)))]) [I_ArrayGetS 5]
badPackedStruct = modWith [I_StructGetS conStructIdx 0]
blockBad = modWith [I_Block (BT_Type 0) []]; blockGood = modWith [I_Block (BT_Type tailSigIdx) []]
tailBad = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] [I_ReturnCall 0, I_LocalGet 0] "x"], wmExports = [], wmElems = [] }
tailGood = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] [I_LocalGet 0, I_ReturnCall 0] "x"], wmExports = [], wmElems = [] }
heapRes = [ ("probe91", checkCanonicalHeapW291 probeHeapModule), ("drift-old", checkCanonicalHeapW290 driftMod), ("drift", checkCanonicalHeapW291 driftMod)
  , ("super-good", checkCanonicalHeapW291 superGood), ("super-fwd-old", checkCanonicalHeapW290 superFwd), ("super-fwd", checkCanonicalHeapW291 superFwd)
  , ("super-final", checkCanonicalHeapW291 superFinal), ("super-prefix", checkCanonicalHeapW291 superPrefix)
  , ("packed-struct", checkCanonicalHeapW291 packedStruct), ("packed-struct-bad-old", checkCanonicalHeapW290 badPackedStruct), ("packed-struct-bad", checkCanonicalHeapW291 badPackedStruct)
  , ("packed-arr", checkCanonicalHeapW291 packedArr), ("packed-arr-bad-old", checkCanonicalHeapW290 plainArr), ("packed-arr-bad", checkCanonicalHeapW291 plainArr)
  , ("block-bad-old", checkCanonicalHeapW290 blockBad), ("block-bad", checkCanonicalHeapW291 blockBad), ("block-good", checkCanonicalHeapW291 blockGood)
  , ("tail-bad-old", checkCanonicalHeapW290 tailBad), ("tail-bad", checkCanonicalHeapW291 tailBad), ("tail-good", checkCanonicalHeapW291 tailGood) ]
flat91 = [SubType False [] (CT_Struct [fI32]), SubType True [0] (CT_Struct [fI32]), SubType True [1] (CT_Struct [fI32, fI32]), SubType True [] (CT_Func (FuncType [] [])), SubType True [] (CT_Func (FuncType [VT_I32] []))]
goodDisp = CastDispatch 0 [CastArm 2 0, CastArm 1 1] 2; shadowDisp = CastDispatch 0 [CastArm 1 0, CastArm 2 1] 2; scrutDisp = CastDispatch 0 [CastArm 0 0] 1
goodTry = TryTable TryNoResult [E.CatchTag 0 0, E.CatchAll 1]; sigTry = TryTable (TrySig 3) [E.CatchAll 0]; badSigStruct = TryTable (TrySig 0) [E.CatchAll 0]
badSigParams = TryTable (TrySig 4) [E.CatchAll 0]; badVarTry = TryTable (TryOne (EV_Ref (ExnRef True (EH_Var 99)))) [E.CatchAll 0]
exnRefTry = TryTable (TryOne (EV_Ref (ExnRef True EH_Exn))) [E.CatchAll 0]; badCatchTry = TryTable TryNoResult [E.CatchTag 2 0]
canon91 tt disp = checkCanonicalExnDispatchW291 5 2 3 flat91 Unmasked 0 tt disp
exnRes = [ ("exn-good", canon91 goodTry goodDisp), ("exn-sig-good", canon91 sigTry goodDisp), ("exn-ref-good", canon91 exnRefTry goodDisp)
  , ("shadow-old", checkCastDispatchSubtype flat91 shadowDisp), ("shadow", canon91 goodTry shadowDisp)
  , ("scrut-old", checkCastDispatch 5 3 scrutDisp), ("scrut-arm", canon91 goodTry scrutDisp)
  , ("trysig-struct-old", checkTryTable 5 2 3 badSigStruct), ("trysig-struct", canon91 badSigStruct goodDisp)
  , ("trysig-params", canon91 badSigParams goodDisp), ("tryvar-oor", canon91 badVarTry goodDisp)
  , ("catch-routable-old", checkTryTable 5 3 3 badCatchTry), ("catch-unroutable", checkCatchRoutableW291 (ttCatches badCatchTry)) ]
goodFrames = [StackFrame 10 FrUpdate [1, 2] 0 True, StackFrame 11 FrCatch [3] 0 True]
goodTable = SafepointTable [PollPoint 0 1024, PollPoint 1 2048] goodFrames
goodEdges = [LoopEdge 0 True, LoopEdge 1 True]
goodRoots = [RootDesc 1 RootWeak True, RootDesc 2 RootStable True, RootDesc 3 RootWeak True]
goodFins = [FinalizerEdge 1 2]; canonSpi91 t r f = checkCanonicalSafepointW291 t goodEdges r f
spiRes = [ ("spi91-good", canonSpi91 goodTable goodRoots goodFins)
  , ("spi-pollorder-old", checkCanonicalSafepointW290 (goodTable { stPolls = reverse (stPolls goodTable) }) goodEdges goodRoots), ("spi-pollorder", canonSpi91 (goodTable { stPolls = reverse (stPolls goodTable) }) goodRoots goodFins)
  , ("spi-frameorder", canonSpi91 (goodTable { stFrames = reverse goodFrames }) goodRoots goodFins)
  , ("spi-liveorder-old", checkCanonicalSafepointW290 (SafepointTable (stPolls goodTable) [StackFrame 10 FrUpdate [2, 1] 0 True, StackFrame 11 FrCatch [3] 0 True]) goodEdges goodRoots), ("spi-liveorder", canonSpi91 (SafepointTable (stPolls goodTable) [StackFrame 10 FrUpdate [2, 1] 0 True, StackFrame 11 FrCatch [3] 0 True]) goodRoots goodFins)
  , ("spi-unregistered-old", checkCanonicalSafepointW290 goodTable goodEdges (goodRoots ++ [RootDesc 9 RootWeak False])), ("spi-unregistered", canonSpi91 goodTable (goodRoots ++ [RootDesc 9 RootWeak False]) goodFins)
  , ("spi-fin-cycle-old", checkCanonicalSafepointW290 goodTable goodEdges goodRoots), ("spi-fin-cycle", canonSpi91 goodTable goodRoots [FinalizerEdge 1 2, FinalizerEdge 2 1]) ]
loopMod = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] [I_LocalGet 0, I_ReturnCall 0] "stgLoop"], wmExports = [], wmElems = [] }
main = getArgs >>= \args -> case args of
  ["heap"] -> reportAll heapRes; ["exn"] -> reportAll exnRes; ["spi"] -> reportAll spiRes
  ["emitwasm", out] -> case emitProbeBytes loopMod of Left e -> failWith e; Right (bytes, _) -> BS.writeFile out bytes >> putStrLn ("EMIT-LEN " ++ show (BS.length bytes))
  _ -> failWith "usage"
'''
PROBE = """import java.nio.file.*;
public class WasmProbe {
  public static void main(String[] a) throws Exception {
    byte[] b = Files.readAllBytes(Path.of(a[0])); byte[] magic = {0, 0x61, 0x73, 0x6D, 1, 0, 0, 0};
    if (b.length <= 8) throw new AssertionError("short wasm");
    for (int i = 0; i < 8; i++) if (b[i] != magic[i]) throw new AssertionError("bad magic/version at " + i);
    System.out.println("WASM-PROBE ok len=" + b.length); } }
"""
PKGS = [x for p in "base bytestring containers directory filepath process".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (hits[-1] if hits else "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    flags = ["-O0", "-Wall", "-Werror", "-Wno-missing-signatures", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wcompat"]
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = sdk + os.pathsep + env.get("LIBRARY_PATH", "")
    cmd = [ghc, "--make", *flags, *PKGS, f"-i{ROOT / 'native-hs/wasmgc'}", "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class WasmGcW291TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291-g08-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "javac").is_file(), "temurin javac not found"
    def mode(self, name: str) -> dict:
        p = run([str(self.bin), name], self.work); self.assertEqual(p.returncode, 0, p.stderr[-1000:])
        return dict(line.split(" ", 1) for line in p.stdout.strip().splitlines() if " " in line)
    def test_regression_pre_fix_holes_admitted_by_w290_gates(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k in ("drift-old", "super-fwd-old", "packed-struct-bad-old", "packed-arr-bad-old", "block-bad-old", "tail-bad-old"): self.assertTrue(h[k].startswith("RIGHT"), k + "=" + h[k])
        self.assertTrue(e["shadow-old"].startswith("RIGHT"), e["shadow-old"]); self.assertTrue(e["scrut-old"].startswith("RIGHT"), e["scrut-old"])
        for k in ("trysig-struct-old", "catch-routable-old"): self.assertTrue(e[k].startswith("RIGHT"), k + "=" + e[k])
        for k in ("spi-pollorder-old", "spi-liveorder-old", "spi-unregistered-old", "spi-fin-cycle-old"): self.assertTrue(s[k].startswith("RIGHT"), k + "=" + s[k])
    def test_positive_canonical_shapes_admitted(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k in ("probe91", "super-good", "packed-struct", "packed-arr", "block-good", "tail-good"): self.assertTrue(h[k].startswith("RIGHT"), k + "=" + h[k])
        for k in ("exn-good", "exn-sig-good", "exn-ref-good"): self.assertTrue(e[k].startswith("RIGHT"), k + "=" + e[k])
        self.assertTrue(s["spi91-good"].startswith("RIGHT"), s["spi91-good"]); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        wasm = self.work / "probe.wasm"; p = run([str(self.bin), "emitwasm", str(wasm)], self.work); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        emit_len = int(p.stdout.strip().rsplit(" ", 1)[-1]); self.assertEqual(wasm.stat().st_size, emit_len)
        src = self.work / "WasmProbe.java"; src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "WasmProbe", str(wasm)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stdout + out.stderr); self.assertIn(f"WASM-PROBE ok len={emit_len}", out.stdout)
    def test_negative_noncanonical_shapes_refused(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k, needle in (("drift", "canonical closure group"), ("super-fwd", "earlier supertype"), ("super-final", "final supertype"), ("super-prefix", "field prefix"), ("packed-struct-bad", "packed"), ("packed-arr-bad", "packed"), ("block-bad", "function signature"), ("tail-bad", "tail")):
            self.assertTrue(h[k].startswith("LEFT heap-lowering:") and needle in h[k], k + "=" + h[k])
        for k, needle in (("shadow", "shadowed dispatch arm"), ("scrut-arm", "scrutinee"), ("trysig-struct", "function signature"), ("trysig-params", "empty parameters"), ("tryvar-oor", "out of range"), ("catch-unroutable", "sync/async")):
            self.assertTrue(e[k].startswith("LEFT exn-dispatch:") and needle in e[k], k + "=" + e[k])
        for k, needle in (("spi-pollorder", "canonical order"), ("spi-frameorder", "canonical order"), ("spi-liveorder", "canonical order"), ("spi-unregistered", "unregistered root"), ("spi-fin-cycle", "cyclic weak-finalizer")):
            self.assertTrue(s[k].startswith("LEFT rts-safepoint:") and needle in s[k], k + "=" + s[k])
if __name__ == "__main__":
    unittest.main()
