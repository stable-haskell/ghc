#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w293-g05: WasmGC heap call/decl, exn result-heap, RTS safepoint finalizer/ephemeron hardening (<=140 LOC).
Regression (pre-fix, all admitted RIGHT by W291 gates): plain call/call_ref/ref.func indices unchecked, try_table BT_Type naming a struct, local/global VT_Ref HT_Var past the type table, TryOne EH_Abs(HT_Var) past table, TryOne nofunc/noextern bottom results, finalizer edges over undeclared/stable handles, ephemeron steps unchecked. Positive (+): canonical probe, in-range call sites, func-typed try block, in-range locals, bounded abs-var result, live ephemeron step over declared key root. Negative (-): every non-canonical shape refused fail-closed with heap-lowering:/exn-dispatch:/rts-safepoint: prefix."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w293-g05", ROOT / ".build/w293-g05/harness", ROOT / ".build/w293-g05/obj"
OWNED = [ROOT / f"native-hs/wasmgc/{n}" for n in ("WasmGcHeapLowering.hs", "WasmGcExnDispatch.hs", "WasmGcRtsSafepoint.hs")]
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WasmGcAst
import WasmGcHeapLowering (checkCanonicalHeapW291, checkCanonicalHeapW293, conStructIdx, emitProbeBytes, probeHeapModule, tailSigIdx)
import WasmGcExnDispatch (CastArm (..), CastDispatch (..), ExnHeap (..), ExnRef (..), ExnVal (..), MaskState (..), TryResult (..), TryTable (..), checkCanonicalExnDispatchW291, checkCanonicalExnDispatchW293, checkTryResultHeapW293)
import qualified WasmGcExnDispatch as E
import WasmGcRtsSafepoint (EphemeronStep (..), FinalizerEdge (..), FrameKind (..), LoopEdge (..), PollPoint (..), RootDesc (..), RootKind (..), SafepointTable (..), StackFrame (..), checkCanonicalSafepointW291, checkCanonicalSafepointW293)
failWith m = do hPutStrLn stderr m; exitFailure
showRes (Left e) = "LEFT " ++ e; showRes (Right v) = "RIGHT " ++ show v
reportAll rs = mapM_ (\(n, r) -> putStrLn (n ++ " " ++ showRes r)) rs
modWith body = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] body "x"] }
callRefBad = modWith [I_CallRef conStructIdx]; callBad = modWith [I_Call 99]; refFuncBad = modWith [I_RefFunc 99]
callGood = modWith [I_Call 0, I_CallRef tailSigIdx, I_RefFunc 0]
tryBad = modWith [I_TryTable (BT_Type conStructIdx) [CatchAll 0] []]; tryGood = modWith [I_TryTable (BT_Type tailSigIdx) [CatchAll 0] []]
localBad = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [VT_Ref (RefType True (HT_Var 99))] [] "x"] }
localGood = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [VT_Ref (RefType True (HT_Var conStructIdx))] [] "x"] }
globalBad = probeHeapModule { wmGlobals = [WasmGlobal False (VT_Ref (RefType True (HT_Var 99))) []] }
heapRes = [ ("probe293", checkCanonicalHeapW293 probeHeapModule)
  , ("callref-old", checkCanonicalHeapW291 callRefBad), ("callref-bad", checkCanonicalHeapW293 callRefBad)
  , ("call-old", checkCanonicalHeapW291 callBad), ("call-bad", checkCanonicalHeapW293 callBad)
  , ("reffunc-bad", checkCanonicalHeapW293 refFuncBad), ("call-good", checkCanonicalHeapW293 callGood)
  , ("tryblock-old", checkCanonicalHeapW291 tryBad), ("tryblock-bad", checkCanonicalHeapW293 tryBad), ("tryblock-good", checkCanonicalHeapW293 tryGood)
  , ("local-old", checkCanonicalHeapW291 localBad), ("local-bad", checkCanonicalHeapW293 localBad), ("local-good", checkCanonicalHeapW293 localGood)
  , ("global-old", checkCanonicalHeapW291 globalBad), ("global-bad", checkCanonicalHeapW293 globalBad) ]
fI32 = FieldType False (ST_Val VT_I32)
flat91 = [SubType False [] (CT_Struct [fI32]), SubType True [0] (CT_Struct [fI32]), SubType True [1] (CT_Struct [fI32, fI32]), SubType True [] (CT_Func (FuncType [] [])), SubType True [] (CT_Func (FuncType [VT_I32] []))]
goodDisp = CastDispatch 0 [CastArm 2 0, CastArm 1 1] 2
goodTry = TryTable TryNoResult [E.CatchTag 0 0, E.CatchAll 1]
absVarBad = TryTable (TryOne (EV_Ref (ExnRef True (EH_Abs (HT_Var 99))))) [E.CatchAll 0]
absVarGood = TryTable (TryOne (EV_Ref (ExnRef True (EH_Abs (HT_Var 1))))) [E.CatchAll 0]
noFuncTry = TryTable (TryOne (EV_Ref (ExnRef True (EH_Abs HT_NoFunc)))) [E.CatchAll 0]
noExternTry = TryTable (TryOne (EV_Ref (ExnRef True (EH_Abs HT_NoExtern)))) [E.CatchAll 0]
canon291 tt = checkCanonicalExnDispatchW291 5 2 3 flat91 Unmasked 0 tt goodDisp
canon293 tt = checkCanonicalExnDispatchW293 5 2 3 flat91 Unmasked 0 tt goodDisp
exnRes = [ ("exn-good", canon293 goodTry), ("absvar-good", canon293 absVarGood)
  , ("absvar-old", canon291 absVarBad), ("absvar-oor", canon293 absVarBad)
  , ("absvar-direct", checkTryResultHeapW293 flat91 absVarBad)
  , ("nofunc-old", canon291 noFuncTry), ("nofunc", canon293 noFuncTry), ("noextern", canon293 noExternTry) ]
frames293 = [StackFrame 10 FrUpdate [1] 0 True, StackFrame 11 FrCatch [3] 0 True]
table293 = SafepointTable [PollPoint 0 1024, PollPoint 1 2048] frames293
edges293 = [LoopEdge 0 True, LoopEdge 1 True]
roots293 = [RootDesc 1 RootWeak True, RootDesc 2 RootEphemeronKey True, RootDesc 3 RootWeak True]
canonSpi293 fins steps = checkCanonicalSafepointW293 table293 edges293 roots293 fins steps
spiRes = [ ("spi293-good", canonSpi293 [FinalizerEdge 1 3] [EphemeronStep 2 True True])
  , ("spi-fin-ghost-old", checkCanonicalSafepointW291 table293 edges293 roots293 [FinalizerEdge 99 98])
  , ("spi-fin-ghost", canonSpi293 [FinalizerEdge 99 98] [])
  , ("spi-fin-stable-old", checkCanonicalSafepointW291 table293 edges293 roots293 [FinalizerEdge 2 1])
  , ("spi-fin-stable", canonSpi293 [FinalizerEdge 2 1] [])
  , ("spi-fin-target", canonSpi293 [FinalizerEdge 1 99] [])
  , ("spi-eph-old", checkCanonicalSafepointW291 table293 edges293 roots293 [FinalizerEdge 1 3])
  , ("spi-eph-orphan", canonSpi293 [FinalizerEdge 1 3] [EphemeronStep 99 False False])
  , ("spi-eph-dead", canonSpi293 [FinalizerEdge 1 3] [EphemeronStep 2 False True]) ]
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
class WasmGcW293TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293-g05-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "javac").is_file(), "temurin javac not found"
    def mode(self, name: str) -> dict:
        p = run([str(self.bin), name], self.work); self.assertEqual(p.returncode, 0, p.stderr[-1000:])
        return dict(line.split(" ", 1) for line in p.stdout.strip().splitlines() if " " in line)
    def test_regression_pre_fix_holes_admitted_by_w291_gates(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k in ("callref-old", "call-old", "tryblock-old", "local-old", "global-old"): self.assertTrue(h[k].startswith("RIGHT"), k + "=" + h[k])
        for k in ("absvar-old", "nofunc-old"): self.assertTrue(e[k].startswith("RIGHT"), k + "=" + e[k])
        for k in ("spi-fin-ghost-old", "spi-fin-stable-old", "spi-eph-old"): self.assertTrue(s[k].startswith("RIGHT"), k + "=" + s[k])
    def test_positive_canonical_shapes_admitted(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k in ("probe293", "call-good", "tryblock-good", "local-good"): self.assertTrue(h[k].startswith("RIGHT"), k + "=" + h[k])
        for k in ("exn-good", "absvar-good"): self.assertTrue(e[k].startswith("RIGHT"), k + "=" + e[k])
        self.assertTrue(s["spi293-good"].startswith("RIGHT"), s["spi293-good"]); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        wasm = self.work / "probe.wasm"; p = run([str(self.bin), "emitwasm", str(wasm)], self.work); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        emit_len = int(p.stdout.strip().rsplit(" ", 1)[-1]); self.assertEqual(wasm.stat().st_size, emit_len)
        src = self.work / "WasmProbe.java"; src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "WasmProbe", str(wasm)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stdout + out.stderr); self.assertIn(f"WASM-PROBE ok len={emit_len}", out.stdout)
    def test_negative_noncanonical_shapes_refused(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k, needle in (("callref-bad", "call_ref"), ("call-bad", "call function index"), ("reffunc-bad", "ref.func"), ("tryblock-bad", "try_table"), ("local-bad", "heap type index"), ("global-bad", "global type")):
            self.assertTrue(h[k].startswith("LEFT heap-lowering:") and needle in h[k], k + "=" + h[k])
        for k, needle in (("absvar-oor", "out of range"), ("absvar-direct", "out of range"), ("nofunc", "uninhabited"), ("noextern", "uninhabited")):
            self.assertTrue(e[k].startswith("LEFT exn-dispatch:") and needle in e[k], k + "=" + e[k])
        for k, needle in (("spi-fin-ghost", "registered weak root"), ("spi-fin-stable", "registered weak root"), ("spi-fin-target", "declared root"), ("spi-eph-orphan", "ephemeron-key root"), ("spi-eph-dead", "kept past dead key")):
            self.assertTrue(s[k].startswith("LEFT rts-safepoint:") and needle in s[k], k + "=" + s[k])
if __name__ == "__main__":
    unittest.main()
