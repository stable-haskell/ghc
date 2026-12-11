#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w290-g07: canonical WasmGC struct/array GC lowering, exception dispatch, RTS safepoint validation.
Regression (pre-fix): immutable struct/array set, widening br_on_cast, bad tag payload sig, undeclared async routing, widening dispatch arms, orphan polls, cross-frame dup slots, dup root handles, yield-count mismatch all admitted RIGHT by per-site gates. Positive (+): canonical probe/mutable writes/narrowing casts/routing/disjoint spilled table admitted. Negative (-): non-canonical shapes refused fail-closed with owning heap-lowering:/exn-dispatch:/rts-safepoint: prefix."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w290-g07", ROOT / ".build/w290-g07/harness", ROOT / ".build/w290-g07/obj"
OWNED = [ROOT / f"native-hs/wasmgc/{n}" for n in ("WasmGcHeapLowering.hs", "WasmGcExnDispatch.hs", "WasmGcRtsSafepoint.hs")]
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WasmGcAst
import WasmGcHeapLowering (checkArrayAccess, checkCanonicalHeapW290, checkCastIndices, checkStructFieldAccess, checkThrowTags, closureHeaderIdx, conStructIdx, emitProbeBytes, probeHeapModule, tailSigIdx, thunkStructIdx)
import WasmGcExnDispatch (CastArm (..), CastDispatch (..), ExnHeap (..), ExnRef (..), ExnVal (..), MaskState (..), TryResult (..), TryTable (..), checkCanonicalExnDispatchW290, checkCastDispatch, checkCastDispatchSubtype, checkThrowRouteW290, routeThrow)
import qualified WasmGcExnDispatch as E
import WasmGcRtsSafepoint (FrameKind (..), LoopEdge (..), PollPoint (..), RootDesc (..), RootKind (..), SafepointTable (..), StackFrame (..), checkCanonicalSafepointW290, checkLoopPolls, checkSafepointLiveness, checkYieldSpill, checkYieldSpillCountW290)
failWith m = do hPutStrLn stderr m; exitFailure
showRes (Left e) = "LEFT " ++ e; showRes (Right v) = "RIGHT " ++ show v
reportAll rs = mapM_ (\(n, r) -> putStrLn (n ++ " " ++ showRes r)) rs
flatOf = flattenTypes . wmTypes
modWith body = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] body "x"] }
arrType mut = RecGroup [SubType True [] (CT_Array (FieldType mut (ST_Val VT_I32)))]
arrMod mut body = probeHeapModule { wmTypes = wmTypes probeHeapModule ++ [arrType mut], wmFuncs = [WasmFunc tailSigIdx [] body "x"] }
heapRes =
  let badStruct = modWith [I_StructSet conStructIdx 1]; goodStruct = modWith [I_StructSet thunkStructIdx 1]
      badArr = arrMod False [I_ArraySet 5]; goodArr = arrMod True [I_ArrayNew 5, I_ArraySet 5]
      badCast = modWith [I_BrOnCast 0 (RefType True (HT_Var conStructIdx)) (RefType True (HT_Var closureHeaderIdx))]
      goodCast = modWith [I_BrOnCast 0 (RefType True (HT_Var closureHeaderIdx)) (RefType True (HT_Var conStructIdx))]
      badTag = probeHeapModule { wmTags = [WasmTag tailSigIdx] }
      goodTag = probeHeapModule { wmTypes = wmTypes probeHeapModule ++ [RecGroup [SubType True [] (CT_Struct [FieldType False (ST_Val VT_I32)]), SubType True [] (CT_Func (FuncType [VT_I32] []))]], wmTags = [WasmTag 6] }
  in [ ("probe-canon", checkCanonicalHeapW290 probeHeapModule), ("badstruct-old", checkStructFieldAccess (flatOf badStruct) badStruct)
     , ("badstruct", checkCanonicalHeapW290 badStruct), ("goodstruct", checkCanonicalHeapW290 goodStruct)
     , ("badarr-old", checkArrayAccess (flatOf badArr) badArr), ("badarr", checkCanonicalHeapW290 badArr), ("goodarr", checkCanonicalHeapW290 goodArr)
     , ("badcast-old", checkCastIndices (flatOf badCast) badCast), ("badcast", checkCanonicalHeapW290 badCast), ("goodcast", checkCanonicalHeapW290 goodCast)
     , ("badtag-old", checkThrowTags badTag), ("badtag", checkCanonicalHeapW290 badTag), ("goodtag", checkCanonicalHeapW290 goodTag) ]
flatExn = [SubType False [] (CT_Struct [FieldType False (ST_Val VT_I32)]), SubType True [0] (CT_Struct [FieldType False (ST_Val VT_I32)]), SubType True [] (CT_Func (FuncType [] []))]
goodDisp = CastDispatch 0 [CastArm 1 0] 1; badDispWide = CastDispatch 1 [CastArm 0 0] 1; badDispFunc = CastDispatch 0 [CastArm 2 0] 1
goodTry = TryTable TryNoResult [E.CatchTag 0 0, E.CatchAll 1]; noexnTry = TryTable (TryOne (EV_Ref (ExnRef True EH_NoExn))) [E.CatchAll 0]
routeRes = [ ("route-old", routeThrow Unmasked 1), ("route-undeclared", checkThrowRouteW290 1 Unmasked 1)
  , ("route-masked-async", checkThrowRouteW290 2 MaskedInterruptible 1), ("route-masked-sync", checkThrowRouteW290 2 MaskedUninterruptible 0) ]
exnRes = [ ("subtype-good", checkCastDispatchSubtype flatExn goodDisp), ("subtype-wide-old", checkCastDispatch 3 2 badDispWide)
  , ("subtype-wide", checkCastDispatchSubtype flatExn badDispWide), ("subtype-func", checkCastDispatchSubtype flatExn badDispFunc)
  , ("canon-exn-good", checkCanonicalExnDispatchW290 3 2 2 flatExn MaskedInterruptible 1 goodTry goodDisp)
  , ("canon-exn-wide", checkCanonicalExnDispatchW290 3 2 2 flatExn MaskedInterruptible 1 goodTry badDispWide)
  , ("canon-exn-noexn", checkCanonicalExnDispatchW290 3 2 2 flatExn Unmasked 0 noexnTry goodDisp) ]
goodFrames = [StackFrame 10 FrUpdate [1, 2] 0 True, StackFrame 11 FrCatch [3] 0 True]
goodTable = SafepointTable [PollPoint 0 1024, PollPoint 1 2048] goodFrames
goodEdges = [LoopEdge 0 True, LoopEdge 1 True]
goodRoots = [RootDesc 1 RootWeak True, RootDesc 2 RootStable True, RootDesc 3 RootWeak True]
xFrames = [StackFrame 10 FrUpdate [1] 0 True, StackFrame 11 FrCatch [1] 0 True]
spiRes =
  let orphanTable = goodTable { stPolls = stPolls goodTable ++ [PollPoint 9 10] }; dupRoots = goodRoots ++ [RootDesc 1 RootEphemeronKey True]
  in [ ("spi-good", checkCanonicalSafepointW290 goodTable goodEdges goodRoots), ("spi-orphan-old", checkLoopPolls (stPolls orphanTable) goodEdges)
     , ("spi-orphan", checkCanonicalSafepointW290 orphanTable goodEdges goodRoots), ("spi-xframe-old", checkSafepointLiveness xFrames [RootDesc 1 RootWeak True])
     , ("spi-xframe", checkCanonicalSafepointW290 (SafepointTable (stPolls goodTable) xFrames) goodEdges [RootDesc 1 RootWeak True])
     , ("spi-duproot-old", checkSafepointLiveness goodFrames dupRoots), ("spi-duproot", checkCanonicalSafepointW290 goodTable goodEdges dupRoots)
     , ("spi-yieldcount-old", checkYieldSpill goodFrames 999), ("spi-yieldcount-bad", checkYieldSpillCountW290 goodFrames 999), ("spi-yieldcount-good", checkYieldSpillCountW290 goodFrames 3) ]
loopMod = probeHeapModule { wmFuncs = [WasmFunc tailSigIdx [] [I_LocalGet 0, I_ReturnCall 0] "stgLoop"], wmExports = [], wmElems = [] }
main = getArgs >>= \args -> case args of
  ["heap"] -> reportAll heapRes; ["exn"] -> reportAll exnRes >> reportAll routeRes; ["spi"] -> reportAll spiRes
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
class WasmGcHeapExnSafepointTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290-g07-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "javac").is_file(), "temurin javac not found"
    def mode(self, name: str) -> dict:
        p = run([str(self.bin), name], self.work); self.assertEqual(p.returncode, 0, p.stderr[-1000:])
        return dict(line.split(" ", 1) for line in p.stdout.strip().splitlines() if " " in line)
    def test_regression_pre_fix_holes_admitted_by_old_gates(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k in ("badstruct-old", "badarr-old", "badcast-old", "badtag-old"): self.assertTrue(h[k].startswith("RIGHT"), k + "=" + h[k])
        self.assertTrue(e["subtype-wide-old"].startswith("RIGHT"), e["subtype-wide-old"]); self.assertTrue(e["route-old"].startswith("RIGHT DeliverNow"), e["route-old"])
        for k in ("spi-orphan-old", "spi-xframe-old", "spi-duproot-old", "spi-yieldcount-old"): self.assertTrue(s[k].startswith("RIGHT"), k + "=" + s[k])
    def test_positive_canonical_shapes_admitted(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k in ("probe-canon", "goodstruct", "goodarr", "goodcast", "goodtag"): self.assertTrue(h[k].startswith("RIGHT"), k + "=" + h[k])
        self.assertTrue(e["subtype-good"].startswith("RIGHT"), e["subtype-good"]); self.assertEqual(e["route-masked-async"], "RIGHT DeferUntilUnmask")
        self.assertEqual(e["route-masked-sync"], "RIGHT DeliverNow"); self.assertTrue(e["canon-exn-good"].startswith("RIGHT"), e["canon-exn-good"])
        for k in ("spi-good", "spi-yieldcount-good"): self.assertTrue(s[k].startswith("RIGHT"), k + "=" + s[k])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        wasm = self.work / "probe.wasm"; p = run([str(self.bin), "emitwasm", str(wasm)], self.work); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        emit_len = int(p.stdout.strip().rsplit(" ", 1)[-1]); self.assertEqual(wasm.stat().st_size, emit_len)
        src = self.work / "WasmProbe.java"; src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "WasmProbe", str(wasm)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stdout + out.stderr); self.assertIn(f"WASM-PROBE ok len={emit_len}", out.stdout)
    def test_negative_noncanonical_shapes_refused(self) -> None:
        h, e, s = self.mode("heap"), self.mode("exn"), self.mode("spi")
        for k, needle in (("badstruct", "immutable field"), ("badarr", "immutable array"), ("badcast", "not below"), ("badtag", "empty results")):
            self.assertTrue(h[k].startswith("LEFT heap-lowering:") and needle in h[k], k + "=" + h[k])
        for k, needle in (("subtype-wide", "not below"), ("subtype-func", "struct"), ("route-undeclared", "out of range"), ("canon-exn-wide", "not below"), ("canon-exn-noexn", "uninhabited")):
            self.assertTrue(e[k].startswith("LEFT exn-dispatch:") and needle in e[k], k + "=" + e[k])
        for k, needle in (("spi-orphan", "orphan"), ("spi-xframe", "duplicate live slot"), ("spi-duproot", "duplicate root handle"), ("spi-yieldcount-bad", "live count mismatch")):
            self.assertTrue(s[k].startswith("LEFT rts-safepoint:") and needle in s[k], k + "=" + s[k])
if __name__ == "__main__":
    unittest.main()
