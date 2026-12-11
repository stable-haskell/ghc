#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w282-s9c: WasmGC catch#/throw#/maskAsyncExceptions# routing triad.
Regression: a handler after catch_all, and a second arm for an
already-routed tag (CatchTag/CatchRef on the same tag), verified
Right in checkTryTable/checkExnTable and decoded Right, so the dead
arm never fired and the exception escaped the protected region.
Positive (+): canonical sync/async/catch-all-ref routing checks and
decodes; coalesceCatches repairs exact duplicates and dead tails so
the result re-admits; routeThrow delivers sync always and async only
when unmasked. Negative (-): shadowed arms, duplicate-tag routing in
either order, a second catch-all, ExnTable frame equivalents, wire
decodes of shadowed tables, and throw tags past the RTS sync/async
pair all refuse fail-closed. Harness links real
WasmGc{Ast,Leb128,AbiImport,ExnDispatch,ExnTable}; a temp cabal
package also builds the owned modules -Wall -Werror."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"
BIN = ROOT / ".build/w282-s9c/harness"
FILES = ("WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcAbiImport.hs", "WasmGcExnDispatch.hs", "WasmGcExnTable.hs")
HARNESS = r'''
module Main (main) where
import Data.Word (Word32)
import qualified Data.ByteString as BS
import WasmGcExnDispatch
import WasmGcExnTable
e2s :: Either String () -> String; e2s (Left e) = "Left " ++ e; e2s (Right ()) = "Right ok"
d2s :: Either String Delivery -> String; d2s (Left e) = "Left " ++ e; d2s (Right d) = "Right " ++ show d
ttOf :: [CatchClause] -> TryTable; ttOf cs = TryTable TryNoResult cs
chk :: [CatchClause] -> String; chk cs = e2s (checkTryTable 8 2 3 (ttOf cs))
dec :: [CatchClause] -> String; dec cs = case decodeTryTableAt 8 2 3 (BS.pack (encodeTryTable (ttOf cs))) 0 of
  Left e -> "Left " ++ e; Right (t, _) -> "Right " ++ show (ttCatches t)
fr :: ClauseKind -> HandlerOp -> Word32 -> Word32 -> Word32 -> ExnFrame
fr k h t l a = ExnFrame k h t l 0 True True True a
goodTab :: ExnTable
goodTab = ExnTable [(0, 0), (1, 1)]
  [fr CK_Catch HopCatch 0 0 0, fr CK_CatchRef HopMasked 1 1 1, fr CK_CatchAllRef HopUninterruptible 0 2 0]
shadowTab :: ExnTable
shadowTab = ExnTable [(0, 0)]
  [fr CK_CatchAll HopCatch 0 0 0, fr CK_Catch HopCatch 0 1 0]
dupTab :: ExnTable
dupTab = ExnTable [(0, 0)]
  [fr CK_Catch HopCatch 0 0 0, fr CK_CatchRef HopMasked 0 1 0]
exnDec :: ExnTable -> String; exnDec t = e2s (fmap (const ()) (decodeExnTable 2 3 (BS.pack (encodeExnTable t))))
main :: IO ()
main = mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v))
  [ ("shadow-check", chk [CatchAll 0, CatchTag 0 1])
  , ("duptag-check", chk [CatchTag 0 0, CatchRef 0 1])
  , ("duprev-check", chk [CatchRef 0 1, CatchTag 0 0])
  , ("second-all", chk [CatchAll 0, CatchAllRef 1])
  , ("shadow-decode", dec [CatchAll 0, CatchTag 0 1])
  , ("duptag-decode", dec [CatchTag 0 0, CatchRef 0 1])
  , ("exn-shadow", e2s (checkExnTable 2 3 shadowTab))
  , ("exn-duptag", e2s (checkExnTable 2 3 dupTab))
  , ("exn-shadow-decode", exnDec shadowTab)
  , ("exn-duptag-decode", exnDec dupTab)
  , ("good-check", chk [CatchTag 0 0, CatchRef 1 1, CatchAllRef 2])
  , ("good-decode", dec [CatchTag 0 0, CatchRef 1 1, CatchAllRef 2])
  , ("good-exn", e2s (checkExnTable 2 3 goodTab))
  , ("good-exn-decode", exnDec goodTab)
  , ("coalesce-repairs", chk (coalesceCatches [CatchTag 0 0, CatchTag 0 0, CatchAll 1, CatchTag 1 2]))
  , ("coalesce-duptag", chk (coalesceCatches [CatchTag 0 0, CatchRef 0 1]))
  , ("route-sync-masked", d2s (routeThrow MaskedUninterruptible 0))
  , ("route-sync-interr", d2s (routeThrow MaskedInterruptible 0))
  , ("route-async-unmasked", d2s (routeThrow Unmasked 1))
  , ("route-async-masked", d2s (routeThrow MaskedInterruptible 1))
  , ("route-async-uninterr", d2s (routeThrow MaskedUninterruptible 1))
  , ("route-unknown", d2s (routeThrow Unmasked 2))
  , ("route-unknown-masked", d2s (routeThrow MaskedUninterruptible 7))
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
    (src / "w282s9c.cabal").write_text("cabal-version: 3.0\nname: w282s9c\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
      "library\n  exposed-modules: WasmGcAst, WasmGcLeb128, WasmGcAbiImport, WasmGcExnDispatch, WasmGcExnTable\n  hs-source-dirs: .\n"
      "  ghc-options: " + " ".join(FLAGS) + "\n  build-depends: base, bytestring, containers\n  default-language: Haskell2010\n", encoding="utf-8")
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:w282s9c", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class ExnMaskRoutingTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w282s9c-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        proc = run([str(cls.bin)], cls.work); assert proc.returncode == 0, proc.stderr[-2000:]
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_shadowed_and_duplicate_routing_refused(self) -> None:
        o = self.out
        for key in ("shadow-check", "duptag-check", "duprev-check", "second-all", "shadow-decode", "duptag-decode"):
            self.assertTrue(o[key].startswith("Left exn-dispatch: "), key + ": " + o[key])
        self.assertIn("after catch_all", o["shadow-check"]); self.assertIn("after catch_all", o["second-all"])
        self.assertIn("duplicate catch tag", o["duptag-check"]); self.assertIn("duplicate catch tag", o["duprev-check"])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_canonical_routing_and_mask_delivery(self) -> None:
        o = self.out
        self.assertEqual(o["good-check"], "Right ok"); self.assertEqual(o["good-decode"], "Right [CatchTag 0 0,CatchRef 1 1,CatchAllRef 2]")
        self.assertEqual(o["good-exn"], "Right ok"); self.assertEqual(o["good-exn-decode"], "Right ok")
        self.assertEqual(o["coalesce-repairs"], "Right ok")
        self.assertEqual(o["route-sync-masked"], "Right DeliverNow"); self.assertEqual(o["route-sync-interr"], "Right DeliverNow")
        self.assertEqual(o["route-async-unmasked"], "Right DeliverNow")
        self.assertEqual(o["route-async-masked"], "Right DeferUntilUnmask"); self.assertEqual(o["route-async-uninterr"], "Right DeferUntilUnmask")
    def test_3_negative_frame_routing_and_unknown_throw_tags(self) -> None:
        o = self.out
        for key in ("exn-shadow", "exn-duptag", "exn-shadow-decode", "exn-duptag-decode"):
            self.assertTrue(o[key].startswith("Left exn-table: "), key + ": " + o[key])
        self.assertIn("after catch_all", o["exn-shadow"]); self.assertIn("duplicate handler tag", o["exn-duptag"])
        self.assertTrue(o["coalesce-duptag"].startswith("Left exn-dispatch: "), o["coalesce-duptag"])
        self.assertIn("outside RTS sync/async routing", o["route-unknown"]); self.assertIn("outside RTS sync/async routing", o["route-unknown-masked"])
if __name__ == "__main__":
    unittest.main()
