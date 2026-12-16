#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 309 slot 02: MSTG wire codec + optimizer substitution triad.

Regression: thawBinary accepted non-canonical integer magnitudes
(negative zero, leading-zero magnitude) that freezeBinary never emits;
DualWireCodec readers recursed one frame per character.
Positive (+): valid/negative/big integers, long DualWire atoms, and a
case-of-known-constructor peephole fold round-trip and rewrite.
Negative (-): corrupt magic/version/truncation/trailing bytes, bad
DualWire tags/versions, and malformed shadowed binders fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec
import DualWireCodec
import MstgOpt
import MstgLint (LintError)
lid :: String -> Integer -> MstgIdent
lid n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
lb :: String -> Integer -> MstgBinder
lb n o = MstgBinder (lid n o) [] Nothing
entryB :: MstgBinder
entryB = MstgBinder (MstgIdent (Just "p") (Just "P") "v" "entry" Nothing Nothing) [] Nothing
modCharge :: Integer -> MstgModule
modCharge n = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind entryB (MClosure "updatable" "c" [] [] (MChargeBytes n (MLit (NumberLit "int" "1"))) Nothing Nothing)]]
verdict :: Either String a -> String
verdict r = either ("LEFT:"++) (const "RIGHT") r
gId :: String -> MstgIdent
gId n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
foldMod :: MstgModule
foldMod = MstgModule "p" "P" "jvm25" "3.0" [] []
  [MstgDataCon (gId "C") (gId "T") 1 1 (FieldReps [MstgRep "a"])]
  [MstgTyCon (gId "T") [(gId "C", 1)]] []
  [MBindGroup False [MstgBind (MstgBinder (gId "f") [] Nothing)
    (MClosure "updatable" "dont-care" [] [lb "y" 7]
      (MCase (MCon (gId "C") [MVarArg (lid "y" 7)]) (lb "s" 8) (MAlgAlt (gId "T"))
        [MstgAlt (MDataAlt (gId "C")) [MstgBinder (lid "x" 9) [MstgRep "a"] Nothing] (MVar (lid "x" 9))]) Nothing Nothing)]]
shadowMod :: MstgModule
shadowMod = MstgModule "p" "P" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind entryB (MClosure "updatable" "c" [] [lb "x" 0]
    (MLet False [MstgBind (lb "x" 0) (MThunk (MLit (NumberLit "int" "1")))] (MVar (lid "x" 0))) Nothing Nothing)]]
foldOut :: Either [LintError] MstgModule
foldOut = runMstgPipeline (defaultOptEnv jvm25Profile) [passPeephole] foldMod
directPass :: MstgModule -> MstgModule
directPass mm = case passPeephole of MstgPass _ f -> f (defaultOptEnv jvm25Profile) mm
main :: IO ()
main = do
  let bs = freezeBinary (modCharge 0)
      bl = BS.unpack bs
      negZero = BS.pack (take 65 bl ++ [1] ++ drop 66 bl)
      leadZero = BS.pack (take 65 bl ++ [0,2,0,0] ++ drop 67 bl)
      badMagic = BS.pack (99 : drop 1 bl)
      trunc = BS.pack (take 40 bl)
      verBad = BS.pack (take 5 bl ++ [4] ++ drop 6 bl)
      trail = BS.pack (bl ++ [0])
      longAtom = replicate 300000 'a'
      tree = SList [SAtom "x", SAtom "a b"]
  putStrLn ("negzero: " ++ verdict (thawBinary negZero))
  putStrLn ("leadzero: " ++ verdict (thawBinary leadZero))
  putStrLn ("badmagic: " ++ verdict (thawBinary badMagic))
  putStrLn ("trunc: " ++ verdict (thawBinary trunc))
  putStrLn ("verbad: " ++ verdict (thawBinary verBad))
  putStrLn ("trailing: " ++ verdict (thawBinary trail))
  putStrLn ("valid-roundtrip: " ++ verdict (roundTripBinaryBytes bs))
  putStrLn ("neg5-roundtrip: " ++ verdict (roundTripBinaryBytes (freezeBinary (modCharge (-5)))))
  putStrLn ("big-roundtrip: " ++ verdict (roundTripBinaryBytes (freezeBinary (modCharge 12345678901234567890))))
  case decodeBinary "BCORE" (encodeBinary "BCORE" (SAtom longAtom)) of
    Right (SAtom s) -> putStrLn ("dual-bin-long: " ++ show (length s == 300000))
    _ -> putStrLn "dual-bin-long: BAD"
  case parseSTree ("\"" ++ longAtom ++ "\"") of
    Right (SAtom s) -> putStrLn ("dual-txt-long: " ++ show (length s == 300000))
    _ -> putStrLn "dual-txt-long: BAD"
  putStrLn ("dual-badtag: " ++ verdict (decodeBinary "BCORE" (BS.pack [66,67,79,82,69,0,0,0,1,90])))
  putStrLn ("dual-badver: " ++ verdict (decodeBinary "BCORE" (BS.pack [66,67,79,82,69,0,0,0,2,65,0,0,0,0])))
  putStrLn ("dual-trunc: " ++ verdict (decodeBinary "BCORE" (BS.pack [66,67,79,82])))
  putStrLn ("dual-roundtrip: " ++ show ((decodeBinary "BCORE" (encodeBinary "BCORE" tree)) == Right tree))
  putStrLn ("dual-txt-roundtrip: " ++ show ((parseSTree (renderSTree tree)) == Right tree))
  putStrLn ("dual-determinism: " ++ show (encodeBinary "BCORE" tree == encodeBinary "BCORE" tree))
  case foldOut of
    Right mm2 -> putStrLn ("peephole-fold: " ++ concat [show e | MBindGroup _ bs2 <- mstgItems mm2, MstgBind _ (MClosure _ _ _ _ e _ _) <- bs2])
    Left es -> putStrLn ("peephole-fold: LEFT " ++ show es)
  putStrLn ("shadow-pipeline: " ++ verdict (either (Left . show) Right (runMstgPipeline (defaultOptEnv jvm25Profile) [passPeephole] shadowMod)))
  putStrLn ("shadow-direct-unchanged: " ++ show (directPass shadowMod == shadowMod))
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc-9.14.1") or shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    env = dict(os.environ); env.pop("GHCRTS", None); env["PATH"] = "/Users/angerman/.ghcup/bin:" + env.get("PATH", "")
    with tempfile.TemporaryDirectory(prefix="w309-s02-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        incs = [f"-i{ROOT/'native-hs'/d}" for d in ("mstg", "jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        pkgs = [x for p in ("base", "bytestring", "containers") for x in ("-package", p)]
        r = subprocess.run([ghc, "--make", "-j1", "-O0", *STRICT, "-hide-all-packages", *pkgs, *incs,
            "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500, env=env)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=300, env=env)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2].strip()) for l in p.stdout.splitlines() if ":" in l)
    return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        c = (ROOT / "native-hs/mstg/MstgCodec.hs").read_text()
        d = (ROOT / "native-hs/mstg/DualWireCodec.hs").read_text()
        o = (ROOT / "native-hs/mstg/MstgOpt.hs").read_text()
        g = (ROOT / "native-hs/mstg/MstgOptGeneral.hs").read_text()
        for n in ("non-canonical .bmstg integer (negative zero)", "leading zero"): self.assertIn(n, c)
        self.assertIn("utf8Decode input = fmap reverse (go input [])", d)
        self.assertIn("parseQuoted cs = go cs []", d)
        self.assertIn("if rec then extendBinds binds blocked else blocked", o)
        self.assertGreaterEqual(g.count("rhsBlocked rec binds blocked"), 4)
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_noncanonical(self):
        self.assertIn("negative zero", self.o.get("negzero", "")); self.assertIn("leading zero", self.o.get("leadzero", ""))
    def test_positive_roundtrips(self):
        for k in ("valid-roundtrip", "neg5-roundtrip", "big-roundtrip"): self.assertEqual(self.o.get(k), "RIGHT", k)
    def test_positive_dualwire(self):
        for k in ("dual-bin-long", "dual-txt-long", "dual-roundtrip", "dual-txt-roundtrip", "dual-determinism"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_positive_opt_fold(self):
        b = self.o.get("peephole-fold", ""); self.assertIn('"y"', b); self.assertNotIn('"x"', b); self.assertNotIn("MCase", b)
    def test_negative_corrupt(self):
        for k in ("badmagic", "trunc", "verbad", "trailing", "dual-badtag", "dual-badver", "dual-trunc"):
            self.assertTrue(self.o.get(k, "").startswith("LEFT:"), k)
    def test_negative_shadow(self):
        self.assertTrue(self.o.get("shadow-pipeline", "").startswith("LEFT:"))
        self.assertEqual(self.o.get("shadow-direct-unchanged"), "True")
if __name__ == "__main__": unittest.main()
