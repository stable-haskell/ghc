#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w283-s8b): composable Phase IR pipes triad.
Regression: a dangling Core CVar linted clean and commuted silently.
Fix: closed-module dangling checks in PhaseLinter (Core, STG con-rhs),
the PhaseIrs header contract rechecked by thaw*Checked, lint-gated commute.
Positive: four-phase bin+txt+checked roundtrip, stdin->stdout chain.
Negative: dangling/tuple/corrupt refuse empty-stdout; USTG open by design."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w283-s8b", ROOT / ".build/w283-s8b/harness", ROOT / ".build/w283-s8b/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("PhaseIrs.hs", "PhaseLinter.hs", "PhasePipeline.hs")]
HARNESS = r"""{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import qualified Data.ByteString as BS
import Data.Bits (shiftR, (.&.))
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import DualWireCodec
import PhaseIrs
import PhaseLinter
import PhasePipeline
die m = hPutStrLn stderr m >> exitFailure
need c m = if c then pure () else die m
intT = TyConApp intTyCon []
mkC n i = CoreId n (Unique "v" i) intT stdIdInfo False
verBytes = map fromIntegral [(irWireVersion `shiftR` 24) .&. 255, (irWireVersion `shiftR` 16) .&. 255, (irWireVersion `shiftR` 8) .&. 255, irWireVersion .&. 255]
hdr magic bs = BS.unpack (BS.take 4 bs) == map (fromIntegral . fromEnum) magic && BS.unpack (BS.take 4 (BS.drop 4 bs)) == verBytes
ghostCore = CoreModule "C" [] [CNonRec (mkC "x" 1) (CVar (mkC "ghost" 99))] [] []
wideDc = DataCon "MkWide" (Unique "dc" 60) 1 [intT] [IntRep] "Wide"
ghostStg = StgModule "S" [] [StgNonRec (StgId "t" (Unique "v" 1) intT [LiftedRep] stdIdInfo) (StgCon wideDc [StgVarArg (StgId "ghost" (Unique "v" 99) intT [IntRep] stdIdInfo)])]
tupleUstg = UstgModule "U" [] [UstgNonRec (UstgId "t" (Unique "v" 1) intT (TupleRep [IntRep, IntRep]) stdIdInfo) (UstgThunk (UstgClosure Updatable []) (ULit (MachInt 0 IntRep)))]
leftOnly (Left _) _ = pure ()
leftOnly (Right _) m = die m
pipe thaw step = do
  bs <- BS.getContents
  case thaw bs >>= step of
    Left e -> die e
    Right out -> BS.putStr out
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("roundtrip" : dir : _) -> do
      need (coreLint sampleCoreModule == [] && stgLint sampleStgModule == [] && ustgLint sampleUstgModule == [] && cmmLint sampleCmmModule == []) "sample-lint"
      need (hdr coreIrMagic (freezeBin sampleCoreModule) && hdr stgIrMagic (freezeBin sampleStgModule) && hdr ustgIrMagic (freezeBin sampleUstgModule) && hdr cmmIrMagic (freezeBin sampleCmmModule)) "headers"
      need (thawBin sampleCoreModule (freezeBin sampleCoreModule) == Right sampleCoreModule && thawTxt sampleCoreModule (freezeTxt sampleCoreModule) == Right sampleCoreModule) "rt-core"
      need (thawBin sampleStgModule (freezeBin sampleStgModule) == Right sampleStgModule && thawTxt sampleStgModule (freezeTxt sampleStgModule) == Right sampleStgModule) "rt-stg"
      need (thawBin sampleUstgModule (freezeBin sampleUstgModule) == Right sampleUstgModule && thawTxt sampleUstgModule (freezeTxt sampleUstgModule) == Right sampleUstgModule) "rt-ustg"
      need (thawBin sampleCmmModule (freezeBin sampleCmmModule) == Right sampleCmmModule && thawTxt sampleCmmModule (freezeTxt sampleCmmModule) == Right sampleCmmModule) "rt-cmm"
      need (thawCoreChecked (freezeBin sampleCoreModule) == Right sampleCoreModule && thawStgChecked (freezeBin sampleStgModule) == Right sampleStgModule && thawUstgChecked (freezeBin sampleUstgModule) == Right sampleUstgModule && thawCmmChecked (freezeBin sampleCmmModule) == Right sampleCmmModule) "checked"
      case commuteMonolithic sampleCoreModule of
        Left e -> die e
        Right (dll, _) -> need (not (BS.null dll)) "commute-dll"
      BS.writeFile (dir ++ "/core.bin") (freezeBin sampleCoreModule) >> BS.writeFile (dir ++ "/stg.bin") (freezeBin sampleStgModule) >> BS.writeFile (dir ++ "/ustg.bin") (freezeBin sampleUstgModule) >> BS.writeFile (dir ++ "/cmm.bin") (freezeBin sampleCmmModule)
      putStrLn "ROUNDTRIP-OK"
    ("negatives" : _) -> do
      need (not (null (coreLint ghostCore))) "core-dangling-lint"
      leftOnly (thawCoreChecked (freezeBin ghostCore)) "core-dangling-thaw"
      case commuteMonolithic ghostCore of
        Left e -> need ("dangling" `isInfixOf` e) "commute-msg"
        Right _ -> die "commute-ghost"
      need (not (null (stgLint ghostStg))) "stg-con-dangling"
      leftOnly (thawStgChecked (freezeBin ghostStg)) "stg-con-thaw"
      leftOnly (thawUstgChecked (freezeBin tupleUstg)) "ustg-tuple-thaw"
      let sib = CoreModule "C" [] [CNonRec (mkC "f" 1) (CVar (mkC "g" 2)), CNonRec (mkC "g" 2) (CLit (MachInt 1 IntRep))] [] []
      need (coreLint sib == []) "core-sibling-ok"
      putStrLn "NEGATIVES-OK"
    ("pipe-core" : _) -> pipe thawCoreChecked (Right . freezeBin . runToDos coreToDos)
    ("lower-core" : _) -> pipe thawCoreChecked (Right . freezeBin . coreToStg . runToDos coreToDos)
    ("pipe-stg" : _) -> pipe thawStgChecked (Right . freezeBin . runToDos stgToDos)
    ("lower-stg" : _) -> pipe thawStgChecked (\m -> freezeBin <$> unariseStg (runToDos stgToDos m))
    ("pipe-ustg" : _) -> pipe thawUstgChecked (Right . freezeBin . runToDos ustgToDos)
    ("lower-ustg" : _) -> pipe thawUstgChecked (Right . freezeBin . ustgToCmm . runToDos ustgToDos)
    ("pipe-cmm" : _) -> pipe thawCmmChecked (Right . freezeBin . runToDos cmmToDos)
    _ -> die "usage: roundtrip DIR | negatives | pipe-*/lower-*"
"""
def run(cmd, inp=None, timeout=300):
    return subprocess.run(cmd, input=inp, capture_output=True, timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")) or sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp:
        return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers directory filepath process".split() for x in ("-package", p)]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([ghc, "--make", "-O0", *flags, "-threaded", "-hide-all-packages", *pkgs,
                f"-i{ROOT / 'native-hs/mstg'}", f"-i{ROOT / 'native-hs/clr'}", f"-i{ROOT / 'native-hs/jstg'}",
                "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=2400)
    assert proc.returncode == 0, proc.stderr.decode("utf-8", "replace")[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class PhaseIrPipeTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w283s8b-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.bin = build_harness()
    def close(self, mode, data):
        p = run([str(self.bin), mode], inp=data, timeout=120)
        assert p.returncode == 0, (mode, p.stderr.decode("utf-8", "replace")[-1500:])
        return p.stdout
    def test_regression_dangling_binders(self) -> None:
        p = run([str(self.bin), "negatives"], timeout=120)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace")[-1500:])
        self.assertIn(b"NEGATIVES-OK", p.stdout)
    def test_positive_roundtrip_and_pipe_chain(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        p = run([str(self.bin), "roundtrip", str(self.work)], timeout=180)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace")[-1500:])
        self.assertIn(b"ROUNDTRIP-OK", p.stdout)
        core = (self.work / "core.bin").read_bytes()
        self.assertEqual(core[:4], b"BCOR"); self.assertEqual(core[4:8], b"\x00\x00\x00\x01")
        data = core
        for mode, magic in (("lower-core", b"BSTG"), ("lower-stg", b"BUST"), ("lower-ustg", b"BCMM"), ("pipe-cmm", b"BCMM")):
            with self.subTest(mode=mode):
                data = self.close(mode, data); self.assertEqual(data[:4], magic)
        out = self.close("pipe-core", core); self.assertEqual(out[:4], b"BCOR")
    def test_negative_corrupt_streams_fail_closed(self) -> None:
        p = run([str(self.bin), "roundtrip", str(self.work)], timeout=180); self.assertEqual(p.returncode, 0)
        core = (self.work / "core.bin").read_bytes()
        badver = bytearray(core); badver[7] = 9
        variants = [b"X" + core[1:], bytes(badver), core[:5], core + b"\x00", b""]
        for i, bad in enumerate(variants):
            with self.subTest(variant=i):
                p = run([str(self.bin), "pipe-core"], inp=bad, timeout=120)
                self.assertNotEqual(p.returncode, 0); self.assertEqual(p.stdout, b"")
if __name__ == "__main__":
    unittest.main()
