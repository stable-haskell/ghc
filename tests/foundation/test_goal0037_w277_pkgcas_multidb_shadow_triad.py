#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s8b: .pkg-cas stacked package-DB shadowing triad.

Regression: a tampered self-hash index (pack record whose upSelfHash no
longer matches sha256(unitId)) was silently accepted by resolveUnitPacks
and flat duplicate unit-ids had no layered meaning at all.
Positive (+): layers are priority-ordered (head = topmost); the highest
layer carrying a unit-id wins deterministically (permuting a layer does
not change the dependencies-first order), the shadowed copy is excluded,
and PkgCasReader.resolveStackedPacks mirrors the in-memory loader.
Negative (-): duplicates within one layer, corrupt self-hash/TOC
indices, epoch drift among winners, missing providers, and flipped pack
bytes all refuse fail-closed. pkg-cas.cabal is built -Wall -Werror.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w277-s8b/harness"; HS_FILES = ("PkgCasFormat.hs", "PkgCasHash.hs", "PkgCasReader.hs", "PkgCasWriter.hs", "PkgCasUnitLoader.hs")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.List (isInfixOf)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (CasKeyProfile (..), MmapMode (..), Pack (..), checkPackTocIndex, closePack, openPkgCas, resolveStackedPacks)
import PkgCasUnitLoader
import PkgCasWriter
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
h :: String -> B.ByteString; h = sha256 . utf8Encode
mkFp :: String -> CasFingerprint; mkFp r = case mkCasFingerprintWithProfile "compiler-1" r "codegen-1" (CasKeyProfile "aarch64-apple-darwin" "rts-abi-1" 2) of Right fp -> fp; Left e -> error e
fp0, fpRts :: CasFingerprint; fp0 = mkFp "rts-1"; fpRts = mkFp "rts-2"
mkUnit :: String -> String -> String -> [ReExportSpec] -> PkgCasUnit
mkUnit uid md occ re = PkgCasUnit { puUnitId=uid, puWireHash=cfCompiler fp0, puCallHash=cfCodegen fp0, puRtsHash=cfRts fp0, puIfaceHash=h ("iface:"++uid++md), puBackend=1, puBits=8, puPurity=1, puPureProfile=True, puIndefinite=False, puModules=[ModuleSpec "p" md 1 0 0], puSccs=[SccSpec "p" md occ NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (h ("type:"++occ)) (h ("unfold:"++occ)) (h ("sem:"++occ)) (h ("mstg:"++occ)) Nothing], puReexports=re, puCoh=[], puFixities=[], puCodes=[], puHeaders=[], puLibs=[], puHoles=[] }
topA, botA, libb, driftB :: PkgCasUnit
topA = mkUnit "liba-1" "TopMod" "fTop" []
botA = mkUnit "liba-1" "BotMod" "fBot" []
libb = mkUnit "libb-1" "LibB" "fB" [ReExportSpec "LibB" "fB" NsValue "liba-1" "TopMod" "fTop"]
driftB = libb { puRtsHash = cfRts fpRts }
die :: String -> IO a; die m = do hPutStrLn stderr m; exitFailure
tag :: Either PkgCasError [UnitPack] -> String; tag (Left e) = "Left " ++ pceReason e; tag (Right ps) = "Right " ++ show (map upUnitId ps)
tagR :: Either PkgCasError [Pack] -> String; tagR (Left e) = "Left " ++ pceReason e; tagR (Right ps) = "Right " ++ show (map packUnitId ps)
openU :: PkgCasUnit -> IO UnitPack; openU u = do (bs, _) <- either (die . pceReason) pure (buildPkgCas u); either (die . pceReason) pure (openUnitPack bs)
endsTop :: [Pack] -> String; endsTop ps = case [pk | pk <- ps, packUnitId pk == utf8Encode "liba-1"] of [pk] -> show ("top.pkg-cas" `isInfixOf` packPath pk); _ -> "NONE"
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["run", dir] -> do
      pt <- openU topA; pb <- openU botA; pl <- openU libb
      (bt, _) <- either (die . pceReason) pure (buildPkgCas topA); B.writeFile (dir ++ "/top.pkg-cas") bt
      (bb, _) <- either (die . pceReason) pure (buildPkgCas botA); B.writeFile (dir ++ "/bot.pkg-cas") bb
      (bl, _) <- either (die . pceReason) pure (buildPkgCas libb); B.writeFile (dir ++ "/libb.pkg-cas") bl
      (pkD, _) <- either (die . pceReason) pure (buildPkgCas driftB); pd <- either (die . pceReason) pure (openUnitPack pkD)
      rre <- stackRead (dir ++ "/top.pkg-cas"); rt <- either (die . pceReason) pure rre
      rbe <- stackRead (dir ++ "/bot.pkg-cas"); rb <- either (die . pceReason) pure rbe
      rle <- stackRead (dir ++ "/libb.pkg-cas"); rl <- either (die . pceReason) pure rle
      let stacked = resolveStackedUnitPacks [[pt], [pb, pl]]
          permuted = resolveStackedUnitPacks [[pt], [pl, pb]]
          winner = case stacked of Right ps -> [p | p <- ps, upUnitId p == "liba-1"]; _ -> []
          badHash = pt { upSelfHash = h "evil" }
          badToc = rt { packToc = dupToc rt }
          stackedR = resolveStackedPacks [[rt], [rb, rl]]
      mapM_ putStrLn
        [ "stacked=" ++ tag stacked, "permuted-same=" ++ show (tag permuted == tag stacked)
        , "winner-top=" ++ show (case winner of [w] -> lookupUnitSymbol w "p" "TopMod" "fTop" NsValue; _ -> Left (pkgCasCorrupt "x" 0 0 "none"))
        , "winner-bot=" ++ show (case winner of [w] -> lookupUnitSymbol w "p" "BotMod" "fBot" NsValue; _ -> Left (pkgCasCorrupt "x" 0 0 "none"))
        , "empty=" ++ tag (resolveStackedUnitPacks [[], []])
        , "regression-tamper=" ++ tag (resolveUnitPacks [badHash])
        , "regression-tamper-stacked=" ++ tag (resolveStackedUnitPacks [[badHash]])
        , "flat-dup=" ++ tag (resolveUnitPacks [pt, pb])
        , "layer-dup=" ++ tag (resolveStackedUnitPacks [[pt, pb]])
        , "epoch-drift=" ++ tag (resolveStackedUnitPacks [[pt], [pd]])
        , "missing-provider=" ++ tag (resolveStackedUnitPacks [[pl]])
        , "reader-stacked=" ++ tagR stackedR
        , "reader-top=" ++ case stackedR of Right ps -> endsTop ps; Left _ -> "Left"
        , "reader-layer-dup=" ++ tagR (resolveStackedPacks [[rt, rb]])
        , "reader-bad-toc=" ++ show (checkPackTocIndex badToc) ]
    ["open", path] -> do
      bytes <- B.readFile path
      case openUnitPack bytes of
        Left e -> putStrLn ("OPEN-REFUSED loader:" ++ pceReason e)
        Right _ -> do re <- openPkgCas ForcePRead path; case re of Left e -> putStrLn ("OPEN-REFUSED reader:" ++ pceReason e); Right rp -> do closePack rp; putStrLn "OPEN-OK"
    _ -> die "usage"
  where
    stackRead path = openPkgCas ForcePRead path
    dupToc rp = case packToc rp of (t : ts) -> t : t : ts; [] -> []
'''
def run(cmd, cwd, timeout=900, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def build_harness(work: Path) -> Path:
    ghc = os.environ.get("GHC") or shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [MSTG / n for n in HS_FILES] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers directory filepath unix".split() for x in ("-package", p)]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([ghc, "--make", "-O0", *flags, "-hide-all-packages", *pkgs, f"-i{MSTG}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"), str(harness)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def cabal_build(work: Path) -> None:
    cabal = shutil.which("cabal"); assert cabal, "cabal not on PATH"
    src = work / "cabal-src"; src.mkdir(parents=True, exist_ok=True); shutil.copy(MSTG / "pkg-cas.cabal", src / "pkg-cas.cabal")
    for f in glob.glob(str(MSTG / "PkgCas*.hs")): shutil.copy(f, src / Path(f).name)
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:pkg-cas", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class PkgCasStackedShadowTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277s8b-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        proc = run([str(cls.bin), "run", str(cls.work)], cls.work, 300)
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.o = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def open_out(self, data: bytes, name: str) -> str:
        path = self.work / name; path.write_bytes(data)
        proc = run([str(self.bin), "open", str(path)], self.work, 120)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:]); return proc.stdout.strip()
    def test_1_regression_corrupt_index_and_flat_dup(self) -> None:
        self.assertIn("selfHash index mismatch: liba-1", self.o["regression-tamper"])
        self.assertIn("selfHash index mismatch: liba-1", self.o["regression-tamper-stacked"])
        self.assertIn("duplicate unit: liba-1", self.o["flat-dup"])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_topmost_wins_deterministic(self) -> None:
        self.assertEqual(self.o["stacked"], 'Right ["liba-1","libb-1"]'); self.assertEqual(self.o["permuted-same"], "True")
        self.assertEqual(self.o["winner-top"], "Right (Just 0)"); self.assertEqual(self.o["winner-bot"], "Right Nothing")
        self.assertEqual(self.o["empty"], "Right []"); self.assertEqual(self.o["reader-top"], "True")
        self.assertEqual(self.o["reader-stacked"].count("liba-1"), 1); self.assertIn("libb-1", self.o["reader-stacked"])
    def test_3_negative_layer_dup_drift_missing_corrupt(self) -> None:
        self.assertIn("duplicate unit: liba-1", self.o["layer-dup"]); self.assertIn("epoch drift: rts", self.o["epoch-drift"])
        self.assertIn("unknown unit dependency", self.o["missing-provider"])
        self.assertIn("duplicate unit in layer", self.o["reader-layer-dup"]); self.assertIn("duplicate TOC section tag", self.o["reader-bad-toc"])
        good = bytearray((self.work / "libb.pkg-cas").read_bytes()); flipped = bytearray(good); flipped[len(flipped) // 2] ^= 0xFF
        for name, data in {"flip": bytes(flipped), "trunc": bytes(good[:500]), "empty": b""}.items():
            self.assertTrue(self.open_out(data, f"{name}.pkg-cas").startswith("OPEN-REFUSED"), name)
        self.assertEqual(self.open_out(bytes(good), "good.pkg-cas"), "OPEN-OK")
if __name__ == "__main__": unittest.main()
