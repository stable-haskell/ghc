#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-g07): epoch-stamped CoreSem disk cache + hashing.
Regression: disk entries carried no epoch stamp, so a legacy (pre-stamp) entry
was served as a hit, wrong-slot symbol rows leaked, and no format epoch existed
for external verifiers (INV-COMP-008). Fix (Note [W287g07 Epoch-Stamped Sem
Disk Entries]): entries stamped with defaultSemEpoch; cache fallback and
readEntryDiskEpoch refuse missing/mismatched stamps, sidecar rows must match
(H_sem, projIdx), driverSemEpoch folds defaultSemEpoch, Case binders hash
their type, hasher total. Positive: round-trip, distinct epochs, alpha-rename
invariance, Java stamp cross-check. Negative: legacy/mismatched/corrupt fail
closed (miss or empty symbols, never a hit)."""
from __future__ import annotations
import glob, shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
GHC = ROOT / ".build" / "test-w287g07"
PROBE = r'''
module Main (main) where
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.List (sort)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import GHC.Clock (getMonotonicTimeNSec)
import CoreSemCache
import CoreSemDriver (DriverConfig (..), ModuleHash (..), defaultDriverConfig, driverSemEpoch, hashCoreFiles)
import CoreSemHasher (SccHash (..))
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name (getOccName)
import GHC.Types.Var (varName)
leg bad n b = putStrLn ((if b then "ok w287: " else "FAIL ") ++ n) >> when (not b) (modifyIORef' bad (+ 1))
main :: IO ()
main = do
  (libdir : _) <- getArgs
  bad <- newIORef 0
  Right h <- return (hash256FromHex (replicate 64 'a'))
  let e = SemSummaryEntry h 0 (SemOptFacts 1 False [] [] Nothing 3) (BS.pack [1, 2, 3]) Nothing []
      sym = SymbolEntry 7 "u" "M" "o" "v" "F.hs" 1 1 2 2 h 0
      badSym = sym { symProj = 9 }
  base <- getTemporaryDirectory; stamp <- getMonotonicTimeNSec
  let root = base </> ("w287g07-" ++ show stamp); dir = root </> "cache"
  createDirectoryIfMissing True dir
  c1 <- newCoreSemCacheEpoch 424242 (Just dir) defaultMaxEntries defaultMaxBytes
  insertSemCache c1 e [sym]
  c2 <- newCoreSemCacheEpoch 424242 (Just dir) defaultMaxEntries defaultMaxBytes
  hit2 <- lookupSemCache c2 h 0
  leg bad "p-roundtrip" (hit2 == Just e)
  let ldir = root </> "legacy"; lpath = semEntryPath ldir h 0
  createDirectoryIfMissing True (takeDirectory lpath)
  BS.writeFile lpath (encodeEntryJSON e)
  cl <- newCoreSemCache (Just ldir) defaultMaxEntries defaultMaxBytes
  leg bad "r-legacy-disk" . (== Nothing) =<< lookupSemCache cl h 0
  let sdir = root </> "sym"
  c3 <- newCoreSemCacheEpoch 424242 (Just sdir) defaultMaxEntries defaultMaxBytes
  insertSemCache c3 e [sym]
  BS.writeFile (semSymPath sdir h 0) (encodeSymbolsJSON [badSym])
  leg bad "n-sym-mismatch" . (== Just (e, [])) =<< readEntryDisk sdir h 0
  let gdir = root </> "garbage"; gpath = semEntryPath gdir h 0
  createDirectoryIfMissing True (takeDirectory gpath)
  BS.writeFile gpath (BS.pack (map (fromIntegral . fromEnum) "not json {{"))
  leg bad "n-corrupt-entry" . (== Nothing) =<< readEntryDisk gdir h 0
  let a = semEpochFor ["a", "b"]
  leg bad "p-epoch-02" (a /= semEpochFor ["b", "a"] && a /= semEpochFor ["ab"] && a /= semEpochFor [])
  leg bad "p-driver-epoch" (driverSemEpoch defaultDriverConfig /= driverSemEpoch defaultDriverConfig { dcExtraFlags = ["-O2"] })
  let alphaSrc nm x y g b c = unlines
        [ "module Alpha where", nm ++ " :: Int -> Int", nm ++ " " ++ x
        , "  = case " ++ x ++ " of { " ++ y ++ " -> " ++ g ++ " " ++ y ++ " 1 }"
        , g ++ " :: Int -> Int -> Int", g ++ " " ++ x ++ " " ++ b, "  = let " ++ c ++ " = " ++ x ++ " + " ++ b ++ " in " ++ c ++ " * 2" ]
      d1 = root </> "a1"; d2 = root </> "a2"
  createDirectoryIfMissing True d1; createDirectoryIfMissing True d2
  writeFile (d1 </> "Alpha.hs") (alphaSrc "f" "x" "y" "g" "b" "c")
  writeFile (d2 </> "Alpha.hs") (alphaSrc "f" "p" "q" "g" "n" "k")
  let collect (Right mhs) = sort [(occNameString (getOccName (varName v)), i, hash256Hex (shSem sh)) | mh <- mhs, sh <- mhSccs mh, (v, i) <- shMembers sh]
      collect (Left _) = []
      cfg d = defaultDriverConfig { dcGhcLibdir = libdir, dcExtraFlags = ["-i" ++ d] }
  r1 <- hashCoreFiles (cfg d1) [d1 </> "Alpha.hs"]
  r2 <- hashCoreFiles (cfg d2) [d2 </> "Alpha.hs"]
  leg bad "p-alpha-rename" (not (null (collect r1)) && collect r1 == collect r2)
  putStrLn ("FILE " ++ semEntryPath dir h 0); putStrLn ("EPOCH " ++ show defaultSemEpoch)
  n <- readIORef bad; when (n > 0) exitFailure
'''
JAVA = r'''
package w287; import java.nio.file.*; import java.util.regex.*;
public final class W287EpochCheck {
  public static void main(String[] a) throws Exception {
    Matcher m = Pattern.compile("\"epoch\":(\\d+)").matcher(Files.readString(Path.of(a[0])));
    if (m.find()) System.out.println("JAVAEPOCH " + m.group(1));
    else { System.out.println("JAVAEPOCH MISSING"); System.exit(1); } } }
'''
def _run() -> str:
    GHC.mkdir(parents=True, exist_ok=True); src = GHC / "src"; src.mkdir(exist_ok=True)
    probe = src / "Probe.hs"; probe.write_text(PROBE, encoding="utf-8")
    ghc = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    if not Path(ghc).is_file(): ghc = shutil.which("ghc") or "ghc"
    iconv = next((p for p in glob.glob("/nix/store/*libiconv-*/lib") if Path(p).is_dir()), None)
    cmd = [ghc, "--make", "-O1", "-Wall", "-package", "ghc", "-inative-hs/mstg", str(probe),
           "-outputdir", str(GHC / "obj"), "-o", str(GHC / "probe")]
    if iconv: cmd.append("-optl-L" + iconv)
    p = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    libdir = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"
    if not Path(libdir).is_dir(): libdir = subprocess.run([ghc, "--print-libdir"], capture_output=True, text=True).stdout.strip()
    p = subprocess.run([str(GHC / "probe"), libdir], cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    out = p.stdout + p.stderr
    if p.returncode == 0:
        path = next((l[5:] for l in out.splitlines() if l.startswith("FILE ")), "")
        ep = next((l[6:] for l in out.splitlines() if l.startswith("EPOCH ")), "")
        jf = src / "W287EpochCheck.java"; jf.write_text(JAVA, encoding="utf-8")
        j = subprocess.run([shutil.which("java") or "java", "-cp", str(cached_javac([jf])),
                            "w287.W287EpochCheck", path], capture_output=True, text=True, timeout=120)
        assert j.returncode == 0, j.stdout + j.stderr
        out += "\nok w287: p-java-stamp\n" if ("JAVAEPOCH " + ep) in j.stdout else "\nFAIL w287: p-java-stamp " + j.stdout
    return out
class CoreSemCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run(); m = ROOT / "native-hs/mstg"
        cls.cache = (m / "CoreSemCache.hs").read_text(); cls.hasher = (m / "CoreSemHasher.hs").read_text(); cls.driver = (m / "CoreSemDriver.hs").read_text()
    def test_regression_epoch_stamp(self) -> None:
        self.assertIn("ok w287: r-legacy-disk", self.out, self.out)
        self.assertIn("ok w287: p-java-stamp", self.out, self.out)
        self.assertIn("readEntryDiskEpoch", self.cache); self.assertIn("decodeEntryJSONEpoch", self.cache)
        self.assertIn("verifyReceiptEpoch", self.driver)
    def test_positive(self) -> None:
        for leg in ("p-roundtrip", "p-epoch-02", "p-driver-epoch", "p-alpha-rename"):
            self.assertIn("ok w287: " + leg, self.out, leg)
        self.assertGreaterEqual(self.hasher.count("encType ee (varType b)"), 3)
    def test_negative_and_loc(self) -> None:
        for leg in ("n-sym-mismatch", "n-corrupt-entry"):
            self.assertIn("ok w287: " + leg, self.out, leg)
        self.assertNotIn('error "', self.hasher)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
