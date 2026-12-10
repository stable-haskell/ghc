#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273 INV-QUAL-007 canonical .bmstg normalization triad.
Regression: identical ASTs whose local binders differ only in source
uniques (miOrdinal: 0/1/2 vs 100/207/9999 vs permuted) froze to distinct
.bmstg bytes and CAS digests, so alpha-equivalent modules missed cache.
Positive (+): all unique variants encode to identical canonical bytes,
share one CAS digest/lookup, checked-decode round-trips, idempotent.
Negative (-): a renamed binder (not a unique change) still differs;
magic-flip/truncations refuse fail-closed; raw freeze is not canonical.
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
PIPE = ROOT / "native-hs/mstg/UnifiedMstgPhasePipe.hs"
BIN = ROOT / ".build/w273-s8d/harness"; OBJ = ROOT / ".build/w273-s8d/obj"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary)
import UnifiedMstgPhasePipe (casDigestModule, casInsert, casLookup,
  decodeBmstgBytesChecked, decodeBmstgBytesCheckedSafe, emptyCasStore,
  encodeBmstgBytes, normalizeBmstgBinderUniques)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
check :: String -> Bool -> IO (); check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
lb :: String -> Integer -> MstgBinder; lb n o = MstgBinder (localIdent n o) [MstgRep "int"] Nothing
mkMod :: String -> Integer -> Integer -> Integer -> MstgModule; mkMod yName ox oy oz =
  let x = lb "x" ox; y = lb yName oy; z = lb "z" oz
      entry = MstgBinder (MstgIdent (Just "probe") (Just "Main") "v" "entry" Nothing Nothing) [MstgRep "int"] (Just False)
      body = MLet False [MstgBind z (MThunk (MOp (MPrimOp "+#") [MVarArg (binderIdent x), MVarArg (binderIdent y)] [MstgRep "int"] Nothing))] (MVar (binderIdent z))
      bind1 = MstgBind entry (MClosure "updatable" "dont-care" [] [x, y] body (Just [MstgRep "int"]) Nothing)
  in MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind1]]
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
main :: IO (); main = do
  let base = mkMod "y" 0 1 2; high = mkMod "y" 100 207 9999
      perm = mkMod "y" 2 0 1; renamed = mkMod "yy" 0 1 2
      eb = encodeBmstgBytes base; eh = encodeBmstgBytes high; ep = encodeBmstgBytes perm
  check "canon-equal-all-uniques" (eb == eh && eb == ep)
  check "raw-freeze-not-canonical" (freezeBinary high /= eh && freezeBinary base /= freezeBinary high)
  check "cas-digest-equal" (casDigestModule base == casDigestModule high && casDigestModule base == casDigestModule perm)
  check "cas-lookup-cross-unique" (casLookup (casInsert emptyCasStore base) high == Just eb)
  case decodeBmstgBytesChecked eh of
    Left e -> failWith ("FAIL decode-roundtrip " ++ e)
    Right mm -> check "decode-roundtrip" (encodeBmstgBytes mm == eb && freezeBinary mm == eh)
  check "idempotent" (let n1 = normalizeBmstgBinderUniques high in normalizeBmstgBinderUniques n1 == n1 && encodeBmstgBytes n1 == eb)
  check "renamed-binder-differs" (encodeBmstgBytes renamed /= eb)
  check "top-level-untouched" (case mstgItems (normalizeBmstgBinderUniques high) of
    [MBindGroup _ [MstgBind b _]] -> miOrdinal (binderIdent b) == Nothing; _ -> False)
  let cuts = [BS.take n eh | n <- [0, 5, 9]] ++ [BS.dropEnd 1 eh, BS.cons 0x58 (BS.tail eh)]
  oks <- mapM (\bs -> isL <$> decodeBmstgBytesCheckedSafe bs) cuts
  check "corrupt-refused" (and oks && length oks == 5)
'''
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]

def build():
    ghc = shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found (set PATH)"
    owned = [PIPE, Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime() for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = subprocess.run([ghc, "--make", "-j4", "-O1", *STRICT, "-threaded", "-hide-all-packages",
                        *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src),
                        "-outputdir", str(OBJ), "-o", str(BIN)], capture_output=True, timeout=3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")

class BmstgCanonicalNormTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build()
        r = subprocess.run([str(BIN)], capture_output=True, timeout=300)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-2000:]
        cls.out = r.stdout.decode()

    def test_regression_surface_wired(self):
        src = PIPE.read_text(encoding="utf-8")
        for n in ("normalizeBmstgBinderUniques", "encodeBmstgBytes"):
            self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_canonical_across_uniques(self):
        for m in ("canon-equal-all-uniques", "cas-digest-equal", "cas-lookup-cross-unique",
                  "decode-roundtrip", "idempotent", "top-level-untouched"):
            self.assertIn("OK " + m, self.out)

    def test_negative_overnorm_and_corrupt_refuse(self):
        for m in ("raw-freeze-not-canonical", "renamed-binder-differs", "corrupt-refused"):
            self.assertIn("OK " + m, self.out)
        self.assertNotIn("FAIL", self.out)

if __name__ == "__main__":
    unittest.main()
