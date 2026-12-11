#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w290-g06: CilBlobSig/ClrIlcPipeline/ClrTargetInfo tightening (<=140 LOC).
Regression (pre-fix probe, all admitted): checkCanonicalCompressedUInt accepting
the 5-byte form of 0x20000000 in signature position, SZARRAY VOID / BYREF VOID /
BYREF BYREF type sigs in both directions, lone-surrogate UTF-8 emitted as CESU-8,
a control-char ilc flag token, edge-padded/invalid-char assembly names,
"a/.. /b.dll" and "a/.../b.dll" confined paths, and hostile macros spelled
"-Dlinux_HOST_OS=1" escaping the census. Positive: 29-bit canonical boundary,
SZARRAY-of-BYREF / BYREF-of-SZARRAY round-trips, valid UTF-8 boundaries,
interior-space assembly names, lone-dot confined segments, benign macro
spellings, and a confined sorted response file verified by a cached_javac
Java oracle. Negative: truncated/non-canonical integers, void/byref corrupt
blobs, blank/suffixed/separated assembly names, absolute/dotdot paths,
conflicting flags, and over-range target versions all fail closed.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"; CG = ROOT / "native-hs/codegen"; BUILD = ROOT / ".build/w290-g06"
HARNESS = r"""
module Main (main) where
import CilAst (CilType (..), CilTypeRef (..))
import CilBlobSig
import ClrIlcPipeline
import ClrTargetInfo
import Control.Monad (forM_)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
res :: CilTypeRef -> Either String TypeDefOrRef
res _ = Right (TDORTypeRef 7)
unres :: TypeDefOrRef -> Either String CilTypeRef
unres _ = Right (CilTypeRef (Just "System.Runtime") "System" "Object")
isL :: Either String a -> Bool
isL (Left _) = True; isL (Right _) = False
isR :: Either String a -> Bool
isR = not . isL
sub :: String -> String -> Bool
sub needle hay = any (needle `isPrefixOf'`) (tails' hay) where
  isPrefixOf' [] _ = True; isPrefixOf' (x:xs) (y:ys) = x == y && isPrefixOf' xs ys; isPrefixOf' _ [] = False
  tails' [] = [[]]; tails' s@(_:r) = s : tails' r
txt :: Either String String -> String
txt (Right s) = s; txt (Left _) = ""
eitherStr :: Either String a -> String
eitherStr (Left e) = e; eitherStr (Right _) = ""
checks :: [(String, Bool)]
checks =
  [ ("r-canon5byte", isL (checkCanonicalCompressedUInt (encodeCompressedUInt 0x20000000)) && sub "29-bit" (eitherStr (checkCanonicalCompressedUInt (encodeCompressedUInt 0x20000000))))
  , ("r-szarray-void", isL (encodeTypeSig res (TSzArray TVoid)) && isL (decodeTypeSig unres [0x1D, 0x01]) && sub "SZARRAY of VOID" (eitherStr (decodeTypeSig unres [0x1D, 0x01])))
  , ("r-byref-void", isL (encodeTypeSig res (TByRef TVoid)) && isL (decodeTypeSig unres [0x10, 0x01]))
  , ("r-byref-byref", isL (encodeTypeSig res (TByRef (TByRef TInt32))) && isL (decodeTypeSig unres [0x10, 0x10, 0x08]) && sub "BYREF to BYREF" (eitherStr (decodeTypeSig unres [0x10, 0x10, 0x08])))
  , ("r-utf8-surrogate", encodeUtf8 "\xD800" == [0xEF, 0xBF, 0xBD] && encodeUtf8 "\xDC00x" == [0xEF, 0xBF, 0xBD, 0x78])
  , ("r-flag-control", isL (validateIlcCapFlags ["--trimmode:full", "--foo\x01\&bar"]))
  , ("r-asm-edges-chars", all (isL . validateAssemblyName) [" app", "app ", "app.", "app*", "app?", "a|b", "a<b"])
  , ("r-confine-dotspace", all (not . isConfinedPath) ["a/.. /b.dll", "a/.../b.dll", "a/.. ./b.dll"] && all (isL . confineOutputPath) ["a/.. /b.dll", "a/.../b.dll"])
  , ("r-macro-spellings", clrLeakedHostMacros ["-Dlinux_HOST_OS=1"] == ["linux_HOST_OS"] && clrLeakedHostMacros ["darwin_HOST_OS=1", "-Dmingw32_HOST_OS"] == ["darwin_HOST_OS", "mingw32_HOST_OS"])
  , ("p-canon-boundary", checkCanonicalCompressedUInt (encodeCompressedUInt 0x1FFFFFFF) == Right 0x1FFFFFFF && checkCanonicalCompressedUInt [0x2A] == Right 42 && checkCanonicalCompressedUInt (encodeCompressedUInt 16384) == Right 16384)
  , ("p-valid-nesting", all (\t -> isR (verifyTypeSigRoundtrip res unres t)) [TSzArray (TByRef TInt32), TByRef (TSzArray TString), TSzArray (TSzArray TBool), TByRef TObject])
  , ("p-utf8-boundaries", encodeUtf8 "A" == [0x41] && encodeUtf8 "\x7FF" == [0xDF, 0xBF] && encodeUtf8 "\x800" == [0xE0, 0xA0, 0x80] && encodeUtf8 "\x1F600" == [0xF0, 0x9F, 0x98, 0x80])
  , ("p-asm-valid", validateAssemblyName "My App" == Right "My App" && validateAssemblyName "my-app_2" == Right "my-app_2" && validateAssemblyName "app.v2" == Right "app.v2")
  , ("p-confine-valid", isConfinedPath "./out/app.dll" && isConfinedPath "a/./b.dll" && isConfinedPath "a/..foo/b.dll" && isR (confineOutputPath "out/app.dll"))
  , ("p-flags-valid", isR (validateIlcCapFlags ["--trimmode:full", "--runtimeidentifier:linux-x64", "-r:refs/a.dll"]))
  , ("p-macro-benign", clrLeakedHostMacros ["-Dclr_HOST_ARCH=1", "net10_HOST_OS=1", "-Dx86_64_HOST_ARC", "X86_64_HOST_ARCH", "-D", ""] == [])
  , ("p-rsp-verify", let c = txt (ilcResponseFileChecked "app" RidLinuxX64 ["b.dll", "a.dll"]) in isR (verifyIlcResponseFile c "app" RidLinuxX64 ["b.dll", "a.dll"]) && sub "-r:a.dll" c)
  , ("n-blob-corrupt", isL (checkCanonicalCompressedUInt [0x80]) && isL (checkCanonicalCompressedUInt [0x80, 0x05]) && isL (decodeTypeSigExact unres [0x1D, 0x01]) && isL (decodeTypeSigExact unres [0x08, 0x08]))
  , ("n-ilc-corrupt", isL (validateAssemblyName "") && isL (validateAssemblyName "app.dll") && isL (validateAssemblyName "a/b") && isL (confineOutputPath "/abs/x.dll") && isL (confineOutputPath "../x.dll") && isL (confineOutputPath "a/../b.dll") && isL (validateIlcCapFlags ["--trimmode:full", "--trimmode:none"]) && isL (validateIlcCapFlags ["--trimmode:full", "bad flag"]))
  , ("n-target-corrupt", isL (clrValidateTarget "2147483648") && isL (clrValidateTarget "9") && isL (clrValidateTarget ""))
  ]
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["emitrsp", p] -> writeFile p (txt (ilcResponseFileChecked "app" RidLinuxX64 ["b.dll", "a.dll"]))
    ["all"] -> do
      forM_ checks $ \(n, ok) -> if ok then pure () else hPutStrLn stderr ("FAIL " ++ n)
      if all snd checks then putStrLn ("ALL-OK " ++ show (length checks)) else exitFailure
    _ -> hPutStrLn stderr "usage" >> exitFailure
"""
JAVA = r"""
import java.nio.file.*;
public class RspCheck {
  public static void main(String[] a) throws Exception {
    String s = Files.readString(Path.of(a[0]));
    if (s.chars().anyMatch(c -> c < 0x20 && c != '\n')) throw new AssertionError("control");
    if (!s.contains("--runtimeidentifier:linux-x64\n")) throw new AssertionError("rid");
    for (String line : s.split("\n")) if (line.startsWith("-r:")) {
      String r = line.substring(3);
      if (r.startsWith("/") || r.contains("://") || r.contains("..")) throw new AssertionError("ref " + r);
    }
    if (s.indexOf("-r:a.dll") > s.indexOf("-r:b.dll")) throw new AssertionError("order");
    System.out.println("JAVA-OK");
  }
}
"""
def run(cmd, timeout=600): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
class ClrBlobSigIlcW290Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w290-g06-"))
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "RspCheck.java").write_text(JAVA, encoding="utf-8")
        cls.java_cp = Path(cached_javac([cls.tmp / "RspCheck.java"]))
        ghc = shutil.which("ghc"); assert ghc, "ghc not found"
        BUILD.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wmissing-export-lists", "-threaded", f"-i{CLR}", f"-i{CG}", f"-i{ROOT / 'native-hs/mstg'}", f"-i{ROOT / 'native-hs/jstg'}", "-main-is", "Main", str(cls.tmp / "Harness.hs"), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")], timeout=900)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        cls.bin = BUILD / "harness"
    def test_regression_previously_admitted_now_refused(self):
        r = run([str(self.bin), "all"], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("ALL-OK 20", r.stdout)  # r-*/p-*/n-* legs incl. canon5byte, void/byref, surrogate, dotspace, macro spellings
    def test_positive_roundtrips_and_java_oracle(self):
        rsp = self.tmp / "app.ilc.rsp"
        self.assertEqual(run([str(self.bin), "emitrsp", str(rsp)]).returncode, 0)
        java = shutil.which("java"); self.assertTrue(java, "java not found")
        j = run([java, "-cp", str(self.java_cp), "RspCheck", str(rsp)])
        self.assertEqual((j.returncode, j.stdout.strip()), (0, "JAVA-OK"), j.stderr)
    def test_negative_corrupt_inputs_fail_closed_and_hygiene(self):
        r = run([str(self.bin), "all"], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertTrue(r.stdout.startswith("ALL-OK "), r.stdout)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
