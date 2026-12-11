#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288-g11: CilBlobSig/ClrIlcPipeline/ClrTargetInfo hardening (<=140 LOC).
Regression (pre-fix probe, all admitted): 200-deep SZARRAY blob decode/encode,
-fclr-target=18446744073709551626 wrapping to Right 10, confineOutputPath
"a\\nb.dll", validateAssemblyName "app.Dll"/".", validateIlcCapFlags "-r:/abs/x.dll",
and AOT --info reporting the JIT triple. Positive: depth-64/roundtrip/canonical
blob gates, confined sorted response files verified in Haskell and by a
cached_javac Java oracle, bounded target parse. Negative: depth-65, trailing/
non-canonical/nil/over-wide/truncated blobs, control-char paths, blank/dot/
mixed-case assembly names, whitespace/abs/remote -r: flags, tampered linker
and root-descriptor artifacts, and over-range target versions all fail closed.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"; CG = ROOT / "native-hs/codegen"; BUILD = ROOT / ".build/w288-g11"
HARNESS = r"""
module Main (main) where
import CilAst (CilLocal (..), CilType (..), CilTypeRef (..))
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
nest :: Int -> CilType
nest 0 = TInt32
nest n = TSzArray (nest (n - 1))
isL :: Either String a -> Bool
isL (Left _) = True
isL (Right _) = False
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
  [ ("r-deep-decode", isL (decodeTypeSig unres (replicate 200 0x1D ++ [0x08])) && sub "maximum depth" (eitherStr (decodeTypeSig unres (replicate 200 0x1D ++ [0x08]))))
  , ("r-deep-encode", isL (encodeTypeSig res (nest 200)))
  , ("r-target-wrap", isL (clrValidateTarget "18446744073709551626") && sub "exceeds maximum" (eitherStr (clrValidateTarget "18446744073709551626")))
  , ("r-confine-newline", isL (confineOutputPath "a\nb.dll"))
  , ("r-asm-mixedcase-dot", isL (validateAssemblyName "app.Dll") && isL (validateAssemblyName "."))
  , ("r-flags-absref", isL (validateIlcCapFlags ["--trimmode:full", "-r:/abs/x.dll"]))
  , ("r-info-aot", lookup "Target platform" (clrInfoFields True) == Just "clr-unknown-net10-aot")
  , ("p-depth64-ok", isR (encodeTypeSig res (nest 64)))
  , ("p-type-roundtrips", all (\t -> isR (verifyTypeSigRoundtrip res unres t)) [TInt32, nest 10, TGenericInst (TClass (CilTypeRef (Just "System.Runtime") "System" "Object")) [TInt32, TString], TByRef TObject, TMVar 3])
  , ("p-sig-roundtrips", isR (verifyMethodSigRoundtrip res unres True 2 TInt32 [TString, nest 3]) && isR (verifyPropertySigRoundtrip res unres True TString [TInt32]) && isR (verifyFieldSigRoundtrip res unres (TSzArray TBool)) && isR (verifyLocalSigRoundtrip res unres [CilLocal TInt32 True, CilLocal TString False]))
  , ("p-tdor-roundtrip", all (\t -> (decodeTypeDefOrRef =<< encodeTypeDefOrRef t) == Right t) [TDORTypeDef 1, TDORTypeRef 7, TDORTypeSpec 9])
  , ("p-canonical", checkCanonicalCompressedUInt [0x2A] == Right 42 && checkCanonicalCompressedUInt (encodeCompressedUInt 16384) == Right 16384)
  , ("p-exact", decodeTypeSigExact unres [0x08] == Right TInt32)
  , ("p-flat-many-params", isR (verifyMethodSigRoundtrip res unres False 0 TInt32 (replicate 2000 TInt32)))
  , ("p-ilc-valid", isR (confineOutputPath "out/app.dll") && validateAssemblyName "my-app_2" == Right "my-app_2" && isR (validateIlcCapFlags ["--trimmode:full", "--runtimeidentifier:linux-x64", "-r:refs/a.dll"]))
  , ("p-rsp-verify", let c = txt (ilcResponseFileChecked "app" RidLinuxX64 ["b.dll", "a.dll"]) in isR (verifyIlcResponseFile c "app" RidLinuxX64 ["b.dll", "a.dll"]) && sub "-r:a.dll" c)
  , ("p-linker-rd-verify", let l = txt (nativeLinkerRspChecked "app" RidWinX64 ["b.obj", "a.obj"]); d = txt (rootDescriptorXmlB3Checked "app" ["Main"] [] ["Hot"] ["Cold"]) in isR (verifyNativeLinkerRsp l "app" RidWinX64 ["b.obj", "a.obj"]) && isR (verifyRootDescriptorXmlB3 d "app" ["Main"] [] ["Hot"] ["Cold"]))
  , ("p-bundle-tools", aotBundleFilesChecked "app" RidOsxArm64 == Right (aotBundleFiles "app" RidOsxArm64) && linkerToolFor RidWinX64 == "link" && linkerToolFor RidOsxX64 == "clang")
  , ("p-target-valid", clrValidateTarget "10" == Right 10 && clrValidateTarget "010" == Right 10 && clrValidateTarget "2147483647" == Right 2147483647 && parseNatBoundedW288 "42" == Just 42 && lookup "Target platform" (clrInfoFields False) == Just "clr-unknown-net10")
  , ("n-depth65", isL (encodeTypeSig res (nest 65)) && isL (decodeTypeSig unres (replicate 65 0x1D ++ [0x08])))
  , ("n-blob-corrupt", isL (decodeTypeSigExact unres [0x08, 0x08]) && isL (checkCanonicalCompressedUInt [0x80, 0x05]) && isL (checkCanonicalCompressedUInt [0x80]) && isL (decodeTypeDefOrRef 1) && isL (decodeTypeDefOrRef 3) && isL (decodeTypeDefOrRef 0x20000000))
  , ("n-ilc-corrupt", isL (validateAssemblyName "   ") && isL (validateAssemblyName "app.eXe") && isL (validateIlcCapFlags ["--trimmode:full", "bad flag"]) && isL (validateIlcCapFlags ["--trimmode:full", "-r:https://h/x.dll"]) && isL (ilcResponseFileChecked "a\nb" RidLinuxX64 []) && isL (nativeLinkerRspChecked "a\tb" RidLinuxX64 []) && isL (aotBundleFilesChecked "/abs" RidLinuxX64) && isL (rootDescriptorXmlB3Checked "app" [""] [] [] []))
  , ("n-tampered", let l = txt (nativeLinkerRspChecked "app" RidWinX64 ["a.obj"]); d = txt (rootDescriptorXmlB3Checked "app" ["Main"] [] ["Hot"] ["Cold"]) in isL (verifyNativeLinkerRsp (l ++ "evil.obj\n") "app" RidWinX64 ["a.obj"]) && isL (verifyRootDescriptorXmlB3 (d ++ "      <Type Name=\"GhcClr.Rts.Evil\" />\n") "app" ["Main"] [] ["Hot"] ["Cold"]))
  , ("n-target-corrupt", isL (clrValidateTarget "2147483648") && isL (clrValidateTarget "9") && isL (clrValidateTarget "") && isL (clrValidateTarget "1a") && parseNatBoundedW288 "99999999999999999999" == Nothing)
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
class ClrBlobSigIlcTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w288-g11-"))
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
        self.assertIn("ALL-OK 24", r.stdout)  # all r-*/p-*/n-* legs incl. deep-decode, target-wrap, confine-newline, flags-absref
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
