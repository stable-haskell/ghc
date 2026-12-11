#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W280-s9d triad (INV-QUAL-007 <=145 LOC): CLR verifier signature bounds fuzz.
Regression: a MethodDefSig CLASS coded byte patched to TypeRef row 15 (only 2
rows) verified clean, and unbounded SZARRAY/FNPTR nesting recursed per blob byte.
Positive: valid DLL verifies; depth-32 nested type sigs decode writer+verifier.
Negative: truncated method/type/generic sigs, zero-arg GENERICINST, rank-0 ARRAY,
>64-deep recursive specs, unterminated #Strings tail, deep writer types fail closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def find_ghc() -> str | None:
    try: cached_javac([])
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return hits[0] if hits else shutil.which("ghc")
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word8)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu)
import PeCliVerifier (CliHeaderInfo (..), DllSummary (..), SectionInfo (..), StreamInfo (..), checkMethodSigBytes, checkTypeSigBytes, verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W280S9D " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 140 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ take 110 err); Right _ -> report ref name False "unexpected success" }
expectRight :: IORef Int -> String -> Either String a -> IO ()
expectRight ref name res = case res of { Left err -> report ref name False err; Right _ -> report ref name True "ok" }
isL :: Either String a -> Bool
isL (Left _) = True; isL _ = False
objRef :: CilTypeRef
objRef = CilTypeRef (Just "mscorlib") "System" "Object"
deepTy :: Int -> CilType
deepTy n = foldr (\_ acc -> TSzArray acc) TInt32 [1 .. n]
asm :: CilAssembly
asm = CilAssembly "W280Sig" version0000 [CilTypeDef "W280Sig" "T" True True False sysObject []
  [ CilMethod "M" TInt32 [("x", TClass objRef)] True True False True [] Nothing [ILdArg 0, IPop, ILdcI4 1, IRet] Nothing False
  , CilMethod "N" TInt32 [("y", TInt32)] True True False True [] Nothing [ILdArg 0, IRet] Nothing False
  , CilMethod "Deep" TVoid [("z", deepTy 32)] True True False True [] Nothing [ILdArg 0, IPop, IRet] Nothing False
  ]] Nothing
deepAsm :: CilAssembly
deepAsm = CilAssembly "W280Deep" version0000 [CilTypeDef "W280Deep" "T" True True False sysObject []
  [CilMethod "D" TVoid [("z", deepTy 5000)] True True False True [] Nothing [ILdArg 0, IPop, IRet] Nothing False]] Nothing
findSub :: BS.ByteString -> BS.ByteString -> Maybe Int
findSub pat bs = go 0 where go i | i + BS.length pat > BS.length bs = Nothing | BS.take (BS.length pat) (BS.drop i bs) == pat = Just i | otherwise = go (i + 1)
patchByte :: BS.ByteString -> Int -> Word8 -> BS.ByteString
patchByte bs i v = BS.pack [if j == i then v else b | (j, b) <- zip [0 ..] (BS.unpack bs)]
strTailOff :: DllSummary -> IORef Int -> IO (Maybe Int)
strTailOff ds ref = case filter (\s -> streamName s == "#Strings") (dsStreams ds) of
  (st : _) -> case filter (\s -> cliMetadataRva (dsCli ds) >= secRva s && cliMetadataRva (dsCli ds) < secRva s + max (secVSize s) (secRawSize s)) (dsSections ds) of
    (sec : _) -> let metaOff = fromIntegral (secRawPtr sec) + fromIntegral (cliMetadataRva (dsCli ds) - secRva sec) :: Int
                     tailOff = metaOff + fromIntegral (streamOffset st) + fromIntegral (streamSize st) - 1
                 in report ref "p-strings-found" (tailOff > 0) (show tailOff) >> pure (Just tailOff)
    [] -> report ref "p-strings-found" False "no section" >> pure Nothing
  [] -> report ref "p-strings-found" False "no #Strings" >> pure Nothing
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  expectRight ref "p-depth32-type" (checkTypeSigBytes (BS.pack (replicate 32 0x1D ++ [0x08])))
  expectRight ref "p-method-sig" (checkMethodSigBytes (BS.pack [0x00, 0x01, 0x08, 0x08]))
  expectLeft ref "r-deep-szarray" "maximum nesting depth" (checkTypeSigBytes (BS.pack (replicate 5000 0x1D ++ [0x08])))
  expectLeft ref "r-deep-fnptr" "maximum nesting depth" (checkTypeSigBytes (BS.pack (concat (replicate 5000 [0x1B, 0x00, 0x00]) ++ [0x08])))
  expectLeft ref "n-trunc-method-params" "truncated" (checkMethodSigBytes (BS.pack [0x00, 0x7F, 0x08]))
  expectLeft ref "n-trunc-szarray-elem" "truncated" (checkTypeSigBytes (BS.pack [0x1D]))
  expectLeft ref "n-trunc-generic" "truncated" (checkTypeSigBytes (BS.pack [0x15, 0x12]))
  report ref "n-zero-shapes" (isL (checkTypeSigBytes (BS.pack [0x15, 0x12, 0x05, 0x00])) && isL (checkTypeSigBytes (BS.pack [0x14, 0x08, 0x00]))) "generic0/arrayRank0"
  expectLeft ref "n-writer-deep" "maximum nesting depth" (writeDllAnyCpu deepAsm)
  case writeDllAnyCpu asm of
    Left err -> report ref "p-valid-write" False err
    Right dll -> do
      report ref "p-valid-dll-verifies" (case verifyDll dll of { Right _ -> True; Left _ -> False }) "verifyDll"
      case verifyDll dll of
        Left err -> report ref "p-strings-found" False err
        Right ds -> do
          _ <- strTailOff ds ref
          case findSub (BS.pack [0x05, 0x00, 0x01, 0x08, 0x12]) dll of
            Nothing -> report ref "r-coded-oob" False "sig pattern not found"
            Just i -> expectLeft ref "r-coded-oob" "out of range" (verifyDll (patchByte dll (i + 5) 0x3D))
          case findSub (BS.pack [0x04, 0x00, 0x01, 0x08, 0x08]) dll of
            Nothing -> report ref "n-trunc-in-dll" False "sig pattern not found"
            Just i -> expectLeft ref "n-trunc-in-dll" "truncated" (verifyDll (patchByte dll (i + 4) 0x0F))
          case filter (\s -> streamName s == "#Strings") (dsStreams ds) of
            (st : _) -> case filter (\s -> cliMetadataRva (dsCli ds) >= secRva s && cliMetadataRva (dsCli ds) < secRva s + max (secVSize s) (secRawSize s)) (dsSections ds) of
              (sec : _) -> let metaOff = fromIntegral (secRawPtr sec) + fromIntegral (cliMetadataRva (dsCli ds) - secRva sec) :: Int
                               tailOff = metaOff + fromIntegral (streamOffset st) + fromIntegral (streamSize st) - 1
                           in expectLeft ref "n-strings-unterminated" "NUL-terminated" (verifyDll (patchByte dll tailOff 0x58))
              [] -> report ref "n-strings-unterminated" False "no section"
            [] -> report ref "n-strings-unterminated" False "no #Strings"
  fails <- readIORef ref; putStrLn ("W280S9D SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w280-s9d-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["p-depth32-type", "p-method-sig", "r-deep-szarray", "r-deep-fnptr", "n-trunc-method-params", "n-trunc-szarray-elem", "n-trunc-generic", "n-zero-shapes", "n-writer-deep", "p-valid-dll-verifies", "p-strings-found", "r-coded-oob", "n-trunc-in-dll", "n-strings-unterminated"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_wiring_size_and_no_banned_scan(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        v = (CLR / "PeCliVerifier.hs").read_text(encoding="utf-8"); w = (CLR / "CilDllWriter.hs").read_text(encoding="utf-8")
        for n in ("maxSigDepth", "maximum nesting depth", "checkCountFits", "not NUL-terminated", "out of range", "checkTypeSigBytes"): self.assertIn(n, v)
        for n in ("checkTypeDepth", "maxWriterTypeDepth", "maximum nesting depth"): self.assertIn(n, w)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "PeCliVerifier.hs", CLR / "CilDllWriter.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w280s9d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W280S9DProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.bin = cls.tmp / "bin" / "w280s9d-probe"
        pkgs = [x for p in ("base bytestring containers").split() for x in ("-package", p)]
        cls.build = _run([str(ghc), "--make", "-j2", "-O0", *FLAGS, "-hide-all-packages", *pkgs, f"-i{ROOT / 'native-hs/clr'}", f"-i{cls.tmp}", str(probe), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.bin)], cls.env, 1200) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin)], cls.env, 300).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-3000:])
        self.assertIn("W280S9D SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W280S9D {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
if __name__ == "__main__": unittest.main()
