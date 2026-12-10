#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W274-s7d triad (INV-QUAL-007 <=145 LOC): corrupt .bmstg refusal & deterministic PE timestamp/GUID invariance.
Regression: PeCliVerifier accepted a patched non-zero COFF TimeDateStamp and patched #GUID byte as verify-clean.
Positive: valid .bmstg resumes to verify-clean DLL (PE64+AnyCPU) with TimeDateStamp==0 and #GUID==contentGuid(name),
byte-identical across calls/processes; driver re-emits same bytes. Negative: trunc/trailing/bad-magic/empty/garbage
.bmstg + sparse xor mutations refuse fail-closed (no exception; driver exit 2, no DLL); patched ts/GUID refuse.
Oracle: PeCliVerifier.verifyDll with independent FNV-1a GUID re-derivation; build -Wall -Werror -Wincomplete-*."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
def find_ghc() -> str | None:
    try: cached_javac([])
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return hits[0] if hits else shutil.which("ghc")
PROBE_HS = r"""module Main (main) where
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.&.))
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word32, Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (contentGuid, peTimeDateStamp, writeDll, writeDllAnyCpu)
import ClrFromMstg (ClrIrFormat (..), resumableDllFromBytes)
import MstgAst (MstgBinder (..), MstgBind (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgRep (..), MstgRhs (..))
import MstgCodec (freezeBinary)
import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W274S7D " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ take 120 err); Right _ -> report ref name False "unexpected success" }
gIdent :: String -> MstgIdent
gIdent n = MstgIdent (Just "test") (Just "Det") "v" n Nothing Nothing
fixtureModule :: MstgModule
fixtureModule = MstgModule "test" "Det" "jvm25" "2.2-draft" [] [] [] [] [] [MBindGroup True [MstgBind (MstgBinder (gIdent "entry") [MstgRep "int"] (Just True)) (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
handAsm :: CilAssembly
handAsm = CilAssembly "W274Pe" version0000 [CilTypeDef "W274Pe" "Det" True True False sysObject [] [CilMethod "Answer" TInt32 [] True True False True [] Nothing [ILdcI4 42, IRet] Nothing False]] Nothing
resume :: ClrIrFormat -> BS.ByteString -> IO (Either String BS.ByteString)
resume fmt bytes = do { outcome <- try (resumableDllFromBytes fmt bytes); case outcome of { Left err -> pure (Left ("EXCEPTION: " ++ show (err :: SomeException))); Right (Left why) -> pure (Left why); Right (Right dll) -> evaluate (BS.length dll) >> pure (Right dll) } }
patchByte :: BS.ByteString -> Int -> Word8 -> BS.ByteString
patchByte bs i v = BS.pack [if j == i then v else b | (j, b) <- zip [0 ..] (BS.unpack bs)]
tsOffset :: BS.ByteString -> Int
tsOffset bs = 4 + sum [fromIntegral (BS.index bs (0x3C + k)) * (256 ^ k) | k <- [0 .. 3]] + 4
tsBytes :: BS.ByteString -> [Word8]
tsBytes bs = map (BS.index bs) [tsOffset bs .. tsOffset bs + 3]
u32le :: Word32 -> [Word8]
u32le v = [fromIntegral ((v `shiftR` s) .&. 0xFF) | s <- [0, 8, 16, 24]]
findSub :: BS.ByteString -> BS.ByteString -> Maybe Int
findSub pat bs = go 0 where go i | i + BS.length pat > BS.length bs = Nothing | BS.take (BS.length pat) (BS.drop i bs) == pat = Just i | otherwise = go (i + 1)
isRight :: Either String a -> Bool
isRight (Right _) = True; isRight (Left _) = False
mutOk :: Either String BS.ByteString -> Bool
mutOk (Left why) = take 11 why /= "EXCEPTION: "; mutOk (Right dll) = isRight (verifyDll dll)
checkFlavour :: IORef Int -> String -> Either String BS.ByteString -> IO ()
checkFlavour ref tag res = case res of
  Left why -> report ref ("p-" ++ tag ++ "-write") False why
  Right dll -> mapM_ (\(n, o, d) -> report ref n o d) [("p-" ++ tag ++ "-verify", isRight (verifyDll dll), "verifyDll"), ("p-" ++ tag ++ "-timestamp0", tsBytes dll == u32le peTimeDateStamp && peTimeDateStamp == 0, "ts=" ++ show (tsBytes dll)), ("p-" ++ tag ++ "-guid", findSub (BS.pack (contentGuid "W274Pe")) dll /= Nothing, "guid present")]
expectRefused :: IORef Int -> String -> BS.ByteString -> IO ()
expectRefused ref name bytes = resume FmtBmstg bytes >>= \res -> case res of { Left why -> report ref name (take 11 why /= "EXCEPTION: ") ("got=" ++ take 100 why); Right _ -> report ref name False "unexpected success" }
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int); args <- getArgs
  (dllOut, bmstgOut) <- case args of { [d, b] -> pure (d, b); _ -> hPutStrLn stderr "usage: DLL BMSTG" >> exitFailure }
  let binBytes = freezeBinary fixtureModule
  BS.writeFile bmstgOut binBytes
  resumed <- resume FmtBmstg binBytes
  case resumed of
    Left why -> report ref "p-bmstg-resume" False why
    Right dll -> do { BS.writeFile dllOut dll; report ref "p-bmstg-resume" True ("len=" ++ show (BS.length dll)); report ref "p-verify-resumed" (isRight (verifyDll dll)) "verifyDll" }
  mapM_ (\(tag, res) -> checkFlavour ref tag res) [("pe64", writeDll handAsm), ("anycpu", writeDllAnyCpu handAsm)]
  case writeDll handAsm of
    Right dll -> do
      report ref "p-determinism-twice" (writeDll handAsm == Right dll && writeDllAnyCpu handAsm == writeDllAnyCpu handAsm) "twice"
      expectLeft ref "r-ts-patch-refused" "TimeDateStamp" (verifyDll (patchByte dll (tsOffset dll) 1))
      case findSub (BS.pack (contentGuid "W274Pe")) dll of { Just gi -> expectLeft ref "r-guid-patch-refused" "#GUID deterministic" (verifyDll (patchByte dll gi (BS.index dll gi `xor` 0xFF))); Nothing -> report ref "r-guid-patch-refused" False "guid not found" }
    Left why -> report ref "p-determinism-twice" False why
  mapM_ (\(n, b) -> expectRefused ref n b) [("n-trunc-half", BS.take (BS.length binBytes `div` 2) binBytes), ("n-trailing", binBytes `BS.append` BS.pack [0]), ("n-empty", BS.empty), ("n-garbage", BS.pack [0xFF, 0, 1, 2, 3, 4, 5]), ("n-magic-flip", patchByte binBytes 0 (BS.index binBytes 0 `xor` 0xFF))]
  mapM_ (\i -> resume FmtBmstg (patchByte binBytes i (BS.index binBytes i `xor` 0xFF)) >>= \res -> report ref ("n-mutate-" ++ show i) (mutOk res) (show i)) [0, 5, 6, BS.length binBytes `div` 2, BS.length binBytes - 1]
  fails <- readIORef ref; putStrLn ("W274S7D SUMMARY failures=" ++ show fails)
  when (fails /= 0) $ hPutStrLn stderr "w274-s7d-probe: FAILURES" >> exitFailure
"""
EXPECTED = ["p-bmstg-resume", "p-verify-resumed", "p-pe64-verify", "p-pe64-timestamp0", "p-pe64-guid", "p-anycpu-verify", "p-anycpu-timestamp0", "p-anycpu-guid", "p-determinism-twice", "r-ts-patch-refused", "r-guid-patch-refused", "n-trunc-half", "n-trailing", "n-empty", "n-garbage", "n-magic-flip"]
def _run(cmd, env, timeout):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_wiring_and_size(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        w = (CLR / "CilDllWriter.hs").read_text(encoding="utf-8"); v = (CLR / "PeCliVerifier.hs").read_text(encoding="utf-8"); d = (CLR / "ClrFromMstg.hs").read_text(encoding="utf-8")
        for n in ("peTimeDateStamp = 0", "contentGuid", ", peTimeDateStamp", ", contentGuid"): self.assertIn(n, w)
        for n in ("TimeDateStamp", "#GUID deterministic", "deterministicGuid", "Note [Deterministic PE]"): self.assertIn(n, v)
        for n in ("refusing non-.bmstg bytes", "decodeBmstgBytesCheckedSafe"): self.assertIn(n, d)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "PeCliVerifier.hs", CLR / "CilDllWriter.hs", CLR / "ClrFromMstg.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274s7d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W274S7DProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.probe_bin = cls.tmp / "bin" / "w274s7d-probe"; cls.drv = cls.tmp / "bin" / "clr-from-mstg"
        pkgs = [x for p in ("base bytestring containers directory filepath process unix").split() for x in ("-package", p)]
        incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc")]
        def build(main_mod, src, out):
            return _run([str(ghc), "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *incs, "-main-is", main_mod, str(src), "-outputdir", str(cls.tmp / "obj"), "-o", str(out)], cls.env, 1200)
        cls.build = build("Main", probe, cls.probe_bin) if cls.ghc_ok else None
        cls.build_drv = build("ClrFromMstgMain", ROOT / "native-hs/clr/ClrFromMstgMain.hs", cls.drv) if cls.ghc_ok else None
        cls.dll, cls.bmstg = cls.tmp / "a.dll", cls.tmp / "det.bmstg"; cls.out = ""
        if cls.build and cls.build.returncode == 0: cls.out = _run([str(cls.probe_bin), str(cls.dll), str(cls.bmstg)], cls.env, 600).stdout
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-3000:])
        self.assertEqual(self.build_drv.returncode, 0, msg=self.build_drv.stderr[-12000:] + self.build_drv.stdout[-3000:])
        self.assertIn("W274S7D SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W274S7D {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
    def test_driver_deterministic_and_corrupt_no_dll(self):
        raw = self.bmstg.read_bytes(); self.assertEqual(raw[:5], b"BMSTG"); good = self.tmp / "drv.dll"
        r = _run([str(self.drv), f"--from-mstg={self.bmstg}", f"--emit-dll={good}"], self.env, 300)
        self.assertEqual(r.returncode, 0, msg=r.stderr[-2000:]); self.assertEqual(good.read_bytes(), self.dll.read_bytes())
        good2 = self.tmp / "drv2.dll"; r = _run([str(self.drv), f"--from-mstg={self.bmstg}", f"--emit-dll={good2}"], self.env, 300)
        self.assertEqual((r.returncode, good2.read_bytes()), (0, good.read_bytes()))
        e = int.from_bytes(good.read_bytes()[0x3C:0x40], "little"); self.assertEqual(good.read_bytes()[e + 8:e + 12], b"\x00\x00\x00\x00")
        for name, data in {"trunc.bmstg": raw[:len(raw) // 2], "trail.bmstg": raw + b"\x00", "magic.bmstg": bytes([raw[0] ^ 0xFF]) + raw[1:]}.items():
            bad = self.tmp / name; bad.write_bytes(data); out = self.tmp / (name + ".dll")
            r = _run([str(self.drv), f"--from-mstg={bad}", f"--emit-dll={out}"], self.env, 300)
            self.assertEqual(r.returncode, 2, msg=f"{name}: rc={r.returncode} {r.stderr[-500:]}"); self.assertFalse(out.exists(), f"{name}: corrupt created DLL")
if __name__ == "__main__":
    unittest.main()
