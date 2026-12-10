#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W277-s7d triad (INV-QUAL-007 <=145 LOC): corrupt PE/CLI header fuzz.
Regression: PeCliVerifier accepted flipped CLI dir size (ignored _cliSize),
runtime version, flags, bogus entry token, non-zero CLI extension bytes, and
overlapping/headers-aliased sections. Positive: valid PE64/AnyCPU+entry DLLs
verify; truncated .bmstg stdin refuses rc=2 (no output). Negative: all patches
+ bogus RVAs refuse Left, named, no crash. Build -Wall -Werror -Wincomplete-*."""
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
import Control.Monad (when)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word32, Word16, Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilEntryPoint (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (writeDll, writeDllAnyCpu)
import ClrFromMstg (ClrIrFormat (..), resumableDllFromBytes)
import MstgAst (MstgBinder (..), MstgBind (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgRep (..), MstgRhs (..))
import MstgCodec (freezeBinary)
import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W277S7D " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ take 120 err); Right _ -> report ref name False "unexpected success" }
isRight :: Either String a -> Bool
isRight (Right _) = True; isRight (Left _) = False
handAsm :: CilAssembly
handAsm = CilAssembly "W277Clr" version0000 [CilTypeDef "W277Clr" "Det" True True False sysObject [] [CilMethod "Main" TVoid [] True True False True [] Nothing [IRet] Nothing False]] (Just (CilEntryPoint "W277Clr" "Det" "Main"))
gIdent :: String -> MstgIdent
gIdent n = MstgIdent (Just "test") (Just "Det") "v" n Nothing Nothing
fixtureModule :: MstgModule
fixtureModule = MstgModule "test" "Pipe" "jvm25" "2.2-draft" [] [] [] [] [] [MBindGroup True [MstgBind (MstgBinder (gIdent "entry") [MstgRep "int"] (Just True)) (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
u8at :: BS.ByteString -> Int -> Int
u8at bs o = fromIntegral (BS.index bs o)
le16 :: BS.ByteString -> Int -> Int
le16 bs o = u8at bs o + u8at bs (o + 1) * 256
le32 :: BS.ByteString -> Int -> Int
le32 bs o = sum [u8at bs (o + k) * (256 ^ k) | k <- [0 .. 3]]
patchBytes :: BS.ByteString -> Int -> [Word8] -> BS.ByteString
patchBytes bs off vs = BS.pack [if j >= off && j < off + length vs then vs !! (j - off) else b | (j, b) <- zip [0 ..] (BS.unpack bs)]
u32bytes :: Word32 -> [Word8]
u32bytes v = [fromIntegral ((v `shiftR` s) .&. 0xFF) | s <- [0, 8, 16, 24]]
u16bytes :: Word16 -> [Word8]
u16bytes v = [fromIntegral ((v `shiftR` s) .&. 0xFF) | s <- [0, 8]]
patchU32 :: BS.ByteString -> Int -> Word32 -> BS.ByteString
patchU32 bs off v = patchBytes bs off (u32bytes v)
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int); args <- getArgs
  (dllOut, bmstgOut) <- case args of { [d, b] -> pure (d, b); _ -> hPutStrLn stderr "usage: DLL BMSTG" >> exitFailure }
  BS.writeFile bmstgOut (freezeBinary fixtureModule)
  resumed <- resumableDllFromBytes FmtBmstg (freezeBinary fixtureModule)
  case resumed of { Left why -> report ref "p-pe64-verify" False why; Right rdll -> BS.writeFile dllOut rdll }
  case (writeDll handAsm, writeDllAnyCpu handAsm) of
    (Right dll, Right dll32) -> do
      report ref "p-pe64-verify" (isRight (verifyDll dll)) "verifyDll"
      report ref "p-anycpu-verify-entry" (isRight (verifyDll dll32)) "verifyDll"
      let pe = le32 dll 0x3C; coff = 4 + pe; opt = coff + 20
          dirBase = if le16 dll opt == 0x10B then 96 else 112
          cliDir = opt + dirBase + 14 * 8; sectOff = opt + le16 dll (coff + 16)
          textRva = le32 dll (sectOff + 12); textRaw = le32 dll (sectOff + 20)
          cliOff = textRaw + (le32 dll cliDir - textRva); relocSec = sectOff + 40
      mapM_ (\(nm, v) -> expectLeft ref nm "CLI data directory size" (verifyDll (patchU32 dll (cliDir + 4) v))) [("n-clisize-73", 73), ("n-clisize-huge", 0x1000)]
      expectLeft ref "n-cb-flip" "cb is" (verifyDll (patchU32 dll cliOff 71))
      expectLeft ref "n-runtime-flip" "CLI runtime version" (verifyDll (patchBytes dll (cliOff + 4) (u16bytes 9 ++ u16bytes 9)))
      mapM_ (\(nm, v) -> expectLeft ref nm "CLI flags" (verifyDll (patchU32 dll (cliOff + 16) v))) [("n-flags-clear", 0), ("n-flags-bogus", 0xFFFFFFFF)]
      expectLeft ref "r-entry-bogus" "CLI entry point" (verifyDll (patchU32 dll (cliOff + 20) 0x06000063))
      expectLeft ref "n-entry-row0" "CLI entry point" (verifyDll (patchU32 dll (cliOff + 20) 0x06000000))
      expectLeft ref "n-cli-extension" "CLI header extension" (verifyDll (patchBytes dll (cliOff + 24) [1]))
      let growText b = patchU32 b (sectOff + 16) (fromIntegral (BS.length dll - textRaw))
      expectLeft ref "n-sec-raw-overlap" "overlap" (verifyDll (growText (patchU32 dll (relocSec + 20) (fromIntegral textRaw))))
      expectLeft ref "n-sec-va-overlap" "overlap" (verifyDll (patchU32 dll (relocSec + 12) (fromIntegral textRva)))
      expectLeft ref "n-sec-raw-headers" "headers" (verifyDll (growText (patchU32 dll (relocSec + 20) 0)))
      expectLeft ref "n-clirva-bogus" "not inside any section" (verifyDll (patchU32 dll cliDir 0x99990000))
      expectLeft ref "n-mdsize-huge" "MetaData" (verifyDll (patchU32 dll (cliOff + 12) 0x7FFFFFFF))
      expectLeft ref "n-anycpu-clirva-bogus" "not inside any section" (verifyDll (patchU32 dll32 ((4 + le32 dll32 0x3C) + 20 + 96 + 14 * 8) 0x99990000))
    (Left why, _) -> report ref "p-pe64-verify" False why
    (_, Left why) -> report ref "p-anycpu-verify-entry" False why
  fails <- readIORef ref; putStrLn ("W277S7D SUMMARY failures=" ++ show fails)
  when (fails /= 0) $ hPutStrLn stderr "w277-s7d-probe: FAILURES" >> exitFailure
"""
EXPECTED = ["p-pe64-verify", "p-anycpu-verify-entry", "n-clisize-73", "n-clisize-huge", "n-cb-flip", "n-runtime-flip", "n-flags-clear", "n-flags-bogus", "r-entry-bogus", "n-entry-row0", "n-cli-extension", "n-sec-raw-overlap", "n-sec-va-overlap", "n-sec-raw-headers", "n-clirva-bogus", "n-mdsize-huge", "n-anycpu-clirva-bogus"]
def _run(cmd, env, timeout, inp=None):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, input=inp, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_wiring_and_size(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        v = (CLR / "PeCliVerifier.hs").read_text(encoding="utf-8"); m = (CLR / "ClrFromMstgMain.hs").read_text(encoding="utf-8")
        for n in ("checkSectionLayout", "CLI data directory size", "CLI runtime version", "CLI flags", "CLI entry point", "CLI header extension"): self.assertIn(n, v); self.assertIn("evaluate (BS.length", m); self.assertIn("resumableDllFromBytes", m)  # ClrFromMstgMain stdin forcing
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "PeCliVerifier.hs", CLR / "ClrFromMstgMain.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277s7d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W277S7DProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.probe_bin = cls.tmp / "bin" / "w277s7d-probe"; cls.drv = cls.tmp / "bin" / "clr-from-mstg"
        pkgs = [x for p in ("base bytestring containers directory filepath process unix").split() for x in ("-package", p)]
        incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc")]
        def build(main_mod, src, out):
            return _run([str(ghc), "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *incs, "-main-is", main_mod, str(src), "-outputdir", str(cls.tmp / "obj"), "-o", str(out)], cls.env, 1200)
        cls.build = build("Main", probe, cls.probe_bin) if cls.ghc_ok else None
        cls.build_drv = build("ClrFromMstgMain", ROOT / "native-hs/clr/ClrFromMstgMain.hs", cls.drv) if cls.ghc_ok else None
        cls.dll, cls.bmstg = cls.tmp / "a.dll", cls.tmp / "in.bmstg"; cls.out = ""
        if cls.build and cls.build.returncode == 0: cls.out = _run([str(cls.probe_bin), str(cls.dll), str(cls.bmstg)], cls.env, 600).stdout.decode()
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC 9.14 unavailable"); self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:].decode(errors="replace") + self.build.stdout[-3000:].decode(errors="replace"))
        self.assertEqual(self.build_drv.returncode, 0, msg=self.build_drv.stderr[-12000:].decode(errors="replace") + self.build_drv.stdout[-3000:].decode(errors="replace"))
        self.assertIn("W277S7D SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W277S7D {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
    def test_bmstg_stdin_pipe(self):
        raw = self.bmstg.read_bytes(); want = self.dll.read_bytes(); self.assertEqual(raw[:5], b"BMSTG")
        r = _run([str(self.drv), "--from-bmstg", "-", "--target=clr", "-o", "-"], self.env, 300, raw)
        self.assertEqual((r.returncode, r.stdout), (0, want), msg=r.stderr[-1000:].decode(errors="replace"))
        for name, data in {"trunc-half": raw[: len(raw) // 2], "trunc-1": raw[:-1], "magic-flip": bytes([raw[0] ^ 0xFF]) + raw[1:], "empty": b"", "garbage": b"\xff\x00\x01\x02"}.items():
            with self.subTest(case=name):
                out = self.tmp / f"{name}.dll"
                r = _run([str(self.drv), "--from-bmstg", "-", "--target=clr", "--emit-dll=" + str(out)], self.env, 300, data)
                self.assertEqual(r.returncode, 2, msg=f"{name}: rc={r.returncode} {r.stderr[-500:]!r}"); self.assertFalse(out.exists(), name)
                r = _run([str(self.drv), "--from-bmstg", "-", "--target=clr", "-o", "-"], self.env, 300, data)
                self.assertEqual((r.returncode, r.stdout), (2, b""), msg=f"{name} stdout door: {r.stderr[-500:]!r}")
if __name__ == "__main__":
    unittest.main()
