#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W275-s7d triad (INV-QUAL-007 <=145 LOC): CLR .bmstg pipe door + deterministic-PE verifier fuzz.
Regression: ClrFromMstgMain accepted only --from-mstg (so `ghc --from-bmstg --target=clr`, file or stdin,
refused as unknown flags; `-o -` created a file literally named "-"), and PeCliVerifier accepted a PE with
non-zero COFF symbol-table fields or trailing overlay bytes as verify-clean.
Positive: --from-bmstg (file, stdin `-`, bare stdin) with --target=clr emits byte-identical verified DLL
to a path or stdout, twice. Negative: --target!=clr, non-BMSTG stdin, truncated .bmstg, patched
timestamp/#GUID/symbol-table/trailing/truncated PE all refuse fail-closed (driver rc=2, no output).
Build: ghc --make -Wall -Werror -Wcompat -Wincomplete-*."""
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
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (contentGuid, writeDll, writeDllAnyCpu)
import ClrFromMstg (ClrIrFormat (..), resumableDllFromBytes)
import MstgAst (MstgBinder (..), MstgBind (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgRep (..), MstgRhs (..))
import MstgCodec (freezeBinary)
import PeCliVerifier (verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W275S7D " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ take 120 err); Right _ -> report ref name False "unexpected success" }
isRight :: Either String a -> Bool
isRight (Right _) = True; isRight (Left _) = False
gIdent :: String -> MstgIdent
gIdent n = MstgIdent (Just "test") (Just "Det") "v" n Nothing Nothing
fixtureModule :: MstgModule
fixtureModule = MstgModule "test" "Pipe" "jvm25" "2.2-draft" [] [] [] [] [] [MBindGroup True [MstgBind (MstgBinder (gIdent "entry") [MstgRep "int"] (Just True)) (MClosure "reentrant" "current" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
handAsm :: CilAssembly
handAsm = CilAssembly "W275Pipe" version0000 [CilTypeDef "W275Pipe" "Det" True True False sysObject [] [CilMethod "Answer" TInt32 [] True True False True [] Nothing [ILdcI4 42, IRet] Nothing False]] Nothing
patchByte :: BS.ByteString -> Int -> Word8 -> BS.ByteString
patchByte bs i v = BS.pack [if j == i then v else b | (j, b) <- zip [0 ..] (BS.unpack bs)]
coffOff :: BS.ByteString -> Int
coffOff bs = 4 + sum [fromIntegral (BS.index bs (0x3C + k)) * (256 ^ k) | k <- [0 .. 3]]
findSub :: BS.ByteString -> BS.ByteString -> Maybe Int
findSub pat bs = go 0 where go i | i + BS.length pat > BS.length bs = Nothing | BS.take (BS.length pat) (BS.drop i bs) == pat = Just i | otherwise = go (i + 1)
checkPe :: IORef Int -> String -> BS.ByteString -> IO ()
checkPe ref tag dll = do
  report ref ("p-" ++ tag ++ "-verify") (isRight (verifyDll dll)) "verifyDll"
  expectLeft ref ("n-" ++ tag ++ "-trailing-refused") "trailing" (verifyDll (dll `BS.append` BS.pack [0])); expectLeft ref ("n-" ++ tag ++ "-trunc1-refused") "extends past end of file" (verifyDll (BS.take (BS.length dll - 1) dll))
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int); args <- getArgs
  (dllOut, bmstgOut) <- case args of { [d, b] -> pure (d, b); _ -> hPutStrLn stderr "usage: DLL BMSTG" >> exitFailure }
  let binBytes = freezeBinary fixtureModule
  BS.writeFile bmstgOut binBytes
  resumed <- resumableDllFromBytes FmtBmstg binBytes
  case resumed of
    Left why -> report ref "p-bmstg-resume" False why
    Right dll -> do { BS.writeFile dllOut dll; report ref "p-bmstg-resume" True ("len=" ++ show (BS.length dll)); report ref "p-verify-resumed" (isRight (verifyDll dll)) "verifyDll" }
  mapM_ (\(tag, res) -> case res of { Left why -> report ref ("p-" ++ tag ++ "-verify") False why; Right dll -> checkPe ref tag dll }) [("pe64", writeDll handAsm), ("anycpu", writeDllAnyCpu handAsm)]
  case writeDll handAsm of
    Right dll -> do
      report ref "p-determinism-twice" (writeDll handAsm == Right dll) "twice"
      let coff = coffOff dll
      expectLeft ref "n-timestamp-refused" "TimeDateStamp" (verifyDll (patchByte dll (coff + 4) 1))
      expectLeft ref "n-symptr-refused" "symbol table" (verifyDll (patchByte dll (coff + 8) 1))
      expectLeft ref "n-symnum-refused" "symbol table" (verifyDll (patchByte dll (coff + 12) 1))
      case findSub (BS.pack (contentGuid "W275Pipe")) dll of
        Just gi -> expectLeft ref "n-guid-refused" "#GUID deterministic" (verifyDll (patchByte dll gi (BS.index dll gi `xor` 0xFF)))
        Nothing -> report ref "n-guid-refused" False "guid not found"
    Left why -> report ref "p-determinism-twice" False why
  badText <- resumableDllFromBytes FmtBmstg (BS.pack [0xFF, 0, 1, 2, 3]); report ref "n-bmstg-garbage-refused" (case badText of { Left _ -> True; Right _ -> False }) "non-BMSTG bytes"
  fails <- readIORef ref; putStrLn ("W275S7D SUMMARY failures=" ++ show fails)
  when (fails /= 0) $ hPutStrLn stderr "w275-s7d-probe: FAILURES" >> exitFailure
"""
EXPECTED = ["p-bmstg-resume", "p-verify-resumed", "p-pe64-verify", "n-pe64-trailing-refused", "n-pe64-trunc1-refused", "p-anycpu-verify", "n-anycpu-trailing-refused", "n-anycpu-trunc1-refused", "p-determinism-twice", "n-timestamp-refused", "n-symptr-refused", "n-symnum-refused", "n-guid-refused", "n-bmstg-garbage-refused"]
def _run(cmd, env, timeout, inp=None):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, input=inp, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_wiring_and_size(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        m = (CLR / "ClrFromMstgMain.hs").read_text(encoding="utf-8"); v = (CLR / "PeCliVerifier.hs").read_text(encoding="utf-8")
        for n in ("--from-bmstg", "--target", "resumableDllFromBytes", "Note [Clr Bmstg Pipe Door]"): self.assertIn(n, m)
        for n in ("PointerToSymbolTable", "trailing", "Note [Deterministic PE]"): self.assertIn(n, v)
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "ClrFromMstgMain.hs", CLR / "PeCliVerifier.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275s7d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir()
        probe = cls.tmp / "W275S7DProbe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file())
        cls.probe_bin = cls.tmp / "bin" / "w275s7d-probe"; cls.drv = cls.tmp / "bin/clr-from-mstg"
        pkgs = [x for p in ("base bytestring containers directory filepath process unix").split() for x in ("-package", p)]
        incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc")]
        def build(main_mod, src, out):
            return _run([str(ghc), "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *incs, "-main-is", main_mod, str(src), "-outputdir", str(cls.tmp / "obj"), "-o", str(out)], cls.env, 1200)
        cls.build = build("Main", probe, cls.probe_bin) if cls.ghc_ok else None
        cls.build_drv = build("ClrFromMstgMain", ROOT / "native-hs/clr/ClrFromMstgMain.hs", cls.drv) if cls.ghc_ok else None
        cls.dll, cls.bmstg = cls.tmp / "a.dll", cls.tmp / "pipe.bmstg"; cls.out = ""
        if cls.build and cls.build.returncode == 0: cls.out = _run([str(cls.probe_bin), str(cls.dll), str(cls.bmstg)], cls.env, 600).stdout.decode()
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:].decode(errors="replace") + self.build.stdout[-3000:].decode(errors="replace"))
        self.assertEqual(self.build_drv.returncode, 0, msg=self.build_drv.stderr[-12000:].decode(errors="replace") + self.build_drv.stdout[-3000:].decode(errors="replace"))
        self.assertIn("W275S7D SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W275S7D {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
    def test_pipe_door_file_and_stdin(self):
        raw = self.bmstg.read_bytes(); want = self.dll.read_bytes(); self.assertEqual(raw[:5], b"BMSTG")
        cases = [("eq", [self.drv, f"--from-bmstg={self.bmstg}", "--target=clr", "--emit-dll={o}"], None),
                 ("sep", [self.drv, "--from-bmstg", str(self.bmstg), "--target", "clr", "-o", "{o}"], None),
                 ("stdin-dash", [self.drv, "--from-bmstg", "-", "--target=clr", "--emit-dll={o}"], raw),
                 ("stdin-bare", [self.drv, "--from-bmstg", "--target=clr", "-o", "{o}"], raw)]
        for name, argv, inp in cases:
            with self.subTest(case=name):
                out = self.tmp / f"{name}.dll"; r = _run([a.format(o=str(out)) if isinstance(a, str) else a for a in argv], self.env, 300, inp)
                self.assertEqual(r.returncode, 0, msg=r.stderr[-2000:].decode(errors="replace")); self.assertEqual(out.read_bytes(), want)
        r = _run([str(self.drv), "--from-bmstg", "--target=clr", "-o", "-"], self.env, 300, raw)
        self.assertEqual(r.returncode, 0, msg=r.stderr[-2000:].decode(errors="replace")); self.assertEqual(r.stdout, want); self.assertFalse((self.tmp / "-").exists())
    def test_pipe_door_refusals(self):
        raw = self.bmstg.read_bytes(); trunc = self.tmp / "trunc.bmstg"; trunc.write_bytes(raw[: len(raw) // 2])
        cases = [([self.drv, f"--from-bmstg={self.bmstg}", "--target=llvm", "--emit-dll={o}"], None, "bad-target.dll"),
                 ([self.drv, "--from-bmstg", "-", "--target=clr", "--emit-dll={o}"], b"not a bmstg frame", "bad-stdin.dll"),
                 ([self.drv, f"--from-bmstg={trunc}", "--target=clr", "--emit-dll={o}"], None, "trunc.dll")]
        for argv, inp, name in [( [str(a) for a in v], i, n) for v, i, n in cases]:
            out = self.tmp / name; r = _run([a.format(o=str(out)) for a in argv], self.env, 300, inp)
            self.assertEqual(r.returncode, 2, msg=f"{name}: {r.stderr[-500:]!r}"); self.assertFalse(out.exists(), name)
if __name__ == "__main__":
    unittest.main()
