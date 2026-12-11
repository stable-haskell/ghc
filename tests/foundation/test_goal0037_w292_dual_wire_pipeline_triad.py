#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w292-g03): fail-closed DualWireCodec + InTreeMstgPipeline triad.
Regression: overlong/surrogate UTF-8 accepted, chr crashes (UTF-8+MachChar),
non-canonical numbers, raw CR, hard-coded 4-byte magics, profile-blind resume,
unchecked direct/optimized pairing. Positive (+): sample modules roundtrip
binary+text identical, nasty atoms/flat lists pass, matched resume and jar
HotSpot run. Negative (-): invalid UTF-8, deep nesting, bad MachChar/numbers,
bad framing, cross-profile, incoherent pairs refuse as plain Left."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD, BIN, OBJ = ROOT / ".build/w292-g03", ROOT / ".build/w292-g03/harness", ROOT / ".build/w292-g03/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("DualWireCodec.hs", "InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs")]
HARNESS = r'''
module Main (main) where
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.Word (Word8)
import System.Environment (getArgs)
import DualWireCodec
import PhaseIrs
import InTreeMstgPipeline
import MstgAst
import MstgCodec (freezeBinary, freezeText)
hdr :: [Word8]; hdr = [0x42,0x53,0x54,0x47, 0,0,0,1]
atomBs :: [Word8] -> BS.ByteString; atomBs bs = BS.pack (hdr ++ [0x41, 0,0,0, fromIntegral (length bs)] ++ bs)
deepBin :: BS.ByteString; deepBin = BS.pack (hdr ++ concat (replicate 5000 [0x4C,0,0,0,1]) ++ [0x41,0,0,0,1,0x61])
sidTxt :: String -> String; sidTxt v = "(sid \"x\" (unique \"t\" " ++ v ++ ") (tyvar \"a\") () (idinfo (no-demand) (no-cpr) 0 no-one-shot (tag) maybe-caf (no-inline-pragma) (no-unfold)))"
stgTxt :: String -> String; stgTxt inner = "(stg-module \"M\" () ((s-nonrec " ++ sidTxt "1" ++ " (sthunk (closure reentrant () ()) " ++ inner ++ "))))"
stgTxtId :: String -> String; stgTxtId v = "(stg-module \"M\" () ((s-nonrec " ++ sidTxt v ++ " (sthunk (closure reentrant () ()) (s-lit (mach-int 1 int))))))"
cmmTxt :: String -> String; cmmTxt d = "(cmm-module \"M\" ((proc \"p\" (bid 1) ((block (bid 1) () (return ((clit-f " ++ d ++ " f64))))))))"
gid :: String -> MstgIdent; gid n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing
bind1 :: MstgBind; bind1 = MstgBind (MstgBinder (gid "result") [] Nothing) (MThunk (MLit (NumberLit "int" "42")))
goodMod :: MstgModule; goodMod = MstgModule "test" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind1]]
force :: Show a => Either String a -> IO (Either String String)
force r = do
  e <- (try (evaluate (foldr (\c acc -> c `seq` acc) (0 :: Int) (show r))) :: IO (Either SomeException Int))
  pure (case e of Left ex -> Left ("EXC " ++ take 60 (show ex)); Right _ -> either Left (const (Right "ok")) r)
rep :: Show a => String -> Either String a -> IO ()
rep k r = do r2 <- force r; putStrLn (k ++ "=" ++ either (("Left " ++) . take 240) ("Right " ++) r2)
only :: Either String a -> Either String String; only = either Left (const (Right "accepted"))
gate :: String -> Bool -> Either String String; gate k b = if b then Right "ok" else Left (k ++ " mismatch")
binOk :: (IsResumableIr ir, Eq ir) => ir -> Bool; binOk m = case thawBin m (freezeBin m) of Right m2 -> m2 == m && freezeBin m2 == freezeBin m; Left _ -> False
txtOk :: (IsResumableIr ir, Eq ir) => ir -> Bool; txtOk m = case thawTxt m (freezeTxt m) of Right m2 -> m2 == m && freezeTxt m2 == freezeTxt m; Left _ -> False
nasty :: [STree]; nasty = map SAtom ["", "plain", "with space", "semi;colon", "par(en)", "quo\"te", "back\\slash", "new\nline", "tab\there", "car\rreturn", "caf\233", "\128512", "mix;\r\n\"\\"]
flat5000 :: STree; flat5000 = SList (replicate 5000 (SAtom "a"))
codecRows :: [(String, Either String String)]
codecRows =
  [ ("bin-core", gate "bin-core" (binOk sampleCoreModule)), ("bin-stg", gate "bin-stg" (binOk sampleStgModule))
  , ("bin-ustg", gate "bin-ustg" (binOk sampleUstgModule)), ("bin-cmm", gate "bin-cmm" (binOk sampleCmmModule)) , ("txt-core", gate "txt-core" (txtOk sampleCoreModule)), ("txt-stg", gate "txt-stg" (txtOk sampleStgModule)) , ("txt-cmm", gate "txt-cmm" (txtOk sampleCmmModule)) , ("cross-tree", gate "cross" (decodeBinary "BCOR" (freezeBin sampleCoreModule) == parseSTree (freezeTxt sampleCoreModule)))
  , ("cr-noraw", gate "cr" ('\r' `notElem` renderSTree (SAtom "a\rb"))) , ("magic5", gate "m5" (decodeBinary "BSTGX" (encodeBinary "BSTGX" (SAtom "x")) == Right (SAtom "x")))
  , ("flat-bin", gate "fb" (decodeBinary "BSTG" (encodeBinary "BSTG" flat5000) == Right flat5000)) , ("flat-txt", gate "ft" (parseSTree (renderSTree flat5000) == Right flat5000))
  , ("neg-overlong", only (decodeBinary "BSTG" (atomBs [0xC0,0x80]))), ("neg-surrogate", only (decodeBinary "BSTG" (atomBs [0xED,0xA0,0x80]))) , ("neg-toolarge", only (decodeBinary "BSTG" (atomBs [0xF4,0x90,0x80,0x80]))), ("neg-deep-bin", only (decodeBinary "BSTG" deepBin)) , ("neg-deep-txt", only (parseSTree (replicate 5000 '(' ++ replicate 5000 ')'))) , ("neg-machchar-big", only (thawTxt sampleStgModule (stgTxt "(s-lit (mach-char 1114112))")))
  , ("neg-machchar-neg", only (thawTxt sampleStgModule (stgTxt "(s-lit (mach-char -1))"))) , ("neg-int-hex", only (thawTxt sampleStgModule (stgTxtId "0x10"))), ("neg-int-zero", only (thawTxt sampleStgModule (stgTxtId "007"))) , ("neg-dbl", only (thawTxt sampleCmmModule (cmmTxt "1e2"))), ("dbl-canon", gate "dbl" (either (const False) (const True) (thawTxt sampleCmmModule (cmmTxt "100.0")))) , ("neg-badmagic", only (decodeBinary "BSTG" (BS.pack [0x42,0x53,0x54,0x58, 0,0,0,1,0x41,0,0,0,0])))
  , ("neg-version", only (decodeBinary "BSTG" (BS.pack [0x42,0x53,0x54,0x47, 0,0,0,2,0x41,0,0,0,0]))) , ("neg-trailing", only (decodeBinary "BSTG" (freezeBin sampleStgModule `BS.append` BS.pack [0x41]))) , ("neg-truncated", only (decodeBinary "BSTG" (BS.take 12 (freezeBin sampleStgModule)))) , ("neg-empty", only (parseSTree "")), ("neg-unterminated", only (parseSTree "(abc"))]
  ++ [(("nasty-bin-" ++ show i), gate "nb" (decodeBinary "BSTG" (encodeBinary "BSTG" t) == Right t)) | (i, t) <- zip [(0 :: Int) ..] nasty]
  ++ [(("nasty-txt-" ++ show i), gate "nt" (parseSTree (renderSTree t) == Right t)) | (i, t) <- zip [(0 :: Int) ..] nasty]
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("probe" : work : _) -> probeMain work
    ("emitjar" : path : _) -> case emitJarBytesChecked goodMod "result" of
      Left e -> putStrLn ("emitjar=Left " ++ take 110 e)
      Right bs -> BS.writeFile path bs >> putStrLn "emitjar=Right"
    _ -> putStrLn "usage: probe|emitjar"
probeMain :: FilePath -> IO ()
probeMain work = do
  forM_ codecRows $ \(k, r) -> rep k r
  let bmPath = work ++ "/good.bmstg"; mstgPath = work ++ "/good.mstg"
  BS.writeFile bmPath (freezeBinary goodMod); BS.writeFile mstgPath (freezeText goodMod)
  r1 <- loadIrModule jvm25Profile Nothing bmPath; rep "load-match" (only r1)
  r2 <- loadIrModule clr10Profile Nothing bmPath; rep "load-cross" (either Left (const (Right "ok")) r2)
  r3 <- loadIrModule wasmGcProfile Nothing mstgPath; rep "load-cross-txt" (either Left (const (Right "ok")) r3)
  rep "pair-ok" (either Left (const (Right "ok")) (compiledModuleOfIrChecked bmPath goodMod goodMod)); rep "pair-target" (either Left (const (Right "ok")) (compiledModuleOfIrChecked bmPath goodMod (goodMod {mstgTarget = "clr10"})))
  rep "pair-mismatch" (either Left (const (Right "ok")) (compiledModuleOfIrChecked bmPath goodMod (goodMod {mstgName = "Other"})))
'''
LOADER = r"""import ghcjvm.rts.Loader; import java.util.zip.ZipFile;
public class LoaderProbe { public static void main(String[] a) throws Exception { int ok = 0, rej = 0;
  try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement(); if (!e.getName().endsWith(".class")) continue; String in = e.getName().substring(0, e.getName().length() - 6); try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; } } } System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc driver".split(); INCS = [ROOT / "frontend/src"] + [ROOT / "native-hs" / d for d in DIRS]
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]; FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
def run(cmd, cwd, timeout=300, env=None, inp=None): return subprocess.run(cmd, capture_output=True, cwd=str(cwd), timeout=timeout, env=env, input=inp)
def pinned_ghc() -> str:
    h = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return os.environ.get("PINNED_GHC") or (h[-1] if h else shutil.which("ghc") or "")
def find_tool(name: str) -> str:
    h = sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}")); return h[-1] if h else shutil.which(name) or ""
def stamp() -> str: return hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
def build_harness(work: Path) -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp(): return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-hide-all-packages", *PKGS, *[f"-i{d}" for d in INCS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr).decode(errors="replace")[-3000:]; (BUILD / "harness.sha256").write_text(stamp(), encoding="utf-8"); return BIN
class DualWirePipelineTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w292g03-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cls.java = find_tool("java"); assert cls.java, "java (Temurin 25) not found"
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(LOADER, encoding="utf-8")
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=find_tool("javac"))
        pr = run([str(cls.bin), "probe", str(cls.work)], cls.work, timeout=300); assert pr.returncode == 0, (pr.stdout + pr.stderr)[-2000:]
        cls.out = dict(line.split("=", 1) for line in pr.stdout.decode().splitlines() if "=" in line)
        cls.jar = cls.work / "good.jar"; em = run([str(cls.bin), "emitjar", str(cls.jar)], cls.work, timeout=300)
        assert em.returncode == 0 and cls.jar.is_file(), (em.stdout + em.stderr)[-2000:]; cls.emit_out = em.stdout.decode().strip()
    def test_1_regression_former_crashes_now_refuse(self) -> None:
        o = self.out
        for key in ("neg-overlong", "neg-surrogate", "neg-toolarge", "neg-machchar-big", "neg-machchar-neg"):
            self.assertTrue(o[key].startswith("Left "), (key, o[key])); self.assertNotIn("EXC", o[key])
        self.assertIn("invalid UTF-8", o["neg-overlong"] + o["neg-toolarge"]); self.assertIn("mach-char", o["neg-machchar-big"])
        self.assertTrue(o["load-cross"].startswith("Left ") and "does not match requested profile" in o["load-cross"], o["load-cross"])
        self.assertTrue(o["pair-mismatch"].startswith("Left ") and "incoherent" in o["pair-mismatch"], o["pair-mismatch"])
    def test_2_positive_roundtrips_and_jar(self) -> None:
        o = self.out
        for key in ("bin-core", "bin-stg", "bin-ustg", "bin-cmm", "txt-core", "txt-stg", "txt-cmm", "cross-tree", "magic5", "flat-bin", "flat-txt", "cr-noraw", "dbl-canon"):
            self.assertTrue(o[key].startswith("Right"), (key, o[key]))
        self.assertTrue(o["load-match"].startswith("Right") and o["pair-ok"].startswith("Right"), (o["load-match"], o["pair-ok"]))
        for i in range(13): self.assertTrue(o[f"nasty-bin-{i}"].startswith("Right"), i); self.assertTrue(o[f"nasty-txt-{i}"].startswith("Right"), i)
        self.assertEqual(self.emit_out, "emitjar=Right")
        run_out = run([self.java, "-Xverify:all", "-jar", str(self.jar)], self.work, timeout=180)
        self.assertEqual(run_out.returncode, 0, (run_out.stdout + run_out.stderr)[-1000:]); self.assertEqual(run_out.stdout.decode().strip(), "42")
        with zipfile.ZipFile(self.jar) as zf:
            classes = [n for n in zf.namelist() if n.endswith(".class")]; self.assertTrue(classes)
            for n in classes:
                data = zf.read(n); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, n)
        probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(self.jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout); ok = int(probe.stdout.decode().split("ok=")[1].split()[0]); rej = int(probe.stdout.decode().split("rejected=")[1].split()[0]); self.assertEqual(ok + rej, len(classes), probe.stdout)
    def test_3_negative_fail_closed(self) -> None:
        o = self.out
        for key in ("neg-deep-bin", "neg-deep-txt", "neg-int-hex", "neg-int-zero", "neg-dbl", "neg-badmagic", "neg-version", "neg-trailing", "neg-truncated", "neg-empty", "neg-unterminated", "pair-target", "load-cross-txt"):
            self.assertTrue(o[key].startswith("Left "), (key, o.get(key)))
        self.assertIn("nesting too deep", o["neg-deep-bin"] + o["neg-deep-txt"])
        for owned in OWNED: text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), []); self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
if __name__ == "__main__": unittest.main()
