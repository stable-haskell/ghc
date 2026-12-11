#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w290-g02): tightened pre/post -dmstg-lint validation triad.
Regression: W289 labelled capture/opt/decode doors, but CAS/link doors stayed
loose -- violating modules persisted unchecked, thawed on CAS resume unlinted,
merged under mergeForLink False bypassing the malformed-binder precondition,
lint-off reported one generic message, empty label produced ":scope" scopes.
Positive (+): clean modules pass merge/cas-store/cas-resume and a real .hs
compile->jar->run leg (native parity, Loader.check clean); lint-off CAS store
of a merely-duplicate module still succeeds.
Negative (-): shadowed binder refused at post-link even with lint off (naming
the site), empty label refused, duplicate refused at cas-store (lint on) and
again at cas-resume when thawed from a lint-off store."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD, BIN, OBJ = ROOT / ".build/w290-g02", ROOT / ".build/w290-g02/harness", ROOT / ".build/w290-g02/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("InTreeMstgPipeline.hs", "UnifiedInTreePipeline.hs", "MstgLint.hs")]
MAIN_HS = "module Main where\n{-# NOINLINE entry #-}\nentry :: Int\nentry = 20 + 22\nmain :: IO ()\nmain = print entry\n"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import InTreeMstgPipeline
import UnifiedInTreePipeline
import UnifiedMultiTargetLink (LinkTarget (..))
import MstgAst
import MstgCodec (freezeText)
import MstgLint (LintError (..), enforceLintBoundary)
gid :: String -> MstgIdent; gid n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing
bind1 :: MstgBind; bind1 = MstgBind (MstgBinder (gid "result") [] Nothing) (MThunk (MLit (NumberLit "int" "42")))
shadowBind :: MstgBind
shadowBind = MstgBind (MstgBinder (gid "result") [] Nothing)
  (MClosure "reentrant" "current" [] [MstgBinder (gid "result") [] Nothing] (MVar (gid "result")) Nothing Nothing)
goodMod, badMod, shadowMod :: MstgModule
goodMod = MstgModule "test" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind1]]
badMod = goodMod {mstgItems = [MBindGroup False [bind1], MBindGroup False [bind1]]}
shadowMod = goodMod {mstgItems = [MBindGroup False [shadowBind]]}
flat :: String -> String; flat = take 160 . filter (/= '\n')
row :: String -> Either String String -> IO (); row k (Left e) = putStrLn (k ++ "=Left " ++ flat e); row k (Right v) = putStrLn (k ++ "=Right " ++ flat v)
tag :: Either a b -> Either String String; tag = either (const (Left "x")) (const (Right "ok"))
main :: IO (); main = do
  args <- getArgs
  case args of
    ("emit" : work : srcDir : jarPath : libdir : _) -> do
      let cfg = (defaultInTreeConfig work) {itcEntry = "entry", itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1", "-i" ++ srcDir]}
      res <- compileHsToMstg cfg [srcDir ++ "/Main.hs"]
      case res >>= \cms -> linkCompiledJarStrict True "entry" cms of
        Left e -> putStrLn ("emit=Left " ++ flat e)
        Right bytes -> BS.writeFile jarPath bytes >> putStrLn "emit=Right"
    ("probe" : casDir : hiDir : _) -> do
      row "merge-good-on" (tag (mergeForLink True "result" [goodMod]))
      row "merge-shadow-off" (tag (either Left (const (Right "ok")) (fmap (const ()) (mergeForLink False "result" [shadowMod]))))
      row "merge-shadow-off-msg" (either (Right . flat) (const (Right "no-error")) (mergeForLink False "result" [shadowMod]))
      row "lint-empty-label" (either (Left . unlines . map (\e -> "[" ++ lintScope e ++ "] " ++ lintMessage e)) (const (Right "ok")) (enforceLintBoundary "" True goodMod))
      row "lint-off-shadow" (either (Left . unlines . map (\e -> "[" ++ lintScope e ++ "] " ++ lintMessage e)) (const (Right "ok")) (enforceLintBoundary "pre-opt" False shadowMod))
      let optsOn = defaultInTreeOptions {itoPkgCasDir = Just casDir, itoLint = True}
          optsOff = optsOn {itoLint = False}
      r1 <- persistUnifiedModules optsOn hiDir [("Test", goodMod)]; row "cas-store-good" (tag r1)
      r2 <- persistUnifiedModules optsOn hiDir [("Test", badMod)]; row "cas-store-bad-on" (tag (either Left (const (Right "ok")) r2))
      r3 <- persistUnifiedModules optsOff hiDir [("Test", badMod)]; row "cas-store-bad-off" (tag r3)
      r4 <- lookupUnifiedModule optsOn "Test" badMod; row "cas-resume-bad" (tag r4)
      r5 <- lookupUnifiedModule optsOn "Test" goodMod; row "cas-resume-good" (tag r5)
      row "decode-good" (tag (resolveInTreeInputs LinkJvmJar (Just "mstg") [InTreeInputs "Good.mstg" (freezeText goodMod)]))
      row "preopt-shadow-on" (either Left (\(pre, _) -> Right (mstgName pre)) (applyInTreeOpt defaultInTreeOptions shadowMod))
    _ -> putStrLn "usage: emit|probe"
'''
LOADER = r"""import ghcjvm.rts.Loader; import java.util.zip.ZipFile;
public class LoaderProbe { public static void main(String[] a) throws Exception { int ok = 0, rej = 0;
  try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement(); if (!e.getName().endsWith(".class")) continue; String in = e.getName().substring(0, e.getName().length() - 6);
    try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; } } } System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc driver".split(); INCS = [ROOT / "frontend/src"] + [ROOT / "native-hs" / d for d in DIRS]
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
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
    proc = run([ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-hide-all-packages", *PKGS,
                *[f"-i{d}" for d in INCS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr).decode(errors="replace")[-3000:]; (BUILD / "harness.sha256").write_text(stamp(), encoding="utf-8"); return BIN
class InTreeLintTightenTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290g02-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cls.java = find_tool("java"); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.libdir = run([cls.ghc, "--print-libdir"], ROOT, timeout=60).stdout.decode().strip()
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3", "jar"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(LOADER, encoding="utf-8")
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=find_tool("javac"))
        cls.srcs = cls.work / "srcs"; cls.srcs.mkdir(); (cls.srcs / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}"); cls.jar = cls.work / "lint.jar"
        em = run([str(cls.bin), "emit", str(cls.work / "wd"), str(cls.srcs), str(cls.jar), cls.libdir], cls.work, timeout=600, env=cls.env)
        assert em.returncode == 0 and cls.jar.is_file() and cls.jar.stat().st_size > 16, (em.stdout + em.stderr)[-2000:]
        cls.emit_out = em.stdout.decode().strip()
        cls.cas, cls.hi = cls.work / "cas", cls.work / "hi"; cls.cas.mkdir(); cls.hi.mkdir(); (cls.hi / "Test.hi").write_bytes(b"hi-bytes")
        pr = run([str(cls.bin), "probe", str(cls.cas), str(cls.hi)], cls.work, timeout=300, env=cls.env)
        assert pr.returncode == 0, (pr.stdout + pr.stderr)[-2000:]; cls.out = dict(line.split("=", 1) for line in pr.stdout.decode().splitlines() if "=" in line)
    def java_out(self) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(self.jar)], self.work, timeout=180); self.assertEqual(out.returncode, 0, (out.stdout + out.stderr)[-1000:]); return out.stdout.decode().strip()
    def test_1_regression_cas_and_link_doors_lint(self) -> None:
        o = self.out
        self.assertTrue(o["merge-shadow-off"].startswith("Left "), o["merge-shadow-off"]); self.assertIn("binder shadows enclosing binder", o["merge-shadow-off-msg"]); self.assertIn("[post-link:", o["merge-shadow-off-msg"])
        self.assertTrue(o["cas-store-bad-on"].startswith("Left "), o["cas-store-bad-on"]); self.assertTrue(o["cas-resume-bad"].startswith("Left "), o["cas-resume-bad"])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process lint legs")
    def test_2_positive_clean_doors_and_jar_parity(self) -> None:
        o = self.out
        for key in ("merge-good-on", "cas-store-good", "cas-store-bad-off", "cas-resume-good", "decode-good"):
            self.assertTrue(o[key].startswith("Right"), (key, o[key]))
        self.assertEqual(self.emit_out, "emit=Right"); nat = run([self.ghc, "-O1", "Main.hs", "-o", str(self.work / "native")], self.srcs, timeout=300)
        self.assertEqual(nat.returncode, 0, (nat.stdout + nat.stderr)[-1000:]); expected = run([str(self.work / "native")], self.work, timeout=60).stdout.decode().strip()
        self.assertEqual(expected, "42"); self.assertEqual(self.java_out(), expected)
        with zipfile.ZipFile(self.jar) as zf:
            names, classes = zf.namelist(), [n for n in zf.namelist() if n.endswith(".class")]
            self.assertTrue(classes); self.assertIn("META-INF/MANIFEST.MF", names)
            for n in classes:
                data = zf.read(n); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, n)
        probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(self.jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, (probe.stdout + probe.stderr)[-500:]); ok = int(probe.stdout.decode().split("ok=")[1].split()[0]); rej = int(probe.stdout.decode().split("rejected=")[1].split()[0]); self.assertEqual(ok + rej, len(classes), probe.stdout)
    def test_3_negative_labelled_boundaries(self) -> None:
        o = self.out
        self.assertTrue(o["lint-empty-label"].startswith("Left "), o["lint-empty-label"]); self.assertIn("empty lint boundary label", o["lint-empty-label"])
        self.assertTrue(o["lint-off-shadow"].startswith("Left "), o["lint-off-shadow"]); self.assertIn("binder shadows enclosing binder", o["lint-off-shadow"]); self.assertIn("[pre-opt:", o["lint-off-shadow"])
        self.assertTrue(o["preopt-shadow-on"].startswith("Left "), o["preopt-shadow-on"]); self.assertIn("[pre-opt:", o["preopt-shadow-on"])
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertIn("cas-resume", OWNED[1].read_text(encoding="utf-8")); self.assertIn("post-link", OWNED[0].read_text(encoding="utf-8")); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
if __name__ == "__main__": unittest.main()
