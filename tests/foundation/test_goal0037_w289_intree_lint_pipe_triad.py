#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w289-g02): pre/post -dmstg-lint boundary triad for both in-tree pipelines.
Regression: a lint-violating module (duplicate top-level binder) froze cleanly
and re-entered through the non-auto decode door (resolveInTreeInputs mstg/bmstg)
and the InTree resume door (loadIrModule) with no lint at all, while the stdin
auto door and the capture/opt doors refused it -- enforcement depended on the
spelling of the door. Both pipelines now share one labelled boundary
(enforceLintBoundary in MstgLint) at decode/resume/capture, pre-opt and post-opt.
Positive (+): lint-clean modules pass every door; a real .hs compile links a
jar that runs 42 under -Xverify:all with native parity and Loader.check clean.
Negative (-): bmstg/auto/pre-opt/opt doors all refuse the bad module labelled,
and the lint-off switch still admits it to the optimizer (no boundary, no label)."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD, BIN, OBJ = ROOT / ".build/w289-g02", ROOT / ".build/w289-g02/harness", ROOT / ".build/w289-g02/obj"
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
import MstgCodec (freezeBinary, freezeText)
gid :: String -> MstgIdent; gid n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing
bind1 :: MstgBind; bind1 = MstgBind (MstgBinder (gid "result") [] Nothing) (MThunk (MLit (NumberLit "int" "42")))
goodMod, badMod :: MstgModule
goodMod = MstgModule "test" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind1]]
badMod = goodMod {mstgItems = [MBindGroup False [bind1], MBindGroup False [bind1]]}
flat :: String -> String; flat = take 140 . filter (/= '\n')
row :: String -> Either String String -> IO (); row k (Left e) = putStrLn (k ++ "=Left " ++ flat e); row k (Right v) = putStrLn (k ++ "=Right " ++ flat v)
main :: IO (); main = do
  args <- getArgs
  case args of
    ("emit" : work : srcDir : jarPath : libdir : _) -> do
      let cfg = (defaultInTreeConfig work) {itcEntry = "entry", itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1", "-i" ++ srcDir]}
      res <- compileHsToMstg cfg [srcDir ++ "/Main.hs"]
      case res >>= \cms -> linkCompiledJarStrict True "entry" cms of
        Left e -> putStrLn ("emit=Left " ++ flat e)
        Right bytes -> BS.writeFile jarPath bytes >> putStrLn "emit=Right"
    ("probe" : badPath : goodPath : _) -> do
      BS.writeFile badPath (freezeText badMod); BS.writeFile goodPath (freezeText goodMod)
      let dec lang name bytes = resolveInTreeInputs LinkJvmJar lang [InTreeInputs name bytes]
          tagE = either Left (const (Right "ok"))
          cfgOn = (defaultInTreeConfig "") {itcOptPasses = Just [], itcLint = True}
          cfgOff = cfgOn {itcLint = False}
      row "decode-mstg-bad" (tagE (dec (Just "mstg") "Bad.mstg" (freezeText badMod)))
      row "decode-bmstg-bad" (tagE (dec (Just "bmstg") "Bad.bmstg" (freezeBinary badMod)))
      row "decode-auto-bad" (tagE (dec (Just "auto") "-" (freezeBinary badMod)))
      row "decode-mstg-good" (tagE (dec (Just "mstg") "Good.mstg" (freezeText goodMod)))
      let resumeRow k p = do r <- loadIrModule jvm25Profile Nothing p; row k (tagE r)
      resumeRow "resume-bad" badPath; resumeRow "resume-good" goodPath
      row "preopt-bad-on" (either Left (\(pre, _) -> Right (mstgName pre)) (applyInTreeOpt defaultInTreeOptions badMod))
      row "opt-bad-on" (either (Left . unlines) (const (Right "ok")) (applyOptPasses cfgOn badMod))
      row "opt-bad-off" (either (Left . unlines) (const (Right "ok")) (applyOptPasses cfgOff badMod))
      row "opt-good-on" (either (Left . unlines) (const (Right "ok")) (applyOptPasses cfgOn goodMod))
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
class InTreeLintBoundaryTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289g02-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cls.java = find_tool("java"); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.libdir = run([cls.ghc, "--print-libdir"], ROOT, timeout=60).stdout.decode().strip()
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3", "jar"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(LOADER, encoding="utf-8")
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=find_tool("javac"))
        cls.srcs = cls.work / "srcs"; cls.srcs.mkdir(); (cls.srcs / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.jar = cls.work / "lint.jar"
        em = run([str(cls.bin), "emit", str(cls.work / "wd"), str(cls.srcs), str(cls.jar), cls.libdir], cls.work, timeout=600, env=cls.env)
        assert em.returncode == 0 and cls.jar.is_file() and cls.jar.stat().st_size > 16, (em.stdout + em.stderr)[-2000:]
        cls.emit_out = em.stdout.decode().strip()
        pr = run([str(cls.bin), "probe", str(cls.work / "Bad.mstg"), str(cls.work / "Good.mstg")], cls.work, timeout=300, env=cls.env)
        assert pr.returncode == 0, (pr.stdout + pr.stderr)[-2000:]; cls.out = dict(line.split("=", 1) for line in pr.stdout.decode().splitlines() if "=" in line)
    def java_out(self) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(self.jar)], self.work, timeout=180); self.assertEqual(out.returncode, 0, (out.stdout + out.stderr)[-1000:]); return out.stdout.decode().strip()
    def test_1_regression_decode_and_resume_doors_lint(self) -> None:
        o = self.out
        for key, needle in [("decode-mstg-bad", "duplicate top-level binder"), ("decode-bmstg-bad", "duplicate top-level binder"), ("resume-bad", "[resume:")]:
            self.assertTrue(o[key].startswith("Left "), (key, o[key])); self.assertIn(needle, o[key], key); self.assertIn("duplicate top-level binder", o[key], key)
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process lint boundary legs")
    def test_2_positive_clean_doors_and_jar_parity(self) -> None:
        o = self.out
        for key in ("decode-mstg-good", "resume-good", "opt-good-on"):
            self.assertTrue(o[key].startswith("Right"), (key, o[key]))
        self.assertTrue(o["opt-bad-off"].startswith("Right"), o["opt-bad-off"])
        nat = run([self.ghc, "-O1", "Main.hs", "-o", str(self.work / "native")], self.srcs, timeout=300)
        self.assertEqual(nat.returncode, 0, (nat.stdout + nat.stderr)[-1000:]); expected = run([str(self.work / "native")], self.work, timeout=60).stdout.decode().strip()
        self.assertEqual(expected, "42"); self.assertEqual(self.emit_out, "emit=Right"); self.assertEqual(self.java_out(), expected)
        with zipfile.ZipFile(self.jar) as zf:
            names, classes = zf.namelist(), [n for n in zf.namelist() if n.endswith(".class")]
            self.assertTrue(classes); self.assertIn("META-INF/MANIFEST.MF", names)
            for n in classes:
                data = zf.read(n); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, n)
        probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(self.jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, (probe.stdout + probe.stderr)[-500:])
        ok = int(probe.stdout.decode().split("ok=")[1].split()[0]); rej = int(probe.stdout.decode().split("rejected=")[1].split()[0]); self.assertEqual(ok + rej, len(classes), probe.stdout)
    def test_3_negative_labelled_opt_boundaries_and_switch(self) -> None:
        o = self.out
        self.assertTrue(o["decode-auto-bad"].startswith("Left "), o["decode-auto-bad"]); self.assertIn("duplicate top-level binder", o["decode-auto-bad"])
        self.assertTrue(o["preopt-bad-on"].startswith("Left "), o["preopt-bad-on"]); self.assertIn("[pre-opt:", o["preopt-bad-on"])
        self.assertTrue(o["opt-bad-on"].startswith("Left "), o["opt-bad-on"]); self.assertIn("duplicate top-level binder", o["opt-bad-on"])
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertIn("enforceLintBoundary", OWNED[2].read_text(encoding="utf-8")); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
if __name__ == "__main__": unittest.main()
