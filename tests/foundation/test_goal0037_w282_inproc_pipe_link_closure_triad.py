#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w282-s8b): multi-module .bmstg pipe + .jar link closure triad.
Regression: multi-module compiles emit one canonical .bmstg frame per module,
so stdout pipes carry concatenated frames, but the in-tree door decoded one
module and refused the rest as "trailing bytes". decodeResumableStream now
splits/re-freezes whole streams, resolveInTreeInputs expands "-" per module,
and resumed Lib+Main links closed (both jar paths run -Xverify:all = native).
Positive (+): binary+text round-trips, native parity, Loader.check.
Negative (-): truncated/garbage/corrupt-2nd/empty streams, missing-Lib strict
link, bad strict entry -- all fail closed, no jar bytes."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD, BIN, OBJ = ROOT / ".build/w282-s8b", ROOT / ".build/w282-s8b/harness", ROOT / ".build/w282-s8b/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("InTreeMstgPipeline.hs", "UnifiedMultiTargetLink.hs", "UnifiedInTreePipeline.hs")]
LIB = "module Lib where\n{-# NOINLINE libValue #-}\nlibValue :: Int\nlibValue = 20\n"
MAIN = ("module Main where\nimport Lib (libValue)\n{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = libValue + 22\nmain :: IO ()\nmain = print entry\n")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Control.Exception (evaluate)
import Data.List (intercalate)
import System.Environment (getArgs)
import System.IO (hSetBinaryMode, stdin)
import InTreeMstgPipeline
import UnifiedInTreePipeline
import UnifiedMultiTargetLink
import PureJvmBootLinker (LinkSpec (..), linkModulesJar)
import MstgAst (MstgModule (..))
tag :: Either String a -> String; tag (Left e) = "Left " ++ e; tag (Right _) = "Right"
eitherNames :: Either String [MstgModule] -> String; eitherNames (Left e) = "Left " ++ take 80 e; eitherNames (Right ms) = "Right " ++ intercalate "," (map mstgName ms)
main :: IO (); main = do
  hSetBinaryMode stdin True; args <- getArgs
  case args of
    ("emit" : work : srcDir : streamPath : libdir : _) -> do
      let cfg = (defaultInTreeConfig work) { itcEntry = "entry", itcLibdir = Just libdir, itcGhcArgs = ["-O1", "-i" ++ srcDir] }
      res <- compileHsToMstg cfg [srcDir ++ "/Lib.hs", srcDir ++ "/Main.hs"]; case res of
        Left e -> putStrLn ("emit=Left " ++ e)
        Right cms -> do
          BS.writeFile streamPath (encodeResumableStream True (map cmOptimized cms)); putStrLn ("modules=" ++ intercalate "," (map cmName cms)); putStrLn ("imports=" ++ show [(cmName m, map fst (cmImports m)) | m <- cms])
    ("link" : jar1 : jar2 : _) -> do
      bytes <- BS.hGetContents stdin; _ <- evaluate (BS.length bytes)
      let stream = decodeResumableStream bytes; mods = case stream of Left _ -> []; Right ms -> ms
          resolved = resolveInTreeInputs LinkJvmJar (Just "auto") [InTreeInputs "-" bytes]
          rowNames = either (const "Left") (intercalate "," . map fst) resolved; cms = [compiledModuleOfIr (mstgName m) m m | m <- mods]
          mainOnly = [c | c <- cms, cmName c == "Main"]; jarViaStrict = linkCompiledJarStrict True "entry" cms
          jarViaMulti = case linkModules defaultLinkOptions { loEntry = "entry" } [LinkJvmJar] mods of
            Left e -> Left e; Right [a] -> Right (laBytes a); Right _ -> Left "link: arity"
          jarViaLink = fmap fst (linkModulesJar (LinkSpec "entry" True) cms)
          corrupt2 = encodeResumableStream True (take 1 mods) <> BS.pack [0, 1, 98]
          rows = [ ("single", tag (decodeResumableBytes bytes)), ("stream", eitherNames stream), ("rt-bin", show (fmap (encodeResumableStream True) stream == Right bytes))
                 , ("rt-text", eitherNames (decodeResumableStream (encodeResumableStream False mods))), ("resolved", eitherNames (fmap (map snd) resolved) ++ " rows=" ++ rowNames)
                 , ("jar-link", tag jarViaLink), ("jar-strict", tag jarViaStrict), ("jar-multi", tag jarViaMulti), ("trunc", tag (decodeResumableStream (BS.take (BS.length bytes - 1) bytes)))
                 , ("garbage", tag (decodeResumableStream (bytes <> BS.pack [88, 89, 90]))), ("corrupt2", tag (decodeResumableStream corrupt2)), ("empty", tag (decodeResumableStream BS.empty))
                 , ("missing-lib", tag (linkCompiledJarStrict True "entry" mainOnly)), ("bad-entry", tag (linkCompiledJarStrict True "nopeEntry" cms)) ]
      mapM_ (\(k, v) -> putStrLn (k ++ "=" ++ v)) rows
      mapM_ (\(p, r) -> either (const (pure ())) (BS.writeFile p) r) [(jar1, jarViaLink), (jar2, jarViaStrict)]
    _ -> putStrLn "usage: emit|link"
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
def cabal_build(work: Path) -> None:
    cabal = shutil.which("cabal"); assert cabal, "cabal not on PATH"
    if (BUILD / "cabal.sha256").is_file() and (BUILD / "cabal.sha256").read_text().strip() == stamp(): return
    src = work / "Harness.hs"; assert src.is_file()
    mods = sorted({p.relative_to(OBJ).with_suffix("").as_posix().replace("/", ".") for p in OBJ.rglob("*.hi")} - {"Main"})
    mods = [m for m in mods if any((d / (m.replace(".", "/") + ".hs")).is_file() for d in INCS)]
    farm = BUILD / "cabal-farm"; farm.mkdir(parents=True, exist_ok=True); (farm / "Main.hs").write_text(HARNESS, encoding="utf-8")
    deps = ", ".join("base bytestring containers directory filepath process unix ghc ghc-boot time".split())
    (farm / "w282s8b.cabal").write_text("cabal-version: 2.4\nname: w282s8b\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\nexecutable w282s8b\n  main-is: Main.hs\n  hs-source-dirs: . " + " ".join(str(d) for d in INCS) + "\n  other-modules: " + ", ".join(mods) + f"\n  ghc-options: -O0 {' '.join(FLAGS)}\n  build-depends: {deps}\n  default-language: GHC2021\n", encoding="utf-8")
    proc = run([cabal, "build", f"--builddir={BUILD / 'cabal-dist'}", "exe:w282s8b"], farm, timeout=2400, env={**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"})
    assert proc.returncode == 0, (proc.stdout + proc.stderr).decode(errors="replace")[-3000:]; BUILD.mkdir(parents=True, exist_ok=True); (BUILD / "cabal.sha256").write_text(stamp(), encoding="utf-8")
class PipeLinkClosureTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w282s8b-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work); cls.java = find_tool("java"); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.libdir = run([cls.ghc, "--print-libdir"], ROOT, timeout=60).stdout.decode().strip(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3", "jar"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(LOADER, encoding="utf-8"); cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=find_tool("javac"))
        cls.srcs = cls.work / "srcs"; cls.srcs.mkdir(); (cls.srcs / "Lib.hs").write_text(LIB, encoding="utf-8"); (cls.srcs / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.stream = cls.work / "pipe.bmstg"; cls.jar1, cls.jar2 = cls.work / "link.jar", cls.work / "strict.jar"
        em = run([str(cls.bin), "emit", str(cls.work / "wd-emit"), str(cls.srcs), str(cls.stream), cls.libdir], cls.work, timeout=600, env=cls.env)
        assert em.returncode == 0 and cls.stream.is_file() and cls.stream.stat().st_size > 16, (em.stdout + em.stderr)[-2000:]
        cls.emit_out = dict(line.split("=", 1) for line in em.stdout.decode().splitlines() if "=" in line)
        ln = run([str(cls.bin), "link", str(cls.jar1), str(cls.jar2)], cls.work, timeout=600, env=cls.env, inp=cls.stream.read_bytes())
        assert ln.returncode == 0, (ln.stdout + ln.stderr)[-2000:]; cls.out = dict(line.split("=", 1) for line in ln.stdout.decode().splitlines() if "=" in line)
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=180); self.assertEqual(out.returncode, 0, (out.stdout + out.stderr)[-1000:]); return out.stdout.decode().strip()
    def test_1_regression_multi_module_stream_links_closed(self) -> None:
        o = self.out
        self.assertTrue(o["single"].startswith("Left "), o["single"]); self.assertIn("trailing bytes", o["single"])
        self.assertEqual({n for n in o["stream"].removeprefix("Right ").split(",")}, {"Lib", "Main"}); self.assertEqual(o["rt-bin"], "True"); self.assertEqual(o["rt-text"], o["stream"])
        self.assertTrue(o["resolved"].endswith("rows=-,-#2"), o["resolved"]); self.assertEqual((o["jar-link"], o["jar-strict"], o["jar-multi"]), ("Right", "Right", "Right"))
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process pipe/link")
        for jar in (self.jar1, self.jar2): self.assertEqual(self.java_out(jar), "42", jar.name)
    def test_2_positive_native_parity_and_loader_check(self) -> None:
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], self.srcs, timeout=300)
        self.assertEqual(nat.returncode, 0, (nat.stdout + nat.stderr)[-1000:]); expected = run([str(self.work / "native")], self.work, timeout=60).stdout.decode().strip()
        self.assertEqual(expected, "42"); self.assertEqual(self.java_out(self.jar1), expected); self.assertEqual({m for m in self.emit_out["modules"].split(",")}, {"Lib", "Main"})
        self.assertIn("Lib", self.emit_out["imports"]); self.assertIn("Main", self.emit_out["imports"])
        for jar, probe_it in ((self.jar1, True), (self.jar2, False)):
            with zipfile.ZipFile(jar) as zf:
                names, classes = zf.namelist(), [n for n in zf.namelist() if n.endswith(".class")]
                self.assertTrue(classes); self.assertIn("META-INF/MANIFEST.MF", names)
                for n in classes:
                    data = zf.read(n); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, n)
            if probe_it:
                probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(jar)], self.work, timeout=120); self.assertEqual(probe.returncode, 0, (probe.stdout + probe.stderr)[-500:])
                ok = int(probe.stdout.decode().split("ok=")[1].split()[0]); rej = int(probe.stdout.decode().split("rejected=")[1].split()[0]); self.assertEqual(ok + rej, len(classes), probe.stdout)
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertIn("decodeResumableStream", OWNED[2].read_text(encoding="utf-8")); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
    def test_3_negative_corrupt_stream_and_unclosed_link(self) -> None:
        o = self.out
        for key, needle in [("trunc", "resumable stream frame 2"), ("garbage", "resumable stream frame"), ("corrupt2", "resumable stream frame 2"), ("empty", "empty stream"), ("missing-lib", "unlinked external")]:
            self.assertTrue(o[key].startswith("Left "), (key, o[key])); self.assertIn(needle, o[key], key)
        self.assertTrue(o["bad-entry"].startswith("Left "), o["bad-entry"]); self.assertTrue("nopeEntry" in o["bad-entry"] or "not bound" in o["bad-entry"], o["bad-entry"])
if __name__ == "__main__": unittest.main()
