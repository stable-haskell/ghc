#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w275-s9d): in-process JVM .bmstg -> deterministic jar + boot jar.
Regression: a raw per-module doc binds @main@ twice (different ordinals); both
emitted @main(Object)Object@ into bridge/Main, so a .bmstg boot jar failed
BootVerifier (duplicate method). Positive: driver (.hs->.bmstg, resume x3 +
reversed) yields one identical jar == .hs jar, -Xverify:all to the native
oracle, Loader.check classifies every class; boot-docs harness yields one
deterministic boot jar (both orders) with fail=0. Scoped Cabal leg keeps
owned modules clean under -Wall -Werror (pre-existing clr/llvm/wasmgc errors
are outside this slice). Negative: truncated/missing/duplicate .bmstg inputs
fail closed with no jar. (-Wcompat trips pre-existing frontend code: driver
closure omits it; bootprobe closure carries it over the owned files.)"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w275-s9d"; BIN, OBJ = BUILD / "bin", BUILD / "obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmPrimopLower.hs", "InTreeMstgDriverMain.hs")]
LIB = ("module Lib where\nimport Data.List (foldl')\nimport Data.Maybe (fromMaybe)\n"
       "{-# NOINLINE total #-}\ntotal :: [Int] -> Int\ntotal xs = foldl' (+) 0 xs\n"
       "{-# NOINLINE pick #-}\npick :: Maybe Int -> Int\npick = fromMaybe 41\n")
MAIN = ("module Main where\nimport Lib (total, pick)\nimport System.IO.Unsafe (unsafePerformIO)\n"
        "{-# NOINLINE entry #-}\nentry :: Int\nentry = unsafePerformIO (pure (total [1,2,3] + pick Nothing))\nmain :: IO ()\nmain = print entry\n")
BOOT = ('module Main (main) where\nimport qualified Data.ByteString as BS\nimport JvmBootArchiveLower (compileBootDocsToJar)\n'
        'import MstgBridge (toJstgDoc)\nimport MstgCodec (thawBinary)\nimport System.Environment (getArgs)\n'
        'import System.Exit (exitFailure)\nimport System.IO (hPutStrLn, stderr)\nmain :: IO ()\nmain = do\n'
        '  (out : paths) <- getArgs\n'
        '  mods <- mapM (\\p -> BS.readFile p >>= \\b -> case thawBinary b of { Left e -> err e; Right m -> pure m }) paths\n'
        '  docs <- either err pure (mapM toJstgDoc mods)\n  (jar, _) <- either err pure (compileBootDocsToJar docs)\n'
        '  BS.writeFile out jar\n  where err e = hPutStrLn stderr e >> exitFailure\n')
PROBE = ("import ghcjvm.rts.Loader; import java.util.zip.ZipFile;\npublic class LoaderProbe {\n"
         "  public static void main(String[] a) throws Exception { int ok = 0, rej = 0;\n"
         "    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries();\n"
         "      while (es.hasMoreElements()) { var e = es.nextElement();\n"
         "        if (!e.getName().endsWith(\".class\")) { continue; }\n"
         "        String in = e.getName().substring(0, e.getName().length() - 6);\n"
         "        try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; }\n"
         "        catch (Loader.Rejected r) { rej++; System.out.println(\"LOADER-REJECT \" + in + \": \" + r.getMessage()); } } }\n"
         "    System.out.println(\"LOADER-PROBE ok=\" + ok + \" rejected=\" + rej); } }\n")
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def tool(name, pat):
    hits = sorted(glob.glob(pat)); cands = [hits[-1] if hits else "", shutil.which(name) or ""]; return next((c for c in cands if c and Path(c).is_file()), "")
def shaof(paths):
    h = hashlib.sha256(); [h.update(Path(p).read_bytes()) for p in paths]; return h.hexdigest()
def build_one(ghc, src, tag, flags, stamp_files):
    out, outdir, stamp = BIN / tag, OBJ / tag, BUILD / f"{tag}.sha256"
    if out.is_file() and stamp.is_file() and stamp.read_text().strip() == shaof(stamp_files): return out
    for d in (BUILD, BIN, outdir): d.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j2", "-O0", *flags, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(src), "-outputdir", str(outdir), "-o", str(out)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]; stamp.write_text(shaof(stamp_files) + "\n", encoding="utf-8"); return out
def cabal_leg(ghc, cabal):
    stamp = BUILD / "cabal.sha256"; want = shaof(OWNED + [ROOT / "native-hs/mstg/mstg-omni.cabal"])
    if stamp.is_file() and stamp.read_text().strip() == want: return
    pkg, mdir = BUILD / "cabal-pkg", BUILD / "cabal-pkg/mstg"; mdir.mkdir(parents=True, exist_ok=True)
    for d in ("jstg", "codegen", "clr", "wasmgc", "llvm"):
        if not (pkg / d).exists(): (pkg / d).symlink_to(ROOT / "native-hs" / d, target_is_directory=True)
    for f in (ROOT / "native-hs/mstg").iterdir():
        if f.suffix != ".cabal" and not (mdir / f.name).exists(): (mdir / f.name).symlink_to(f, target_is_directory=f.is_dir())  # noqa
    text = (ROOT / "native-hs/mstg/mstg-omni.cabal").read_text(encoding="utf-8"); (mdir / "mstg-omni.cabal").write_text(text[text.index("cabal-version"):], encoding="utf-8")
    env = dict(os.environ, PATH=f"{Path(cabal).parent}:{Path(ghc).parent}:{os.environ['PATH']}")
    proc = run([cabal, "build", "lib:mstg-omni", f"--builddir={BUILD / 'cabal-dist'}", "-j2", "--ghc-options=-Wno-missing-home-modules"], mdir, timeout=2400, env=env)
    out = proc.stdout + proc.stderr; assert "Compiling MstgToJvmClass" in out and "Compiling JvmPrimopLower" in out, out[-2000:]
    bad = [ln for ln in out.splitlines() if "error:" in ln and any(x in ln for x in ("MstgToJvmClass.hs", "JvmPrimopLower.hs", "InTreeMstgDriverMain.hs"))]; assert not bad, bad; stamp.write_text(want + "\n", encoding="utf-8")
class BootArchiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w275-s9d-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.ghc = tool("ghc", "/nix/store/*ghc-9.14.1/bin/ghc"); assert cls.ghc, "pinned GHC 9.14 not found"
        cls.java = tool("java", "/nix/store/*temurin-bin-25*/bin/java"); assert cls.java, "Temurin 25 java not found"
        cls.cabal = tool("cabal", "/nix/store/*cabal-install-3.17*/bin/cabal"); assert cls.cabal, "cabal not found"; cls.libdir = run([cls.ghc, "--print-libdir"], ROOT, 60).stdout.strip(); BUILD.mkdir(parents=True, exist_ok=True)
        warn = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
        cls.boot_src = BUILD / "BootProbe.hs"
        if not cls.boot_src.is_file() or cls.boot_src.read_text(encoding="utf-8") != BOOT: cls.boot_src.write_text(BOOT, encoding="utf-8")
        cls.driver = build_one(cls.ghc, ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs", "driver", ["-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"], OWNED)
        cls.bootprobe = build_one(cls.ghc, cls.boot_src, "bootprobe", warn, OWNED + [cls.boot_src]); cabal_leg(cls.ghc, cls.cabal)
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for t in ("ghc", "javac", "java", "python3"):
            s = cls.shims / t; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}"); cls.src = cls.work / "src"; cls.src.mkdir()
        (cls.src / "Lib.hs").write_text(LIB, encoding="utf-8"); (cls.src / "Main.hs").write_text(MAIN, encoding="utf-8"); cls.bmdir = cls.work / "bmstg"
        nat = run([cls.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(cls.work / "native")], cls.src, timeout=600); assert nat.returncode == 0, nat.stderr[-1000:]
        cls.expected = run([str(cls.work / "native")], cls.work, 120).stdout.strip(); assert cls.expected == "47", cls.expected
        cls.hsproc, cls.hsjar = cls.drive("hs", ["--ghc-libdir", cls.libdir, "--bmstg-out", str(cls.bmdir), "-o", "hs.jar", "Lib.hs", "Main.hs"], cls.src); assert cls.hsproc.returncode == 0, (cls.hsproc.stdout + cls.hsproc.stderr)[-2000:]
    @classmethod
    def drive(cls, tag, args, cwd):
        out = cls.work / f"{tag}.jar"; fixed = [str(out) if a.endswith(".jar") else a for a in args]
        return run([str(cls.driver), "--work-dir", str(cls.work / f"wd-{tag}"), "--no-dmstg-lint", *fixed], cwd, timeout=900, env=cls.env), out
    def java_out(self, jar):
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=300)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def loader_check(self, jar):
        src = BUILD / "LoaderProbe.java"
        if not src.is_file() or src.read_text(encoding="utf-8") != PROBE: src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=300)
        self.assertEqual(probe.returncode, 0, (probe.stderr + probe.stdout)[-1000:])
        ok = int(probe.stdout.rsplit("ok=", 1)[1].split()[0]); rej = int(probe.stdout.rsplit("rejected=", 1)[1].split()[0])
        with zipfile.ZipFile(jar) as zf: ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        self.assertEqual(ok + rej, ncls, probe.stdout[-1000:])
        for ln in probe.stdout.splitlines():  # noqa
            if ln.startswith("LOADER-REJECT"): self.assertIn("superclass must be ghcjvm/rts/Code", ln)
    def test_regression_duplicate_main_boot_jar(self):
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        hashes = set(); bootjar = None
        for tag, order in (("fwd", ["Lib.bmstg", "Main.bmstg"]), ("rev", ["Main.bmstg", "Lib.bmstg"])):
            out = self.work / f"boot-{tag}.jar"
            proc = run([str(self.bootprobe), str(out)] + [str(self.bmdir / n) for n in order], self.work, timeout=600, env=self.env)
            self.assertEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:])); hashes.add(hashlib.sha256(out.read_bytes()).hexdigest()); bootjar = out
        self.assertEqual(len(hashes), 1, "boot jar differs by .bmstg input order"); ver = run([self.java, "-Xverify:all", "-cp", str(bootjar), "bridge.rt.BootVerifier", str(bootjar)], self.work, timeout=300)
        self.assertEqual(ver.returncode, 0, ver.stdout[-1000:])
        with zipfile.ZipFile(bootjar) as zf:  # noqa
            names = zf.namelist(); ncls = len([n for n in names if n.endswith(".class")])
            self.assertIn("bridge/Main.class", names); self.assertIn(b"main$dup1", zf.read("bridge/Main.class"))
        self.assertIn(f"ok={ncls}", ver.stdout); self.assertIn("fail=0", ver.stdout)
        src = OWNED[0].read_text(encoding="utf-8"); self.assertIn("duplicate method", src); self.assertIn("csTopMethodCounts", src); self.assertIn("canonicaliseJarBytes", OWNED[2].read_text(encoding="utf-8"))
    def test_positive_deterministic_bmstg_jar_loadercheck(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), []); self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(self.java_out(self.hsjar), self.expected); hashes = {hashlib.sha256(self.hsjar.read_bytes()).hexdigest()}
        both = [str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Main.bmstg")]
        for tag, files in (("r1", both), ("r2", both), ("r3", list(reversed(both)))):
            proc, jar = self.drive(tag, ["-x", "bmstg", "-o", f"{tag}.jar", *files], self.work)
            self.assertEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:])); hashes.add(hashlib.sha256(jar.read_bytes()).hexdigest()); self.assertEqual(self.java_out(jar), self.expected)
        self.assertEqual(len(hashes), 1, "jar bytes differ across .bmstg runs/orders or vs .hs jar"); self.loader_check(self.hsjar); bjar = self.work / "boot-fwd.jar"; run([str(self.bootprobe), str(bjar), str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Main.bmstg")], self.work, timeout=300, env=self.env); self.loader_check(bjar)
        real = ROOT / ".build/boot-archive/boot-archive.jar"
        if real.is_file(): self.loader_check(real)  # noqa
    def test_negative_fail_closed_no_jar(self):
        self.assertFalse(self.hits.exists(), "poisoned tool invoked")
        bad = self.work / "bad.bmstg"; bad.write_bytes((self.bmdir / "Main.bmstg").read_bytes()[:100])
        cases = {"truncated": ["-x", "bmstg", "-o", "truncated.jar", str(bad)], "missing-unit": ["-x", "bmstg", "-o", "missing-unit.jar", str(self.bmdir / "Main.bmstg")],
                 "duplicate": ["-x", "bmstg", "-o", "duplicate.jar", str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Main.bmstg")]}
        for tag, args in cases.items():
            with self.subTest(case=tag):
                proc, jar = self.drive(tag, args, self.work)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:])); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")  # noqa
        proc = run([str(self.bootprobe), str(self.work / "badboot.jar"), str(bad)], self.work, timeout=300, env=self.env); self.assertNotEqual(proc.returncode, 0); self.assertFalse((self.work / "badboot.jar").exists())
if __name__ == "__main__":
    unittest.main()
