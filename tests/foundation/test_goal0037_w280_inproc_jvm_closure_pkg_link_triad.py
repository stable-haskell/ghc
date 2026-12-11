#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w280-s8c): in-process JVM package-link triad.
Regression: a multi-unit chain (base Data.List/Data.Maybe in leaf custom
library BaseUse -> Lib -> Main) carrying a capturing closure from Main
into Lib and the base `map` external (scaleList = map (k *)) across units
returned null (135 became 123) through the boxed external stub; the link
now resolves map at merge time. The chain must compile and
link through InTreeMstgDriverMain.hs (exe:ghc --target=jvm) in-process
(poisoned PATH, no jvm/compiler subprocess) and run on ghcjvm.rts under
-Xverify:all with the native result; Loader.check classifies every class.
Negative: dropped custom-library unit, dropped leaf unit, bad entry, and
unknown target all fail closed with no jar written."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w280-s8c", ROOT / ".build/w280-s8c/driver", ROOT / ".build/w280-s8c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs")]
BASEUSE = ("module BaseUse where\nimport Data.List (foldl')\nimport Data.Maybe (fromMaybe)\n"
           "{-# NOINLINE scaleList #-}\nscaleList :: Int -> [Int] -> [Int]\nscaleList k = map (k *)\n"
           "{-# NOINLINE baseScore #-}\nbaseScore :: Maybe Int -> [Int] -> Int\n"
           "baseScore m xs = fromMaybe 100 m + foldl' (+) 0 xs\n"
           "{-# NOINLINE applyTwice #-}\napplyTwice :: (Int -> Int) -> Int -> Int\napplyTwice f x = f (f x)\n")
LIB = ("module Lib where\nimport BaseUse (applyTwice, baseScore, scaleList)\n"
       "{-# NOINLINE libEntry #-}\nlibEntry :: (Int -> Int) -> Int\n"
       "libEntry f = applyTwice f 3 + baseScore Nothing (scaleList 2 [3, 1, 2])\n")
MAIN = ("module Main where\nimport Lib (libEntry)\n{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = let bonus = 10 in libEntry (\\x -> x + bonus)\nmain :: IO ()\nmain = print entry\n")
EXPECTED = "135"
LOADER = r"""import ghcjvm.rts.Loader; import java.util.zip.ZipFile;
public class LoaderProbe { public static void main(String[] a) throws Exception { int ok = 0, rej = 0;
  try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement();
    if (!e.getName().endsWith(".class")) continue; String in = e.getName().substring(0, e.getName().length() - 6);
    try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; } } }
  System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    return next((c for c in cands + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if c and Path(c).is_file()), "")
def build_driver() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j2", "-O1", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main",
                str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class ClosurePkgLinkTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280s8c-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3", "jar"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(LOADER, encoding="utf-8")
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(cls.java).with_name("javac")))
    def srcs(self, tag: str, files=("BaseUse.hs", "Lib.hs", "Main.hs")) -> Path:
        d = self.work / f"src-{tag}"; d.mkdir(exist_ok=True)
        for name, text in (("BaseUse.hs", BASEUSE), ("Lib.hs", LIB), ("Main.hs", MAIN)):
            if name in files: (d / name).write_text(text, encoding="utf-8")
        return d
    def link(self, tag: str, entry: str = "entry", files=("BaseUse.hs", "Lib.hs", "Main.hs"), target: str = "jvm", extra=()):
        d = self.srcs(tag, files); out = self.work / f"{tag}.jar"; env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        args = [str(self.bin), f"--ghc-libdir={self.libdir}", f"--target={target}", f"--entry={entry}", *extra, f"--work-dir={self.work / f'wd-{tag}'}", "-i" + str(d), "-o", str(out), *[str(d / f) for f in files]]
        return run(args, self.work, timeout=600, env=env), out
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:] + out.stdout[-500:]); return out.stdout.strip()
    def test_regression_closure_pkg_link_xverify(self) -> None:
        proc, jar = self.link("regression"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        self.assertEqual(self.java_out(jar), EXPECTED)
        with zipfile.ZipFile(jar) as zf:
            names = zf.namelist(); self.assertIn("META-INF/MANIFEST.MF", names)
            self.assertTrue(any(n.endswith("Main.class") for n in names), names)
            for n in names:
                if n.endswith(".class"):
                    data = zf.read(n); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, n)
            ncls = len([n for n in names if n.endswith(".class")])
        probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-500:] + probe.stderr[-500:])
        ok = int(probe.stdout.split("ok=")[1].split()[0]); rej = int(probe.stdout.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, ncls, probe.stdout)
    def test_positive_matches_native(self) -> None:
        d = self.srcs("native")
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "BaseUse.hs", "-o", str(self.work / "native")], d, timeout=300)
        self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=60).stdout.strip(); self.assertEqual(expected, EXPECTED)
        proc, jar = self.link("positive"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertEqual(self.java_out(jar), expected)
        pipe, drv = (p.read_text(encoding="utf-8") for p in OWNED)
        for text in (pipe, drv): self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertIn("linkModulesJar", drv); self.assertIn("compileHsToMstg", drv); self.assertIn("parseInTreeTarget", drv)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
    def test_negative_fail_closed_no_jar(self) -> None:
        cases = [("badentry", dict(entry="nopeEntry")), ("droplib", dict(files=("Main.hs",))), ("dropleaf", dict(files=("Lib.hs", "Main.hs"))), ("badtarget", dict(target="java9"))]
        for tag, kw in cases:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, **kw); self.assertNotEqual(proc.returncode, 0, proc.stdout[-500:] + proc.stderr[-500:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
        proc, jar = self.link("corrupt"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        bad = self.work / "trunc.jar"; data = jar.read_bytes(); bad.write_bytes(data[: len(data) // 2])
        out = run([self.java, "-Xverify:all", "-jar", str(bad)], self.work, timeout=120); self.assertNotEqual(out.returncode, 0, out.stdout[-500:])
if __name__ == "__main__":
    unittest.main()
