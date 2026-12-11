#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w281-s8c): in-process JVM benchmark-suite subset triad.

Regression: representative arithmetic (``Int``/``Double``; ``round``
on a ``Double`` reached the pipeline as a refused ``rintDouble``
foreign site),
recursion (naive ``fib``, tail ``loop``, ``ack``) and ADT (custom
polymorphic ``Tree`` with a capturing higher-order fold) benchmarks did
not all reach a verified runnable jar through
``InTreeMstgDriverMain.hs`` (``--target=jvm -O2``, strict
``-Wall -Werror`` driver build, poisoned PATH) on ``ghcjvm.rts``.
Positive: the jar under ``-Xverify:all`` prints the native GHC stdout
byte-for-byte and ``Loader.check`` classifies every class.
Negative: bad entry, unknown target, missing input and a corrupt jar
all fail closed with no (usable) jar.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w281-s8c", ROOT / ".build/w281-s8c/driver", ROOT / ".build/w281-s8c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs", "JvmClosureLower.hs")]
MAIN = ("module Main where\nimport Data.List (foldl')\n"
        "data Tree a = Leaf a | Node (Tree a) a (Tree a)\n"
        "{-# NOINLINE fib #-}\nfib :: Int -> Int\nfib n | n < 2 = n | otherwise = fib (n - 1) + fib (n - 2)\n"
        "{-# NOINLINE loop #-}\nloop :: Int -> Int -> Int\nloop 0 acc = acc\nloop n acc = loop (n - 1) (acc + n * n)\n"
        "{-# NOINLINE ack #-}\nack :: Int -> Int -> Int\nack 0 n = n + 1\nack m 0 = ack (m - 1) 1\nack m n = ack (m - 1) (ack m (n - 1))\n"
        "{-# NOINLINE treeSum #-}\ntreeSum :: Tree Int -> Int\ntreeSum (Leaf x) = x\ntreeSum (Node l x r) = treeSum l + x + treeSum r\n"
        "{-# NOINLINE treeMapSum #-}\ntreeMapSum :: (Int -> Int) -> Tree Int -> Int\ntreeMapSum f t = go t where go (Leaf x) = f x; go (Node l x r) = go l + f x + go r\n"
        "{-# NOINLINE arith #-}\narith :: Int\narith = foldl' (+) 0 (map (\\i -> i * i * i - i * i + quot (1000 * i) 7) [1 .. 20]) + 123456789 `div` 1000 + 123456789 `mod` 1000\n"
        "{-# NOINLINE big #-}\nbig :: Int\nbig = product [1 .. 12]\n"
        "{-# NOINLINE dloop #-}\ndloop :: Int -> Double -> Double\ndloop 0 acc = acc\ndloop n acc = dloop (n - 1) (acc + fromIntegral n / 3.0)\n"
        "{-# NOINLINE dbl #-}\ndbl :: Double\ndbl = dloop 30 0.0\n"
        "{-# NOINLINE entry #-}\nentry :: Int\nentry = arith + fib 15 + loop 100 0 + ack 2 5 + treeSum (Node (Leaf 1) 2 (Node (Leaf 3) 4 (Leaf 5))) + treeMapSum (* 3) (Leaf 7) + (big `mod` 1000000) + round (dbl * 1000.0) + round (2.5 :: Double) + round (3.5 :: Double) - round (-2.5 :: Double)\n"
        "main :: IO ()\nmain = print entry\n")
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
class InProcJvmSuite37SubsetTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281s8c-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3", "jar"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.src = cls.work / "src"; cls.src.mkdir(); (cls.src / "Main.hs").write_text(MAIN, encoding="utf-8")
        nat = run([cls.ghc, "-O2", "Main.hs", "-o", str(cls.work / "native")], cls.src, timeout=300)
        assert nat.returncode == 0, nat.stderr[-1000:]
        cls.expected = run([str(cls.work / "native")], cls.work, timeout=60).stdout
        assert cls.expected.strip(), "native produced no stdout"
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(LOADER, encoding="utf-8")
        cls.ldir = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(cls.java).with_name("javac")))
    def link(self, tag: str, entry: str = "entry", target: str = "jvm", files=("Main.hs",), extra=()):
        out = self.work / f"{tag}.jar"
        args = [str(self.bin), f"--ghc-libdir={self.libdir}", f"--target={target}", "-O2", f"--entry={entry}", *extra,
                f"--work-dir={self.work / f'wd-{tag}'}", "-o", str(out), *[str(self.src / f) for f in files]]
        return run(args, self.work, timeout=900, env=self.env), out
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=180)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:] + out.stdout[-500:]); return out.stdout
    def test_regression_benchmarks_o2_xverify_match_native(self) -> None:
        proc, jar = self.link("regression"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process compile")
        self.assertEqual(self.java_out(jar), self.expected)
    def test_positive_strict_build_and_loader_check(self) -> None:
        proc, jar = self.link("positive"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertEqual(self.java_out(jar), self.expected)
        with zipfile.ZipFile(jar) as zf:
            names = zf.namelist(); self.assertIn("META-INF/MANIFEST.MF", names)
            classes = [n for n in names if n.endswith(".class")]; self.assertTrue(classes)
            for n in classes:
                data = zf.read(n); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, n)
        probe = run([self.java, "-cp", str(self.ldir), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-500:] + probe.stderr[-500:])
        ok = int(probe.stdout.split("ok=")[1].split()[0]); rej = int(probe.stdout.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, len(classes), probe.stdout)
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        drv = OWNED[1].read_text(encoding="utf-8")
        for needle in ("compileHsToMstg", "linkModulesJar", "parseInTreeTarget", "lowerMutablePrimops"): self.assertIn(needle, drv)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
    def test_negative_fail_closed_no_jar(self) -> None:
        cases = [("badentry", dict(entry="nopeEntry")), ("badtarget", dict(target="java9")), ("missing", dict(files=("Nope.hs",)))]
        for tag, kw in cases:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, **kw); self.assertNotEqual(proc.returncode, 0, proc.stdout[-500:] + proc.stderr[-500:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
        proc, jar = self.link("corrupt"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        bad = self.work / "trunc.jar"; data = jar.read_bytes(); bad.write_bytes(data[: len(data) // 2])
        out = run([self.java, "-Xverify:all", "-jar", str(bad)], self.work, timeout=120); self.assertNotEqual(out.returncode, 0, out.stdout[-500:])
if __name__ == "__main__":
    unittest.main()
