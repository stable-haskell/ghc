#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w275-s9c): in-process JVM MutVar/MVar/ByteArray + sharding triad.
Regression: sequential tryPut/isEmpty/atomicModifyIORef' programs were refused by the boot linker ("unsupported primop(s)") and their flag lanes stubbed.
Positive: Lib (IORef/MVar/ByteArray# primops + 150-function chain) and Main
compile via InTreeMstgDriverMain -> PureJvmBootLinker (zero jvm/compiler
subprocess), shard into $C classes with cross-shard invokestatic direct
calls, pass Loader.check, print native result under -Xverify:all. Negative ("fork#"/bad entry/dropped Lib) fails closed, no jar."""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w278-s8a", ROOT / ".build/w278-s8a/driver", ROOT / ".build/w278-s8a/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs", "JvmClosureLower.hs")]
NA, NF, FAN = 30, 120, 12
def gen_lib() -> tuple[str, int]:
    lines = [
      "{-# LANGUAGE MagicHash, UnboxedTuples #-}\n" "module Lib where\n" "import Data.IORef (newIORef, readIORef, writeIORef, modifyIORef')\n" "import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryTakeMVar, tryPutMVar, tryReadMVar, isEmptyMVar)",
      "import GHC.Exts (Int(..), newByteArray#, writeWord8Array#, indexWord8Array#, unsafeFreezeByteArray#, copyByteArray#, plusWord#, word2Int#, wordToWord8#, word8ToWord#)\n" "import GHC.Types (IO(..))\n" "import System.IO.Unsafe (unsafePerformIO)\n" "{-# NOINLINE tryReadRound #-}",
      "tryReadRound :: IO Int\n" "tryReadRound = do mv <- newEmptyMVar :: IO (MVar Int); putMVar mv 42; r <- tryReadMVar mv; t <- tryTakeMVar mv; pure ((case r of Just v -> v; Nothing -> 1000) + (case t of Just v -> v; Nothing -> 2000))",
      "{-# NOINLINE tryEmptyRound #-}",
      "tryEmptyRound :: IO Int",
      "tryEmptyRound = do mv <- newEmptyMVar :: IO (MVar Int); t <- tryTakeMVar mv; r <- tryReadMVar mv; pure ((case t of Nothing -> 8; Just _ -> 8000) + (case r of Nothing -> 2; Just _ -> 4000))",
      "{-# NOINLINE byteRound #-}",
      "byteRound :: IO Int",
      "byteRound = IO $ \\s0 -> case newByteArray# 4# s0 of (# s1, marr #) -> case writeWord8Array# marr 0# (wordToWord8# 70##) s1 of s2 -> case writeWord8Array# marr 1# (wordToWord8# 2##) s2 of s3 -> case unsafeFreezeByteArray# marr s3 of (# s4, barr #) -> case newByteArray# 4# s4 of (# s5, marr2 #) -> case copyByteArray# barr 0# marr2 0# 2# s5 of s6 -> case writeWord8Array# marr2 2# (wordToWord8# 10##) s6 of s7 -> case unsafeFreezeByteArray# marr2 s7 of (# s8, barr2 #) -> (# s8, I# (word2Int# (plusWord# (plusWord# (word8ToWord# (indexWord8Array# barr2 0#)) (word8ToWord# (indexWord8Array# barr2 1#))) (word8ToWord# (indexWord8Array# barr2 2#)))) #)",
    ]
    for i in range(NA):
        lines.append("{-# NOINLINE a%d #-}\na%d :: Int -> Int\na%d x = x + %d" % (i, i, i, i))
    for i in range(NF):
        terms = ["x"] + ["a%d x" % ((i + 7 * k) % NA) for k in range(FAN)]
        if i + 1 < NF: terms.append("f%d x" % (i + 1))
        lines.append("{-# NOINLINE f%d #-}\nf%d :: Int -> Int\nf%d x = %s" % (i, i, i, " + ".join(terms)))
    lines += [
      "{-# NOINLINE chainVal #-}",
      "chainVal :: Int",
      "chainVal = f0 3",
      "{-# NOINLINE entryAB #-}",
      "entryAB :: IO Int",
      "entryAB = do ref <- newIORef (40 :: Int); modifyIORef' ref (+ 2); v1 <- readIORef ref; writeIORef ref (v1 + 1); v2 <- readIORef ref; mv <- newEmptyMVar :: IO (MVar Int); e0 <- isEmptyMVar mv; p0 <- tryPutMVar mv 41; e1 <- isEmptyMVar mv; v3 <- takeMVar mv; pure (v2 + v3 + (if e0 then 1 else 1000) + (if p0 then 2 else 2000) + (if e1 then 4000 else 4))",
      "{-# NOINLINE entry #-}",
      "entry :: Int",
      "entry = unsafePerformIO $ do a <- entryAB; c <- tryReadRound; e <- byteRound; f <- tryEmptyRound; pure (a + c + e + f + chainVal)",
    ]
    chain = sum((FAN + 1) * 3 + sum((i + 7 * k) % NA for k in range(FAN)) for i in range(NF))
    return "\n".join(lines) + "\n", 91 + 84 + 82 + 10 + chain
FORK_LIB = """module Lib where
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import System.IO.Unsafe (unsafePerformIO)
{-# NOINLINE entry #-}
entry :: Int
entry = unsafePerformIO $ do mv <- newEmptyMVar :: IO (MVar Int); _ <- forkIO (putMVar mv 41); takeMVar mv
"""
MAIN = "module Main where\nimport Lib (entry)\nmain :: IO ()\nmain = print entry\n"
PROBE = ("import ghcjvm.rts.Loader; import java.util.zip.ZipFile;\n"
         "public class LoaderProbe {\n"
         "  public static void main(String[] a) throws Exception { int ok = 0, rej = 0;\n"
         "    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement(); if (!e.getName().endsWith(\".class\")) { continue; } String in = e.getName().substring(0, e.getName().length() - 6); try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; System.out.println(\"LOADER-REJECT \" + in + \": \" + r.getMessage()); } } }\n"
         "    System.out.println(\"LOADER-PROBE ok=\" + ok + \" rejected=\" + rej); } }\n")
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_driver() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class MutVarArrayShardTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w275-s9c-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            s = cls.shims / tool; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}"); lib, cls.expected = gen_lib(); cls.srcs = {}
        for tag, text in (("pos", lib), ("fork", FORK_LIB)):
            d = cls.work / f"src-{tag}"; d.mkdir(); (d / "Lib.hs").write_text(text, encoding="utf-8"); (d / "Main.hs").write_text(MAIN, encoding="utf-8"); cls.srcs[tag] = d
        drop = cls.work / "src-drop"; drop.mkdir(); (drop / "Main.hs").write_text(MAIN, encoding="utf-8"); cls.srcs["drop"] = drop
        cls.posproc, cls.jar = MutVarArrayShardTest.drive(cls, "pos", "entry", cls.srcs["pos"], ["Lib.hs", "Main.hs"])
    def drive(self, tag: str, entry: str, cwd: Path, files: list[str]):
        jar = self.work / f"{tag}.jar"
        return run([str(self.bin), "--ghc-libdir", self.libdir, "--work-dir", str(self.work / f"wd-{tag}"), "--no-dmstg-lint", "--entry", entry, "-o", str(jar), *files], cwd, timeout=900, env=self.env), jar
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=180)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def test_regression_mutable_primops_link_and_run(self) -> None:
        self.assertEqual(self.posproc.returncode, 0, (self.posproc.stdout + self.posproc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        self.assertEqual(self.java_out(self.jar), str(self.expected))
    def test_positive_native_oracle_shards_and_loader(self) -> None:
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], self.srcs["pos"], timeout=600); self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=120).stdout.strip()
        self.assertEqual(expected, str(self.expected)); self.assertEqual(self.java_out(self.jar), expected)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED: self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        closure = (ROOT / "native-hs/mstg/JvmClosureLower.hs").read_text(encoding="utf-8"); pipe = OWNED[0].read_text(encoding="utf-8"); self.assertIn("data MutablePlan", closure); self.assertIn("shardClassFor", closure); self.assertIn("ownerOfShardClass", closure); self.assertNotIn("data MutablePlan", pipe); self.assertIn("import JvmClosureLower (MutablePlan (..), mutablePlanFor)", pipe); self.assertIn("checkExplicitStackClasses", pipe)
        src = BUILD / "LoaderProbe.java"; BUILD.mkdir(parents=True, exist_ok=True); src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(self.jar)], self.work, timeout=180)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        with zipfile.ZipFile(self.jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            names = zf.namelist(); shards = [n for n in names if re.match(r"bridge/LibMain\$C\d+\.class$", n)]
            self.assertTrue(shards, names[:8])
            blobs = {n: zf.read(n) for n in names if n.endswith(".class")}
        for n, d in blobs.items():
            self.assertEqual(d[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(d[6:8], "big"), 69, n)
        for ln in probe.stdout.splitlines():
            if ln.startswith("LOADER-REJECT"): self.assertIn("superclass must be ghcjvm/rts/Code", ln)  # bridge gate
        jd = self.work / "javap"; jd.mkdir(exist_ok=True); direct = False
        for n in shards + ["bridge/LibMain.class"]:
            f = jd / Path(n).name; f.write_bytes(blobs[n])
            out2 = run([str(Path(self.java).parent / "javap"), "-c", str(f)], jd, timeout=120)
            direct = direct or bool(re.search(r"invokestatic[^\n]*\$C\d+", out2.stdout))
        self.assertTrue(direct, "cross-shard direct static calls missing")
    def test_negative_fail_closed(self) -> None:
        cases = [("fork", "entry", self.srcs["fork"], ["Lib.hs", "Main.hs"], "fork#"),
                 ("badentry", "nopeEntry", self.srcs["pos"], ["Lib.hs", "Main.hs"], ""),
                 ("drop", "entry", self.srcs["drop"], ["Main.hs"], "Lib")]
        for tag, entry, cwd, files, needle in cases:
            with self.subTest(case=tag):
                proc, jar = self.drive(tag, entry, cwd, files)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
                if needle: self.assertIn(needle, proc.stderr + proc.stdout)
if __name__ == "__main__":
    unittest.main()
