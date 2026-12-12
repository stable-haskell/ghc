#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (slot mutlive): production atomic MutVar# primops, real State#.
Exercise swap, lazy update, forced selector, identity, and malformed input."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module AtomicMod where
import GHC.Prim (Int#, MutVar#, State#, atomicSwapMutVar#, atomicModifyMutVar2#, atomicModifyMutVar_#)
data Box = B Int#
data Pair = P Box
giveW :: Int# -> Box
giveW x = B x
wrap :: Box -> Pair
wrap x = P x
idBox :: Box -> Box
idBox x = x
swapW :: MutVar# s Box -> Box -> State# s -> (# State# s, Box #)
swapW mv v s = atomicSwapMutVar# mv v s
mod2W :: MutVar# s Box -> (Box -> Pair) -> State# s -> (# State# s, Box, Pair #)
mod2W mv f s = atomicModifyMutVar2# mv f s
mod2ForceW :: MutVar# s Box -> (Box -> Pair) -> State# s -> (# State# s, Box, Box #)
mod2ForceW mv f s = case atomicModifyMutVar2# mv f s of (# s', o, z #) -> case z of P x -> (# s', o, x #)
modW :: MutVar# s Box -> (Box -> Box) -> State# s -> (# State# s, Box, Box #)
modW mv f s = atomicModifyMutVar_# mv f s
modForceW :: MutVar# s Box -> (Box -> Box) -> State# s -> (# State# s, Box, Box #)
modForceW mv f s = case atomicModifyMutVar_# mv f s of (# s', o, z #) -> case z of x@(B _) -> (# s', o, x #)
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, MutVar#, State#, atomicSwapMutVar#)
bad :: MutVar# s Int -> Int# -> State# s -> (# State# s, Int #)
bad mv x s = atomicSwapMutVar# mv x s
"""
CASMOD = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module CasMod where
import GHC.Prim (Int#, MutVar#, State#, casMutVar#)
{-# NOINLINE casW #-}
casW :: MutVar# s Int -> Int -> Int -> State# s -> (# State# s, Int#, Int #)
casW mv o n s = casMutVar# mv o n s
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class AtomicProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); return f; }
  static Info find(Code c, String n) { for (int k = 0; k < 10; ++k) { Info i = c.info(k); if (i != null && n.equals(i.name)) return i; } throw new AssertionError("INFO-MISSING " + n); }
  static Fiber run(Info info, Object r0, Object r1, int words, int refs) {
    Fiber f = fiber(); f.r[0] = r0; f.r[1] = r1; f.w[0] = -1; f.pushInfo(Stop.frame(words, refs)); f.next = info;
    ck(Dispatcher.run(f) == Abi.DONE, "must DONE " + info.name); return f;
  }
  public static void main(String[] a) throws Exception {
    var files = new java.util.HashMap<String,byte[]>();
    try (var jar = new java.util.jar.JarFile("atomic.jar")) {
      for (var e : jar.stream().toList()) files.put(e.getName(), jar.getInputStream(e).readAllBytes()); }
    Code code = new Linker(files).link("AtomicMod","giveW",1,java.util.List.of("int"),java.util.List.of("lifted")).code;
    Pap id = Pap.ofFunction(find(code, a[0].startsWith("mod2") ? "AtomicMod.wrap" : "AtomicMod.idBox"));
    switch (a[0]) {
      case "swapW" -> { Info info = find(code, "AtomicMod.swapW"); ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "swap info");
        Object prior = new Object(), fresh = new Object(); MutVar mv = new MutVar(prior); Fiber f = run(info, mv, fresh, 0, 1);
        ck(f.r[0] == prior, "swap returns exact prior"); ck(mv.read() == fresh, "swap installs new"); }
      case "mod2W" -> { Info info = find(code, "AtomicMod.mod2W"); ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "mod2 info");
        Object prior = new Object(); MutVar mv = new MutVar(prior);
        Fiber f = run(info, mv, id, 0, 2); Object z = f.r[1];
        ck(f.r[0] == prior, "mod2 old identity"); ck(z != null && z != prior, "mod2 lazy z");
        Object sel = mv.read(); ck(sel != prior && sel != z, "mod2 installs selector, lazy");
        Fiber g = run(info, mv, id, 0, 2); ck(g.r[0] == sel, "mod2 chain: second old is first selector"); ck(g.r[1] != z, "mod2 fresh z per call"); }
      case "modW" -> { Info info = find(code, "AtomicMod.modW"); ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "mod info");
        Object prior = new Object(); MutVar mv = new MutVar(prior);
        Fiber f = run(info, mv, id, 0, 2); Object z = f.r[1];
        ck(f.r[0] == prior, "mod old identity"); ck(z != null && z != prior, "mod lazy z"); ck(mv.read() == z, "mod_ installs the shared z thunk itself");
        Fiber g = run(info, mv, id, 0, 2); ck(g.r[0] == z, "mod chain: second old is first z"); ck(g.r[1] != z && mv.read() == g.r[1], "mod fresh z installed"); }
      case "mod2ForceW", "modForceW" -> { Info info = find(code, "AtomicMod." + a[0]); ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "force info");
        Info give = find(code, "AtomicMod.giveW"); Fiber gf = fiber(); gf.w[0] = 41; gf.pushInfo(Stop.frame(0, 1)); gf.next = give;
        ck(Dispatcher.run(gf) == Abi.DONE && gf.r[0] != null, "boxed prior"); Object prior = gf.r[0]; MutVar mv = new MutVar(prior);
        Fiber f = run(info, mv, id, 0, 2); ck(f.r[0] == prior, "force old identity"); ck(f.r[1] == prior, "forced z is identical prior"); }
      default -> throw new AssertionError("INFO-MISSING AtomicMod." + a[0]);
    }
    System.out.println("ATOMIC-OK " + a[0]);
  }
}
"""
class LiveAtomicTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-mutlive-atomic-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "AtomicMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "AtomicProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "AtomicProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls()
        self.compile("AtomicMod.hs")
        with zipfile.ZipFile(cls.cwd / "atomic.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/AtomicMod.class"])
            rows = json.loads(jar.read("hs/main/AtomicMod.link.json"))["bindings"]
            self.assertCountEqual([r["id"]["name"] for r in rows if r["kind"] == "function"],
                                  ["P", "B", "idBox", "wrap", "giveW", "swapW", "mod2W", "mod2ForceW", "modW", "modForceW"])
            self.assertIn("LOADER-OK hs/main/AtomicMod", self.java("LoaderProbe", "atomic.jar", "hs/main/AtomicMod"))
    def compile(self, *inputs, ok=True, out="atomic.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:atomic.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_swap_exact_identity_and_transition(self):
        self.assertEqual(self.java("AtomicProbe", "swapW").strip(), "ATOMIC-OK swapW")
    def test_positive_lazy_modify_identities_and_chains(self):
        for name in ("mod2W", "modW"):
            with self.subTest(name=name): self.assertEqual(self.java("AtomicProbe", name).strip(), "ATOMIC-OK " + name)
    def test_positive_modify_force_exact_identity(self):
        for name in ("mod2ForceW", "modForceW"):
            with self.subTest(name=name): self.assertEqual(self.java("AtomicProbe", name).strip(), "ATOMIC-OK " + name)
    def test_negative_illtyped_cas_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "CasMod.hs").write_text(CASMOD, encoding="utf-8"); self.compile("CasMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int ->\n", encoding="utf-8"); self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("AtomicMod.hs", "AtomicMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "atomic.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/AtomicMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("AtomicProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__":
    unittest.main()
