#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Real GHC cross-module calls, static metadata and loader checks.
The production archive used to reject code, including all -c libraries.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
ABI = "--rts-abi=production"
ULIB = """{-# LANGUAGE MagicHash #-}
module ULib where
import GHC.Prim (Int#, (+#))
answer :: Int# -> Int#
answer x = x +# 1#
"""
UMAIN = """{-# LANGUAGE MagicHash #-}
module UMain where
import GHC.Prim (Int#)
import ULib (answer)
entry :: Int# -> Int#
entry x = answer x
"""
PROBE = """
import ghcjvm.rts.*; import java.util.zip.ZipFile;
class PapProbe {
  public static void main(String[] args) throws Exception {
    Code code = Class.forName("hs.main.Mixed").asSubclass(Code.class)
        .getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
    Fiber f = new Fiber(65536L, 1024, true);
    if (!f.reserve(2, 2)) throw new AssertionError("reserve");
    Info entry = code.info(0);
    if (!"Mixed.make".equals(entry.name)) throw new AssertionError(entry.name);
    f.r[0] = entry;
    f.w[0] = Long.MIN_VALUE;
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    if (Dispatcher.run(f) != Abi.DONE) throw new AssertionError("dispatch");
    Pap pap = (Pap) f.r[0];
    if (pap.arityLeft != 1 || pap.refCount() != 1 || pap.wordCount() != 1
        || pap.refAt(0) != entry || pap.wordAt(0) != Long.MIN_VALUE)
      throw new AssertionError("wrong captured value or arity");
    System.out.println(java.util.Arrays.toString(pap.argReps()) + " " + pap.info().name);
  }
}
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      if (zf.getEntry(a[1] + ".class") == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(zf.getEntry(a[1] + ".class")).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    } } }
"""


def find_jdk_bin() -> Path:
    jh = Path(os.environ.get("JAVA_HOME", ""))
    if (jh / "bin/java").is_file(): return jh / "bin"
    found = shutil.which("java")
    return Path(found).parent if found else Path("")


class LinkabiProductionTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="w300-linkabi-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "ULib.hs").write_text(ULIB, encoding="utf-8")
        (cls.cwd / "UMain.hs").write_text(UMAIN, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)

    def compile(self, *inputs, ok=True, mode=("--boot-archive",)):
        jar = self.cwd / "two.jar"
        if jar.exists(): jar.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", ABI, *mode, "-o", "two.jar", *inputs],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout); self.assertFalse(jar.exists(), "refused compile wrote a jar")
        return res

    def java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:two.jar", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        res = subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        return res.stdout.decode()

    def link_two(self):
        self.compile("ULib.hs", "UMain.hs")
        with zipfile.ZipFile(self.cwd / "two.jar") as jar:
            names = jar.namelist(); classes = sorted(n for n in names if n.endswith(".class"))
            self.assertEqual(classes, ["hs/main/ULib.class", "hs/main/UMain.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in names), names)
            if "META-INF/MANIFEST.MF" in names:
                self.assertNotIn("Main-Class", jar.read("META-INF/MANIFEST.MF").decode())
            for cls_path in classes:
                self.assertNotIn(b"bridge/rt/", jar.read(cls_path), cls_path)
                self.assertIn("LOADER-OK " + cls_path[:-6], self.java("LoaderProbe", "two.jar", cls_path[:-6]))
            for mod in ("ULib", "UMain"):
                self.verify_statics(json.loads(jar.read(f"hs/main/{mod}.link.json")), mod)

    def verify_statics(self, manifest, mod):
        # Static declarations live in bindings + static_defs. The
        # separate statics array lists values loaded by executable code.
        rows, defs = manifest["bindings"], manifest["static_defs"]
        data = [r for r in rows if r["kind"] == "static"]
        self.assertTrue(any(r["id"]["name"] == "$trModule" for r in data))
        addresses = [r for r in rows if r["kind"] == "addr"]
        self.assertIn(mod.encode(), [bytes.fromhex(r["bytes"]) for r in addresses])
        tr_defs = [d for d in defs if d["id"]["name"].startswith("$trModule")]
        self.assertTrue(tr_defs, f"{mod}: no $trModule static_def")
        addr_args = [a for d in tr_defs for a in d["args"] if a.get("kind") == "addr"]
        self.assertTrue(addr_args, f"{mod}: $trModule def lacks addr arg: {defs}")
        for arg in addr_args:
            self.assertIn(arg["static"], [r["id"] for r in addresses])

    def test_regression_real_cli_two_module_link(self):
        self.link_two()
        expected = (self.cwd / "two.jar").read_bytes()
        self.compile("UMain.hs", mode=("--make", "-c"))
        self.assertEqual((self.cwd / "two.jar").read_bytes(), expected)
        self.compile("ULib.hs", mode=("--make", "-c"))
        self.assertIn("LOADER-OK hs/main/ULib", self.java("LoaderProbe", "two.jar", "hs/main/ULib"))

    def test_positive_64bit_entry_boundaries(self):
        self.link_two()
        for given, want in (("41", "42"), ("4294967295", "4294967296"), ("9223372036854775807", "-9223372036854775808")):
            self.assertEqual(self.java("ghcjvm.rts.Main", "two.jar", "UMain.entry", given).strip(), want)

    def test_boxed_num_selector_with_boot_dictionary(self):
        src = """{-# LANGUAGE MagicHash #-}
module Boxed where
import GHC.Exts (Int(I#), Int#)
{-# NOINLINE answer #-}
answer :: Int -> Int
answer x = x + 1
entry :: Int# -> Int#
entry x = case answer (I# x) of I# y -> y
"""
        path = self.cwd / "Boxed.hs"
        path.write_text(src, encoding="utf-8")
        self.compile("Boxed.hs", mode=("--make", "-c"))
        self.assertIn("LOADER-OK hs/main/Boxed",
                      self.java("LoaderProbe", "two.jar", "hs/main/Boxed"))
        # --make -c produces a library. The RTS reads the dependency
        # manifests from the program jar, independently of its classpath.
        shutil.copyfile(self.cwd / "boot.jar", self.cwd / "linked.jar")
        with zipfile.ZipFile(self.cwd / "two.jar") as lib, zipfile.ZipFile(
            self.cwd / "linked.jar", "a"
        ) as program:
            guests = [n for n in lib.namelist() if n.startswith("hs/")]
            self.assertCountEqual(guests, ["hs/main/Boxed.class", "hs/main/Boxed.link.json"])
            for guest in guests:
                self.assertNotIn(guest, program.namelist())
                program.writestr(guest, lib.read(guest))
        for x, want in [(41, 42), (-1, 0), ((1 << 63) - 1, -(1 << 63))]:
            actual = self.java("ghcjvm.rts.Main", "linked.jar", "Boxed.entry", str(x))
            self.assertEqual(actual.strip(), str(want))
        path.write_text(src.replace("x + 1", "x + True"), encoding="utf-8")
        self.compile("Boxed.hs", mode=("--make", "-c"), ok=False)

    def test_open_local_function_captures(self):
        src = """{-# LANGUAGE MagicHash #-}
module OpenFns where
import GHC.Prim (Int#, (-#), (+#))
{-# NOINLINE call #-}
call :: (Int# -> Int#) -> Int# -> Int#
call f x = f x
entry :: Int# -> Int#
entry x = call (\\y -> x -# y) 3#
loop :: Int# -> Int#
loop x = call go 5#
  where
    go n = case n of
      0# -> x
      _ -> go (n -# 1#)
{-# NOINLINE minus #-}
minus :: Int# -> Int# -> Int#
minus x y = x -# y
partial :: Int# -> Int#
partial x = call (minus x) 3#
{-# NOINLINE save #-}
save :: (Int# -> Int#) -> Int# -> Int#
save f x = call (\\y -> f (x +# y)) 4#
ref :: Int# -> Int#
ref x = save (minus x) 5#
mutual :: Int# -> Int#
mutual x = call oddStep 5#
  where
    oddStep n = case n of
      0# -> x
      _ -> evenStep (n -# 1#)
    evenStep n = case n of
      0# -> x +# 7#
      _ -> oddStep (n -# 1#)
"""
        path = self.cwd / "OpenFns.hs"
        path.write_text(src, encoding="utf-8")
        self.compile("OpenFns.hs")
        with zipfile.ZipFile(self.cwd / "two.jar") as jar:
            code = jar.read("hs/main/OpenFns.class")
            for method in (b"ofN", b"unsafeSharingEnv", b"seal"):
                self.assertIn(method, code)
        self.assertIn("LOADER-OK hs/main/OpenFns",
                      self.java("LoaderProbe", "two.jar", "hs/main/OpenFns"))
        for name, x, want in [("entry", 45, 42), ("entry", -(1 << 63), (1 << 63) - 3),
                              ("loop", 123, 123), ("loop", -65, -65),
                              ("partial", 8, 5), ("ref", 51, 42), ("mutual", 35, 42)]:
            actual = self.java("ghcjvm.rts.Main", "two.jar", "OpenFns." + name, str(x))
            self.assertEqual(actual.strip(), str(want))
        path.write_text(src.replace("x -# y", "unknown -# y"), encoding="utf-8")
        self.compile("OpenFns.hs", ok=False)

    def test_mixed_capture_metadata(self):
        src = r"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Mixed where
import GHC.Prim (Int#, (+#))
make :: (Int# -> Int#) -> Int# -> (# (Int# -> Int#) #)
make a z = (# \x -> a (z +# x) #)
"""
        path = self.cwd / "Mixed.hs"
        path.write_text(src, encoding="utf-8")
        self.compile("Mixed.hs")
        self.assertIn("LOADER-OK hs/main/Mixed",
                      self.java("LoaderProbe", "two.jar", "hs/main/Mixed"))
        self.assertRegex(self.java("PapProbe").strip(), r"^\[0, 1\] Mixed\..+/pap$")
        path.write_text(src.replace("a (z +# x)", "z (a +# x)"), encoding="utf-8")
        self.compile("Mixed.hs", ok=False)

    def test_oversaturated_selector(self):
        # The first argument chooses a function. The remaining two
        # arguments apply to that function, in order. A swap changes
        # the sign and omitting the apply frames returns a closure.
        src = """{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module Select where
import GHC.Prim
data Op = Op (Int# -> Int# -> Int#)
{-# NOINLINE select #-}
select :: Op -> Int# -> Int# -> Int#
select (Op f) = f
minus :: Int# -> Int# -> Int#
minus a b = a -# b
entry :: Int# -> Int#
entry x = select (Op minus) x 3#
"""
        path = self.cwd / "Select.hs"
        path.write_text(src, encoding="utf-8")
        self.compile("Select.hs")
        with zipfile.ZipFile(self.cwd / "two.jar") as jar:
            manifest = json.loads(jar.read("hs/main/Select.link.json"))
            selector = next(b for b in manifest["bindings"] if b["id"]["name"] == "select")
            self.assertEqual(selector["arity"], 1)
            self.assertIn(b"ghcjvm/rts/ApplyFrame", jar.read("hs/main/Select.class"))
        self.assertIn("LOADER-OK hs/main/Select",
                      self.java("LoaderProbe", "two.jar", "hs/main/Select"))
        for x, want in [(45, 42), (-1, -4), (-(1 << 63), (1 << 63) - 3)]:
            actual = self.java("ghcjvm.rts.Main", "two.jar", "Select.entry", str(x))
            self.assertEqual(actual.strip(), str(want))
        path.write_text(src.replace("x 3#", "x 3# 4#"), encoding="utf-8")
        self.compile("Select.hs", ok=False)

    def test_signed_bitops_and_nested_cases(self):
        src = """{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module WordCases where
import GHC.Prim
data T = A | B
entry :: Int# -> Int#
entry x = case andI# x 1# of
  0# -> xorI# (orI# x 1#) 3#
  _ -> notI# x
tag :: T -> Int#
tag t = case dataToTagSmall# t of
  0# -> 44#
  _ -> 88#
check :: Int# -> Int#
check x = tag (case x of { 0# -> A; _ -> B })
"""
        path = self.cwd / "WordCases.hs"
        path.write_text(src, encoding="utf-8")
        self.compile("WordCases.hs")
        self.assertIn("LOADER-OK hs/main/WordCases",
                      self.java("LoaderProbe", "two.jar", "hs/main/WordCases"))
        for x in [-(1 << 63), -1, 0, 1, (1 << 62), (1 << 63) - 1]:
            expected = ~x if x & 1 else (x | 1) ^ 3
            self.assertEqual(self.java("ghcjvm.rts.Main", "two.jar", "WordCases.entry",
                                       str(x)).strip(), str(expected))
        for x, expected in [(0, 44), (1, 88)]:
            self.assertEqual(self.java("ghcjvm.rts.Main", "two.jar", "WordCases.check",
                                       str(x)).strip(), str(expected))
        path.write_text(src.replace("andI# x 1#", "andI# A 1#"), encoding="utf-8")
        self.compile("WordCases.hs", ok=False)

    def test_vendored_panic_primcalls(self):
        doc = ROOT / "tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"
        shutil.copyfile(doc, self.cwd / doc.name)
        self.compile(doc.name)
        owner = "hs/ghc-internal/GHC/Internal/Prim/Panic"
        self.assertIn("LOADER-OK " + owner, self.java("LoaderProbe", "two.jar", owner))
        with zipfile.ZipFile(self.cwd / "two.jar") as jar:
            rows = json.loads(jar.read(owner + ".link.json"))["bindings"]
        labels = {r["id"]["name"]: r["label"] for r in rows if r["kind"] == "function"}
        probe = """
import ghcjvm.rts.*;
public class PanicProbe {
  public static void main(String[] a) throws Exception {
    Class<?> cls = Class.forName(a[0]);
    if (!cls.getProtectionDomain().getCodeSource().getLocation().getPath().endsWith("/two.jar"))
      throw new AssertionError("stale class");
    Code code = cls.asSubclass(Code.class)
      .getConstructor(Info[].class, Object[].class, Info[].class)
      .newInstance(new Info[0], new Object[2], new Info[0]);
    Fiber f = new Fiber(65536L, 1024, true);
    if (!f.reserve(2, 2)) throw new AssertionError("reserve");
    f.r[0] = Addr.staticBytes(new byte[]{65,66,0,67});
    f.pushInfo(Stop.frame(0, 1));
    f.next = code.info(Integer.parseInt(a[1]));
    int status = Dispatcher.run(f);
    if (status != Abi.FAULT) throw new AssertionError("panic returned " + status);
    System.out.println(f.faultMessage());
  }
}
"""
        (self.cwd / "PanicProbe.java").write_text(probe, encoding="utf-8")
        subprocess.run([str(self.jdk / "javac"), "-cp", "rts.jar", "PanicProbe.java"],
                       cwd=self.cwd, timeout=60, check=True)
        for key, message in [("panicError", "AB"), ("absentError", "Oops!  Entered absent arg AB")]:
            self.assertEqual(self.java("PanicProbe", owner.replace("/", "."), str(labels[key])).strip(),
                             message)

    def test_negative_duplicate_and_unresolved_refused(self):
        self.compile("ULib.hs", "ULib.hs", ok=False)
        # Hide the dependency. The pinned frontend resolves home
        # imports even when ULib.hs is omitted from the explicit argv.
        lib = self.cwd / "ULib.hs"
        lib.rename(self.cwd / "hidden")
        try:
            self.compile("UMain.hs", ok=False)
            self.compile("UMain.hs", ok=False, mode=("--make", "-c"))
        finally:
            (self.cwd / "hidden").rename(lib)


if __name__ == "__main__":
    unittest.main()
