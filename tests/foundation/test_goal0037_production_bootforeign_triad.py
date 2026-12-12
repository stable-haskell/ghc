#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise pinned boot FFI: getProgArgv (unsafe) and setNumCapabilities (safe).
Compile against the explicit production boot archive and reach each binding
through the same lazy two-archive linker as the command line.
Positive (+): a scheduler-bound fiber with a real captured ProgramArgv holder
fills caller cells (argc, argv table, NUL-terminated args, NULL table end);
setNumCapabilities at the current count succeeds silently, a wrong count keeps
the count with the pinned non-threaded diagnostic. Negative (-): safe/unsafe
swaps, a wrong result rep, and a tokenless pure ccall (incl. pure
setNumCapabilities and a newtype-wrapped pure result) refuse with no jar.
Positive (+): a newtype-wrapped IO getProgArgv and a pure import of another
label stay accepted.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
HS = ("{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}\nmodule BootMod where\n"
  "import GHC.Prim (State#, RealWorld, Int#, Word32#, Addr#)\nimport GHC.Types (IO(..))\n"
  "import GHC.Word (Word32(..))\nimport Foreign.C.Types (CChar, CInt)\nimport GHC.Ptr (Ptr(..))\n"
  "foreign import ccall unsafe \"getProgArgv\"\n  cArgv :: Ptr CInt -> Ptr (Ptr CChar) -> IO ()\n"
  "foreign import ccall safe \"setNumCapabilities\"\n  cCaps :: Word32 -> IO ()\n"
  "{-# NOINLINE argvFill #-}\nargvFill :: Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "argvFill pa pv s = case cArgv (Ptr pa) (Ptr pv) of IO f -> case f s of (# t, () #) -> (# t, 0# #)\n"
  "{-# NOINLINE capsW #-}\ncapsW :: Word32# -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "capsW n s = case cCaps (W32# n) of IO f -> case f s of (# t, () #) -> (# t, 7# #)\n")
def badmod(decl, ret="IO ()", wrap=None, ctor=False):
    body = wrap or "case cBad pa pv of IO f -> case f s of (# t, () #) -> (# t, 0# #)"
    csig = "CInt(..)" if ctor else "CInt"
    return ("{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}\nmodule BadMod where\n"
      "import GHC.Prim (State#, RealWorld, Int#)\nimport GHC.Types (IO(..))\n"
      f"import Foreign.C.Types (CChar, {csig})\nimport Foreign.Ptr (Ptr)\n"
      f"foreign import ccall {decl} \"getProgArgv\"\n  cBad :: Ptr CInt -> Ptr (Ptr CChar) -> {ret}\n"
      "{-# NOINLINE bad #-}\nbad :: Ptr CInt -> Ptr (Ptr CChar) -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
      f"bad pa pv s = {body}\n")
SAFE = badmod("safe"); WRONGREP = badmod("unsafe", ret="IO CInt", wrap="case cBad pa pv of IO f -> case f s of (# t, CInt _ #) -> (# t, 0# #)", ctor=True)
NOTOKENCAPS = ("{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}\nmodule BadMod where\n"
  "import GHC.Prim (State#, RealWorld, Int#, Word32#)\nimport GHC.Word (Word32(..))\n"
  "foreign import ccall safe \"setNumCapabilities\"\n  cAlias :: Word32 -> ()\n{-# NOINLINE bad #-}\n"
  "bad :: Word32# -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "bad n s = case cAlias (W32# n) of () -> (# s, 0# #)\n")
WRAPPURE = ("{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}\nmodule BadMod where\n"
  "import GHC.Prim (State#, RealWorld, Int#)\nimport Foreign.C.Types (CChar, CInt)\nimport Foreign.Ptr (Ptr)\n"
  "newtype WrapUnit = WrapUnit ()\n"
  "foreign import ccall unsafe \"getProgArgv\"\n  cBad :: Ptr CInt -> Ptr (Ptr CChar) -> WrapUnit\n{-# NOINLINE bad #-}\n"
  "bad :: Ptr CInt -> Ptr (Ptr CChar) -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "bad pa pv s = case cBad pa pv of WrapUnit _ -> (# s, 0# #)\n")
WRAPIO = ("{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}\nmodule WrapMod where\n"
  "import GHC.Prim (State#, RealWorld, Int#, Addr#)\nimport GHC.Types (IO(..))\n"
  "import Foreign.C.Types (CChar, CInt)\nimport GHC.Ptr (Ptr(..))\n"
  "newtype WrapIO = WrapIO (IO ())\n"
  "foreign import ccall unsafe \"getProgArgv\"\n  cWrap :: Ptr CInt -> Ptr (Ptr CChar) -> WrapIO\n{-# NOINLINE wrapFill #-}\n"
  "wrapFill :: Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "wrapFill pa pv s = case cWrap (Ptr pa) (Ptr pv) of WrapIO (IO f) -> case f s of (# t, () #) -> (# t, 0# #)\n")
# strlen is an explicitly supported pure foreign import. Test the
# exclusion through the whole driver with its actual C size result.
PUREOTHER = """{-# LANGUAGE ForeignFunctionInterface #-}
module PureMod where
import Foreign.C.Types (CChar, CSize(..))
import Foreign.Ptr (Ptr)
foreign import ccall unsafe "strlen" cPure :: Ptr CChar -> CSize
{-# NOINLINE pureOther #-}
pureOther :: Ptr CChar -> CSize
pureOther = cPure
"""
NOTOKEN = badmod("unsafe", ret="()", wrap="case cBad pa pv of x -> (# s, 0# #)")
UNSAFECAPS = ("{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}\nmodule BadMod where\n"
  "import GHC.Prim (State#, RealWorld, Int#)\nimport GHC.Types (IO(..))\nimport GHC.Word (Word32(..))\n"
  "foreign import ccall unsafe \"setNumCapabilities\"\n  cBad :: Word32 -> IO ()\n{-# NOINLINE bad #-}\n"
  "bad :: Word32 -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "bad n s = case cBad n of IO f -> case f s of (# t, () #) -> (# t, 0# #)\n")
ILL = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllMod where\n"
  "import GHC.Prim (Int#, State#, RealWorld)\nbad :: State# RealWorld -> (# State# RealWorld, Int# #)\nbad s = (# s, s #)\n")
try:
    from .test_goal0037_w300_linkabi_production_triad import PROBE
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import PROBE
BOOT_JAVA = """
package ghcjvm.rts;
 import java.io.*; import java.nio.charset.StandardCharsets; import java.util.*;
public class BootProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static long capsOf(Fiber f) { return Scheduler.enabledCapabilitiesOf(f).readInt32OffAt(0) & 0xFFFFFFFFL; }
  static Fiber schedFiber(Scheduler sch, Info info) { Fiber f = sch.newFiber(0); f.pushInfo(Stop.frame(1, 0)); f.next = info; return f; }
  public static void main(String[] a) throws Exception {
    try (var jars = Main.LazyJar.scan("bootforeign.jar", "boot.jar")) {
    Linker linker = new Linker(jars);
    switch (a[0]) {
      case "argvFill" -> {
        Info info = linker.link("BootMod", "argvFill", 3, List.of("addr", "addr"), List.of("int"));
        ck(info != null && info.formalArity == 3, "argvFill info");
        Scheduler sch = new Scheduler(2); sch.programArgv = ProgramArgv.capture("bootprog", List.of("hello", ""));
        ck(sch.programArgv != null && sch.programArgv.argc() == 3, "installed argv holder");
        NativeSegment acSeg = new NativeSegment(4), avSeg = new NativeSegment(8);
        Addr argcCell = acSeg.addr(0), argvCell = avSeg.addr(0);
        Fiber f = schedFiber(sch, info); f.r[0] = argcCell; f.r[1] = argvCell;
        ck(Dispatcher.run(f) == Abi.DONE, "argvFill DONE fault=" + f.faultMessage()); ck(f.w[0] == 0, "argvFill result");
        ck(argcCell.readInt32OffAt(0) == 3, "argc cell: " + argcCell.readInt32OffAt(0));
        Addr table = argvCell.readAddrOff(0); ck(table != null && table != Addr.nullAddr(), "argv table installed");
        String[] want = {"bootprog", "hello", ""};
        for (int i = 0; i < want.length; i++) { Addr arg = table.readAddrOff(i); ck(arg != null && arg != Addr.nullAddr(), "argv[i]");
          for (int j = 0; j < want[i].length(); j++) ck(arg.readInt8Off(j) == (byte) want[i].charAt(j), "argv byte");
          ck(arg.readInt8Off(want[i].length()) == 0, "argv NUL terminator"); }
        ck(table.readAddrOff(3) == Addr.nullAddr(), "argv table NULL end"); }
      case "capsW" -> {
        Info info = linker.link("BootMod", "capsW", 2, List.of("word32"), List.of("int"));
        ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 2, "capsW info");
        Scheduler sch = new Scheduler(2); Fiber f = schedFiber(sch, info); long cur = capsOf(f); ck(cur == 2, "current count");
        f.w[0] = cur; ck(Dispatcher.run(f) == Abi.DONE, "capsW current DONE"); ck(f.w[0] == 7, "capsW result"); ck(capsOf(f) == cur, "count changed");
        ByteArrayOutputStream err = new ByteArrayOutputStream(); PrintStream old = System.err; Fiber g = schedFiber(sch, info); g.w[0] = cur + 1; int st;
        System.setErr(new PrintStream(err, true, StandardCharsets.UTF_8));
        try { st = Dispatcher.run(g); } finally { System.setErr(old); }
        ck(st == Abi.DONE && g.w[0] == 7, "capsW wrong DONE"); ck(err.toString(StandardCharsets.UTF_8).contains("setNumCapabilities: not supported in the non-threaded RTS"), "pinned diagnostic");
        ck(capsOf(g) == cur, "count changed on wrong"); }
      default -> throw new AssertionError("INFO-MISSING BootMod." + a[0]); }
    System.out.println("BOOTFOREIGN-OK " + a[0]); } } }
"""
def find_jdk_bin():
    jh = Path(os.environ.get("JAVA_HOME", "")); found = shutil.which("java")
    return jh / "bin" if (jh / "bin/java").is_file() else (Path(found).parent if found else Path(""))
ENTRIES = ("argvFill", "capsW")
class BootforeignTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file():
                if tag in os.environ: raise AssertionError(f"configured {tag} artifact missing: {path}")
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            if "JAVA_HOME" in os.environ: raise AssertionError("configured JAVA_HOME has no java/javac")
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-bootforeign-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "BootMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "BootProbe.java").write_text(BOOT_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-d", ".", "-cp", "rts.jar", "LoaderProbe.java", "BootProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}",
                       BOOT_ARCHIVE_JAR=str(BOOT), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("BootMod.hs", out="bootforeign.jar")
        with zipfile.ZipFile(cls.cwd / "bootforeign.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/BootMod.class"])
            rows = json.loads(jar.read("hs/main/BootMod.link.json"))["bindings"]; names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
        self.assertIn("LOADER-OK hs/main/BootMod", self.java("LoaderProbe", "bootforeign.jar", "hs/main/BootMod"))
    def compile(self, *inputs, ok=True, out="bootforeign.jar", expect=None):
        target = self.cwd / out; target.unlink() if target.exists() else None
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "--boot-jar", "boot.jar", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if expect is not None: self.assertIn(expect, res.stderr.decode("utf-8", "replace"))
        if ok: self.assertTrue(target.is_file(), "accepted compile wrote no jar")
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:.", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))'); cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_getprogargv_fills_cells_for_scheduler_holder(self):
        self.assertEqual(self.java("ghcjvm.rts.BootProbe", "argvFill").strip(), "BOOTFOREIGN-OK argvFill")
    def test_positive_setnumcapabilities_current_and_wrong_count(self):
        self.assertEqual(self.java("ghcjvm.rts.BootProbe", "capsW").strip(), "BOOTFOREIGN-OK capsW")
    def test_positive_newtype_io_and_other_pure_imports_preserved(self):
        (self.cwd / "WrapMod.hs").write_text(WRAPIO, encoding="utf-8"); self.compile("WrapMod.hs", ok=True, out="wrapio.jar")
        (self.cwd / "PureMod.hs").write_text(PUREOTHER, encoding="utf-8"); self.compile("PureMod.hs", ok=True, out="pureother.jar")
    def test_negative_wrong_abi_missing_token_illtyped_refused(self):
        for src, expect in ((SAFE, "getProgArgv shape"), (UNSAFECAPS, '"setNumCapabilities"'),
                            (WRONGREP, "getProgArgv result reps"), (NOTOKEN, "IO result type expected"),
                            (NOTOKENCAPS, "IO result type expected"), (WRAPPURE, "IO result type expected")):
            with self.subTest(expected=expect, source=src):
                (self.cwd / "BadMod.hs").write_text(src, encoding="utf-8")
                self.compile("BadMod.hs", ok=False, out="bad.jar", expect=expect)
        (self.cwd / "IllMod.hs").write_text(ILL, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8"); self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("BootMod.hs", "BootMod.hs", ok=False, out="bad.jar")
        with zipfile.ZipFile(self.cwd / "trunc.jar", "w") as z, zipfile.ZipFile(self.cwd / "bootforeign.jar") as src:
            z.writestr("hs/main/BootMod.class", src.read("hs/main/BootMod.class")[:-3])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/BootMod"); self.assertEqual(res.returncode, 3, res.stderr); self.assertIn(b"LOADER-REJECT", res.stdout)
        res = self.java_raw("ghcjvm.rts.BootProbe", "absent"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__": unittest.main()
