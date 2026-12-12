# SPDX-License-Identifier: Apache-2.0
"""Exercise actual source, the serialized pipe, the RTS Loader and HotSpot."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile

from .test_goal0037_w299_g37abi_production_loader_triad import PROBE, find_jdk, rts_jar

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc")).resolve()
ABI = "--rts-abi=production"


class ProductionDriver(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory()
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        cls.jdk = find_jdk()
        shutil.copyfile(rts_jar(), cls.cwd / "rts.jar")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE)
        (cls.cwd / "DataProbe.java").write_text("""
import ghcjvm.rts.Loader;
import ghcjvm.rts.Code;
import ghcjvm.rts.Info;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Abi;
import java.util.zip.ZipFile;
public class DataProbe {
  public static void main(String[] owners) throws Exception {
    try (var file = new ZipFile("program.jar")) {
      for (String name : owners) {
        Loader.check(name, name, file.getInputStream(file.getEntry(name + ".class")).readAllBytes());
        Code code = Class.forName(name.replace('/', '.')).asSubclass(Code.class)
          .getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(new Info[0], new Object[0], new Info[0]);
        if (name.contains("/UnicodeData/Simple")) {
          boolean lower = name.endsWith("SimpleLowerCaseMapping");
          for (long[] pair : new long[][]{
              {'A', lower ? 'a' : 'A'}, {'z', lower ? 'z' : 'Z'},
              {0x10400, lower ? 0x10428 : 0x10400},
              {0x10428, lower ? 0x10428 : 0x10400}, {0x10ffff, 0x10ffff}}) {
            Fiber fiber = new Fiber(4096L, 1024, true);
            if (!fiber.reserve(0, 1)) throw new AssertionError(fiber.faultMessage());
            fiber.pushInfo(Stop.frame(1, 0));
            fiber.next = code.info(0);
            fiber.w[0] = pair[0];
            int status = Dispatcher.run(fiber);
            if (status != Abi.DONE || fiber.w[0] != pair[1])
              throw new AssertionError(name + " input " + pair[0] + " got " + fiber.w[0]
                  + " status " + status + " " + fiber.faultMessage());
          }
        }
        if (name.equals("hs/ghc-internal/GHC/Internal/Data/Bool")) {
          for (int tag : new int[]{1, 2}) {
            Fiber fiber = new Fiber(1024L, 1024, true);
            if (!fiber.reserve(0, 1)) throw new AssertionError(fiber.faultMessage());
            fiber.pushInfo(Stop.frame(0, 1));
            fiber.next = code.info(0);
            fiber.r[0] = Con.of0(1);
            fiber.r[1] = Con.of0(2);
            fiber.r[2] = Con.of0(tag);
            Object expected = fiber.r[tag - 1];
            int status = Dispatcher.run(fiber);
            if (status != Abi.DONE)
              throw new AssertionError("dispatch status " + status + " " + fiber.faultMessage());
            if (fiber.r[0] != expected)
              throw new AssertionError("bool returned wrong arm at tag " + tag);
          }
        }
      }
    }
    System.out.println("verified " + owners.length);
  }
}
""")
        subprocess.run([cls.jdk / "javac", "-cp", "rts.jar", "LoaderProbe.java", "DataProbe.java"],
                       cwd=cls.cwd, check=True, timeout=30)
        cls.shims = cls.cwd / "shims"
        cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n")
            stub.chmod(0o700)

    def compile(self, *args, ok=True, stdin=b""):
        env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        res = subprocess.run([EXE, *args], input=stdin, capture_output=True,
                             cwd=self.cwd, timeout=45, env=env)
        self.assertFalse((self.cwd / "hits").exists(), "external compiler invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:900])
        return res

    def java(self, *args):
        cmd = [self.jdk / "java", "-Xverify:all", "-Xmx128m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:.:program.jar", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        result = subprocess.run(cmd, cwd=self.cwd, timeout=30, capture_output=True)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr[:900])
        return result.stdout

    def check_jar(self, expected):
        with zipfile.ZipFile(self.cwd / "program.jar") as jar:
            classes = {p[:-6] for p in jar.namelist() if p.endswith(".class")}
            self.assertEqual(classes, {"mstg/prod/Value", "mstg/prod/Value$Host"})
            for key in classes:
                self.assertNotIn(b"bridge/rt", jar.read(key + ".class"))
        self.assertEqual(self.java("LoaderProbe", "program.jar", "mstg/prod/Value"),
                         b"LOADER-OK mstg/prod/Value\n")
        self.assertEqual(self.java("mstg.prod.Value$Host"), f"{expected}\n".encode())

    def source(self, expr):
        (self.cwd / "Value.hs").write_text(
            f"module Value where\nentry :: Int\nentry = {expr}\n")

    def test_regression_real_source_64bit(self):
        for expr, expected in (("2147483647", 2147483647), ("2147483647 + 1", 2147483648),
                               ("4294967295", 4294967295), ("65536 * 65536", 4294967296)):
            self.source(expr)
            for opt in ("-O0", "-O1"):
                with self.subTest(expr=expr, opt=opt):
                    self.compile("--target=jvm", ABI, opt, "-o", "program.jar", "Value.hs")
                    self.check_jar(expected)

    def test_negative_forged_dictionary_owner(self):
        self.source("2147483647 + 1")
        ir = self.compile("--dump-mstg", "-", "-O0", "Value.hs").stdout
        self.assertIn(b"GHC.Internal.Num", ir)
        forged = ir.replace(b"GHC.Internal.Num", b"Foo.Internal.Num")
        bad = self.compile("--from-mstg", "-", "--to-target=jvm", ABI, stdin=forged, ok=False)
        self.assertIn(b"unsupported application", bad.stderr)
        self.assertEqual(b"", bad.stdout)

    def test_positive_pipe_and_make(self):
        self.source("4294967295")
        ir = self.compile("--dump-bmstg", "-", "Value.hs").stdout
        result = self.compile("--from-bmstg", "-", "--to-target=jvm", ABI, stdin=ir)
        (self.cwd / "program.jar").write_bytes(result.stdout)
        self.check_jar(4294967295)
        self.compile("--make", "--target=jvm", ABI, "-o", "program.jar", "Value.hs")
        self.check_jar(4294967295)

    def test_wide_word_locals_and_captured_thunks(self):
        # The Unicode worker emitted fload instead of lstore at b0$direct
        # offset 3. The tuple module miscounted [J in Thunk.of descriptors.
        docs = ROOT / ".build/demo-bootlib/docs"
        names = ["GHC.Internal.Unicode.Char.UnicodeData.Simple" + x + "CaseMapping"
                 for x in ("Lower", "Title", "Upper")] + ["GHC.Internal.Data.Tuple"]
        paths = [docs / (name + ".jstg.json") for name in names]
        flags = ["--target=jvm", ABI, "--boot-archive", "-o", "program.jar"]
        self.compile(*flags, *paths)
        owners = ["hs/ghc-internal/" + name.replace(".", "/") for name in names]
        self.assertEqual(self.java("DataProbe", *owners), b"verified 4\n")
        (self.cwd / "program.jar").unlink()
        self.compile(*flags, *paths, paths[0], ok=False)
        self.assertFalse((self.cwd / "program.jar").exists())

    def test_real_static_archive(self):
        # The previous production path rejected every archive. Compare
        # complete link tables against independently produced boot metadata.
        docs = ROOT / ".build/demo-bootlib/docs"
        reference = ROOT / ".build/boot-archive/boot-archive.jar"
        names = ("Data.Coerce", "Bignum.Backend", "Event.TimeOut",
                 "Foreign.ForeignPtr", "Data.Eq", "Type.Reflection",
                 "Heap.Constants", "TypeNats.Internal", "Data.Type.Bool",
                 "Prim", "TypeLits.Internal", "Foreign.StablePtr",
                 "Bignum.Backend.Selected")
        paths = [docs / f"GHC.Internal.{name}.jstg.json" for name in names]
        owners = ["hs/ghc-internal/GHC/Internal/" + name.replace(".", "/") for name in names]
        flags = ["--target=jvm", ABI, "--boot-archive", "-o", "program.jar"]
        self.compile(*flags, *paths)
        with zipfile.ZipFile(reference) as oracle, zipfile.ZipFile(self.cwd / "program.jar") as actual:
            self.assertEqual(sorted(n for n in actual.namelist() if n.endswith(".class")),
                             sorted(n + ".class" for n in owners))
            for owner in owners:
                with self.subTest(owner=owner):
                    path = owner + ".link.json"
                    self.assertEqual(self.tables(actual.read(path)), self.tables(oracle.read(path)))
        self.assertEqual(self.java("DataProbe", *owners), b"verified 13\n")
        # The original isolated case failed at ireturn 63. Verify the
        # real callable module and its static data next to a data-only one.
        self.compile(*flags, paths[0], docs / "GHC.Internal.Data.Bool.jstg.json")
        self.assertEqual(self.java("DataProbe", owners[0], "hs/ghc-internal/GHC/Internal/Data/Bool"),
                         b"verified 2\n")
        # A valid prefix cannot make a partial archive publishable.
        (self.cwd / "program.jar").unlink()
        for bad in (paths[0], docs / "GHC.Internal.Unicode.Version.jstg.json"):
            self.compile(*flags, paths[0], bad, ok=False)
            self.assertFalse((self.cwd / "program.jar").exists())

    @staticmethod
    def tables(raw):
        value = json.loads(raw)
        if value.get("workers") == {}:
            del value["workers"]
        # Link tables use identities. Ignore insertion order only for
        # these keyed rows and sets, retaining argument and field order.
        def key(item):
            return json.dumps(item, sort_keys=True)
        for row in value["bindings"]:
            row["refs"].sort(key=key)
        for table in ("bindings", "constructors", "static_defs"):
            value[table].sort(key=key)
        return value

    def test_refuse_unsupported_and_conflicting_requests(self):
        # An executable definition still requires code in an archive.
        self.source("2147483647 + 1")
        for flags in (["--target=jvm", ABI, "--boot-archive"], ["--target=llvm", ABI],
                      ["--target=jvm", ABI, "--rts-abi=bridge"],
                      ["--target=jvm", "--rts-abi=unexpected"],
                      ["--target=jvm", ABI, "--entry", "absent"]):
            result = self.compile(*flags, "-o", "bad.jar", "Value.hs", ok=False)
            self.assertEqual(result.stdout, b"")
            self.assertFalse((self.cwd / "bad.jar").exists())
