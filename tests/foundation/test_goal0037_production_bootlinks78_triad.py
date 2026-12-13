#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 bootlinks78: Goal0037BootLinks78 merged-library triad.

Runs the real Java 25 checker over synthetic boot/closure/stub archives in
a temp dir only. Regression: an hs/* method renamed in the second (closure)
jar, which the RTS-owner-only, first-jar-only checker missed, now fails; an
owner present only on the stale java.class.path (not in the explicit jars)
likewise no longer satisfies a ref. Scan jars contribute only hs/ classes;
the RTS stub jar is passed --resolve-only (resolution only, never scanned).
Positive (+): cross-jar hs/* static/instance/field refs, inherited members
via a subclass owner, ghcjvm/rts/* refs, private self-access inside Vault,
and a base class whose <clinit> throws all pass without initialization.
Negative (-): private method/field access from an unrelated hs.b caller,
missing owner, duplicate class across scan jars, vacuous (no hs/ classes),
missing archive, and usage (incl. wildcard/directory) refuse deterministically.
"""
from __future__ import annotations

import os, shutil, subprocess, tempfile, unittest, warnings, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "tests/foundation/Goal0037BootLinks78.java"
SOURCES = {
    "ghcjvm/rts/Stub.java": "package ghcjvm.rts; public final class Stub { public static int counterVal; public static long ping(long x) { return x; } }",
    "hs/a/Base.java": "package hs.a; public class Base { static { if (Base.class != null) throw new AssertionError(\"initialized\"); } public static int counterVal; public long fieldVal; public static long statLong64Value(long x) { return x; } public int instLen(String s) { return s.length(); } }",
    "hs/b/Sub.java": "package hs.b; public class Sub extends hs.a.Base { public Sub() {} }",
    "hs/b/Caller.java": """package hs.b;
public final class Caller { public long go() {
  long a = hs.a.Base.statLong64Value(1L); int b = hs.b.Sub.counterVal; long c = ghcjvm.rts.Stub.ping(a);
  hs.b.Sub s = new hs.b.Sub(); s.fieldVal = c; int d = s.instLen("x"); int e = ghcjvm.rts.Stub.counterVal;
  return a + b + c + s.fieldVal + d + e; } }""",
    "hs/a/Vault.java": "package hs.a; public final class Vault { private int secretX() { return 7; } private long secretF; public long publicF; public int callItX() { return secretX() + (int) secretF; } }",
    "hs/b/Evill.java": """package hs.b;
public final class Evill { public int sneak(hs.a.Vault v) { return v.callItX(); } public long sneakField(hs.a.Vault v) { return v.publicF; } }""",
}
def find_jdk():
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin/java").is_file(): return Path(home) / "bin"
    java = shutil.which("java")
    return Path(java).parent if java else None
def write_jar(path, entries):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with zipfile.ZipFile(path, "w") as zf:
            for name, data in entries: zf.writestr(name, data, compress_type=zipfile.ZIP_STORED)
    return path
class BootLinks78TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.jdk = find_jdk()
        if cls.jdk is None or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        if not HELPER.is_file(): raise unittest.SkipTest(f"missing helper: {HELPER}")
        tmp = tempfile.TemporaryDirectory(prefix="g37-bootlinks78-")
        cls.addClassCleanup(tmp.cleanup)
        cls.dir = Path(tmp.name).resolve(); cls.classes = cls.dir / "classes"; cls.classes.mkdir()
        shutil.copyfile(HELPER, cls.dir / HELPER.name)
        cls.javac([str(cls.dir / HELPER.name)], cls.classes, include=cls.dir)
        cls.out1 = cls.compile(["ghcjvm/rts/Stub.java", "hs/a/Base.java", "hs/a/Vault.java"], None)
        cls.out2 = cls.compile(["hs/b/Sub.java", "hs/b/Caller.java", "hs/b/Evill.java"], cls.out1)
        cls.cls = {n: cls.read(n) for n in ("hs/a/Base", "hs/a/Vault", "hs/b/Sub", "hs/b/Caller", "hs/b/Evill", "ghcjvm/rts/Stub")}
        cls.boot = write_jar(cls.dir / "boot.jar", [("hs/a/Base.class", cls.cls["hs/a/Base"]), ("hs/a/Vault.class", cls.cls["hs/a/Vault"])])
        cls.closure = write_jar(cls.dir / "closure.jar", [("hs/b/Sub.class", cls.cls["hs/b/Sub"]), ("hs/b/Caller.class", cls.cls["hs/b/Caller"]), ("hs/b/Evill.class", cls.cls["hs/b/Evill"])])
        cls.stub = write_jar(cls.dir / "stub.jar", [("ghcjvm/rts/Stub.class", cls.cls["ghcjvm/rts/Stub"])])
    @classmethod
    def javac(cls, srcs, out, include=None):
        argv = [str(cls.jdk / "javac"), "-d", str(out)]
        if include is not None: argv += ["-cp", str(include)]
        subprocess.run(argv + [str(s) for s in srcs], check=True, text=True, timeout=120)
    @classmethod
    def compile(cls, names, include):
        work = cls.dir / ("src" + str(len(list(cls.dir.glob("src*")))))
        files = []
        for rel in names:
            src = work / rel; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(SOURCES[rel], encoding="utf-8"); files.append(src)
        out = work / "out"; cls.javac(files, out, include)
        return out
    @classmethod
    def read(cls, internal):
        root = cls.out1 if internal.startswith(("hs/a", "ghcjvm")) else cls.out2
        return (root / (internal + ".class")).read_bytes()
    def run_links(self, *argv, extra_cp=""):
        cp = str(self.classes) + (os.pathsep + extra_cp if extra_cp else "")
        return subprocess.run([str(self.jdk / "java"), "-cp", cp, "Goal0037BootLinks78", *[str(a) for a in argv]], cwd=self.dir, capture_output=True, text=True, timeout=120)
    def resolve_only(self, jar):
        return f"--resolve-only={jar}"
    def patched_closure(self, old, new):
        data = self.cls["hs/b/Caller"].replace(old, new)
        self.assertNotEqual(data, self.cls["hs/b/Caller"])
        return write_jar(self.dir / f"closure-{new.decode().replace('/', '_')}.jar", [("hs/b/Sub.class", self.cls["hs/b/Sub"]), ("hs/b/Caller.class", data)])
    def test_positive_cross_jar_inherited_no_init(self):
        self.assertEqual(self.run_links("--self-test").returncode, 0)
        res = self.run_links(self.boot, self.closure, self.resolve_only(self.stub))
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertTrue(res.stdout.startswith("classes=5 refs="), res.stdout)
        self.assertTrue(res.stdout.endswith("failures=0\n"), res.stdout)
    def test_regression_hs_ref_in_second_jar(self):
        bad = self.patched_closure(b"statLong64Value", b"statLong64ValuX")
        first = self.run_links(self.boot, bad, self.resolve_only(self.stub))
        self.assertEqual(first.returncode, 1, first.stdout)
        self.assertIn("statLong64ValuX", first.stderr)
        self.assertIn("no accessible method with exact descriptor", first.stderr)
        again = self.run_links(self.boot, bad, self.resolve_only(self.stub))
        self.assertEqual((again.returncode, again.stderr, again.stdout), (1, first.stderr, first.stdout))
    def test_negative_private_cross_and_stale_classpath(self):
        for old, new, needle in [(b"callItX", b"secretX", "method with exact descriptor is inaccessible"), (b"publicF", b"secretF", "field with exact type is inaccessible")]:
            data = self.cls["hs/b/Evill"].replace(old, new)
            self.assertNotEqual(data, self.cls["hs/b/Evill"])
            bad = write_jar(self.dir / f"evill-{new.decode()}.jar", [("hs/b/Evill.class", data)])
            res = self.run_links(self.boot, bad, self.resolve_only(self.stub))
            self.assertEqual(res.returncode, 1, res.stdout + res.stderr)
            self.assertIn(needle, res.stderr)
            self.assertIn("hs/b/Evill", res.stderr)
        stale = self.dir / "stale"; (stale / "hs/a").mkdir(parents=True)
        (stale / "hs/a/Base.class").write_bytes(self.cls["hs/a/Base"])
        boot_no_base = write_jar(self.dir / "boot-nobase.jar", [("hs/a/Vault.class", self.cls["hs/a/Vault"])])
        res = self.run_links(boot_no_base, self.closure, self.resolve_only(self.stub), extra_cp=str(stale))
        self.assertEqual(res.returncode, 1, res.stdout + res.stderr)
        self.assertIn("owner not loadable", res.stderr)
    def test_negative_missing_owner_duplicate_vacuous_usage(self):
        bad_owner = self.patched_closure(b"hs/a/Base", b"hs/a/BasX")
        res = self.run_links(self.boot, bad_owner, self.resolve_only(self.stub))
        self.assertEqual(res.returncode, 1, res.stdout)
        self.assertIn("owner not loadable", res.stderr)
        dup = write_jar(self.dir / "dup.jar", [("hs/a/Base.class", self.cls["hs/a/Base"])])
        res = self.run_links(self.boot, dup)
        self.assertEqual(res.returncode, 1, res.stdout)
        self.assertIn("duplicate class hs/a/Base.class", res.stderr)
        res = self.run_links(self.stub)
        self.assertEqual(res.returncode, 1, res.stdout)
        self.assertIn("refusing vacuous pass", res.stderr)
        self.assertEqual(self.run_links(self.dir / "nope.jar").returncode, 1)
        self.assertEqual(self.run_links().returncode, 2)
        self.assertEqual(self.run_links("--bogus", self.boot).returncode, 2)
        self.assertEqual(self.run_links(self.resolve_only(self.stub)).returncode, 2)
        self.assertEqual(self.run_links("*.jar").returncode, 2)
        self.assertEqual(self.run_links(self.dir).returncode, 2)
if __name__ == "__main__":
    unittest.main()
