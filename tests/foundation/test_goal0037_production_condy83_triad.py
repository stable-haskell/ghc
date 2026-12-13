#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 production condy83: BootLinks78 CONSTANT_Dynamic triad.

Runs the real Java 25 checker over synthetic archives in a temp dir only.
Regression: a guest class whose only owned reference is its BootstrapMethods
handle to ghcjvm/rts/LinkerCondyBootstrap.bootstrap (a CONSTANT_Dynamic site
with no invoke/field instruction) previously passed vacuously for that site
because collect() walked code only; a renamed bootstrap now fails closed.
Positive (+): the exact LinkerCondyBootstrap.bootstrap descriptor resolves
from the resolve-only stub jar, and --self-test (protected-ctor same-package
vs cross-package, superclass-before-interface ordering, static-interface
restriction) passes. Negative (-): renamed bootstrap, missing stub owner,
and vacuous/usage inputs refuse deterministically. Limits: this triad (like
BootLinks78) never executes the bootstrap or a condy settled-immutable
lookup and is not Loader.check verification; Goal0037VerifyLibrary is the
separate required companion for that.
"""
from __future__ import annotations

import os, shutil, struct, subprocess, tempfile, unittest, warnings, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "tests/foundation/Goal0037BootLinks78.java"
BOOT_DESC = ("(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;"
             "Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;")
STUB_SRC = ("package ghcjvm.rts; import java.lang.invoke.MethodHandles;\n"
            "public final class LinkerCondyBootstrap { public static Object bootstrap("
            "MethodHandles.Lookup l, String n, Class<?> t, String u, String m, String s) { return null; } }")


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


def condy_class(bootstrap_name=b"bootstrap"):
    cp = []
    def add(entry): cp.append(entry); return len(cp)
    def utf8(v): return b"\x01" + struct.pack(">H", len(v)) + v
    def clazz(i): return b"\x07" + struct.pack(">H", i)
    def string(i): return b"\x08" + struct.pack(">H", i)
    def nat(a, b): return b"\x0c" + struct.pack(">HH", a, b)
    i_this = add(clazz(add(utf8(b"hs/b/CondyCaller"))))
    i_sup = add(clazz(add(utf8(b"java/lang/Object"))))
    i_go = add(utf8(b"go")); i_god = add(utf8(b"()Ljava/lang/Object;")); i_code = add(utf8(b"Code"))
    i_bsm_attr = add(utf8(b"BootstrapMethods"))
    i_nat = add(nat(add(utf8(bootstrap_name)), add(utf8(BOOT_DESC.encode()))))
    i_mref = add(b"\x0a" + struct.pack(">HH", add(clazz(add(utf8(b"ghcjvm/rts/LinkerCondyBootstrap")))), i_nat))
    i_mh = add(b"\x0f\x06" + struct.pack(">H", i_mref))
    i_dyn = add(b"\x11" + struct.pack(">HH", 0, add(nat(add(utf8(b"c1")), add(utf8(b"Ljava/lang/Object;"))))))
    args = [add(string(add(utf8(v)))) for v in (b"u", b"M", b"sym")]
    pool = b"".join(cp)
    code_attr = struct.pack(">HI", i_code, 15) + struct.pack(">HHI", 1, 0, 3) + bytes((0x12, i_dyn, 0xb0)) + struct.pack(">HH", 0, 0)
    method = struct.pack(">HHHH", 0x0009, i_go, i_god, 1) + code_attr
    bsm_body = struct.pack(">HHHHHH", 1, i_mh, 3, args[0], args[1], args[2])
    bsm_attr = struct.pack(">HI", i_bsm_attr, len(bsm_body)) + bsm_body
    head = b"\xca\xfe\xba\xbe" + struct.pack(">HHH", 0, 65, len(cp) + 1) + pool
    return head + struct.pack(">HHH", 0x0021, i_this, i_sup) + struct.pack(">HHH", 0, 0, 1) + method + struct.pack(">H", 1) + bsm_attr


class Condy83TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.jdk = find_jdk()
        if cls.jdk is None or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        if not HELPER.is_file(): raise unittest.SkipTest(f"missing helper: {HELPER}")
        tmp = tempfile.TemporaryDirectory(prefix="g37-condy83-")
        cls.addClassCleanup(tmp.cleanup)
        cls.dir = Path(tmp.name).resolve(); cls.classes = cls.dir / "classes"; cls.classes.mkdir()
        shutil.copyfile(HELPER, cls.dir / HELPER.name)
        subprocess.run([str(cls.jdk / "javac"), "-d", str(cls.classes), str(cls.dir / HELPER.name)],
                       check=True, text=True, timeout=120)
        src = cls.dir / "ghcjvm/rts"; src.mkdir(parents=True)
        (src / "LinkerCondyBootstrap.java").write_text(STUB_SRC, encoding="utf-8")
        out = cls.dir / "stub-classes"
        subprocess.run([str(cls.jdk / "javac"), "-d", str(out), str(src / "LinkerCondyBootstrap.java")],
                       check=True, text=True, timeout=120)
        cls.stub = write_jar(cls.dir / "stub.jar", [("ghcjvm/rts/LinkerCondyBootstrap.class",
                                                     (out / "ghcjvm/rts/LinkerCondyBootstrap.class").read_bytes())])
        cls.good = write_jar(cls.dir / "condy.jar", [("hs/b/CondyCaller.class", condy_class())])
        cls.bad = write_jar(cls.dir / "condy-renamed.jar", [("hs/b/CondyCaller.class", condy_class(b"bootstraX"))])

    def run_links(self, *argv):
        return subprocess.run([str(self.jdk / "java"), "-cp", str(self.classes), "Goal0037BootLinks78",
                               *[str(a) for a in argv]], cwd=self.dir, capture_output=True, text=True, timeout=120)

    def test_positive_condy_bootstrap_and_self_test(self):
        probe = self.run_links("--self-test")
        self.assertEqual(probe.returncode, 0, probe.stderr)
        res = self.run_links(self.good, f"--resolve-only={self.stub}")
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertTrue(res.stdout.startswith("classes=1 refs="), res.stdout)
        self.assertTrue(res.stdout.endswith("failures=0\n"), res.stdout)

    def test_regression_renamed_bootstrap_refused(self):
        first = self.run_links(self.bad, f"--resolve-only={self.stub}")
        self.assertEqual(first.returncode, 1, first.stdout)
        self.assertIn("bootstraX", first.stderr)
        self.assertIn("ghcjvm/rts/LinkerCondyBootstrap", first.stderr)
        self.assertIn("no accessible method with exact descriptor", first.stderr)
        again = self.run_links(self.bad, f"--resolve-only={self.stub}")
        self.assertEqual((again.returncode, again.stderr, again.stdout), (1, first.stderr, first.stdout))

    def test_negative_missing_stub_vacuous_usage(self):
        res = self.run_links(self.good)
        self.assertEqual(res.returncode, 1, res.stdout + res.stderr)
        self.assertIn("owner not loadable", res.stderr)
        res = self.run_links(self.stub)
        self.assertEqual(res.returncode, 1, res.stdout)
        self.assertIn("refusing vacuous pass", res.stderr)
        self.assertEqual(self.run_links().returncode, 2)


if __name__ == "__main__":
    unittest.main()
