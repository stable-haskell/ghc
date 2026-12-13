#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 verifylib76: Goal0037VerifyLibrary precise library-jar triad.

Runs the real Java verifier (Loader.check + JVM -Xverify:all,
Class.forName(name, false, loader), reflection-forced linkage, exact
unshadowed CodeSource origin) over synthetic paired archives in a temp
dir only. Regression: corrupt class bytes fail closed deterministically.
Positive (+): one paired hs/ archive and a merged two-unit archive pass
with exact sorted OK lines. Negative (-): unpaired class/manifest,
duplicate, traversal/outside-hs paths, MANIFEST bridge entry, shadowed
origin (same class on the parent classpath), missing archive and wrong
argc all refuse with FAIL/path diagnostics and no OK for the bad class.
"""
from __future__ import annotations

import os, shutil, subprocess, tempfile, unittest, warnings, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
VERIFIER = ROOT / "tests/foundation/Goal0037VerifyLibrary.java"
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", str(ROOT / ".build/jvm/ghc-jvm-rts.jar")))
GUEST = """package {pkg};
public final class {name} extends ghcjvm.rts.Code {{
  public {name}() {{}}
  public int run(int label, ghcjvm.rts.Fiber f) {{ return {ret}; }}
  public ghcjvm.rts.Info info(int label) {{ return null; }}
}}
"""
def find_jdk():
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin/java").is_file():
        return Path(home) / "bin"
    java = shutil.which("java")
    return Path(java).parent if java else None


def write_jar(path, entries):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with zipfile.ZipFile(path, "w") as zf:
            for name, data in entries:
                zf.writestr(name, data, compress_type=zipfile.ZIP_STORED)
    return path
class VerifyLibraryTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.jdk = find_jdk()
        if cls.jdk is None or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        if not VERIFIER.is_file() or not RTS.is_file():
            raise unittest.SkipTest(f"missing verifier or RTS jar: {RTS}")
        tmp = tempfile.TemporaryDirectory(prefix="g37-verifylib76-")
        cls.addClassCleanup(tmp.cleanup)
        cls.dir = Path(tmp.name).resolve()
        cls.classes = cls.dir / "classes"; cls.classes.mkdir()
        shutil.copyfile(VERIFIER, cls.dir / VERIFIER.name)
        subprocess.run([str(cls.jdk / "javac"), "-cp", str(RTS), "-d", str(cls.classes),
                        str(cls.dir / VERIFIER.name)], check=True, capture_output=True, text=True, timeout=120)
        cls.guest = {}
        for pkg, name, ret in (("hs.t", "T", 0), ("hs.u", "U", 0)):
            cls.guest[f"{pkg}/{name}"] = cls.compile_guest(pkg, name, ret, cls.dir / f"src-{name}")
        cls.shadow_class = cls.compile_guest("hs.t", "T", 1, cls.dir / "src-shadow")
        cls.shadow_jar = write_jar(cls.dir / "shadow.jar", [("hs/t/T.class", cls.shadow_class)])

    @classmethod
    def compile_guest(cls, pkg, name, ret, work):
        src = work / "/".join(pkg.split(".")) / f"{name}.java"
        src.parent.mkdir(parents=True, exist_ok=True)
        src.write_text(GUEST.format(pkg=pkg, name=name, ret=ret), encoding="utf-8")
        out = work / "out"
        subprocess.run([str(cls.jdk / "javac"), "-cp", str(RTS), "-d", str(out), str(src)],
                       check=True, capture_output=True, text=True, timeout=120)
        return (out / "/".join(pkg.split(".")) / f"{name}.class").read_bytes()

    def jar(self, filename, pairs):
        return write_jar(self.dir / filename,
                         [(s + suffix, data) for s, data, suffix in pairs])

    def run_verify(self, *argv, cp_extra=""):
        cp = f"{self.classes}:{RTS}" + (f":{cp_extra}" if cp_extra else "")
        return subprocess.run([str(self.jdk / "java"), "-Xverify:all", "-cp", cp,
                               "Goal0037VerifyLibrary", *[str(a) for a in argv]],
                              cwd=self.dir, capture_output=True, text=True, timeout=120)

    def test_positive_paired_and_merged(self):
        one = self.jar("lib.jar", [("hs/t/T", self.guest["hs.t/T"], ".class"),
                                   ("hs/t/T", b"{}", ".link.json")])
        res = self.run_verify(one)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout, "OK\ths/t/T\n")
        merged = self.jar("merged.jar", [("hs/u/U", self.guest["hs.u/U"], ".class"),
                                         ("hs/t/T", self.guest["hs.t/T"], ".class"),
                                         ("hs/u/U", b"{}", ".link.json"),
                                         ("hs/t/T", b"{}", ".link.json")])
        res = self.run_verify(merged)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout, "OK\ths/t/T\nOK\ths/u/U\n")

    def test_regression_corrupt_bytes_fail_deterministically(self):
        bad = bytearray(self.guest["hs.t/T"]); bad[0:4] = b"\x00\x00\x00\x00"
        jar = self.jar("corrupt.jar", [("hs/t/T", bytes(bad), ".class"),
                                       ("hs/t/T", b"{}", ".link.json")])
        first = self.run_verify(jar)
        self.assertEqual(first.returncode, 1, first.stdout)
        self.assertTrue(first.stdout.startswith("FAIL\ths/t/T\t"), first.stdout)
        self.assertNotIn("OK\t", first.stdout)
        again = self.run_verify(jar)
        self.assertEqual((again.returncode, again.stdout), (1, first.stdout))

    def test_negative_structural_refusals(self):
        good = self.guest["hs.t/T"]
        cases = {
            "unpaired-class": [("hs/t/T.class", good)],
            "unpaired-link": [("hs/t/T.link.json", b"{}")],
            "duplicate": [("hs/t/T.class", good), ("hs/t/T.class", good),
                          ("hs/t/T.link.json", b"{}")],
            "traversal": [("hs/../evil/T.class", good), ("hs/../evil/T.link.json", b"{}")],
            "outside-hs": [("evil/T.class", good), ("evil/T.link.json", b"{}")],
            "manifest-bridge": [("hs/t/T.class", good), ("hs/t/T.link.json", b"{}"),
                                ("META-INF/MANIFEST.MF", b"Class-Path: shadow.jar\n")],
            "empty-class-stem": [("hs/.class", good), ("hs/.link.json", b"{}")],
        }
        for label, entries in cases.items():
            with self.subTest(label=label):
                jar = write_jar(self.dir / f"bad-{label}.jar", entries)
                res = self.run_verify(jar)
                self.assertEqual(res.returncode, 1, res.stdout + res.stderr)
                self.assertTrue(res.stdout.startswith("FAIL\t"), res.stdout)
                self.assertNotIn("OK\t", res.stdout)

    def test_negative_shadow_missing_and_usage(self):
        jar = self.jar("lib2.jar", [("hs/t/T", self.guest["hs.t/T"], ".class"),
                                    ("hs/t/T", b"{}", ".link.json")])
        res = self.run_verify(jar, cp_extra=str(self.shadow_jar))
        self.assertEqual(res.returncode, 1, res.stdout)
        self.assertIn("FAIL\ths/t/T\t", res.stdout)
        self.assertIn("shadowed origin", res.stdout)
        missing = self.dir / "nope.jar"
        res = self.run_verify(missing)
        self.assertEqual(res.returncode, 1, res.stdout)
        self.assertTrue(res.stdout.startswith(f"FAIL\t{missing}\t"), res.stdout)
        self.assertEqual(self.run_verify().returncode, 2)
        self.assertEqual(self.run_verify(jar, jar).returncode, 2)
if __name__ == "__main__":
    unittest.main()
