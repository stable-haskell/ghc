#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: unmask silent ``bad exit code (3)`` run lane (w264).

Diagnosis (verified in-lane): the target wrapper never mints 3 -- refusals
return 2 with an attributed flushed ``UNSUPPORTED:`` line and a launch is
an ``execve`` of ``java -jar`` inheriting fd 2. Run-lane 3 is
``Abi.EXIT_LINK`` from JarMain/Main link phase; those sites printed the
bare refusal with no jar attribution, and the three JarMain entry sites
printed without the C-stdio flush every Main site performs, so a refusal
read as opaque bare 3 in JUnit. ``PrePruneValidate`` (compile-lane twin,
same EXIT_LINK contract) let a denied snapshot temp (SecurityException
under a deny-default sandbox TMPDIR) and unchecked malformed-entry faults
escape as uncaught crashes instead of the typed loud contract. Fixes: jar
attribution + flush parity on every run-lane EXIT_LINK print; snapshot/
entry Security/Runtime faults mapped to loud EXIT_LOAD. Success paths
stay byte-silent; no upstream golden is touched (INV-TEST-001/003).

* regression: pre-change sources (pinned commit) lack attribution/catches.
* positive (+): missing-entry jar -> typed EXIT_LINK handled, not thrown;
  wrapper accepts a well-formed manifest JAR (check_target, no marker).
* negative (-): malformed entry.json / truncated zip refuse loud typed
  rc, handled; wrapper refusals stay rc 2 UNSUPPORTED, never 3 or silent 0.
"""
from __future__ import annotations

import contextlib
import io
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402
from _jvm_test_cache import cached_javac  # noqa: E402

_PRE = "16400df9c9e1caa99d4bf0025e3cc43b7dc93aa8"
_RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
PROBE = r"""
package ghcjvm.rts;
import java.util.zip.*;
import java.io.*;
public class ProbeW264 {
  static byte[] jar(String body) throws Exception {
    ByteArrayOutputStream bos = new ByteArrayOutputStream();
    try (ZipOutputStream z = new ZipOutputStream(bos)) {
      z.putNextEntry(new ZipEntry("META-INF/MANIFEST.MF"));
      z.write("Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n".getBytes());
      z.closeEntry();
      if (body != null) {
        z.putNextEntry(new ZipEntry("META-INF/ghcjvm/entry.json"));
        z.write(body.getBytes()); z.closeEntry();
      }
    }
    return bos.toByteArray();
  }
  public static void main(String[] a) throws Exception {
    System.out.println("missing=" + PrePruneValidate.validate(jar(null)).rc());
    System.out.println("badjson=" + PrePruneValidate.validate(jar("not json")).rc());
    System.out.println("trunc=" + PrePruneValidate.validate(new byte[]{80, 75, 3, 4}).rc());
    System.out.println("handled-ok");
  }
}
"""


def _at_commit(rel: str) -> str:
    p = subprocess.run(["git", "show", "%s:%s" % (_PRE, rel)],
                       capture_output=True, cwd=str(ROOT), check=True)
    return p.stdout.decode("utf-8")


class RegressionTest(unittest.TestCase):
    def test_regression_parent_unattributed_and_uncaught(self):
        old_jar = _at_commit("jvm/rts/src/ghcjvm/rts/JarMain.java")
        old_pp = _at_commit("jvm/rts/src/ghcjvm/rts/PrePruneValidate.java")
        self.assertNotIn("(jar: ", old_jar)
        self.assertNotIn("catch (IOException | SecurityException e)", old_pp)
        cur_jar = (_RTS / "JarMain.java").read_text(encoding="utf-8")
        cur_main = (_RTS / "Main.java").read_text(encoding="utf-8")
        cur_pp = (_RTS / "PrePruneValidate.java").read_text(encoding="utf-8")
        self.assertIn("(jar: ", cur_jar)
        self.assertIn("(jar: ", cur_main)
        self.assertGreaterEqual(cur_jar.count("flushCStdioIfNeeded"), 3)
        self.assertIn("catch (IOException | SecurityException e)", cur_pp)
        self.assertIn("load failed: entry.json", cur_pp)


class ProbeBase(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w264-probe-"))
        (cls.tmp / "ProbeW264.java").write_text(PROBE, encoding="utf-8")
        cls.classes = cached_javac(
            [_RTS / "JarMain.java", _RTS / "Main.java",
             _RTS / "PrePruneValidate.java", cls.tmp / "ProbeW264.java"],
            classpath=[_JAR])
        javac = shutil.which("javac")
        cls.java = str(Path(javac).with_name("java")) if javac else "java"

    def run_probe(self) -> str:
        p = subprocess.run(
            [self.java, "-cp", "%s:%s" % (self.classes, _JAR),
             "ghcjvm.rts.ProbeW264"],
            capture_output=True, text=True, timeout=120, cwd=str(self.tmp))
        self.assertEqual(p.returncode, 0, p.stderr)
        return p.stdout


class PositiveTest(ProbeBase):
    def test_positive_missing_entry_typed_link_refusal(self):
        out = self.run_probe()
        self.assertIn("missing=3", out)
        self.assertIn("handled-ok", out)

    def test_positive_wrapper_accepts_wellformed_jar(self):
        jar = self.tmp / "prog.jar"
        with zipfile.ZipFile(jar, "w") as zf:
            zf.writestr("META-INF/MANIFEST.MF",
                        "Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n"
                        "Enable-Native-Access: ALL-UNNAMED\r\n\r\n")
            zf.writestr("META-INF/ghcjvm/entry.json", '{"schema":1}')
        wrapper.check_target(str(jar))
        self.assertEqual(wrapper.prim_bounds_jvm_opts(str(jar)), [])


class NegativeTest(ProbeBase):
    def test_negative_malformed_truncated_loud_not_thrown(self):
        out = self.run_probe()
        self.assertIn("badjson=3", out)
        self.assertIn("trunc=5", out)

    def test_negative_wrapper_refusal_two_never_three(self):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = wrapper.main([str(self.tmp / "missing.jar")], environ={})
        self.assertEqual(rc, 2)
        self.assertIn("UNSUPPORTED", err.getvalue())


if __name__ == "__main__":
    unittest.main()
