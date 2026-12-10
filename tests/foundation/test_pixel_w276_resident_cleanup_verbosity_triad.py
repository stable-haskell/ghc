# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Main per-request verbosity, scratch cleanup, refusal parity.

Regression: ``Main.run`` refused valid GHC verbosity flags (-v0/-v1/-v2)
as ``unrecognised flag`` (rc 1), so the resident in-process lane
(DriverPipeline -> Main::run, as driven by ResidentSourceWorker) could
not honour per-request -v levels the way the SourceDriver CLI does.

Positive (+): -v0/-v1 stay silent, -v2 emits the phase trace, -v is
level 1, -v=<n> parses, verbosity is last-wins and never leaks into the
next request in the same JVM; successful compiles leave no .tmp/.new
scratch siblings behind.

Negative (-): unknown long flags and malformed -v2x refuse with the
identical rc/stderr in cold CLI and resident in-process modes; a failed
JAR publish (target is a directory) cleans its scratch temp file.
"""
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

REPO = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(REPO / ".build"))) / "jvm"
CP = [BUILD / n for n in ("compiler", "rts", "validator")]
CP.append(REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar")
DOC = REPO / "jvm/compiler/test/ghcjvm/compiler/fixtures/h0-string-addr/H0Pass.jstg.json"
PROBE = r'''
import ghcjvm.compiler.Main;
import java.io.*; import java.nio.charset.StandardCharsets; import java.nio.file.*;
public class W276Probe {
  static String lastErr = "";
  static int run(String... a) throws Exception {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    PrintStream prev = System.err;
    System.setErr(new PrintStream(buf, true, StandardCharsets.UTF_8));
    try { return Main.run(a); } finally {
      System.setErr(prev); lastErr = buf.toString(StandardCharsets.UTF_8); }
  }
  static long leftovers(Path d) throws Exception {
    try (var s = Files.list(d)) { return s.filter(p -> {
      String n = p.getFileName().toString();
      return n.endsWith(".tmp") || n.endsWith(".new"); }).count(); }
  }
  public static void main(String[] a) throws Exception {
    Path tmp = Path.of(a[0]); String doc = a[1];
    Files.createDirectories(tmp.resolve("adir"));
    int r = run("-v2", "--jar", tmp.resolve("v2.jar").toString(), doc);
    System.out.println("v2 rc=" + r + " trace=" + lastErr.contains("compiler_phase"));
    r = run("-v0", "--jar", tmp.resolve("v0.jar").toString(), doc);
    System.out.println("v0 rc=" + r + " trace=" + lastErr.contains("compiler_phase"));
    r = run("-v=1", "--jar", tmp.resolve("v1.jar").toString(), doc);
    System.out.println("v1 rc=" + r + " trace=" + lastErr.contains("compiler_phase"));
    r = run("-v2", "-v0", "--jar", tmp.resolve("lw.jar").toString(), doc);
    System.out.println("lastwins rc=" + r + " trace=" + lastErr.contains("compiler_phase"));
    r = run("--bogus-long-flag", "--jar", tmp.resolve("b.jar").toString(), doc);
    Files.writeString(tmp.resolve("bogus.err"), lastErr);
    System.out.println("bogus rc=" + r);
    r = run("-v2x", "--jar", tmp.resolve("x.jar").toString(), doc);
    Files.writeString(tmp.resolve("malformed.err"), lastErr);
    System.out.println("malformed rc=" + r);
    r = run("-v0", "--jar", tmp.resolve("adir").toString(), doc);
    System.out.println("writefail rc=" + r + " leftovers=" + leftovers(tmp));
  }
}
'''


def _cli(args):
    cp = os.pathsep.join(map(str, CP))
    return subprocess.run(["java", "-cp", cp, "ghcjvm.compiler.Main", *args],
                          capture_output=True, text=True, timeout=300)


class ResidentCleanupVerbosityTest(unittest.TestCase):
    def test_triad(self):
        if not all(p.exists() for p in CP) or not DOC.is_file():
            self.skipTest("built compiler classes or fixture missing")
        with tempfile.TemporaryDirectory(prefix="w276-") as td:
            tmp = Path(td)
            (tmp / "W276Probe.java").write_text(PROBE, encoding="utf-8")
            classes = cached_javac([tmp / "W276Probe.java"], classpath=CP)
            run = subprocess.run(
                ["java", "-cp", os.pathsep.join([str(classes), *map(str, CP)]),
                 "W276Probe", str(tmp), str(DOC)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-3000:])
            kv = {ln.split()[0]: dict(t.split("=", 1) for t in ln.split()[1:]
                  if "=" in t) for ln in run.stdout.splitlines() if ln.strip()}
            # Regression + positive: -v2 traced, -v0/-v1 silent, last-wins.
            self.assertEqual(kv["v2"], {"rc": "0", "trace": "true"})
            self.assertEqual(kv["v0"], {"rc": "0", "trace": "false"})
            self.assertEqual(kv["v1"], {"rc": "0", "trace": "false"})
            self.assertEqual(kv["lastwins"], {"rc": "0", "trace": "false"})
            for jar in ("v2.jar", "v0.jar", "v1.jar", "lw.jar"):
                self.assertTrue((tmp / jar).is_file(), jar)
            # Negative: identical refusals cold vs resident in-process.
            self.assertEqual(kv["bogus"], {"rc": "1"})
            self.assertEqual(kv["malformed"], {"rc": "1"})
            cold = _cli(["--bogus-long-flag", "--jar", str(tmp / "c.jar"), str(DOC)])
            self.assertEqual(cold.returncode, 1)
            self.assertEqual(cold.stderr, (tmp / "bogus.err").read_text(encoding="utf-8"))
            cold = _cli(["-v2x", "--jar", str(tmp / "c.jar"), str(DOC)])
            self.assertEqual(cold.returncode, 1)
            self.assertEqual(cold.stderr, (tmp / "malformed.err").read_text(encoding="utf-8"))
            cold = _cli(["-v0", "--jar", str(tmp / "c0.jar"), str(DOC)])
            self.assertEqual((cold.returncode, cold.stderr), (0, ""))
            # Scratch cleanup: failed publish cleaned its temp sibling.
            self.assertEqual(kv["writefail"], {"rc": "4", "leftovers": "0"})
            leftovers = [p.name for p in tmp.iterdir()
                         if p.name.endswith((".tmp", ".new"))]
            self.assertEqual(leftovers, [])


if __name__ == "__main__":
    unittest.main()
