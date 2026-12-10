# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: warm resident-worker isolation (w275-s4b).

Regression: Main.run cleared CrossJarWorkers at request start but
compileProgram installed the --cp index and nothing cleared it on
return, so a warm JVM kept serving the previous request's static
worker twins to later in-process compiles (cold JVM: empty); and
SourceDriver's single-entry closure cache returned its hit without
revalidating the archive, so deleting the closure jar mid-residence
served a closure cold Main refuses.
(+): sequential --cp then plain Main.run in one JVM give rc 0/0,
byte-identical jars, and an empty worker index after each request;
--pkg-cas-dir state is restored after a refused SourceDriver.run.
(-): a deleted closure jar refuses on the very next resolve (no
stale hit), half-config refuses, blank config stays empty."""
import os, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s

REPO = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(REPO / ".build"))) / "jvm"
CP = [BUILD / n for n in ("compiler", "rts", "validator")]
FIXTURE = "tests/e2e/fixtures/upstream-cgrun004/Main.jstg.json"
PROBE = r'''
package ghcjvm.compiler;
import java.lang.reflect.Field; import java.nio.file.*; import java.util.*;
public class W275Probe {
  static int activeSize() throws Exception {
    Field f = Class.forName("ghcjvm.compiler.Codegen$CrossJarWorkers").getDeclaredField("active");
    f.setAccessible(true); return ((Map<?, ?>) f.get(null)).size(); }
  public static void main(String[] a) throws Exception {
    Path tmp = Path.of(a[0]); Path fx = Path.of(a[1]);
    System.setProperty("user.dir", tmp.toString());
    Path cp = Files.createDirectories(tmp.resolve("cp"));
    Files.writeString(cp.resolve("M.link.json"),
        "{\"module\":\"M\",\"unit\":\"u\",\"workers\":{\"f\":{"
        + "\"arity\":1,\"class\":\"hs/M\",\"direct\":\"b0$sdirect\",\"directDesc\":\"(I)I\"}}}");
    Path out1 = tmp.resolve("o1.jar"), out2 = tmp.resolve("o2.jar");
    int rcCp = Main.run(new String[] {"--cp", cp.toString(), "--jar", out1.toString(), fx.toString()});
    int afterCp = activeSize();
    int rcPlain = Main.run(new String[] {"--jar", out2.toString(), fx.toString()});
    int afterPlain = activeSize();
    boolean jarsEqual = Arrays.equals(Files.readAllBytes(out1), Files.readAllBytes(out2));
    int rcBad = SourceDriver.run(new String[] {"--pkg-cas-dir", "/tmp/w275-cas", "--bogus-xyz"});
    boolean casRestored = System.getProperty("ghcjvm.pkgCasDir") == null;
    Path docs = Files.createDirectories(tmp.resolve("docs"));
    Files.writeString(docs.resolve("Zed.jstg.json"), "{}");
    Path jar = tmp.resolve("closure.jar"); Files.writeString(jar, "x");
    boolean first = SourceDriver.resolveExtraClosure(docs.toString(), jar.toString()).isPresent();
    Files.delete(jar);
    boolean refused = false;
    try { SourceDriver.resolveExtraClosure(docs.toString(), jar.toString()); }
    catch (IllegalStateException e) { refused = true; }
    Files.writeString(jar, "y");
    boolean again = SourceDriver.resolveExtraClosure(docs.toString(), jar.toString()).isPresent();
    boolean half = false;
    try { SourceDriver.resolveExtraClosure(docs.toString(), ""); }
    catch (IllegalStateException e) { half = true; }
    boolean blank = SourceDriver.resolveExtraClosure("", "").isEmpty();
    System.out.println("rcCp=" + rcCp + " afterCp=" + afterCp + " rcPlain=" + rcPlain
        + " afterPlain=" + afterPlain + " jarsEqual=" + jarsEqual + " rcBad=" + rcBad
        + " casRestored=" + casRestored + " first=" + first + " refused=" + refused
        + " again=" + again + " half=" + half + " blank=" + blank);
  }
}
'''

def _fixture_bytes():
    p = REPO / FIXTURE
    return p.read_bytes() if p.is_file() else subprocess.run(
        ["git", "-C", str(REPO), "show", "HEAD:" + FIXTURE], capture_output=True, timeout=60).stdout

def _kv(out):
    return dict(t.split("=", 1) for t in out.split() if "=" in t)

class TriadTest(unittest.TestCase):
    def _run(self):
        if not all(q.exists() for q in CP):
            self.skipTest("built compiler classes missing")
        fx = _fixture_bytes()
        if not fx:
            self.skipTest("fixture unavailable")
        with tempfile.TemporaryDirectory(prefix="w275-") as td:
            pkg = Path(td) / "ghcjvm/compiler"; pkg.mkdir(parents=True)
            src = pkg / "W275Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=CP)
            doc = Path(td) / "Main.jstg.json"; doc.write_bytes(fx)
            work = Path(td) / "work"; work.mkdir()
            env = {k: v for k, v in os.environ.items()
                   if k not in ("GHC_JVM_HOME", "GHC_JVM_PKG_CAS_DIR",
                                "GHC_JVM_EXTRA_CLOSURE_DOCS_DIR", "GHC_JVM_EXTRA_CLOSURE_JAR")}
            run = subprocess.run(
                ["java", "-cp", os.pathsep.join([str(classes), *map(str, CP)]),
                 "ghcjvm.compiler.W275Probe", str(work), str(doc)],
                env=env, capture_output=True, text=True, timeout=300, cwd=str(work))
        self.assertEqual(run.returncode, 0, run.stderr[-3000:] + run.stdout[-1000:])
        return _kv(run.stdout)

    def test_regression_warm_index_and_closure_cache_do_not_leak(self):
        kv = self._run()
        self.assertEqual((kv["afterCp"], kv["afterPlain"], kv["refused"]),
                         ("0", "0", "true"))

    def test_positive_sequential_requests_match_cold(self):
        kv = self._run()
        self.assertEqual((kv["rcCp"], kv["rcPlain"], kv["jarsEqual"], kv["casRestored"],
                          kv["first"], kv["again"]), ("0", "0", "true", "true", "true", "true"))

    def test_negative_refusals_fail_closed(self):
        kv = self._run()
        self.assertEqual((kv["half"], kv["blank"]), ("true", "true"))
        self.assertNotEqual(kv["rcBad"], "0")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
