# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: resident cache-key isolation (w274-s4c).

Regression: DocMemo.OptKey bound (hash, spec, lint, lift) only, so a
property-gated default-pipeline flip (grin devirt / demand cloning /
w34q slab rep) in the same resident JVM served the stale entry, ""
and "none" split keys, and a null OptCtx NPE'd where JstgOpt.run
tolerates it; ResidentSourceWorker.closureKey concatenated with "\n"
(and null as "null"), so distinct closure pairs collided and the
apply cache-hit skipped setting the request's properties.
(+): -O0 "none" vs -O1/-O2 "default", lint/Werror-analog flip, lift
flip, gate flips, and 120 mixed requests each isolate by key.
(-): bogus spec throws 30x uncached inside the mixed loop; closure
newline/null-literal collisions refuse to alias (props actually set)."""
import os, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s

REPO = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(REPO / ".build"))) / "jvm"
CP = [BUILD / n for n in ("compiler", "rts", "validator")]
FIXTURE = "tests/e2e/fixtures/upstream-cgrun004/Main.jstg.json"
MEMO_PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.Doc; import ghcjvm.compiler.opt.OptCtx;
import java.lang.reflect.Field; import java.nio.file.*; import java.util.*;
public class W274MemoProbe {
  static Map<?, ?> optMap() throws Exception { Field f = DocMemo.class.getDeclaredField("OPTIMIZED"); f.setAccessible(true); return (Map<?, ?>) f.get(null); }
  static Doc o(Doc p, String h, String s, boolean lint, int lift) { return DocMemo.optimize(p, h, s, new OptCtx(lint, lift)); }
  public static void main(String[] a) throws Exception {
    byte[] fx = Files.readAllBytes(Path.of(a[0])); Doc p = DocMemo.parse(fx); String h = DocMemo.hashOf(fx);
    Doc none = o(p, h, "none", false, 4); Doc empty = o(p, h, "", false, 4); int s0 = optMap().size();
    Doc dT = o(p, h, "default", true, 4); int s1 = optMap().size();
    Doc dF = o(p, h, "default", false, 4); int s2 = optMap().size();
    System.setProperty("ghcjvm.codegen.grinPointsToEvalDevirt", "false"); o(p, h, "default", false, 4); int s3 = optMap().size();
    System.clearProperty("ghcjvm.codegen.grinPointsToEvalDevirt"); Doc back = o(p, h, "default", false, 4); int s4 = optMap().size();
    System.setProperty("ghcjvm.codegen.demandProducerCloning", "true"); o(p, h, "default", false, 4); int sDem = optMap().size();
    System.clearProperty("ghcjvm.codegen.demandProducerCloning");
    System.setProperty("ghcjvm.w34q.disable", "true"); o(p, h, "default", false, 4); int s5 = optMap().size();
    System.clearProperty("ghcjvm.w34q.disable");
    boolean nullCtxOk; try { nullCtxOk = DocMemo.optimize(p, h, "none", null) == p; } catch (RuntimeException e) { nullCtxOk = false; }
    String[] specs = {"none", "", "default", " default ", "bogus-spec"}; int bogus = 0, okCount = 0;
    for (int i = 0; i < 120; i++) {
      String spec = specs[i % specs.length]; boolean lint = (i % 2 == 0); int lift = (i % 3 == 0) ? 0 : 4;
      try { Doc d = o(p, h, spec, lint, lift); if (d != null && !"bogus-spec".equals(spec.trim())) okCount++; }
      catch (IllegalArgumentException e) { if ("bogus-spec".equals(spec.trim())) bogus++; }
    }
    System.out.println("noneIsParsed=" + (none == p) + " aliasSame=" + (empty == none)
      + " s0=" + s0 + " s1=" + s1 + " s2=" + s2 + " s3=" + s3 + " s4=" + s4 + " sDem=" + sDem + " s5=" + s5
      + " backSame=" + (back == dF) + " nullCtxOk=" + nullCtxOk + " bogus=" + bogus + " okCount=" + okCount
      + " finalSize=" + optMap().size() + " parseSame=" + (DocMemo.parse(fx) == p));
  }
}
'''
WORKER_PROBE = r'''
package ghcjvm.compiler.driver;
import ghcjvm.compiler.SourceDriver; import java.util.Objects;
public class W274WorkerProbe {
  static final String D = SourceDriver.EXTRA_CLOSURE_DOCS_PROP, J = SourceDriver.EXTRA_CLOSURE_JAR_PROP;
  static boolean match(String[] pair) {
    String d = pair == null ? null : pair[0], j = pair == null ? null : pair[1];
    return Objects.equals(d, System.getProperty(D)) && Objects.equals(j, System.getProperty(J)); }
  public static void main(String[] a) throws Exception {
    System.setProperty(D, "/x"); System.clearProperty(J);
    String[] prev = ResidentSourceWorker.applyClosurePair(new String[] {"/q", "/j"});
    ResidentSourceWorker.restoreClosurePair(prev);
    String[] prev2 = ResidentSourceWorker.applyClosurePair(new String[] {"/x", "null"});
    boolean nullLitOk = match(new String[] {"/x", "null"});
    ResidentSourceWorker.restoreClosurePair(prev2);
    System.setProperty(D, "a\nb"); System.setProperty(J, "c");
    prev = ResidentSourceWorker.applyClosurePair(new String[] {"/q", "/j"});
    ResidentSourceWorker.restoreClosurePair(prev);
    prev2 = ResidentSourceWorker.applyClosurePair(new String[] {"a", "b\nc"});
    boolean nlOk = match(new String[] {"a", "b\nc"});
    ResidentSourceWorker.restoreClosurePair(prev2);
    System.clearProperty(D); System.clearProperty(J);
    String[][] pairs = {null, {"/docsA", "/jarA"}, {"/docsB", "/jarB"}, {"", ""}, {"a", "b\nc"}, {"/docsA", "/jarB"}};
    int ok = 0;
    for (int i = 0; i < 120; i++) {
      String[] pair = pairs[i % pairs.length];
      String[] before = ResidentSourceWorker.applyClosurePair(pair);
      if (match(pair)) ok++;
      ResidentSourceWorker.restoreClosurePair(before);
      if (match(new String[] {before[0], before[1]})) ok++;
    }
    System.out.println("nullLitOk=" + nullLitOk + " nlOk=" + nlOk + " cycleOk=" + ok);
  }
}
'''

def _fixture_bytes():
    p = REPO / FIXTURE
    return p.read_bytes() if p.is_file() else subprocess.run(
        ["git", "-C", str(REPO), "show", "HEAD:" + FIXTURE], capture_output=True, timeout=60).stdout

def _run(src_text, pkgdir, name, main, args=()):
    with tempfile.TemporaryDirectory(prefix="w274-") as td:
        pkg = Path(td) / pkgdir; pkg.mkdir(parents=True)
        src = pkg / (name + ".java"); src.write_text(src_text, encoding="utf-8")
        classes = cached_javac([src], classpath=CP)
        env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        return subprocess.run(["java", "-cp", os.pathsep.join([str(classes), *map(str, CP)]), main, *args],
                              env=env, capture_output=True, text=True, timeout=300)

def _kv(out):
    return dict(t.split("=", 1) for t in out.split() if "=" in t)

class TriadTest(unittest.TestCase):
    def _require(self):
        if not all(q.exists() for q in CP): self.skipTest("built compiler classes missing")

    def _memo(self):
        fx = _fixture_bytes()
        if not fx: self.skipTest("fixture unavailable")
        with tempfile.TemporaryDirectory(prefix="w274-") as td:
            p = Path(td) / "Main.jstg.json"; p.write_bytes(fx)
            run = _run(MEMO_PROBE, "ghcjvm/compiler", "W274MemoProbe", "ghcjvm.compiler.W274MemoProbe", (str(p),))
        self.assertEqual(run.returncode, 0, run.stderr[-3000:] + run.stdout[-1000:])
        return _kv(run.stdout)

    def test_regression_gate_flip_and_null_ctx_isolate(self):
        self._require(); kv = self._memo()
        self.assertEqual((kv["noneIsParsed"], kv["aliasSame"], kv["nullCtxOk"]), ("true", "true", "true"))
        self.assertEqual((kv["s0"], kv["s1"], kv["s2"], kv["s3"], kv["s4"], kv["sDem"], kv["s5"], kv["backSame"]), ("1", "2", "3", "4", "4", "5", "6", "true"))

    def test_positive_120_mixed_requests_isolate(self):
        self._require(); kv = self._memo()
        self.assertEqual((kv["bogus"], kv["okCount"], kv["parseSame"]), ("24", "96", "true")); self.assertLessEqual(int(kv["finalSize"]), 24)

    def test_negative_bogus_and_closure_collisions_refused(self):
        self._require(); kv = self._memo()
        run = _run(WORKER_PROBE, "ghcjvm/compiler/driver", "W274WorkerProbe", "ghcjvm.compiler.driver.W274WorkerProbe")
        self.assertEqual(run.returncode, 0, run.stderr[-3000:] + run.stdout[-1000:])
        wkv = _kv(run.stdout)
        self.assertEqual((wkv["nullLitOk"], wkv["nlOk"], wkv["cycleOk"]), ("true", "true", "240")); self.assertEqual(kv["bogus"], "24")
        worker = (REPO / "jvm/compiler/src/ghcjvm/compiler/driver/ResidentSourceWorker.java").read_text(encoding="utf-8")
        memo = (REPO / "jvm/compiler/src/ghcjvm/compiler/DocMemo.java").read_text(encoding="utf-8")
        self.assertIn("SourceDriver.run(cli)", worker); self.assertIn("argv.toArray", worker)
        for gate in ("grinPointsToEvalDevirt", "demandProducerCloning", "w34q.disable", "selectorThunk"):
            self.assertIn(gate, memo)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
