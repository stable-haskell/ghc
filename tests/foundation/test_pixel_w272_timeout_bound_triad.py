# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: TIMEOUT_99 residual bounds (w272-s4b).

Regression: after w271-s4c, socket-mode compiles queued unbounded on
COMPILE_LOCK, request lines read unbounded, concurrent same-content
parse/optimize duplicated heavy work per waiter, and OPTIMIZED retained
256 entries by count only (bytes unbounded) in the shared JVM.
(+): single-flight identity, byte-bounded optimizer memo, slot/line bounds.
(-): malformed docs refuse uncached under concurrency, bogus spec throws
twice uncached, held slot times out fast, oversized line is sentinel."""
import os, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac

REPO = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(REPO / ".build"))) / "jvm"
CP = [BUILD / n for n in ("compiler", "rts", "validator")]
FIXTURE = "tests/e2e/fixtures/upstream-cgrun004/Main.jstg.json"
MEMO_PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.Doc; import ghcjvm.compiler.opt.OptCtx;
import java.lang.reflect.Field; import java.nio.file.*; import java.util.*;
import java.util.concurrent.*;
public class W272MemoProbe {
  static long lf(String n) throws Exception { Field f = DocMemo.class.getDeclaredField(n); f.setAccessible(true); return f.getLong(null); }
  static Set<Doc> race(int n, java.util.function.Supplier<Doc> s) throws Exception {
    var ready = new CountDownLatch(n); var go = new CountDownLatch(1);
    Set<Doc> out = Collections.newSetFromMap(new IdentityHashMap<>());
    List<Thread> ts = new ArrayList<>();
    for (int i = 0; i < n; i++) ts.add(new Thread(() -> { ready.countDown();
      try { go.await(); Doc d = s.get(); synchronized (out) { out.add(d); } } catch (Exception e) { throw new RuntimeException(e); } }));
    ts.forEach(Thread::start); ready.await(); go.countDown(); for (var t : ts) t.join();
    return out; }
  public static void main(String[] a) throws Exception {
    byte[] fx = Files.readAllBytes(Path.of(a[0]));
    String text = new String(fx, java.nio.charset.StandardCharsets.UTF_8);
    int at = text.indexOf("\"Main\"") + 5;
    byte[] big = (text.substring(0, at) + "x".repeat(8 * 1024 * 1024) + text.substring(at)).getBytes(java.nio.charset.StandardCharsets.UTF_8);
    Set<Doc> parsed = race(6, () -> { try { return DocMemo.parse(big); } catch (Exception e) { throw new RuntimeException(e); } });
    Doc first = DocMemo.parse(fx);
    boolean seqSame = DocMemo.parse(fx) == first;
    String hash = DocMemo.hashOf(fx);
    Set<Doc> opts = race(6, () -> DocMemo.optimize(first, hash, "default", new OptCtx(false, 4)));
    boolean optHit = DocMemo.optimize(first, hash, "default", new OptCtx(false, 4)) == opts.iterator().next();
    int refused = 0; for (int i = 0; i < 4; i++) { try { DocMemo.parse(new byte[] {'n', 'o'}); } catch (ghcjvm.rts.Json.Refused e) { refused++; } }
    int bogus = 0; for (int i = 0; i < 2; i++) { try { DocMemo.optimize(first, hash, "bogus-spec", new OptCtx(false, 4)); } catch (IllegalArgumentException e) { bogus++; } }
    String bigHash = DocMemo.hashOf(big); Doc bigDoc = DocMemo.parse(big);
    for (int i = 0; i < 40; i++) DocMemo.optimize(bigDoc, bigHash, "", new OptCtx(false, i));
    Field f = DocMemo.class.getDeclaredField("OPTIMIZED"); f.setAccessible(true);
    System.out.println("parseDistinct=" + parsed.size() + " seqSame=" + seqSame + " optDistinct=" + opts.size()
      + " optHit=" + optHit + " refused=" + refused + " bogus=" + bogus
      + " optBytes=" + lf("OPTIMIZED_BYTES_RETAINED") + " optCap=" + lf("OPTIMIZED_BYTE_CAP")
      + " optEntries=" + ((Map<?, ?>) f.get(null)).size());
  }
}
'''
WORKER_PROBE = r'''
package ghcjvm.compiler.driver;
import java.io.*;
public class W272WorkerProbe {
  public static void main(String[] a) throws Exception {
    boolean held = ResidentSourceWorker.awaitCompileSlot(1000);
    long t0 = System.nanoTime(); boolean[] got = {true};
    Thread t = new Thread(() -> { try { got[0] = ResidentSourceWorker.awaitCompileSlot(60); } catch (Exception e) { throw new RuntimeException(e); } });
    t.start(); t.join(5000); long waitedMs = (System.nanoTime() - t0) / 1_000_000;
    ResidentSourceWorker.releaseCompileSlot();
    boolean after = ResidentSourceWorker.awaitCompileSlot(1000); ResidentSourceWorker.releaseCompileSlot();
    var r = new BufferedReader(new StringReader("abc\n\nxyz"));
    String l1 = ResidentSourceWorker.readRequestLine(r), l2 = ResidentSourceWorker.readRequestLine(r), l3 = ResidentSourceWorker.readRequestLine(r), eof = ResidentSourceWorker.readRequestLine(r);
    String huge = "a".repeat(ResidentSourceWorker.MAX_REQUEST_LINE_CHARS + 5) + "\nnext\n";
    var r2 = new BufferedReader(new StringReader(huge));
    String over = ResidentSourceWorker.readRequestLine(r2), next = ResidentSourceWorker.readRequestLine(r2);
    System.out.println("slot held=" + held + " contended=" + got[0] + " waitedMs<5000=" + (waitedMs < 5000)
      + " after=" + after + " lines=" + l1 + "/" + l2 + "/" + l3 + "/" + eof
      + " over=" + ResidentSourceWorker.OVERSIZED_REQUEST_LINE.equals(over) + " next=" + next
      + " timeout=" + ResidentSourceWorker.DEFAULT_TIMEOUT_MS + "/" + ResidentSourceWorker.MAX_TIMEOUT_MS);
  }
}
'''


def _fixture_bytes():
    p = REPO / FIXTURE
    return p.read_bytes() if p.is_file() else subprocess.run(
        ["git", "-C", str(REPO), "show", "HEAD:" + FIXTURE], capture_output=True, timeout=60).stdout


def _run(src_text, pkgdir, name, main, args=()):
    with tempfile.TemporaryDirectory(prefix="w272-") as td:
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
        if not all(p.exists() for p in CP): self.skipTest("built compiler classes missing")

    def test_regression_singleflight_and_optimized_byte_bound(self):
        self._require()
        fx = _fixture_bytes()
        if not fx:
            self.skipTest("fixture unavailable")
        with tempfile.TemporaryDirectory(prefix="w272-") as td:
            p = Path(td) / "Main.jstg.json"; p.write_bytes(fx)
            run = _run(MEMO_PROBE, "ghcjvm/compiler", "W272MemoProbe", "ghcjvm.compiler.W272MemoProbe", (str(p),))
        self.assertEqual(run.returncode, 0, run.stderr[-3000:] + run.stdout[-1000:])
        kv = _kv(run.stdout)
        self.assertEqual(kv["parseDistinct"], "1"); self.assertEqual(kv["optDistinct"], "1")
        self.assertEqual((kv["seqSame"], kv["optHit"]), ("true", "true"))
        self.assertLessEqual(int(kv["optBytes"]), int(kv["optCap"]))
        self.assertLess(int(kv["optEntries"]), 40); self.assertGreaterEqual(int(kv["optEntries"]), 1)
    def test_negative_refusals_uncached_and_worker_bounds(self):
        self._require()
        fx = _fixture_bytes()
        if not fx:
            self.skipTest("fixture unavailable")
        with tempfile.TemporaryDirectory(prefix="w272-") as td:
            p = Path(td) / "Main.jstg.json"; p.write_bytes(fx)
            run = _run(MEMO_PROBE, "ghcjvm/compiler", "W272MemoProbe", "ghcjvm.compiler.W272MemoProbe", (str(p),))
        self.assertEqual(run.returncode, 0, run.stderr[-3000:])
        kv = _kv(run.stdout); self.assertEqual((kv["refused"], kv["bogus"]), ("4", "2"))
        run = _run(WORKER_PROBE, "ghcjvm/compiler/driver", "W272WorkerProbe", "ghcjvm.compiler.driver.W272WorkerProbe")
        self.assertEqual(run.returncode, 0, run.stderr[-3000:] + run.stdout[-1000:])
        self.assertIn("slot held=true contended=false waitedMs<5000=true after=true", run.stdout)
        self.assertIn("lines=abc//xyz/null", run.stdout)
        self.assertIn("over=true next=next timeout=600000/600000", run.stdout)
    def test_positive_source_ties_bounds_to_pipeline(self):
        worker = (REPO / "jvm/compiler/src/ghcjvm/compiler/driver/ResidentSourceWorker.java").read_text(encoding="utf-8")
        memo = (REPO / "jvm/compiler/src/ghcjvm/compiler/DocMemo.java").read_text(encoding="utf-8")
        self.assertGreaterEqual(worker.count("awaitCompileSlot"), 2); self.assertGreaterEqual(worker.count("readRequestLine"), 3)
        self.assertIn("PARSE_INFLIGHT", memo); self.assertIn("OPTIMIZED_BYTE_CAP", memo); self.assertIn("evictOptimizedLocked", memo)


if __name__ == "__main__":
    unittest.main()
