# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: TIMEOUT_99 + bounded memory (w271-s4c).

Regression: worker default 60s fired rc124 on large compiles
(TIMEOUT_99, e.g. T13704b/T15646) below the adapter's 600s; capture
grew unbounded (one hung compile OOM-killed the shared JVM); DocMemo
retained 512+512 documents by count only; runner applied -Xmx4g
only after pre-warm subprocesses ran.
(+): 600s bounds, capped capture, byte-bounded memo, -Xmx4g early.
(-): over-cap/zero timeouts rc2, malformed docs refuse uncached,
bad runner heap refuses, unset heap takes -Xmx4g."""
import importlib.util, json, os, subprocess, tempfile, types, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac

REPO = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(REPO / ".build"))) / "jvm"
CP = [BUILD / n for n in ("compiler", "rts", "validator")]
FIXTURE = "tests/e2e/fixtures/upstream-cgrun004/Main.jstg.json"
_spec = importlib.util.spec_from_file_location("run_upstream_runtests", REPO / "scripts/run_upstream_runtests.py")
RUNNER = importlib.util.module_from_spec(_spec); _spec.loader.exec_module(RUNNER)
DRIVER_PROBE = r'''
package ghcjvm.compiler.driver;
public class W271GuardProbe {
  public static void main(String[] a) throws Exception {
    var cap = new ResidentSourceWorker.BoundedCapture();
    byte[] big = new byte[(int) ResidentSourceWorker.MAX_CAPTURE_BYTES + 1000];
    java.util.Arrays.fill(big, (byte) 'a'); cap.write(big);
    System.out.println("cap retained=" + cap.size() + " trunc=" + cap.truncated()
        + " tail=" + cap.text().contains("[truncated]"));
    var small = new ResidentSourceWorker.BoundedCapture();
    small.write("héllo".getBytes(java.nio.charset.StandardCharsets.UTF_8));
    System.out.println("small retained=" + small.size() + " trunc=" + small.truncated() + " text=" + small.text());
    System.out.println("timeouts default=" + ResidentSourceWorker.DEFAULT_TIMEOUT_MS
        + " max=" + ResidentSourceWorker.MAX_TIMEOUT_MS);
  }
}
'''
DOC_PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.Doc; import java.lang.reflect.Field; import java.nio.file.*; import java.util.Map;
public class W271MemoProbe {
  static long lf(String n) throws Exception { Field f = DocMemo.class.getDeclaredField(n); f.setAccessible(true); return f.getLong(null); }
  public static void main(String[] a) throws Exception {
    byte[] fx = Files.readAllBytes(Path.of(a[0]));
    Doc first = DocMemo.parse(fx); boolean same = DocMemo.parse(fx) == first;
    long before = lf("PARSED_BYTES_RETAINED"); boolean refused = false;
    try { DocMemo.parse(new byte[] {'n', 'o'}); } catch (ghcjvm.rts.Json.Refused e) { refused = true; }
    long after = lf("PARSED_BYTES_RETAINED");
    String text = new String(fx, java.nio.charset.StandardCharsets.UTF_8);
    int at = text.indexOf("\"Main\"") + 5;
    for (int i = 1; i <= 36; i++) {
      String v = text.substring(0, at) + "x".repeat(i * 8 * 1024 * 1024) + text.substring(at);
      DocMemo.parse(v.getBytes(java.nio.charset.StandardCharsets.UTF_8));
    }
    Field f = DocMemo.class.getDeclaredField("PARSED"); f.setAccessible(true);
    System.out.println("memo same=" + same + " refused=" + refused + " r1=" + before + " r2=" + after
        + " bytes=" + lf("PARSED_BYTES_RETAINED") + " cap=" + lf("PARSED_BYTE_CAP")
        + " entries=" + ((Map<?, ?>) f.get(null)).size() + " entryCap=" + lf("CAP"));
  }
}
'''


def _env():
    return {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}


def _fixture_bytes():
    p = REPO / FIXTURE
    if p.is_file():
        return p.read_bytes()
    out = subprocess.run(["git", "-C", str(REPO), "show", "HEAD:" + FIXTURE], capture_output=True, timeout=60)
    return out.stdout if out.returncode == 0 and out.stdout else b""


def _run_probe(src_text, pkgdir, main, args=()):
    with tempfile.TemporaryDirectory(prefix="w271g-") as td:
        pkg = Path(td) / pkgdir; pkg.mkdir(parents=True)
        src = pkg / ("W271GuardProbe.java" if "Guard" in src_text else "W271MemoProbe.java")
        src.write_text(src_text, encoding="utf-8")
        classes = cached_javac([src], classpath=CP)
        return subprocess.run(["java", "-cp", os.pathsep.join([str(classes), *map(str, CP)]), main, *args], env=_env(), capture_output=True, text=True, timeout=300)


class TriadTest(unittest.TestCase):
    def test_worker_capture_and_timeout_bounds(self):
        if not all(p.exists() for p in CP):
            self.skipTest("built compiler classes missing")
        run = _run_probe(DRIVER_PROBE, "ghcjvm/compiler/driver", "ghcjvm.compiler.driver.W271GuardProbe")
        self.assertEqual(run.returncode, 0, run.stderr[-3000:])
        self.assertIn("trunc=true tail=true", run.stdout)
        self.assertIn("small retained=6 trunc=false text=héllo", run.stdout)
        self.assertIn("timeouts default=600000 max=600000", run.stdout)
        retained = int(next(ln for ln in run.stdout.splitlines() if ln.startswith("cap ")).split("retained=")[1].split()[0])
        self.assertLessEqual(retained, 8 * 1024 * 1024 + 64)

    def test_worker_refuses_out_of_bound_timeouts(self):
        if not all(p.exists() for p in CP):
            self.skipTest("built compiler classes missing")
        with tempfile.TemporaryDirectory(prefix="w271g-") as td:
            reqs = [{"id": i, "argv": ["M.hs"], "cwd": td, "timeout_ms": t} for i, t in (("over", 600001), ("zero", 0), ("neg", -5))]
            proc = subprocess.run(["java", "-cp", os.pathsep.join(map(str, CP)), "ghcjvm.compiler.driver.ResidentSourceWorker"], env=_env(), input="".join(json.dumps(r) + "\n" for r in reqs), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            resps = [json.loads(ln) for ln in proc.stdout.splitlines() if ln.strip()]
            self.assertEqual([r["rc"] for r in resps], [2, 2, 2])

    def test_docmemo_byte_bounded_eviction(self):
        if not all(p.exists() for p in CP):
            self.skipTest("built compiler classes missing")
        with tempfile.TemporaryDirectory(prefix="w271m-") as td:
            fx = Path(td) / "Main.jstg.json"; fx.write_bytes(_fixture_bytes())
            if not fx.stat().st_size:
                self.skipTest("fixture unavailable")
            run = _run_probe(DOC_PROBE, "ghcjvm/compiler", "ghcjvm.compiler.W271MemoProbe", (str(fx),))
            self.assertEqual(run.returncode, 0, run.stderr[-3000:])
            kv = dict(t.split("=", 1) for t in run.stdout.split() if "=" in t)
            self.assertEqual((kv["same"], kv["refused"], kv["r1"] == kv["r2"]), ("true", "true", True))
            self.assertLessEqual(int(kv["bytes"]), int(kv["cap"]))
            self.assertLessEqual(int(kv["entries"]), int(kv["entryCap"]))
            self.assertLessEqual(int(kv["entryCap"]), 256)

    def test_runner_xmx4g_propagation_and_refusals(self):
        env = {"GHC_JVM_WORKER_CLASSPATH": os.pathsep.join(map(str, CP))}
        argv, _ = RUNNER._resident_worker_spawn_argv(env, Path("/usr/bin/java"))
        self.assertIn("-Xmx4g", argv)
        env["GHC_JVM_RUNNER_HEAP"] = "-Xmx2g"
        argv, _ = RUNNER._resident_worker_spawn_argv(env, Path("/usr/bin/java"))
        self.assertIn("-Xmx2g", argv)
        env["GHC_JVM_RUNNER_HEAP"] = "-Xmx2g --bogus"
        argv, _ = RUNNER._resident_worker_spawn_argv(env, Path("/usr/bin/java"))
        self.assertIsNone(argv)
        worker, out_env = RUNNER.maybe_start_resident_worker(types.SimpleNamespace(target="stock"), {})
        self.assertIsNone(worker); self.assertEqual(out_env[RUNNER.RUNNER_JVM_HEAP_ENV], "-Xmx4g")
        self.assertEqual(RUNNER._resident_request_wait_s({}), 630.0)
        self.assertEqual(RUNNER._resident_request_wait_s({"timeout_ms": 1000}), 31.0)
        self.assertEqual(RUNNER._resident_request_wait_s({"timeout_ms": 10**12}), 630.0)
        self.assertEqual(RUNNER._resident_request_wait_s({"timeout_ms": "x"}), 630.0)
        src = (REPO / "scripts/run_upstream_runtests.py").read_text(encoding="utf-8")
        self.assertLess(src.index("_with_runner_heap_default(env)"), src.index("prewarm_ghc_config(top, recipe_test_hc"))


if __name__ == "__main__":
    unittest.main()
