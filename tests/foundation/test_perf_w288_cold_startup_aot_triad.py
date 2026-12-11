#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w288-e14: cold JVM startup trim in JarMain,
AotWarmupMain, and StartupEvents.

Regression: tracing was paid on every cold fork -- JarMain and
AotWarmupMain unconditionally initialized ``StartupTimings`` (enum +
label map + deque/enum-map allocations) even with the trace unset,
JarMain spun an invokedynamic lambda for ``guardTopLevel``, and
``StartupEvents.attachNio`` routed NIO events into the scheduler
trace list even on the silent production lane. All are now deferred
behind one property read / the silent branch with verdicts and
messages byte-identical. Positive (+): trace gate answers, silent
trace discards, timers attach, valid entry and BigNatOps round.
Negative (-): null-scheduler attach legs, silent-trace index, bad
entry schema, and zero warmup rounds refuse as before.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
JAR = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
AOT = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
EVT = ROOT / "jvm/rts/src/ghcjvm/rts/StartupEvents.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.util.HashMap;
import java.util.Map;
public final class W288ColdStartupCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static String refused(Runnable r) {
    try { r.run(); return "<none>"; } catch (RuntimeException e) { return e.getMessage(); }
  }
  public static void main(String[] a) {
    String prev = System.getProperty("ghcjvm.startup.trace");
    System.clearProperty("ghcjvm.startup.trace");
    boolean off = !JarMain.startupTraceOn();
    System.setProperty("ghcjvm.startup.trace", "  ");
    boolean blank = !JarMain.startupTraceOn();
    System.setProperty("ghcjvm.startup.trace", "x");
    boolean on = JarMain.startupTraceOn();
    if (prev == null) System.clearProperty("ghcjvm.startup.trace");
    else System.setProperty("ghcjvm.startup.trace", prev);
    ok("w288.trace-gate", off && blank && on);
    ok("w288.aot-trace-gate", !AotWarmupMain.startupTraceOn() == off);
    java.util.List<String> silent = StartupEvents.SILENT;
    boolean idx = false;
    try { silent.get(0); } catch (IndexOutOfBoundsException e) { idx = true; }
    ok("w288.silent-discard", !silent.add("x") && silent.size() == 0 && idx);
    Scheduler s = new Scheduler(1);
    try {
      ok("w288.attach-timers", StartupEvents.attachTimers(s) != null);
    } finally { s.shutdown(); }
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding"); id.put("module", ":Main"); id.put("name", "main");
    id.put("ns", "v"); id.put("unit", "main");
    Map<String, Object> rec = new HashMap<>();
    rec.put("schema", 1); rec.put("io", Boolean.TRUE);
    rec.put("declaring_module", "Main"); rec.put("entry", id);
    ok("w288.entry-valid", JarMain.checkEntryRecord(rec) == null);
    ok("w288.bignat-round", AotWarmupMain.trainBigNatOps(2) == 1);
    try { StartupEvents.attach(null); ok("w288.neg-attach", false); }
    catch (NullPointerException e) { ok("w288.neg-attach", "scheduler".equals(e.getMessage())); }
    catch (Exception e) { ok("w288.neg-attach", false); }
    ok("w288.neg-timers", "scheduler".equals(refused(() -> StartupEvents.attachTimers(null))));
    try { StartupEvents.attachNio(null); ok("w288.neg-nio", false); }
    catch (NullPointerException e) { ok("w288.neg-nio", "scheduler".equals(e.getMessage())); }
    catch (Exception e) { ok("w288.neg-nio", false); }
    Map<String, Object> bad = new HashMap<>(rec); bad.put("schema", 2);
    ok("w288.neg-entry", "schema must be 1".equals(JarMain.checkEntryRecord(bad)));
    ok("w288.neg-rounds", refused(() -> AotWarmupMain.trainBigNatOps(0)) != null);
    System.out.println("w288 all cases passed");
  }
}
"""


class W288ColdStartupTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/JarMain.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w288e14-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W288ColdStartupCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_eager_shapes_gone(self) -> None:
        jar, aot, evt = (p.read_text(encoding="utf-8") for p in (JAR, AOT, EVT))
        self.assertIn("startupTraceOn", jar)
        self.assertNotIn("guardTopLevel(() -> run(argv))", jar)
        self.assertIn("class RunAction implements Callable", jar)
        self.assertIn("startupTraceOn", aot)
        self.assertEqual(evt.count("recordsTrace() ? scheduler.trace : SILENT"), 2)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W288ColdStartupCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w288.trace-gate", "ok w288.aot-trace-gate", "ok w288.silent-discard",
                  "ok w288.attach-timers", "ok w288.entry-valid", "ok w288.bignat-round",
                  "ok w288.neg-attach", "ok w288.neg-timers", "ok w288.neg-nio",
                  "ok w288.neg-entry", "ok w288.neg-rounds", "w288 all cases passed"):
            self.assertIn(m, p.stdout)


if __name__ == "__main__":
    unittest.main()
