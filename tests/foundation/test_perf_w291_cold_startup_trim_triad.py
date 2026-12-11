#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w291-e12: cold JVM startup trim in JarMain,
AotWarmupMain, and StartupEvents.

Regression: every cold fork paid (a) ``StartupEvents.initEventLogging``
loading the whole ``TraceSink`` (ring deque, counters, lock) via an
unconditional ``setEnabled`` even on the no-``-l`` lane whose gate write
changes nothing, (b) the synthetic anonymous-class spin in the silent
trace list at ``StartupEvents`` class init, (c) two
``ghcjvm.startup.trace`` property scans per packaged launch (``main``
plus ``run``), and (d) a duplicated trace-scan copy in
``AotWarmupMain``. All verdicts and messages stay byte-identical.
Positive (+): event-gate toggle sequence, trace gates (both copies),
silent discard, timers attach, valid entry, BigNatOps round.
Negative (-): null-scheduler attach legs, silent index, bad entry
schema, and zero warmup rounds refuse as before.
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
public final class W291ColdStartupCheck {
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
    ok("w291.trace-gate", off && blank && on);
    ok("w291.aot-trace-gate", AotWarmupMain.startupTraceOn() == JarMain.startupTraceOn());
    boolean was = TraceSink.isEnabled();
    StartupEvents.initEventLogging(false);
    boolean stillOff = !TraceSink.isEnabled();
    StartupEvents.initEventLogging(true);
    boolean enabled = TraceSink.isEnabled();
    StartupEvents.initEventLogging(true);
    boolean idempotent = TraceSink.isEnabled();
    StartupEvents.initEventLogging(false);
    boolean disabled = !TraceSink.isEnabled();
    StartupEvents.initEventLogging(was);
    ok("w291.event-gate", stillOff && enabled && idempotent && disabled
        && TraceSink.isEnabled() == was);
    java.util.List<String> silent = StartupEvents.SILENT;
    boolean idx = false;
    try { silent.get(0); } catch (IndexOutOfBoundsException e) { idx = true; }
    ok("w291.silent-discard", !silent.add("x") && silent.size() == 0 && idx);
    Scheduler s = new Scheduler(1);
    try {
      ok("w291.attach-timers", StartupEvents.attachTimers(s) != null);
    } finally { s.shutdown(); }
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding"); id.put("module", ":Main"); id.put("name", "main");
    id.put("ns", "v"); id.put("unit", "main");
    Map<String, Object> rec = new HashMap<>();
    rec.put("schema", 1); rec.put("io", Boolean.TRUE);
    rec.put("declaring_module", "Main"); rec.put("entry", id);
    ok("w291.entry-valid", JarMain.checkEntryRecord(rec) == null);
    ok("w291.bignat-round", AotWarmupMain.trainBigNatOps(2) == 1);
    try { StartupEvents.attach(null); ok("w291.neg-attach", false); }
    catch (NullPointerException e) { ok("w291.neg-attach", "scheduler".equals(e.getMessage())); }
    catch (Exception e) { ok("w291.neg-attach", false); }
    ok("w291.neg-timers", "scheduler".equals(refused(() -> StartupEvents.attachTimers(null))));
    try { StartupEvents.attachNio(null); ok("w291.neg-nio", false); }
    catch (NullPointerException e) { ok("w291.neg-nio", "scheduler".equals(e.getMessage())); }
    catch (Exception e) { ok("w291.neg-nio", false); }
    Map<String, Object> bad = new HashMap<>(rec); bad.put("schema", 2);
    ok("w291.neg-entry", "schema must be 1".equals(JarMain.checkEntryRecord(bad)));
    ok("w291.neg-rounds", refused(() -> AotWarmupMain.trainBigNatOps(0)) != null);
    System.out.println("w291 all cases passed");
  }
}
"""


class W291ColdStartupTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/JarMain.class"
        stale = not cls_file.is_file() or any(
            s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9
            for s in (JAR, AOT, EVT))
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291e12-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W291ColdStartupCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_eager_shapes_gone(self) -> None:
        jar, aot, evt = (p.read_text(encoding="utf-8") for p in (JAR, AOT, EVT))
        self.assertIn("eventLoggingOn", evt)
        self.assertIn("class SilentTrace extends", evt)
        self.assertNotIn("new java.util.AbstractList<String>() {", evt)
        self.assertEqual(evt.count("recordsTrace() ? scheduler.trace : SILENT"), 2)
        self.assertIn("private static int run(String[] argv, boolean traceOn)", jar)
        self.assertIn("return run(argv, startupTraceOn());", jar)
        self.assertIn("new RunAction(argv, traceOn)", jar)
        self.assertIn("return JarMain.startupTraceOn();", aot)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W291ColdStartupCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w291.trace-gate", "ok w291.aot-trace-gate", "ok w291.event-gate",
                  "ok w291.silent-discard", "ok w291.attach-timers", "ok w291.entry-valid",
                  "ok w291.bignat-round", "ok w291.neg-attach", "ok w291.neg-timers",
                  "ok w291.neg-nio", "ok w291.neg-entry", "ok w291.neg-rounds",
                  "w291 all cases passed"):
            self.assertIn(m, p.stdout)


if __name__ == "__main__":
    unittest.main()
