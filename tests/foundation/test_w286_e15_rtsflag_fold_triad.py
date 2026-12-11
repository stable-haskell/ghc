#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-e15: dead/always-on RTS flag lookups folded.

Regression: isProfilingEnabled/isXcEnabled were plain volatile reads paid
by every ProfReportEmitter/CostCentreStack probe in non-profiling runs
(always-off steady state); RtsFlags re-read four System properties and
re-armed the eventlog gate on every applyLaunchProperties/-l call, and
its four flags were four separate volatile words (torn intermediate
states visible across getters).
Fix: profiling/xc gates become static-final MutableCallSite pairs
(folded to a constant while steady, single syncAll flip on toggle);
RtsFlags packs generations-independent booleans into one volatile word,
caches the one-shot launch-property snapshot (cleared by resetForTest,
never latched on refusal), and arms the eventlog gate only on the
false->true transition.
(+): folded invokers track toggles, resets restore defaults, bracket
parse and launch properties still apply. (-): malformed launch values
and unknown/null bracket tokens refuse without latching the snapshot."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
SRC = [RTS_SRC / "RtsFlags.java", RTS_SRC / "RtsSwitchPoints.java"]
RTS = ROOT / ".build/jvm/rts"
POS = ("pos-folded-invokers", "pos-rtsflags-parse", "pos-launch-props", "pos-profiling-reset")
NEG = ("neg-launch-malformed", "neg-parse-refusals", "neg-speculation-invalidate")
REG = ("reg-profiling-folded-toggle", "reg-launch-one-shot", "reg-packed-defaults")
JAVA = r"""package ghcjvm.rts;
import java.lang.invoke.MethodHandle;
import java.util.List;
public final class W286E15Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static boolean inv(MethodHandle h) { try { return (boolean) h.invokeExact(); } catch (Throwable t) { throw new AssertionError(t); } }
  static boolean refused(Runnable r) { try { r.run(); } catch (IllegalStateException e) { return String.valueOf(e.getMessage()).startsWith("REFUSED"); } return false; }
  static void props(String k, String v) { if (v == null) System.clearProperty(k); else System.setProperty(k, v); }
  static void clearProps() { for (String k : List.of("ghcjvm.rts.generations", "ghcjvm.rts.compactGc", "ghcjvm.rts.ringBell", "ghcjvm.rts.eventlog")) System.clearProperty(k); }
  public static void main(String[] x) {
    leg("reg-profiling-folded-toggle", () -> { RtsSwitchPoints.resetForTests();
      yes(!RtsSwitchPoints.isProfilingEnabled() && !inv(RtsSwitchPoints.mhProfilingEnabled()), "prof default on");
      RtsSwitchPoints.setProfilingEnabled(true);
      yes(RtsSwitchPoints.isProfilingEnabled() && inv(RtsSwitchPoints.mhProfilingEnabled()) && RtsSwitchPoints.isProfilingOrXcEnabled(), "prof arm not folded");
      RtsSwitchPoints.setProfilingEnabled(false);
      yes(!RtsSwitchPoints.isProfilingEnabled() && !inv(RtsSwitchPoints.mhProfilingEnabled()), "prof disarm not folded");
      RtsSwitchPoints.resetForTests(); });
    leg("reg-launch-one-shot", () -> { RtsFlags.resetForTest(); clearProps();
      props("ghcjvm.rts.generations", "5"); props("ghcjvm.rts.compactGc", "true");
      RtsFlags.applyLaunchProperties(); yes(RtsFlags.generations() == 5 && RtsFlags.compactGc(), "first apply");
      props("ghcjvm.rts.generations", "9"); props("ghcjvm.rts.compactGc", "false");
      RtsFlags.applyLaunchProperties(); // steady-state repeat: no property re-read
      yes(RtsFlags.generations() == 5 && RtsFlags.compactGc(), "one-shot re-read props gens=" + RtsFlags.generations());
      RtsFlags.resetForTest(); clearProps(); });
    leg("reg-packed-defaults", () -> { RtsFlags.resetForTest();
      yes(RtsFlags.generations() == 2 && !RtsFlags.compactGc() && !RtsFlags.ringBell() && RtsFlags.eventlogStyles().isEmpty(), "defaults");
      RtsFlags.parse(List.of("+RTS", "-lwt", "-RTS")); yes(RtsFlags.eventlogStyles().equals("wt"), "styles");
      RtsFlags.parse(List.of("+RTS", "-ls", "-RTS")); yes(RtsFlags.eventlogStyles().equals("s"), "styles update");
      RtsFlags.resetForTest(); });
    leg("pos-folded-invokers", () -> { RtsSwitchPoints.resetForTests();
      RtsSwitchPoints.setXcEnabled(true);
      yes(RtsSwitchPoints.isXcEnabled() && inv(RtsSwitchPoints.mhXcEnabled()) && RtsSwitchPoints.isProfilingOrXcEnabled(), "xc arm");
      yes(!RtsSwitchPoints.isProfilingEnabled() && inv(RtsSwitchPoints.mhSingleCapability()) == RtsSwitchPoints.isSingleCapability(), "agree");
      RtsSwitchPoints.resetForTests(); });
    leg("pos-rtsflags-parse", () -> { RtsFlags.resetForTest();
      List<String> prog = RtsFlags.parse(List.of("a", "+RTS", "-G3", "-c", "-B", "-RTS", "b"));
      yes(prog.equals(List.of("a", "b")) && RtsFlags.generations() == 3 && RtsFlags.compactGc() && RtsFlags.ringBell(), "parse " + prog);
      RtsFlags.resetForTest(); });
    leg("pos-launch-props", () -> { RtsFlags.resetForTest(); clearProps();
      props("ghcjvm.rts.generations", "4"); props("ghcjvm.rts.ringBell", "true"); props("ghcjvm.rts.eventlog", "true");
      RtsFlags.applyLaunchProperties();
      yes(RtsFlags.generations() == 4 && RtsFlags.ringBell() && !RtsFlags.compactGc(), "launch props");
      RtsFlags.resetForTest(); clearProps(); });
    leg("pos-profiling-reset", () -> { RtsSwitchPoints.setProfilingEnabled(true); RtsSwitchPoints.setXcEnabled(true);
      RtsSwitchPoints.resetForTests();
      yes(!RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled() && !RtsSwitchPoints.isProfilingOrXcEnabled(), "reset gates");
      yes(!inv(RtsSwitchPoints.mhProfilingEnabled()) && !inv(RtsSwitchPoints.mhXcEnabled()), "reset invokers"); });
    leg("neg-launch-malformed", () -> { RtsFlags.resetForTest(); clearProps(); props("ghcjvm.rts.generations", "0");
      yes(refused(RtsFlags::applyLaunchProperties), "gens 0 accepted");
      props("ghcjvm.rts.generations", "6"); RtsFlags.applyLaunchProperties(); // refusal must not latch
      yes(RtsFlags.generations() == 6, "retry after refusal");
      RtsFlags.resetForTest(); clearProps(); });
    leg("neg-parse-refusals", () -> { RtsFlags.resetForTest();
      yes(refused(() -> RtsFlags.parse(null)), "null args accepted");
      yes(refused(() -> RtsFlags.parse(List.of("+RTS", "-Z9"))), "unknown flag accepted");
      yes(refused(() -> RtsFlags.parse(List.of("+RTS", "-G0"))), "G0 accepted");
      RtsFlags.resetForTest(); });
    leg("neg-speculation-invalidate", () -> { RtsSwitchPoints.resetForTests();
      RtsSwitchPoints.invalidateNoPrompts();
      yes(!RtsSwitchPoints.isNoPrompts() && RtsSwitchPoints.isSingleCapability() && RtsSwitchPoints.isNoAsyncThrow(), "invalidate scope");
      RtsSwitchPoints.resetForTests(); yes(RtsSwitchPoints.isNoPrompts(), "reset restores"); });
    System.out.println(fails == 0 ? "W286E15 OK" : "W286E15 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        flags, sps = (p.read_text() for p in SRC)
        self.assertIn("MCS_PROFILING_ENABLED", sps); self.assertIn("MCS_XC_ENABLED", sps)
        self.assertIn("mhProfilingEnabled", sps); self.assertIn("isProfilingOrXcEnabled", sps)
        self.assertIn("launchPropertiesApplied", flags); self.assertIn("FLAG_COMPACT_GC", flags)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS / "ghcjvm/rts/RtsSwitchPoints.class"
        stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in SRC)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286e15-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W286E15Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{RTS}", "ghcjvm.rts.W286E15Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
