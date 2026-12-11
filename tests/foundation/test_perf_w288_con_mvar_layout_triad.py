#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w288-e10: Con fixed-accessor devirt + MVar CAS-first try-put.
Regression: ref0/ref1/word0 were final delegators to virtual ref(i)/word(i)
switches (two dispatches + tableswitch); multi-cap try-put paid getAcquire+CAS
on every hit. Fix: per-shape direct-field overrides (identical cold refusals),
fused single-carrier probe, CAS-first try-put lanes (miss-only classify).
INV-RTS-004 unchanged: final-field freeze, acquire/CAS/release pairings kept.
Positive: shape accessors/tags agree with generic, uncontended put/take/try
exact, null payload, cross-thread CAS ping-pong. Negative: missing-field
refusals (exact messages), full/empty try fails, traced-cell slow lines."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / ".build" / "jvm" / "rts"; SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
JAVA = r'''
package ghcjvm.rts;
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.*;
import java.util.concurrent.atomic.*;
public final class W288Probe {
  static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w288: " : "FAIL ") + n); if (!b) bad.add(n); }
  static int len(Class<?> cls, String name) throws Exception {
    try (var in = cls.getResourceAsStream("/" + cls.getName().replace('.', '/') + ".class")) {
      for (var m : ClassFile.of().parse(in.readAllBytes()).methods())
        if (m.methodName().stringValue().equals(name) && m.code().isPresent()
            && m.code().get() instanceof CodeAttribute a) return a.codeLength(); }
    return -1; }
  static Info info(String n, int tag, byte... reps) { return Info.constructor(n, tag, reps); }
  static String failMsg(Runnable r) {
    try { r.run(); return "<no-throw>"; } catch (IndexOutOfBoundsException e) { return e.getMessage(); } }
  static Fiber fiber(long fuel) { return new Fiber(fuel, 1 << 16, false); }
  public static void main(String[] a) throws Exception {
    List<String> bad = new ArrayList<>();
    for (String m : new String[] {"put", "take", "tryPut", "tryTake", "tryPutSyncFast", "tryTakeSyncFast"})
      ok(bad, "budget-" + m, len(MVar.class, m) <= 260);
    for (Class<?> c : new Class<?>[] {Con.C0.class, Con.W1.class, Con.R1.class, Con.R2.class, Con.W1R2.class, Con.ConN.class})
      ok(bad, "devirt-" + c.getSimpleName(), len(c, "ref0") > 0 && len(c, "ref0") <= 20 && len(c, "word0") <= 20);
    Con.W1 w1 = new Con.W1(info("I#", 7, Abi.REP_INT), 42L);
    ok(bad, "p-w1", w1.word0() == 42L && w1.tag() == 7 && w1.tag == 7);
    Con.R1 r1 = new Con.R1(info("Just", 1, Abi.REP_REF), "a");
    ok(bad, "p-r1-tagchase", r1.ref0().equals("a") && r1.tag() == 1 && r1.ref(0).equals(r1.ref0()));
    Con.R2 r2 = new Con.R2(info("Pair", 3, Abi.REP_REF, Abi.REP_REF), "x", "y");
    ok(bad, "p-r2", r2.ref0().equals("x") && r2.ref1().equals("y") && r2.tag == 3 && r2.refCount() == 2);
    Con.W1R2 m = new Con.W1R2(info("Bin", 2, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF), 9L, "l", "r");
    ok(bad, "p-w1r2", m.word0() == 9L && m.ref0().equals("l") && m.ref1().equals("r") && m.tag() == 2);
    Con.W2R2 m2 = new Con.W2R2(info("Q", 4, Abi.REP_INT, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF), 1L, 2L, "p", "q");
    Con.R3 r3 = new Con.R3(info("T3", 5, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF), "a", "b", "c");
    Con.ConN cn = new Con.ConN(info("N", 6, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF), new long[] {9L}, new Object[] {"x", "y"});
    ok(bad, "p-mixed", m2.word0() == 1L && m2.ref1().equals("q") && r3.ref1().equals("b")
        && cn.word0() == 9L && cn.ref0().equals("x") && cn.ref1().equals("y") && cn.tag() == 6);
    ok(bad, "n-c0-ref0", failMsg(() -> new Con.C0(info("Unit", 0)).ref0()).equals("C0 carries no reference field 0"));
    ok(bad, "n-w1-ref1", failMsg(() -> w1.ref1()).equals("W1 carries no reference field 1"));
    ok(bad, "n-r1-word0", failMsg(() -> r1.word0()).equals("R1 carries no word field 0"));
    ok(bad, "n-cn-empty", failMsg(() -> new Con.ConN(info("E", 0), null, null).ref0()) != null
        && failMsg(() -> new Con.ConN(info("E", 0), null, null).ref0()).startsWith("Index"));
    Fiber f = fiber(1_000_000_000L); MVar mv = new MVar();
    ok(bad, "p-sync-put-take", mv.tryPutSyncFast(f, "v1") && mv.tryReadSyncFast(f).equals("v1")
        && mv.tryTakeSyncFast(f).equals("v1"));
    ok(bad, "n-sync-full-empty", mv.tryPutSyncFast(f, "x") && !mv.tryPutSyncFast(f, "y")
        && mv.tryTakeSyncFast(f).equals("x") && mv.tryTakeSyncFast(f) == MVar.FAST_MISS);
    f.r[1] = "v2";
    ok(bad, "p-frame-put-take", mv.put(f) == Abi.CONTINUE && mv.take(f) == Abi.CONTINUE
        && f.r[0].equals("v2") && f.r[1] == null);
    f.r[1] = "v3"; boolean tp1 = mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1;
    f.r[1] = "zz"; boolean tp0 = mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 0;
    boolean tt1 = mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1 && f.r[0].equals("v3");
    boolean tt0 = mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0;
    ok(bad, "p-frame-try", tp1 && tp0 && tt1 && tt0);
    ok(bad, "p-try-put-direct", mv.tryPutDirect(f, "v4") == 1L && mv.tryPutDirect(f, "v5") == 0L
        && mv.tryTakeSyncFast(f).equals("v4"));
    ok(bad, "p-null-payload", mv.tryPutSyncFast(f, null) && mv.tryTakeSyncFast(f) == null
        && mv.tryTakeSyncFast(f) == MVar.FAST_MISS);
    List<String> trace = new ArrayList<>(); MVar tm = new MVar(trace); f.r[1] = "t";
    tm.put(f); Object got = null; tm.take(f); got = f.r[0];
    ok(bad, "p-traced-slow", got.equals("t") && trace.contains("mvar-put") && trace.contains("mvar-take"));
    MVar ping = new MVar(); AtomicBoolean failed = new AtomicBoolean(); AtomicLong sum = new AtomicLong();
    Thread prod = Thread.ofPlatform().start(() -> { Fiber pf = fiber(1L << 50);
      for (int k = 0; k < 2000 && !failed.get(); k++) { long spins = 0;
        while (!ping.tryPutSyncFast(pf, k)) { if (++spins > 4_000_000L) { failed.set(true); break; } Thread.onSpinWait(); } } });
    Thread cons = Thread.ofPlatform().start(() -> { Fiber cf = fiber(1L << 50);
      for (int k = 0; k < 2000 && !failed.get(); k++) { long spins = 0;
        while (true) { Object v = ping.tryTakeSyncFast(cf);
          if (v != MVar.FAST_MISS) { if (!v.equals(k)) failed.set(true); sum.addAndGet((Integer) v); break; }
          if (++spins > 4_000_000L) { failed.set(true); break; } Thread.onSpinWait(); } } });
    prod.join(120_000); cons.join(120_000);
    ok(bad, "p-cross-thread-cas", !failed.get() && !prod.isAlive() && !cons.isAlive() && sum.get() == 1999L * 2000 / 2);
    System.out.println(bad.isEmpty() ? "w288 all cases passed" : "w288 FAILURES " + bad);
    if (!bad.isEmpty()) throw new AssertionError(bad.toString());
  }
}
'''
class W288Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS / "ghcjvm/rts/MVar.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = Path(__import__("tempfile").mkdtemp(prefix="w288-"))
        cls.addClassCleanup(lambda: shutil.rmtree(cls.tmp, ignore_errors=True))
        src = cls.tmp / "W288Probe.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])
    def test_regression_structure(self) -> None:
        c = (SRC / "Con.java").read_text(encoding="utf-8"); m = (SRC / "MVar.java").read_text(encoding="utf-8")
        self.assertIn("Note [W288 Con Fixed-Accessor Devirtualization]", c)
        self.assertNotIn("public final Object ref0()", c)
        self.assertEqual(c.count("public Object ref0()"), 25); self.assertEqual(c.count("public Object ref1()"), 25)
        self.assertEqual(c.count("public long word0()"), 25)
        self.assertIn("Note [W288 Fused Carrier Probe and CAS-First Try-Put]", m)
        self.assertIn("c.carrierOpaque() == self", m); self.assertNotIn("c.isCurrentCarrierOpaque()", m)
        self.assertGreaterEqual(m.count("STATE.compareAndSet(this, EMPTY, ev)"), 2)
        seg = m[m.index("public boolean tryPutSyncFast"):m.index("tryPutSyncSlow(ev, hint);")]
        self.assertLess(seg.index("STATE.compareAndSet(this, EMPTY, ev)"), seg.index("STATE.getAcquire(this)"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-cp", f"{self.cp}:{RTS}", "ghcjvm.rts.W288Probe"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for s in ("ok w288: p-w1", "ok w288: p-r2", "ok w288: p-sync-put-take", "ok w288: p-frame-try",
                  "ok w288: p-null-payload", "ok w288: p-traced-slow", "ok w288: p-cross-thread-cas",
                  "ok w288: n-c0-ref0", "ok w288: n-sync-full-empty", "w288 all cases passed"):
            self.assertIn(s, p.stdout)
if __name__ == "__main__": unittest.main()
