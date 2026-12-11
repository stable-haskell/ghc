#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w293-e04: hot emit helpers fit 35B, cold refusals outlined.

Regression: rewindSlots (37B)/local (40B) carried inline concat Failure over
Graal 35B, alloc read `next` twice, emitUnpackClosure rendered ownerPretty
eagerly (281B, refArg 83B). Fix: outline cold refusals, capture alloc slots
(30B), adopt ctx.requireMethodCode deferred budget, chain CodeBuilder calls.
(+): slot sequences, rewind reuse, local hit, zero owner renders under budget,
Tail emit delivers r[0..2]. (-): bad checkpoints/local/carrier/slot/arity and
over-budget refusals fail closed with pinned messages."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("Codegen.java", "CodegenCtx.java", "UnpackClosureFamily.java")]
POS = ("pos-alloc-fit", "pos-rewind-reuse", "pos-local-hit", "pos-ctx-deferred", "pos-emit-tail")
NEG = ("neg-rewind", "neg-local-miss", "neg-unpack-nonref", "neg-unpack-slot", "neg-unpack-shape", "neg-ctx-budget")
REG = ("reg-method-inline-fit", "reg-emit-trim", "reg-deferred-owner")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.reflect.*;
import java.util.*; import java.util.function.Consumer; import sun.misc.Unsafe;
public final class W293E04Check {
  static int fails; interface Throwing { void run() throws Exception; }
  static void leg(String n, Throwing r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Unsafe unsafe() throws Exception { Field f = Unsafe.class.getDeclaredField("theUnsafe"); f.setAccessible(true); return (Unsafe) f.get(null); }
  static Unsafe U;
  static Codegen.Method method(int next) throws Exception { Class<?> mc = Codegen.Method.class;
    Codegen.Method m = (Codegen.Method) U.allocateInstance(mc); U.putInt(m, U.objectFieldOffset(mc.getDeclaredField("next")), next); return m; }
  static int clen(Class<?> c, String name) throws Exception {
    byte[] b; try (var in = c.getResourceAsStream("/" + c.getName().replace('.', '/') + ".class")) { b = in.readAllBytes(); }
    for (var e : ClassFile.of().parse(b)) if (e instanceof MethodModel mm && mm.methodName().equalsString(name)) {
      int n = 0; for (var ce : mm.code().orElseThrow()) if (ce instanceof Instruction ins) n += ins.sizeInBytes(); return n; }
    return -1; }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static final class StubCtx implements CodegenCtx {
    int ownerCalls; Codegen.Val val; List<Codegen.Val> delivered;
    public Codegen.Val argVal(Arg a, Codegen.Method m) { return val; }
    public void pushReturnFrameIfNeeded(Codegen.Cont k, Codegen.Method m) {}
    public void enterNullary(int s, Codegen.Method m) {}
    public Consumer<CodeBuilder> infoLoad(int label) { return null; }
    public int catchHandlerTrampoline() { return 0; } public int catchPopFrame(List<Rep> incoming) { return 0; }
    public void deliver(List<Codegen.Val> vals, Codegen.Cont k, Codegen.Method m) { delivered = vals; m.cb.iconst_0().ireturn(); }
    public String ownerPretty(String fallback) { ownerCalls++; return "OWNER<" + fallback + ">"; }
    public Set<Ident> freeCont(Codegen.Cont k, Codegen.Method m) { return Set.of(); }
    public int[] laneCountsOfIdents(List<Ident> ids, Codegen.Method m) { return new int[2]; }
    public void load(Codegen.Val v, CodeBuilder cb) {}
    public int dataToTagReturnBlock(String n, Codegen.Cont k, List<Ident> s, Codegen.Method m) { return 0; }
    public void emitTagToEnum(OpE op, Codegen.Cont k, Codegen.Method m) {} }
  static OpE op(List<Arg> a, List<Rep> r) { return new OpE(new Op("primop", "unpackClosure#", null, null, null, null, null), a, r, null); }
  static List<Rep> three() { return List.of(Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED); }
  static Method emitM() throws Exception { var m = UnpackClosureFamily.class.getDeclaredMethod("emitUnpackClosure", OpE.class, Codegen.Cont.class, Codegen.Method.class, CodegenCtx.class); m.setAccessible(true); return m; }
  static String emitFail(OpE op, StubCtx ctx) throws Exception {
    try { emitM().invoke(null, op, new Codegen.Tail(), method(2), ctx); return "none"; }
    catch (InvocationTargetException e) { return e.getCause() instanceof Codegen.Failure f ? f.getMessage() : "wrong:" + e.getCause(); } }
  public static void main(String[] x) throws Exception {
    U = unsafe(); Codegen.Method m = method(2);
    leg("reg-method-inline-fit", () -> { int rw = clen(Codegen.Method.class, "rewindSlots"), lc = clen(Codegen.Method.class, "local");
      yes(rw > 0 && rw <= 35, "rewindSlots len=" + rw); yes(lc > 0 && lc <= 35, "local len=" + lc); });
    leg("reg-emit-trim", () -> { int e = clen(UnpackClosureFamily.class, "emitUnpackClosure"), r = clen(UnpackClosureFamily.class, "refArg");
      yes(e > 0 && e <= 250, "emit len=" + e); yes(r > 0 && r <= 75, "refArg len=" + r); });
    leg("pos-alloc-fit", () -> { yes(clen(Codegen.Method.class, "alloc") <= 35 && clen(Codegen.Method.class, "allocLane") <= 35, "alloc fit");
      Codegen.Method a = method(2);
      yes(a.alloc(true).slot() == 2 && a.alloc(false).slot() == 3, "alloc slots"); // next: 2 ->3(ref) ->5(wide)
      yes(a.allocLane(Rep.FLOAT).slot() == 5 && a.allocLane(Rep.INT64).slot() == 6 && a.allocLane(Rep.LIFTED).slot() == 8, "lane slots"); });
    leg("pos-rewind-reuse", () -> { Codegen.Method a = method(2); a.alloc(false);
      int cp = a.slotCheckpoint(); yes(cp == 4, "cp=" + cp); a.alloc(false); a.rewindSlots(cp);
      yes(a.alloc(false).slot() == 4 && a.slotCheckpoint() == 6, "reuse"); });
    leg("pos-local-hit", () -> { Codegen.Method a = method(2); Codegen.Local l = new Codegen.Local(7, true);
      U.putObject(a, U.objectFieldOffset(Codegen.Method.class.getDeclaredField("locals")), new HashMap<>(Map.of(id("x").key(), l))); yes(a.local(id("x")) == l, "hit"); });
    leg("pos-ctx-deferred", () -> { StubCtx s = new StubCtx();
      try { s.requireMethodCode("unpackClosure#", 192); } catch (Codegen.Failure e) { throw new AssertionError(e); } yes(s.ownerCalls == 0, "owner rendered under budget"); });
    leg("pos-emit-tail", () -> { StubCtx s = new StubCtx(); s.val = new Codegen.Val(new Codegen.Local(1, true), null);
      Codegen.Method a = method(2); byte[] bytes = ClassFile.of().build(ClassDesc.of("w293e04.Emit"),
        clb -> clb.withMethodBody("f", MethodTypeDesc.of(ConstantDescs.CD_int, Codegen.CD_FIBER), ClassFile.ACC_PUBLIC, cb -> {
          try { U.putObject(a, U.objectFieldOffset(Codegen.Method.class.getDeclaredField("cb")), cb); emitM().invoke(null, op(List.of(new VarArg(id("c"))), three()), new Codegen.Tail(), a, s); }
          catch (Exception ex) { throw new RuntimeException(ex); } }));
      yes(bytes.length > 0 && s.delivered != null && s.delivered.size() == 3, "delivered=" + s.delivered);
      yes(s.delivered.get(0).local().slot() == 2 && s.delivered.get(1).local().slot() == 3 && s.delivered.get(2).local().slot() == 4, "slots");
      yes(s.ownerCalls == 0, "owner rendered"); });
    leg("reg-deferred-owner", () -> { StubCtx s = new StubCtx(); String msg = emitFail(op(List.of(), three()), s);
      yes(msg.contains("expects one argument") && s.ownerCalls == 0, "msg=" + msg + " owner=" + s.ownerCalls); });
    leg("neg-rewind", () -> { Codegen.Method a = method(6); String lo = "", hi = "";
      try { a.rewindSlots(1); } catch (Codegen.Failure e) { lo = e.getMessage(); }
      try { a.rewindSlots(9); } catch (Codegen.Failure e) { hi = e.getMessage(); }
      yes(lo.equals("slot checkpoint 1 outside [2, 6]") && hi.equals("slot checkpoint 9 outside [2, 6]") && a.slotCheckpoint() == 6, lo + "|" + hi); });
    leg("neg-local-miss", () -> { Codegen.Method a = method(2);
      U.putObject(a, U.objectFieldOffset(Codegen.Method.class.getDeclaredField("locals")), new HashMap<>()); String msg = "";
      try { a.local(id("ghost")); } catch (Codegen.Failure e) { msg = e.getMessage(); }
      yes(msg.contains(id("ghost").toString()) && msg.endsWith("is not in scope in this block"), "msg=" + msg); });
    leg("neg-unpack-nonref", () -> { StubCtx s = new StubCtx(); s.val = new Codegen.Val(new Codegen.Local(3, false), null);
      String msg = emitFail(op(List.of(new VarArg(id("c"))), three()), s);
      yes(msg.equals("unpackClosure# closure expects a reference local") && s.ownerCalls == 0, "msg=" + msg); });
    leg("neg-unpack-slot", () -> { StubCtx s = new StubCtx(); s.val = new Codegen.Val(new Codegen.Local(70000, true), null);
      String msg = emitFail(op(List.of(new VarArg(id("c"))), three()), s);
      yes(msg.equals("unpackClosure# closure slot index out of bounds: saw 70000, want [0, 65535]"), "msg=" + msg); });
    leg("neg-unpack-shape", () -> { StubCtx s = new StubCtx(); s.val = new Codegen.Val(new Codegen.Local(1, true), null);
      String two = emitFail(op(List.of(new VarArg(id("c")), new VarArg(id("c"))), three()), s);
      String nullReps = emitFail(op(List.of(new VarArg(id("c"))), null), s); String nullArgs = emitFail(op(null, three()), s);
      yes(two.contains("expects one argument") && nullReps.contains("expects three results") && nullArgs.contains("expects one argument"), two + "|" + nullReps + "|" + nullArgs); });
    leg("neg-ctx-budget", () -> { StubCtx s = new StubCtx(); String msg = "";
      try { s.requireMethodCode("unpackClosure#", 65536); } catch (Codegen.Failure e) { msg = e.getMessage(); }
      yes(s.ownerCalls == 1 && msg.startsWith("OWNER<unpackClosure#>") && msg.contains("exceeds METHOD_CODE_MAX=65535"), "msg=" + msg); });
    System.out.println(fails == 0 ? "W293E04 OK" : "W293E04 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        cg, ctx, un = (p.read_text(encoding="utf-8") for p in SRC)
        self.assertIn("refuseRewind(cp, next)", cg); self.assertIn("refuseUnbound(id)", cg)
        self.assertIn("Note [W293 Hot Allocator Inline Fit]", cg); self.assertIn("w293-e04", ctx)
        self.assertIn("ctx.requireMethodCode(name, 192)", un); self.assertIn("requireShape(name, args, op)", un)
        self.assertNotIn("requireMethodCode(ctx.ownerPretty", un)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/UnpackClosureFamily.class"; stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293e04-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W293E04Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS], extra_flags=("-nowarn",))
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W293E04Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for mk in POS + NEG + REG: self.assertIn("ok " + mk, p.stdout, "missing leg " + mk)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
