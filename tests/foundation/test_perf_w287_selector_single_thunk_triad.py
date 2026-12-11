#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w287-e04: direct field projections, no blackhole/update.
Regression: already-WHNF selection had no direct emit path (only lazy Selector
thunk + enter + update frame); single-entry forcing had no inline-force plan.
Fix: emitDirectField/tryEmitDirectField (checkcast+getfield) via matchDirectWhnf;
InlineForcePlan via planInlineForce (isEligible + byte budget).
(+): ConE ref proj executes to r1; word proj emits w1; tiny single-use plan.
(-): null builder/spec/shape, bad plan bytes, non-WHNF, over-budget refuse."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("SelectorThunkLowering.java", "SingleEntryThunkLowering.java")]
POS = ("pos-ref-projection", "pos-word-projection", "pos-single-skip-plan")
NEG = ("neg-null-emit", "neg-bad-plan", "neg-nonwhnf", "neg-overbudget")
REG = ("reg-direct-emit-getfield", "reg-single-skip-plan")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.reflect.*;
import java.nio.charset.StandardCharsets; import java.util.*; import java.util.function.Consumer;
import static java.lang.constant.ConstantDescs.*;
public final class W287E04Check {
  static int fails; static int seq;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t + " cause=" + t.getCause()); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static final class L extends ClassLoader { Class<?> def(String n, byte[] b) { return defineClass(n, b, 0, b.length); } }
  static final L LOADER = new L();
  static final Map<String, Class<?>> CACHE = new HashMap<>();
  static Method build(String name, MethodTypeDesc mt, Consumer<CodeBuilder> body) {
    byte[] b = lastBytes = ClassFile.of().build(ClassDesc.of(name + (++seq)), cb -> cb.withMethodBody("m", mt, AccessFlag.PUBLIC.mask() | AccessFlag.STATIC.mask(), body));
    String nm = ClassFile.of().parse(b).thisClass().asSymbol().displayName();
    try { Class<?> c = CACHE.computeIfAbsent(nm, k -> LOADER.def(k, b));
      return Arrays.stream(c.getDeclaredMethods()).filter(m -> m.getName().equals("m")).findFirst().orElseThrow(); }
    catch (NoSuchElementException e) { throw new AssertionError("gen", e); }
  }
  static Object call(Method m, Object... a) { try { return m.invoke(null, a); }
    catch (ReflectiveOperationException e) { throw new AssertionError("call", e); } }
  static boolean has(byte[] b, String s) { return new String(b, StandardCharsets.ISO_8859_1).contains(s); }
  static byte[] lastBytes;
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static final List<Rep> REF = List.of(Rep.LIFTED), WRD = List.of(Rep.INT64);
  static Binder bd(String k, List<Rep> r) { return new Binder(id(k), r, false); }
  static Object unsafe() { try { Field uf = Class.forName("sun.misc.Unsafe").getDeclaredField("theUnsafe"); uf.setAccessible(true); return uf.get(null); } catch (ReflectiveOperationException e) { throw new AssertionError("unsafe", e); } }
  static Object conInstance(String cls) { try { return unsafe().getClass().getMethod("allocateInstance", Class.class).invoke(unsafe(), Class.forName(cls)); } catch (ReflectiveOperationException e) { throw new AssertionError("alloc", e); } }
  static void setField(Object o, String f, Object v, boolean lng) { try {
    Object u = unsafe(); Field fld = o.getClass().getField(f);
    long off = (long) u.getClass().getMethod("objectFieldOffset", Field.class).invoke(u, fld);
    if (lng) u.getClass().getMethod("putLong", Object.class, long.class, long.class).invoke(u, o, off, v);
    else u.getClass().getMethod("putObject", Object.class, long.class, Object.class).invoke(u, o, off, v);
    } catch (ReflectiveOperationException e) { throw new AssertionError("setField", e); } }
  static CaseE selCase(Expr scrut, String con, List<Binder> bs, String proj) {
    return new CaseE(scrut, bd("cs", REF), new AltType("data", bs.size(), id("T"), null), List.of(new Alt("data", id(con), null, bs, new App(id(proj), List.of())))); }
  static LetE singleLet(Expr thunkBody, Expr letBody) {
    Bind b = new Bind(bd("x", REF), new Closure("single-entry", "none", List.of(), List.of(), thunkBody, REF, false));
    return new LetE(false, false, List.of(b), letBody); }
  static Bind singleBind(LetE l) { return l.binds().get(0); }
  static String throwsKind(Runnable r) { try { r.run(); return "none"; }
    catch (NullPointerException e) { return "npe:" + e.getMessage(); }
    catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  public static void main(String[] x) throws Exception {
    ClassDesc r2 = ClassDesc.of("ghcjvm.rts.Con$R2"), w1r1 = ClassDesc.of("ghcjvm.rts.Con$W1R1");
    ConE conE = new ConE(id("Pair"), List.of(new VarArg(id("a")), new VarArg(id("b"))), List.of(REF, REF));
    CaseE cse = selCase(conE, "Pair", List.of(bd("a", REF), bd("b", REF)), "b");
    var spec = SelectorThunkLowering.matchDirectWhnf(conE, cse, Set.of(), Map.of());
    leg("reg-direct-emit-getfield", () -> { yes(spec.isPresent() && spec.get().fieldRefIndex() == 1 && !spec.get().wordProjection(), "spec=" + spec); yes(spec.get().skipsBlackholeUpdate() && spec.get().skipsUpdateFrame(), "skip flags"); build("G", MethodTypeDesc.of(CD_Object, r2), cb -> { cb.aload(0); SelectorThunkLowering.emitDirectField(cb, spec.get(), r2); cb.areturn(); }); byte[] b = lastBytes; yes(has(b, "r1") && !has(b, "ghcjvm/rts/Thunk") && !has(b, "selector"), "bytes leak thunk"); });
    leg("pos-ref-projection", () -> { var m = build("G", MethodTypeDesc.of(CD_Object, r2), cb -> { cb.aload(0); SelectorThunkLowering.emitDirectField(cb, spec.get(), r2); cb.areturn(); });
      Object con = conInstance("ghcjvm.rts.Con$R2"); setField(con, "r0", "zero", false); setField(con, "r1", "one", false); yes("one".equals(call(m, con)), "r1 value"); });
    leg("pos-word-projection", () -> { var ws = new SelectorThunkLowering.DirectWhnfSpec("Mk", 0, -1, 0, true, true);
      var m = build("G", MethodTypeDesc.of(CD_long, w1r1), cb -> { cb.aload(0); SelectorThunkLowering.emitDirectField(cb, ws, w1r1); cb.lreturn(); });
      Object con = conInstance("ghcjvm.rts.Con$W1R1"); setField(con, "w0", 42L, true); yes(Long.valueOf(42L).equals(call(m, con)), "w0 value"); });
    leg("neg-nonwhnf", () -> { App scrut = new App(id("t"), List.of());
      CaseE c2 = selCase(scrut, "Pair", List.of(bd("a", REF), bd("b", REF)), "b"); yes(SelectorThunkLowering.matchDirectWhnf(scrut, c2, Set.of(), Map.of()).isEmpty(), "lazy var matched");
      boolean[] emitted = {true}; build("G", MethodTypeDesc.of(CD_int, CD_Object), cb -> { cb.aload(0); emitted[0] = SelectorThunkLowering.tryEmitDirectField(cb, scrut, c2, Set.of(), Map.of(), r2); cb.pop(); cb.iconst_0(); cb.ireturn(); }); yes(!emitted[0], "tryEmit emitted on non-WHNF"); });
    leg("neg-null-emit", () -> { yes(throwsKind(() -> SelectorThunkLowering.emitDirectField(null, spec.get(), r2)).equals("npe:builder"), "null builder");
      String[] kinds = new String[2]; build("G", MethodTypeDesc.of(CD_int), cb -> { kinds[0] = throwsKind(() -> SelectorThunkLowering.emitDirectField(cb, null, r2)); kinds[1] = throwsKind(() -> SelectorThunkLowering.emitDirectField(cb, spec.get(), null)); cb.iconst_0(); cb.ireturn(); }); yes(kinds[0].equals("npe:spec") && kinds[1].equals("iae"), "kinds=" + Arrays.toString(kinds)); });
    LetE tiny = singleLet(new App(id("y"), List.of()), new CaseE(new App(id("x"), List.of()), bd("cs", REF), new AltType("data", 0, id("T"), null), List.of(new Alt("default", null, null, List.of(), new App(id("z"), List.of())))));
    leg("reg-single-skip-plan", () -> { var p = SingleEntryThunkLowering.planInlineForce(tiny, singleBind(tiny)); yes(p.isPresent() && p.get().skipsBlackholeCas() && p.get().skipsUpdateFrame()
        && p.get().skipsEnterIndirection() && p.get().budgetHeadroom() >= 0, "plan=" + p); });
    leg("pos-single-skip-plan", () -> { var p = SingleEntryThunkLowering.planInlineForce(tiny, singleBind(tiny)); yes(p.isPresent() && p.get().estimatedBytes() <= SingleEntryThunkLowering.MAX_FORCE_INLINE_BYTES
        && SingleEntryThunkLowering.canInlineForce(tiny, singleBind(tiny)), "agree canInlineForce"); });
    leg("neg-bad-plan", () -> { yes(throwsKind(() -> new SingleEntryThunkLowering.InlineForcePlan( SingleEntryThunkLowering.MAX_FORCE_INLINE_BYTES + 1)).equals("iae"), "over-budget plan"); yes(throwsKind(() -> new SingleEntryThunkLowering.InlineForcePlan(-1)).equals("iae"), "negative plan"); yes(SingleEntryThunkLowering.planInlineForce(null, null).isEmpty(), "null plan present"); });
    leg("neg-overbudget", () -> { Expr deep = new App(id("y"), List.of());
      for (int i = 0; i < 20; i++) deep = new CaseE(deep, bd("d" + i, REF), new AltType("data", 0, id("T"), null), List.of(new Alt("default", null, null, List.of(), new App(id("z"), List.of()))));
      LetE big = singleLet(deep, tiny.body()); yes(SingleEntryThunkLowering.planInlineForce(big, singleBind(big)).isEmpty()
        && !SingleEntryThunkLowering.canInlineForce(big, singleBind(big)), "over-budget planned"); });
    System.out.println(fails == 0 ? "W287E04 OK" : "W287E04 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        sel, single = (p.read_text() for p in SRC)
        for needle in ("emitDirectField", "tryEmitDirectField", "skipsBlackholeUpdate"):
            self.assertIn(needle, sel)
        for needle in ("InlineForcePlan", "planInlineForce", "skipsBlackholeCas"):
            self.assertIn(needle, single)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/SelectorThunkLowering.class"
        stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287e04-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W287E04Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src, *SRC], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W287E04Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
