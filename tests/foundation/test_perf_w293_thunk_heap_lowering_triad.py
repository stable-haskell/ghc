#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w293-e06: allocation-free thunk/heap lowering hot paths.
Regression: stream-per-node Graal estimate, fresh PathUses per composition,
signature strings per selector alternative, unfused nested scan, heapclosure
concat per emission (source pins + interned identity). (+): nested exec,
direct fits, Graal bytes/plan, heap handlers. (-): null/wide forces, bad plans/specs, emitter refusals."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("SelectorThunkLowering.java", "SingleEntryThunkLowering.java", "HeapClosureFamily.java")]
REG = ("reg-pathuses-interned", "reg-nested-fused-scan")
POS = ("pos-nested-exec", "pos-direct-fits", "pos-graal-bytes", "pos-graal-plan", "pos-heap-handlers")
NEG = ("neg-graal-nulls", "neg-bad-plans", "neg-nested-bad-spec", "neg-heap-emitter")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.reflect.*; import java.util.*; import java.util.function.Consumer;
import static java.lang.constant.ConstantDescs.*;
public final class W293E06Check {
  static int fails; static int seq;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static final class L extends ClassLoader { Class<?> def(String n, byte[] b) { return defineClass(n, b, 0, b.length); } } static final L LOADER = new L(); static final Map<String, Class<?>> CACHE = new HashMap<>();
  static Method build(String name, MethodTypeDesc mt, Consumer<CodeBuilder> body) {
    byte[] b = ClassFile.of().build(ClassDesc.of(name + (++seq)), cb -> cb.withMethodBody("m", mt, AccessFlag.PUBLIC.mask() | AccessFlag.STATIC.mask(), body));
    String nm = ClassFile.of().parse(b).thisClass().asSymbol().displayName();
    try { Class<?> c = CACHE.computeIfAbsent(nm, k -> LOADER.def(k, b));
      return Arrays.stream(c.getDeclaredMethods()).filter(m -> m.getName().equals("m")).findFirst().orElseThrow(); } catch (NoSuchElementException e) { throw new AssertionError("gen", e); } }
  static Object call(Method m, Object... a) { try { return m.invoke(null, a); } catch (ReflectiveOperationException e) { throw new AssertionError("call", e); } }
  static Object unsafe() { try { Field uf = Class.forName("sun.misc.Unsafe").getDeclaredField("theUnsafe"); uf.setAccessible(true); return uf.get(null); } catch (ReflectiveOperationException e) { throw new AssertionError("unsafe", e); } }
  static Object conInstance(String cls) { try { return unsafe().getClass().getMethod("allocateInstance", Class.class).invoke(unsafe(), Class.forName(cls)); } catch (ReflectiveOperationException e) { throw new AssertionError("alloc", e); } }
  static void setRef(Object o, String f, Object v) { try { Object u = unsafe();
    long off = (long) u.getClass().getMethod("objectFieldOffset", Field.class).invoke(u, o.getClass().getField(f));
    u.getClass().getMethod("putObject", Object.class, long.class, Object.class).invoke(u, o, off, v); } catch (ReflectiveOperationException e) { throw new AssertionError("set", e); } }
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder bd(String k, Rep r) { return new Binder(id(k), List.of(r), false); } static App app(String k) { return new App(id(k), List.of()); }
  static final Rep L = Rep.LIFTED;
  static final AltType ALG = new AltType("alg", 0, null, null);
  static Alt dalt(String c, List<Binder> bs, Expr rhs) { return new Alt("data", id(c), null, bs, rhs); }
  static Jstg.Constructor kc(String c) { return new Jstg.Constructor(id(c), id("T"), 0, 2, List.of(L, L), null); }
  static final String[] CONS = {"P", "Q", "R", "S", "U", "V"};
  static Map<String, Jstg.Constructor> ctors() { Map<String, Jstg.Constructor> m = new LinkedHashMap<>(); for (String c : CONS) m.put(c, kc(c)); return m; }
  static Expr nestRhs(int lvl, int depth) {
    if (lvl == depth - 1) return app("b" + lvl);
    return new CaseE(app("b" + lvl), bd("ib" + lvl, L), ALG,
        List.of(dalt(CONS[lvl + 1], List.of(bd("a" + (lvl + 1), L), bd("b" + (lvl + 1), L)), nestRhs(lvl + 1, depth)))); }
  static Bind nestBind(int depth) { Expr body = new CaseE(app("tgt"), null, ALG, List.of(dalt(CONS[0], List.of(bd("a0", L), bd("b0", L)), nestRhs(0, depth))));
    return new Bind(bd("sel", L), new Closure("updatable", "none", List.of(id("tgt")), List.of(), body, null, false)); }
  static LetE singleLet(Expr thunkBody, Expr letBody) {
    Bind b = new Bind(bd("x", L), new Closure("single-entry", "none", List.of(), List.of(), thunkBody, List.of(L), false));
    return new LetE(false, false, List.of(b), letBody); }
  static String throwsKind(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae:" + e.getMessage(); }
    catch (Throwable th) { return th.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    ClassDesc r2 = ClassDesc.of("ghcjvm.rts.Con$R2");
    var n2 = SelectorThunkLowering.matchNested(nestBind(2), ctors());
    leg("reg-nested-fused-scan", () -> { yes(n2.isPresent() && n2.get().refPath().equals(List.of(1, 1)) && n2.get().emittedBytes() == 13, "fused scan path " + n2);
      yes(SelectorThunkLowering.matchNested(nestBind(6), ctors()).isEmpty(), "depth cap"); });
    leg("reg-pathuses-interned", () -> { var a = new SingleEntryThunkLowering.PathUses(1, true);
      yes(a.then(new SingleEntryThunkLowering.PathUses(1, false)) == SingleEntryThunkLowering.PathUses.VETO, "veto interned");
      yes(a.then(SingleEntryThunkLowering.PathUses.NONE) == SingleEntryThunkLowering.PathUses.ONE_FORCING, "one interned");
      yes(SingleEntryThunkLowering.PathUses.of(9, true) == SingleEntryThunkLowering.PathUses.TWO_FORCING, "clamp"); });
    leg("pos-nested-exec", () -> { var m = build("G", MethodTypeDesc.of(CD_Object, r2), cb -> { cb.aload(0);
        SelectorThunkLowering.emitNestedField(cb, n2.get(), List.of(r2, r2)); cb.areturn(); });
      Object inner = conInstance("ghcjvm.rts.Con$R2"); setRef(inner, "r1", "deep");
      Object outer = conInstance("ghcjvm.rts.Con$R2"); setRef(outer, "r1", inner);
      yes("deep".equals(call(m, outer)), "nested value"); });
    leg("pos-direct-fits", () -> { var s = new SelectorThunkLowering.DirectWhnfSpec("Mk", 1, 1, -1, false, true);
      yes(s.emittedBytes() == 7 && s.fitsGraalInline() && s.skipsBlackholeUpdate(), "direct budget"); });
    Expr useX = new CaseE(app("x"), bd("cs", L), new AltType("data", 0, id("T"), null), List.of(new Alt("default", null, null, List.of(), app("z"))));
    LetE tiny = singleLet(app("y"), useX);
    leg("pos-graal-bytes", () -> { yes(SingleEntryThunkLowering.graalForceBytes(app("y")) == 6, "app");
      yes(SingleEntryThunkLowering.graalForceBytes(new TickE("scc", app("y"))) == 6, "tick");
      yes(SingleEntryThunkLowering.graalForceBytes(new LitE(new Lit("number", "int", "1", null, null, null, null, null))) == 4, "lit");
      yes(SingleEntryThunkLowering.graalForceBytes(new ConE(id("Mk"), List.of(new VarArg(id("a")), new VarArg(id("b"))), null)) == 16, "con");
      Expr cse = new CaseE(app("y"), bd("cs", L), new AltType("data", 0, id("T"), null), List.of(new Alt("default", null, null, List.of(), app("z"))));
      yes(SingleEntryThunkLowering.graalForceBytes(cse) == 16, "case"); });
    leg("pos-graal-plan", () -> { var p = SingleEntryThunkLowering.planGraalInlineForce(tiny, tiny.binds().get(0));
      yes(p.isPresent() && p.get().skipsBlackholeCas() && p.get().skipsUpdateFrame() && p.get().skipsEnterIndirection()
        && p.get().budgetHeadroom() == 35 - p.get().estimatedBytes() && p.get().budgetHeadroom() >= 0, "plan=" + p); });
    leg("pos-heap-handlers", () -> { var fam = new HeapClosureFamily();
      yes(fam.id().equals("heapclosure") && fam.handlers().containsKey("closureSize#") && fam.codegenOwned().contains("closureSize#"), "registries");
      String k = throwsKind(() -> fam.emitters().get("closureSize#").emit(null, new int[0], new int[0]));
      yes(k.equals("IllegalStateException"), "audit probe " + k); });
    leg("neg-graal-nulls", () -> { var nullApp = new App(id("y"), Arrays.asList(new VarArg(id("a")), null));
      var nullCon = new ConE(id("Mk"), Arrays.asList(new VarArg(id("a")), null), null);
      var wide = new App(id("y"), List.of(new VarArg(id("a")), new VarArg(id("b")), new VarArg(id("c")), new VarArg(id("d"))));
      OpE prim = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(), List.of(Rep.INT), null);
      yes(SingleEntryThunkLowering.graalForceBytes(nullApp) == 36 && SingleEntryThunkLowering.graalForceBytes(nullCon) == 36
        && SingleEntryThunkLowering.graalForceBytes(wide) == 36 && SingleEntryThunkLowering.graalForceBytes(prim) == 36
        && SingleEntryThunkLowering.graalForceBytes(null) == 36, "refusals"); });
    leg("neg-bad-plans", () -> { yes(throwsKind(() -> new SingleEntryThunkLowering.GraalInlinePlan(36)).startsWith("iae"), "over");
      yes(throwsKind(() -> new SingleEntryThunkLowering.GraalInlinePlan(-1)).startsWith("iae"), "neg");
      yes(SingleEntryThunkLowering.planGraalInlineForce(null, null).isEmpty() && SingleEntryThunkLowering.planInlineForce(null, null).isEmpty()
        && !SingleEntryThunkLowering.canInlineForce(null, null), "null plans"); });
    leg("neg-nested-bad-spec", () -> { yes(throwsKind(() -> new SelectorThunkLowering.NestedSpec(null, List.of("P", "Q"), List.of(1, 1))).startsWith("iae"), "null target");
      yes(throwsKind(() -> new SelectorThunkLowering.NestedSpec("t", Arrays.asList("P", null), List.of(1, 1))).startsWith("iae"), "null con");
      yes(throwsKind(() -> new SelectorThunkLowering.NestedSpec("t", List.of("P", "Q"), List.of(1, -1))).startsWith("iae"), "neg link"); });
    leg("neg-heap-emitter", () -> { Primops.Emitter e = new HeapClosureFamily().emitters().get("closureSize#");
      String m1 = throwsKind(() -> e.emit(null, null, null)); String m2 = throwsKind(() -> e.emit(null, new int[2], new int[1]));
      yes(m1.startsWith("iae:") && m1.contains("null carrier") && m2.startsWith("iae:") && m2.contains("physical slot arity"), "emitter " + m1 + " / " + m2); });
    System.out.println(fails == 0 ? "W293E06 OK" : "W293E06 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        sel, single, heap = (p.read_text() for p in SRC)
        for src, needles in ((sel, ("refIndexOfKey", "sameBinderKinds", "binderKindsMatchReps")),
                             (single, ("eligibleForceBytes", "PathUses.of", "hasNullArg")),
                             (heap, ("CLOSURE_SIZE_CLOSURE", "count > 1"))):
            for needle in needles: self.assertIn(needle, src)
        for src in (sel, single):
            self.assertNotIn(".stream()", src)
        self.assertNotIn("repSignature", sel)
        self.assertNotIn('name + " closure"', heap)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        stale = any(not (c := COMP / f"ghcjvm/compiler/{s.name[:-5]}.class").is_file() or s.stat().st_mtime > c.stat().st_mtime_ns / 1e9 for s in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293e06-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W293E06Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src, *SRC], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W293E06Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
