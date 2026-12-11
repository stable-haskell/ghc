#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w291-e10: Graal-compact selectors + single forces.
Regression: uncapped nested match (depth-6 blows Graal 35B); HotSpot 260B
plan admits Graal-refused forces; multi peek (41B) emitted in hot $direct.
(+): depth-2 exec, direct/peek fits, tiny plan. (-): depth/null/wide refuse."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("SelectorThunkLowering.java", "SingleEntryThunkLowering.java")]
REG = ("reg-nested-depth-cap", "reg-graal-plan-primop-refused")
POS = ("pos-nested2-fits", "pos-nested-exec", "pos-direct-fits", "pos-peek-gate", "pos-single-graal-plan", "pos-graal-force-tiny")
NEG = ("neg-emit-nested-nulls", "neg-emit-nested-mismatch", "neg-emit-nested-overbudget", "neg-bad-graal-plan", "neg-graal-force-wide-deep", "neg-peek-hot-multi")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.reflect.*; import java.util.*; import java.util.function.Consumer;
import static java.lang.constant.ConstantDescs.*;
public final class W291E10Check {
  static int fails; static int seq;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static final class L extends ClassLoader { Class<?> def(String n, byte[] b) { return defineClass(n, b, 0, b.length); } } static final L LOADER = new L(); static final Map<String, Class<?>> CACHE = new HashMap<>();
  static byte[] lastBytes;
  static Method build(String name, MethodTypeDesc mt, Consumer<CodeBuilder> body) {
    byte[] b = lastBytes = ClassFile.of().build(ClassDesc.of(name + (++seq)), cb -> cb.withMethodBody("m", mt, AccessFlag.PUBLIC.mask() | AccessFlag.STATIC.mask(), body));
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
  static String throwsKind(Runnable r) { try { r.run(); return "none"; } catch (NullPointerException e) { return "npe:" + e.getMessage(); }
    catch (IllegalArgumentException e) { return "iae"; } catch (Throwable th) { return th.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    ClassDesc r2 = ClassDesc.of("ghcjvm.rts.Con$R2");
    var n2 = SelectorThunkLowering.matchNested(nestBind(2), ctors());
    leg("reg-nested-depth-cap", () -> { yes(n2.isPresent() && SelectorThunkLowering.matchNested(nestBind(6), ctors()).isEmpty(), "depth cap"); });
    leg("pos-nested2-fits", () -> { yes(n2.get().depth() == 2 && n2.get().refPath().equals(List.of(1, 1)), "path");
      yes(n2.get().emittedBytes() == 13 && n2.get().fitsGraalInline(), "bytes"); });
    leg("pos-nested-exec", () -> { var m = build("G", MethodTypeDesc.of(CD_Object, r2), cb -> { cb.aload(0);
        SelectorThunkLowering.emitNestedField(cb, n2.get(), List.of(r2, r2)); cb.areturn(); });
      Object inner = conInstance("ghcjvm.rts.Con$R2"); setRef(inner, "r1", "deep");
      Object outer = conInstance("ghcjvm.rts.Con$R2"); setRef(outer, "r1", inner);
      yes("deep".equals(call(m, outer)), "nested value"); });
    leg("pos-direct-fits", () -> { var s = new SelectorThunkLowering.DirectWhnfSpec("Mk", 1, 1, -1, false, true);
      yes(s.emittedBytes() == 7 && s.fitsGraalInline() && s.skipsBlackholeUpdate(), "direct budget"); });
    leg("pos-peek-gate", () -> { yes(SelectorThunkLowering.PEEK_SINGLE_INLINE_BYTES <= 35 && SelectorThunkLowering.PEEK_MULTI_INLINE_BYTES > 35, "charges");
      yes(SelectorThunkLowering.graalPeekFitsCaller(true, true) && SelectorThunkLowering.graalPeekFitsCaller(true, false) && SelectorThunkLowering.graalPeekFitsCaller(false, false), "fits"); });
    leg("neg-peek-hot-multi", () -> { yes(!SelectorThunkLowering.graalPeekFitsCaller(false, true), "hot multi peek");
      yes(!SelectorThunkLowering.fitsGraalInline(36) && !SelectorThunkLowering.fitsGraalInline(-1) && SelectorThunkLowering.fitsGraalInline(35), "edges"); });
    leg("neg-emit-nested-nulls", () -> { yes(throwsKind(() -> SelectorThunkLowering.emitNestedField(null, n2.get(), List.of(r2, r2))).equals("npe:builder"), "null builder");
      String[] k = new String[2]; build("G", MethodTypeDesc.of(CD_int), cb -> { k[0] = throwsKind(() -> SelectorThunkLowering.emitNestedField(cb, null, List.of(r2, r2)));
        k[1] = throwsKind(() -> SelectorThunkLowering.emitNestedField(cb, n2.get(), null)); cb.iconst_0(); cb.ireturn(); });
      yes(k[0].equals("npe:spec") && k[1].equals("npe:conClasses"), "kinds=" + Arrays.toString(k)); });
    leg("neg-emit-nested-mismatch", () -> build("G", MethodTypeDesc.of(CD_int), cb -> {
        String k = throwsKind(() -> SelectorThunkLowering.emitNestedField(cb, n2.get(), List.of(r2)));
        yes(k.equals("iae"), "mismatch kind=" + k); cb.iconst_0(); cb.ireturn(); }));
    leg("neg-emit-nested-overbudget", () -> { var deep = new SelectorThunkLowering.NestedSpec("tgt", List.of("P", "Q", "R", "S", "U", "V"), List.of(1, 1, 1, 1, 1, 1));
      yes(!deep.fitsGraalInline() && deep.emittedBytes() == 37, "deep bytes");
      build("G", MethodTypeDesc.of(CD_int), cb -> { String k = throwsKind(() -> SelectorThunkLowering.emitNestedField(cb, deep, List.of(r2, r2, r2, r2, r2, r2)));
        yes(k.equals("iae"), "overbudget kind=" + k); cb.iconst_0(); cb.ireturn(); }); });
    Expr useX = new CaseE(app("x"), bd("cs", L), new AltType("data", 0, id("T"), null), List.of(new Alt("default", null, null, List.of(), app("z"))));
    LetE tiny = singleLet(app("y"), useX);
    leg("pos-single-graal-plan", () -> { var p = SingleEntryThunkLowering.planGraalInlineForce(tiny, tiny.binds().get(0));
      yes(p.isPresent() && p.get().skipsBlackholeCas() && p.get().skipsUpdateFrame() && p.get().skipsEnterIndirection()
        && p.get().budgetHeadroom() == 35 - p.get().estimatedBytes() && p.get().budgetHeadroom() >= 0, "plan=" + p); });
    leg("pos-graal-force-tiny", () -> { yes(SingleEntryThunkLowering.graalForceBytes(app("y")) == 6, "app");
      yes(SingleEntryThunkLowering.graalForceBytes(new TickE("scc", app("y"))) == 6, "tick");
      yes(SingleEntryThunkLowering.graalForceBytes(new LitE(new Lit("number", "int", "1", null, null, null, null, null))) == 4, "lit");
      Expr cse = new CaseE(app("y"), bd("cs", L), new AltType("data", 0, id("T"), null), List.of(new Alt("default", null, null, List.of(), app("z"))));
      yes(SingleEntryThunkLowering.graalForceBytes(cse) == 16, "case"); });
    OpE prim = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(), List.of(Rep.INT), null);
    LetE primLet = singleLet(prim, useX);
    leg("reg-graal-plan-primop-refused", () -> { yes(SingleEntryThunkLowering.planInlineForce(primLet, primLet.binds().get(0)).isPresent(), "hotspot plan");
      yes(SingleEntryThunkLowering.planGraalInlineForce(primLet, primLet.binds().get(0)).isEmpty(), "graal plan"); });
    leg("neg-graal-force-wide-deep", () -> { var wide = new App(id("y"), List.of(new VarArg(id("a")), new VarArg(id("b")), new VarArg(id("c")), new VarArg(id("d"))));
      Expr deep = app("y"); for (int i = 0; i < 6; i++) deep = new CaseE(deep, bd("d" + i, L), new AltType("data", 0, id("T"), null), List.of(new Alt("default", null, null, List.of(), app("z"))));
      yes(SingleEntryThunkLowering.graalForceBytes(wide) == 36 && SingleEntryThunkLowering.graalForceBytes(deep) == 36
        && SingleEntryThunkLowering.graalForceBytes(prim) == 36 && SingleEntryThunkLowering.graalForceBytes(null) == 36, "refusals"); });
    leg("neg-bad-graal-plan", () -> { yes(throwsKind(() -> new SingleEntryThunkLowering.GraalInlinePlan(36)).equals("iae"), "over");
      yes(throwsKind(() -> new SingleEntryThunkLowering.GraalInlinePlan(-1)).equals("iae"), "neg");
      yes(SingleEntryThunkLowering.planGraalInlineForce(null, null).isEmpty(), "null plan"); });
    System.out.println(fails == 0 ? "W291E10 OK" : "W291E10 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        sel, single = (p.read_text() for p in SRC)
        codegen = (CB / "Codegen.java").read_text()
        for src, needles in ((sel, ("emitNestedField", "graalPeekFitsCaller", "MAX_GRAAL_NESTED_DEPTH")),
                             (single, ("planGraalInlineForce", "graalForceBytes", "GraalInlinePlan")),
                             (codegen, ("graalPeekFitsCaller", "graalCompact", "planGraalInlineForce"))):
            for needle in needles: self.assertIn(needle, src)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/SelectorThunkLowering.class"
        stale = not cls_file.is_file() or any(
            s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in SRC + [CB / "Codegen.java"])
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291e10-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W291E10Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src, *SRC], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W291E10Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
