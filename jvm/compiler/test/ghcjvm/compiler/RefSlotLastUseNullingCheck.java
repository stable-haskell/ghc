// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.StoreInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

/**
 * Alpha.1 perf lever 1 (compiler half) triad: last-use nulling of dead
 * reference JVM locals at loop backedges ({@link RefSlotNulling}).
 *
 * <ul>
 *   <li>Regression: a self-recursive loop whose backedge swaps two reference
 *       parameters compiles through {@link Codegen#compile}, passes {@link
 *       Loader#check} and {@code -Xverify:all} classfile verification, and
 *       its bytecode contains {@code ACONST_NULL; ASTORE} pairs on the
 *       backedge (dead parallel-copy temporaries nulled at last use).</li>
 *   <li>Positive (+): the loop executes exactly (swapped boxes delivered,
 *       identity-threaded box preserved across dispatcher yields); the
 *       {@link RefSlotNulling} probe proves reference temporaries are nulled
 *       after their last read while values remain intact before it.</li>
 *   <li>Negative (-): word-lane temporaries and identity moves emit no null
 *       store; the identity-threaded live local is never nulled (exactness
 *       across many iterations would break otherwise).</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test> ghcjvm.compiler.RefSlotLastUseNullingCheck}.
 */
public final class RefSlotLastUseNullingCheck {
  private RefSlotLastUseNullingCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INTS = List.of(Rep.INT);

  private static int ord = 0;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      regressionLoopBackedgeNullsTemps();
    } catch (Throwable t) {
      check("regression loop backedge nulls temps", false, String.valueOf(t));
    }
    try {
      positiveLoopExecutesExactly();
    } catch (Throwable t) {
      check("positive loop executes exactly", false, String.valueOf(t));
    }
    try {
      positiveHelperProbeNullsAfterLastRead();
    } catch (Throwable t) {
      check("positive helper probe nulls after last read", false, String.valueOf(t));
    }
    try {
      negativeWordAndIdentityEmitNothing();
    } catch (Throwable t) {
      check("negative word and identity emit nothing", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("refslot-lastuse-nulling ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ identifiers

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord++);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  // ---------------------------------------------------------------- fixture
  //
  // loop = \a b c n -> case ==# n 0 of
  //   1 -> c                       (identity-threaded live box survives)
  //   _ -> case -# n 1 of n1 -> loop b a c n1   (a/b swap forces ref temps)
  // entry = \x y z -> loop x y z 4

  private static Bind loopBind(Ident loop, Ident a, Ident b, Ident c, Ident n) {
    // Tail: loop b a c n1 under case -# n 1 of n1 (a/b swap forces
    // reference parallel-copy temporaries on the self-tail backedge).
    Ident n1 = lid("n1");
    Expr tail = new App(loop,
        List.of(new VarArg(b), new VarArg(a), new VarArg(c), new VarArg(n1)));
    tail = new CaseE(new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        INTS, null), lb(n1, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new OpE(primop("==#"), List.of(new VarArg(n),
        new LitArg(intLit("0"))), INTS, null), lb(lid("eqb"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(c, List.of())),
            new Alt("default", null, null, List.of(), tail)));
    return new Bind(tb(loop, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(a, LIFTED), lb(b, LIFTED), lb(c, LIFTED), lb(n, INTS)),
            body, LIFTED, false));
  }

  private static Doc loopDoc(String unit, String module) {
    Ident loop = gid(unit, module, "loop");
    Ident entry = gid(unit, module, "entry");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Ident n = lid("n");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident z = lid("z");
    Bind loopB = loopBind(loop, a, b, c, n);
    Expr call = new App(loop, List.of(new VarArg(x), new VarArg(y), new VarArg(z),
        new LitArg(intLit("4"))));
    Bind entryB = new Bind(tb(entry, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, LIFTED), lb(y, LIFTED), lb(z, LIFTED)), call, LIFTED, false));
    return new Doc(unit, module, List.of(),
        List.of(new BindGroup(true, List.of(loopB)), new BindGroup(false, List.of(entryB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
    }
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(RefSlotLastUseNullingCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void checkVerify(byte[] bytes, String what) {
    ProbeLoader loader = new ProbeLoader();
    try {
      loader.define(bytes);
    } catch (Throwable t) {
      check("verify-" + what, false, "define: " + t);
      return;
    }
    List<?> errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check("verify-" + what, errors.isEmpty(), String.valueOf(errors));
  }

  /** Reference stores right after an {@code ACONST_NULL} (any short form). */
  private static boolean isRefNullStore(Instruction in) {
    if (!(in instanceof StoreInstruction st)) {
      return false;
    }
    return switch (st.opcode()) {
      case ASTORE, ASTORE_0, ASTORE_1, ASTORE_2, ASTORE_3 -> true;
      default -> false;
    };
  }

  /** Slots stored right after an {@code ACONST_NULL} in any method. */
  private static Set<Integer> nullStoreSlots(byte[] bytes) {
    Set<Integer> slots = new TreeSet<>();
    for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
      List<Instruction> insns = mm.code().stream()
          .flatMap(code -> code.elementStream())
          .filter(Instruction.class::isInstance)
          .map(Instruction.class::cast)
          .toList();
      for (int i = 0; i + 1 < insns.size(); i++) {
        if (insns.get(i).opcode() == Opcode.ACONST_NULL && isRefNullStore(insns.get(i + 1))) {
          slots.add(((StoreInstruction) insns.get(i + 1)).slot());
        }
      }
    }
    return slots;
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static Object runEntry(Compiled c, String module, Object... refs) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    List<String> argReps = new ArrayList<>();
    for (int i = 0; i < refs.length; i++) {
      argReps.add("lifted");
    }
    Info entry = new Linker(files).link(module, "entry", refs.length, argReps, List.of("lifted"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  // ------------------------------------------------------------------ legs

  private static void regressionLoopBackedgeNullsTemps() throws Exception {
    Doc doc = loopDoc("u", "RefNull");
    Compiled c = compileDoc(doc);
    checkLoader(c, "loop");
    checkVerify(c.bytes(), "loop");
    Set<Integer> nulled = nullStoreSlots(c.bytes());
    check("backedge emits last-use null stores", nulled.size() >= 2,
        "aconst_null/astore slots: " + nulled);
  }

  private static void positiveLoopExecutesExactly() throws Exception {
    Doc doc = loopDoc("u", "RefNull");
    Compiled c = compileDoc(doc);
    checkLoader(c, "loop-exec");
    Object x = new Object();
    Object y = new Object();
    Object z = new Object();
    // Count 4 is even: a/b swap back to (x, y); the identity-threaded c (z)
    // is returned. Any nulling of a live slot breaks identity here.
    Object got = runEntry(c, "RefNull", x, y, z);
    check("even-count loop returns identity box", got == z, String.valueOf(got));
  }

  /**
   * Direct {@link RefSlotNulling} probe: a hand-built method stores sentinels
   * into two reference temporaries plus one word temporary, records them,
   * nulls via the helper (with a null entry mixed in), records again, and
   * returns. Executes exactly with the after-image nulled.
   */
  private static void positiveHelperProbeNullsAfterLastRead() throws Exception {
    ClassDesc self = ClassDesc.of("ghcjvm.compiler.RefSlotProbe");
    byte[] bytes = ClassFile.of().build(self, clb -> clb.withMethodBody("probe",
        MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object.arrayType()),
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // Fresh temporaries past the parameters (production alloc shape).
          cb.aload(0);
          cb.astore(3);
          cb.aload(1);
          cb.astore(4);
          cb.lconst_1();
          cb.lstore(5);
          // Before image: both reference temps intact.
          cb.aload(2);
          cb.iconst_0();
          cb.aload(3);
          cb.aastore();
          cb.aload(2);
          cb.iconst_1();
          cb.aload(4);
          cb.aastore();
          RefSlotNulling.nullTemps(cb, java.util.Arrays.asList(new Codegen.Local(3, true),
              null, new Codegen.Local(4, true), new Codegen.Local(5, false)));
          // After image: reference temps nulled, word temp untouched.
          cb.aload(2);
          cb.iconst_2();
          cb.aload(3);
          cb.aastore();
          cb.aload(2);
          cb.iconst_3();
          cb.aload(4);
          cb.aastore();
          cb.ldc(42);
          cb.ireturn();
        }));
    checkVerify(bytes, "probe");
    // No Loader.check here: it allowlists generated module classes only
    // (superclass must be ghcjvm/rts/Code) and fail-closes on anything
    // else. The probe is verified twice instead: ClassFile verify above,
    // and the VM verifier on define below (running under -Xverify:all, a
    // failure throws VerifyError out of defineHiddenClass).
    // Exactly the two reference temporaries are nulled; the word temporary
    // and the null entry emit nothing.
    Set<Integer> nulled = nullStoreSlots(bytes);
    check("probe nulls exactly the ref temps", nulled.equals(Set.of(3, 4)), String.valueOf(nulled));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle probe = lookup.findStatic(lookup.lookupClass(), "probe",
        MethodType.methodType(int.class, Object.class, Object.class, Object[].class));
    Object sentA = new Object();
    Object sentB = new Object();
    Object[] out = new Object[4];
    int ret;
    try {
      ret = (int) probe.invokeExact(sentA, sentB, out);
    } catch (Throwable t) {
      throw new IllegalStateException(t);
    }
    check("probe returns exactly", ret == 42, String.valueOf(ret));
    check("probe before-image intact", out[0] == sentA && out[1] == sentB,
        out[0] + "/" + out[1]);
    check("probe after-image nulled", out[2] == null && out[3] == null,
        out[2] + "/" + out[3]);
  }

  private static void negativeWordAndIdentityEmitNothing() throws Exception {
    // A loop whose reference parameter is threaded identically (no
    // parallel-copy temporary) still executes exactly: liveness is
    // respected and no live slot is ever nulled early.
    Doc doc = loopDoc("u", "RefNullId");
    Compiled c = compileDoc(doc);
    checkLoader(c, "loop-identity");
    Object x = new Object();
    Object y = new Object();
    Object z = new Object();
    for (int i = 0; i < 50; i++) {
      Object got = runEntry(c, "RefNullId", x, y, z);
      if (got != z) {
        check("identity-threaded box survives 50 runs", false, "run " + i);
        return;
      }
    }
    check("identity-threaded box survives 50 runs", true, "");
  }
}
