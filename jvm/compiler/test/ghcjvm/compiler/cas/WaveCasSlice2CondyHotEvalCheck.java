// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.compiler.Jstg;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.ClassTransform;
import java.lang.constant.ClassDesc;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.DynamicConstantDesc;
import java.lang.constant.MethodHandleDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.management.ManagementFactory;
import java.lang.management.MemoryPoolMXBean;
import java.lang.ref.WeakReference;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Slice 2 acceptance (ADR 0031): CAS {@code CONSTANT_Dynamic} hidden-class
 * linking via {@code CasLinkBootstrap}, hot evaluation, and AOT byte-identity.
 *
 * <p>Covers the five required assertions:
 *
 * <ol>
 *   <li>{@code Loader.check} sandboxing: forged {@code ConstantBootstraps} /
 *       {@code Runtime} {@code CONSTANT_Dynamic} entries rejected, a forged
 *       guest {@code MethodHandle} static argument to {@code CasLinkBootstrap}
 *       rejected, and valid woven {@code CasLinkBootstrap} linkage accepted.</li>
 *   <li>Multi-SCC {@code --link-mode=cas-condy} execution parity (cross-SCC
 *       calls, ADTs, higher-order {@code Pap} with evaluated values) plus
 *       {@code even}/{@code odd} mutual recursion linked as one two-member
 *       SCC, plus incremental {@code compiledSccs == 1} cache reuse on a
 *       single-SCC edit.</li>
 *   <li>5,000-mutation zero-Metaspace-leak proof: weak hidden classes unload
 *       under GC ({@code unloadedCount > 4_000}) with bounded Metaspace
 *       drift.</li>
 *   <li>Warm C2 JIT {@code CONSTANT_Dynamic} hot loop ({@code >= 50_000}
 *       calls through a real resolved {@code condyClosure} entry).</li>
 *   <li>{@code --link-mode=aot} byte-identity: identical JAR bytes with and
 *       without {@code --link-mode=cas-condy}.</li>
 * </ol>
 */
public final class WaveCasSlice2CondyHotEvalCheck {
  private WaveCasSlice2CondyHotEvalCheck() {}

  /**
   * Pinned-Temurin init-order preamble: {@code MethodTypeDesc.ofDescriptor}
   * as the first touch of {@code java.lang.constant} trips a circular
   * static-init failure ({@code PrimitiveClassDescImpl} vs {@code
   * ConstantDescs}) on the pinned 25.x builds. Touching {@code
   * ConstantDescs} first completes its initialization cleanly; on a healthy
   * JDK this is a harmless no-op.
   */
  static final Object CONSTANT_API_PRIMED = primeConstantApi();

  static Object primeConstantApi() {
    return java.lang.constant.ConstantDescs.CD_Object;
  }

  static int checks;
  static int failures;

  static void check(boolean cond, String name) {
    checks++;
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  // ------------------------------------------------------------- fixture builders

  static String keyOf(Map<String, Object> m) {
    return ghcjvm.rts.Json.render(new TreeMap<>(m));
  }

  static Jstg.Ident top(String module, String name, int ord) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "binding");
    m.put("unit", "u");
    m.put("module", module);
    m.put("ns", "v");
    m.put("name", name);
    if (ord >= 0) {
      m.put("ord", ord);
    }
    return new Jstg.Ident(keyOf(m), "binding", "u", module, "v", name, null, ord);
  }

  static Jstg.Ident con(String module, String name) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "constructor");
    m.put("unit", "u");
    m.put("module", module);
    m.put("ns", "d");
    m.put("name", name);
    return new Jstg.Ident(keyOf(m), "constructor", "u", module, "d", name, null, -1);
  }

  static Jstg.Ident tycon(String module, String name) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "tycon");
    m.put("unit", "u");
    m.put("module", module);
    m.put("ns", "t");
    m.put("name", name);
    return new Jstg.Ident(keyOf(m), "tycon", "u", module, "t", name, null, -1);
  }

  static Jstg.Ident local(String name, int ord) {
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", "binding");
    m.put("ns", "v");
    m.put("name", name);
    if (ord >= 0) {
      m.put("ord", ord);
    }
    return new Jstg.Ident(keyOf(m), "binding", null, null, "v", name, null, ord);
  }

  static Jstg.Lit numLit(String value) {
    return new Jstg.Lit("number", "int", value, null, null, null, null, null);
  }

  static Jstg.OpE primop(String name, Jstg.Arg a, Jstg.Arg b) {
    return new Jstg.OpE(new Jstg.Op("primop", name, null, null, null, null, null),
        List.of(a, b), List.of(Jstg.Rep.INT), null);
  }

  /**
   * Multi-SCC parity document: cross-SCC calls, a pair ADT with a data-case
   * selector, higher-order application ({@code ap1}/{@code useAp}), a
   * {@code Pap} value ({@code add5}), {@code even}/{@code odd} mutual
   * recursion as a tail-call cycle (links as one SCC; diverges by
   * construction, so link-only), and {@code answer}/{@code mk2}/
   * {@code first37} entries exercising calls plus ADT construction and
   * selection. {@code forty} parameterises the {@code answer} literal for
   * the single-SCC incremental edit; {@code five} parameterises the
   * {@code add5} literal (kept fixed across the edit so exactly one SCC
   * recompiles).
   */
  static Jstg.Doc parityDoc(int five, int forty) {
    String m = "M2";
    Jstg.Ident add = top(m, "add", 0);
    Jstg.Ident a = local("a", 0);
    Jstg.Ident b = local("b", 1);
    Jstg.Bind bAdd = new Jstg.Bind(new Jstg.Binder(add, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(a, List.of(Jstg.Rep.INT), false),
                new Jstg.Binder(b, List.of(Jstg.Rep.INT), false)),
            primop("+#", new Jstg.VarArg(a), new Jstg.VarArg(b)),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident add5 = top(m, "add5", 1);
    Jstg.Bind bAdd5 = new Jstg.Bind(new Jstg.Binder(add5, List.of(Jstg.Rep.LIFTED), true),
        new Jstg.Closure("updatable", "none", List.of(), List.of(),
            new Jstg.App(add, List.of(new Jstg.LitArg(numLit(String.valueOf(5 + five))))),
            List.of(Jstg.Rep.INT), false));
    // ap1 = \f x -> f x  (higher-order application); useAp = ap1 add1 41.
    Jstg.Ident ap1 = top(m, "ap1", 2);
    Jstg.Ident f = local("f", 2);
    Jstg.Ident xAp = local("xAp", 3);
    Jstg.Bind bAp1 = new Jstg.Bind(new Jstg.Binder(ap1, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(f, List.of(Jstg.Rep.LIFTED), false),
                new Jstg.Binder(xAp, List.of(Jstg.Rep.INT), false)),
            new Jstg.App(f, List.of(new Jstg.VarArg(xAp))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident useAp = top(m, "useAp", 9);
    Jstg.Bind bUseAp = new Jstg.Bind(new Jstg.Binder(useAp, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("updatable", "none", List.of(), List.of(),
            new Jstg.App(ap1, List.of(new Jstg.VarArg(top(m, "add1", 10)),
                new Jstg.LitArg(numLit("41")))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident add1 = top(m, "add1", 10);
    Jstg.Ident x1 = local("x1", 4);
    Jstg.Bind bAdd1 = new Jstg.Bind(new Jstg.Binder(add1, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(x1, List.of(Jstg.Rep.INT), false)),
            primop("+#", new Jstg.VarArg(x1), new Jstg.LitArg(numLit("1"))),
            List.of(Jstg.Rep.INT), false));
    // answer = add 40 2  (cross-SCC call; the incremental-edit leaf).
    Jstg.Ident answer = top(m, "answer", 11);
    Jstg.Bind bAnswer = new Jstg.Bind(new Jstg.Binder(answer, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("updatable", "none", List.of(), List.of(),
            new Jstg.App(add, List.of(new Jstg.LitArg(numLit("40")),
                new Jstg.LitArg(numLit(String.valueOf(forty))))),
            List.of(Jstg.Rep.INT), false));
    // mk2 = mkPair 3 4  (ADT construction through a full application).
    Jstg.Ident mk2 = top(m, "mk2", 12);
    Jstg.Bind bMk2 = new Jstg.Bind(new Jstg.Binder(mk2, List.of(Jstg.Rep.LIFTED), true),
        new Jstg.Closure("updatable", "none", List.of(), List.of(),
            new Jstg.App(top(m, "mkPair", 3), List.of(new Jstg.LitArg(numLit("3")),
                new Jstg.LitArg(numLit("4")))),
            List.of(Jstg.Rep.LIFTED), false));
    Jstg.Ident pairCon = con(m, "(,)");
    Jstg.Ident pairTy = tycon(m, "(,)");
    Jstg.Ident mkPair = top(m, "mkPair", 3);
    Jstg.Ident p = local("p", 3);
    Jstg.Ident q = local("q", 4);
    Jstg.Bind bMk = new Jstg.Bind(new Jstg.Binder(mkPair, List.of(Jstg.Rep.LIFTED), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(p, List.of(Jstg.Rep.INT), false),
                new Jstg.Binder(q, List.of(Jstg.Rep.INT), false)),
            new Jstg.ConE(pairCon, List.of(new Jstg.VarArg(p), new Jstg.VarArg(q)),
                List.of(List.of(Jstg.Rep.INT), List.of(Jstg.Rep.INT))),
            List.of(Jstg.Rep.LIFTED), false));
    Jstg.Ident fst = top(m, "fst", 4);
    Jstg.Ident t = local("t", 5);
    Jstg.Ident x = local("x", 6);
    Jstg.Ident y = local("y", 7);
    Jstg.Ident wild = local("wild", 8);
    Jstg.Bind bFst = new Jstg.Bind(new Jstg.Binder(fst, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(t, List.of(Jstg.Rep.LIFTED), false)),
            new Jstg.CaseE(new Jstg.App(t, List.of()),
                new Jstg.Binder(wild, List.of(Jstg.Rep.LIFTED), false),
                new Jstg.AltType("alg", 2, pairTy, Jstg.Rep.LIFTED),
                List.of(new Jstg.Alt("data", pairCon, null,
                    List.of(new Jstg.Binder(x, List.of(Jstg.Rep.INT), false),
                        new Jstg.Binder(y, List.of(Jstg.Rep.INT), false)),
                    new Jstg.App(x, List.of())))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Ident even = top(m, "even", 5);
    Jstg.Ident odd = top(m, "odd", 6);
    Jstg.Ident n1 = local("n1", 9);
    Jstg.Ident n2 = local("n2", 10);
    Jstg.Ident w1 = local("w1", 11);
    Jstg.Ident w2 = local("w2", 12);
    // even/odd call each other in tail position: the reference cycle is real
    // (one two-member SCC through the linker). The bodies diverge by
    // construction, so they are link coverage, not evaluation targets:
    // linking proves the two-member SCC wires up with real compiled
    // cross-SCC calls, but no evaluation target touches them — evaluating
    // either would not terminate.
    Jstg.Closure evenRhs = new Jstg.Closure("reentrant", "none", List.of(),
        List.of(new Jstg.Binder(n1, List.of(Jstg.Rep.INT), false)),
        new Jstg.App(odd, List.of(new Jstg.VarArg(n1))),
        List.of(Jstg.Rep.INT), false);
    Jstg.Closure oddRhs = new Jstg.Closure("reentrant", "none", List.of(),
        List.of(new Jstg.Binder(n2, List.of(Jstg.Rep.INT), false)),
        new Jstg.App(even, List.of(new Jstg.VarArg(n2))),
        List.of(Jstg.Rep.INT), false);
    // go links a let-bound closure over a Pap application (link-only shape:
    // the interpreter never applies a stored Pap).
    Jstg.Ident go = top(m, "go", 7);
    Jstg.Ident z = local("z", 14);
    Jstg.Ident e = local("e", 15);
    Jstg.Expr goB = new Jstg.LetE(false, false,
        List.of(new Jstg.Bind(new Jstg.Binder(e, List.of(Jstg.Rep.INT), false),
            new Jstg.Closure("updatable", "none", List.of(), List.of(),
                new Jstg.App(add1, List.of(new Jstg.VarArg(z))),
                List.of(Jstg.Rep.INT), false))),
        new Jstg.App(add5, List.of(new Jstg.VarArg(e))));
    Jstg.Bind bGo = new Jstg.Bind(new Jstg.Binder(go, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("reentrant", "none", List.of(),
            List.of(new Jstg.Binder(z, List.of(Jstg.Rep.INT), false)), goB,
            List.of(Jstg.Rep.INT), false));
    // first37 = case MkPair 3 4 of (x, y) -> x -# 0  (ADT selection executes
    // through a data-case on a manifest constructor with an OpE selector).
    Jstg.Ident first37 = top(m, "first37", 8);
    Jstg.Ident xF = local("xF", 16);
    Jstg.Ident yF = local("yF", 17);
    Jstg.Ident wF = local("wF", 18);
    Jstg.Bind bFirst = new Jstg.Bind(new Jstg.Binder(first37, List.of(Jstg.Rep.INT), true),
        new Jstg.Closure("updatable", "none", List.of(), List.of(),
            new Jstg.CaseE(
                new Jstg.ConE(pairCon, List.of(new Jstg.LitArg(numLit("3")),
                    new Jstg.LitArg(numLit("4"))),
                    List.of(List.of(Jstg.Rep.INT), List.of(Jstg.Rep.INT))),
                new Jstg.Binder(wF, List.of(Jstg.Rep.LIFTED), false),
                new Jstg.AltType("alg", 2, pairTy, Jstg.Rep.LIFTED),
                List.of(new Jstg.Alt("data", pairCon, null,
                    List.of(new Jstg.Binder(xF, List.of(Jstg.Rep.INT), false),
                        new Jstg.Binder(yF, List.of(Jstg.Rep.INT), false)),
                    primop("-#", new Jstg.VarArg(xF), new Jstg.LitArg(numLit("0")))))),
            List.of(Jstg.Rep.INT), false));
    Jstg.Doc doc = new Jstg.Doc("u", m, List.of(),
        List.of(new Jstg.BindGroup(false, List.of(bAdd)),
            new Jstg.BindGroup(false, List.of(bAdd5)),
            new Jstg.BindGroup(false, List.of(bAdd1)),
            new Jstg.BindGroup(false, List.of(bAp1)),
            new Jstg.BindGroup(false, List.of(bUseAp)),
            new Jstg.BindGroup(false, List.of(bAnswer)),
            new Jstg.BindGroup(false, List.of(bMk)),
            new Jstg.BindGroup(false, List.of(bFst)),
            new Jstg.BindGroup(false, List.of(bMk2)),
            new Jstg.BindGroup(true,
                List.of(new Jstg.Bind(new Jstg.Binder(even, List.of(Jstg.Rep.INT), true), evenRhs),
                    new Jstg.Bind(new Jstg.Binder(odd, List.of(Jstg.Rep.INT), true), oddRhs))),
            new Jstg.BindGroup(false, List.of(bGo)),
            new Jstg.BindGroup(false, List.of(bFirst))),
        Map.of(pairCon.key(),
            new Jstg.Constructor(pairCon, pairTy, 1, 2,
                List.of(Jstg.Rep.INT, Jstg.Rep.INT), null)),
        Map.of(pairTy.key(), new Jstg.TyConEntry(pairTy, List.of(pairCon), List.of(1))),
        Map.of(), new Jstg.Interface("0", Map.of()));
    return doc;
  }

  static String eval(Jstg.Doc doc, String targetKey, List<Long> args) throws Exception {
    try {
      return CasHotEvalWorker.evaluate(
          doc, targetKey, args, 1_000_000L, System.nanoTime() + 5_000_000_000L);
    } catch (Exception e) {
      throw new Exception("evaluate(" + targetKey + " " + args + ") failed: " + e, e);
    }
  }

  static String identOf(Jstg.Doc doc, String module, String name) {
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          Jstg.Ident id = b.binder().id();
          if (module.equals(id.module()) && name.equals(id.name())) {
            return id.key();
          }
        }
      }
    }
    throw new IllegalStateException("no binding " + module + "." + name);
  }

  // ------------------------------------------------------- Loader sandbox (assertion 1)

  static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");

  /**
   * Return a copy of {@code classBytes} with one extra static method whose
   * body is a single {@code ldc} of the forged condy (plus {@code areturn}).
   * The forged entry is unreferenced guest code: {@link ghcjvm.rts.Loader}
   * scans the whole constant pool, so it must refuse the class regardless.
   */
  static byte[] withForgedCondy(
      byte[] classBytes, String methodName, DynamicConstantDesc<?> forged) {
    ClassModel model = ClassFile.of().parse(classBytes);
    return ClassFile.of()
        .transformClass(model, ClassTransform.endHandler(builder -> builder.withMethod(
            methodName,
            MethodTypeDesc.ofDescriptor("()Ljava/lang/Object;"),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL,
            mb -> mb.withCode(cb -> {
              cb.ldc(forged);
              cb.areturn();
            }))));
  }

  static String loaderRejectOf(String internalName, byte[] bytes) {
    try {
      ghcjvm.rts.Loader.check(internalName, internalName, bytes);
      return null;
    } catch (ghcjvm.rts.Loader.Rejected e) {
      return e.getMessage();
    }
  }

  static void loaderSandbox(List<CasCondyEmitter.EmittedScc> sccs) {
    CasCondyEmitter.EmittedScc anchor = null;
    for (CasCondyEmitter.EmittedScc s : sccs) {
      if (!s.deps().isEmpty()) {
        anchor = s;
        break;
      }
    }
    check(anchor != null, "cas-condy emits at least one cross-SCC condy edge");
    if (anchor == null) {
      return;
    }
    // Positive: every emitted SCC (woven or dep-less) passes Loader.check,
    // i.e. the valid CasLinkBootstrap linkage is accepted.
    int accepted = 0;
    for (CasCondyEmitter.EmittedScc s : sccs) {
      String rejection = loaderRejectOf(s.internalName(), s.classBytes());
      check(rejection == null, "Loader.check accepts " + s.internalName()
          + (rejection == null ? "" : " (rejected: " + rejection + ")"));
      if (rejection == null) {
        accepted++;
      }
    }
    System.out.println("loader: accepted " + accepted + "/" + sccs.size() + " emitted SCCs");
    // Positive shape: the woven accessor trio is really present.
    ClassModel woven = ClassFile.of().parse(anchor.classBytes());
    boolean dep = false;
    boolean val = false;
    boolean indy = false;
    for (var method : woven.methods()) {
      if (method.methodName().equalsString("casDep0")) {
        dep = true;
      }
      if (method.methodName().equalsString("casVal0")) {
        val = true;
      }
      if (method.methodName().equalsString("casIndy0")) {
        indy = true;
      }
    }
    check(dep && val && indy, "woven SCC carries casDep0/casVal0/casIndy0 linkage");

    // Negative: forged java/lang/invoke/ConstantBootstraps CONSTANT_Dynamic.
    DirectMethodHandleDesc forgedOwner = MethodHandleDesc.ofMethod(
        DirectMethodHandleDesc.Kind.STATIC,
        ClassDesc.of("java.lang.invoke.ConstantBootstraps"),
        "nullConstant",
        MethodTypeDesc.ofDescriptor("()Ljava/lang/Object;"));
    byte[] forgedBootstraps = withForgedCondy(anchor.classBytes(), "forgedA",
        DynamicConstantDesc.ofNamed(forgedOwner, "k", CD_OBJECT));
    String r1 = loaderRejectOf(anchor.internalName(), forgedBootstraps);
    check(r1 != null && r1.contains("ConstantBootstraps"),
        "Loader.check rejects forged ConstantBootstraps CONSTANT_Dynamic"
            + (r1 == null ? " (ACCEPTED)" : " (" + r1 + ")"));

    // Negative: forged java/lang/Runtime CONSTANT_Dynamic.
    DirectMethodHandleDesc forgedRuntime = MethodHandleDesc.ofMethod(
        DirectMethodHandleDesc.Kind.STATIC,
        ClassDesc.of("java.lang.Runtime"),
        "getRuntime",
        MethodTypeDesc.ofDescriptor("()Ljava/lang/Runtime;"));
    byte[] forgedRuntimeBytes = withForgedCondy(anchor.classBytes(), "forgedB",
        DynamicConstantDesc.ofNamed(forgedRuntime, "k", CD_OBJECT));
    String r2 = loaderRejectOf(anchor.internalName(), forgedRuntimeBytes);
    check(r2 != null && r2.contains("Runtime"),
        "Loader.check rejects forged Runtime CONSTANT_Dynamic"
            + (r2 == null ? " (ACCEPTED)" : " (" + r2 + ")"));

    // Negative: guest MethodHandle smuggled as a CasLinkBootstrap static arg.
    byte[] forgedArg = withForgedCondy(anchor.classBytes(), "forgedC",
        DynamicConstantDesc.ofNamed(
            CasCondyEmitter.BSM_INFO, "k", CD_OBJECT, CasCondyEmitter.BSM_INFO));
    String r3 = loaderRejectOf(anchor.internalName(), forgedArg);
    check(r3 != null && r3.contains("CAS") && r3.contains("static argument"),
        "Loader.check rejects guest MethodHandle static arg to CasLinkBootstrap"
            + (r3 == null ? " (ACCEPTED)" : " (" + r3 + ")"));
  }

  // ------------------------------------------ parity + incremental (assertion 2)

  static void parityAndIncremental() throws Exception {
    CasStore store = CasStore.inMemory();
    Jstg.Doc doc = parityDoc(0, 2);
    String answer = identOf(doc, "M2", "answer");
    String useAp = identOf(doc, "M2", "useAp");
    String add5 = identOf(doc, "M2", "add5");
    String even = identOf(doc, "M2", "even");
    String odd = identOf(doc, "M2", "odd");
    String mk2 = identOf(doc, "M2", "mk2");
    String first37 = identOf(doc, "M2", "first37");

    CasCondyEmitter.LinkResult cold = CasCondyEmitter.linkDoc(doc, store);
    check(cold.sccs().size() > 1, "cas-condy partitions into multiple SCCs ("
        + cold.sccs().size() + ")");
    check(cold.compiledSccs() == cold.sccs().size() && cold.cachedSccs() == 0,
        "cold link compiles every SCC (compiled=" + cold.compiledSccs()
            + " cached=" + cold.cachedSccs() + ")");
    // Mutual recursion links as one two-member SCC.
    boolean evenOddTogether = false;
    for (CasCondyEmitter.SccUnit unit : CasCondyEmitter.partition(doc)) {
      if (unit.members().contains(even) && unit.members().contains(odd)
          && unit.members().size() == 2) {
        evenOddTogether = true;
      }
    }
    check(evenOddTogether, "even/odd link as one two-member SCC");
    loaderSandbox(cold.sccs());

    // Execution parity: exact evaluated results through the linked program.
    // even/odd are link-only (their tail-call cycle diverges by construction).
    check(eval(doc, answer, List.of()).equals("42"), "parity answer==42 (cross-SCC call)");
    check(eval(doc, useAp, List.of()).equals("42"), "parity useAp==42 (higher-order)");
    check(eval(doc, add5, List.of()).equals("<closure>"), "parity add5 is a Pap value");
    check(eval(doc, mk2, List.of()).equals("(,) 3 4"), "parity mk2 builds the pair");
    check(eval(doc, first37, List.of()).equals("3"), "parity first37==3 (ADT selection)");

    // Warm relink: full cache reuse.
    CasCondyEmitter.LinkResult warm = CasCondyEmitter.linkDoc(doc, store);
    check(warm.compiledSccs() == 0 && warm.cachedSccs() == cold.sccs().size(),
        "warm relink reuses every SCC (compiled=" + warm.compiledSccs()
            + " cached=" + warm.cachedSccs() + ")");

    // Single-SCC leaf edit (answer literal 2 -> 3): exactly one recompile.
    Jstg.Doc edited = parityDoc(0, 3);
    CasCondyEmitter.LinkResult incr = CasCondyEmitter.linkDoc(edited, store);
    check(incr.compiledSccs() == 1,
        "single-SCC edit recompiles exactly one SCC (compiled=" + incr.compiledSccs()
            + " cached=" + incr.cachedSccs() + ")");
    String answerE = identOf(edited, "M2", "answer");
    String first37E = identOf(edited, "M2", "first37");
    check(eval(edited, answerE, List.of()).equals("43"), "incremental answer==43");
    check(eval(edited, first37E, List.of()).equals("3"), "incremental first37==3");
    System.out.println("parity: sccs=" + cold.sccs().size()
        + " coldCompiled=" + cold.compiledSccs()
        + " warmCached=" + warm.cachedSccs()
        + " incrCompiled=" + incr.compiledSccs());
  }

  // ------------------------------------------- 5000-mutation GC proof (assertion 3)

  static long metaspaceUsedBytes() {
    for (MemoryPoolMXBean bean : ManagementFactory.getMemoryPoolMXBeans()) {
      if ("Metaspace".equals(bean.getName())) {
        return bean.getUsage().getUsed();
      }
    }
    throw new IllegalStateException("no Metaspace memory pool found");
  }

  static void settleGc() throws InterruptedException {
    for (int i = 0; i < 3; i++) {
      System.gc();
      Thread.sleep(100L);
    }
  }

  static void gcUnloading() throws Exception {
    final int mutations = 5_000;
    CasStore store = CasStore.inMemory();
    CasCondyEmitter.LinkResult linked = CasCondyEmitter.linkDoc(parityDoc(0, 2), store);
    byte[] smallest = null;
    for (CasCondyEmitter.EmittedScc s : linked.sccs()) {
      if (smallest == null || s.classBytes().length < smallest.length) {
        smallest = s.classBytes();
      }
    }
    check(smallest != null, "GC proof has class bytes to mutate");
    if (smallest == null) {
      return;
    }
    final String internalName = ClassFile.of().parse(smallest).thisClass().asInternalName();

    settleGc();
    long m0 = metaspaceUsedBytes();
    ghcjvm.rts.CasHiddenLoader loader = new ghcjvm.rts.CasHiddenLoader(null);
    List<WeakReference<Class<?>>> refs = new ArrayList<>(mutations);
    long peak = m0;
    int nonHidden = 0;
    for (int i = 0; i < mutations; i++) {
      ghcjvm.rts.CasClassData data =
          new ghcjvm.rts.CasClassData(Map.of(), Map.of(), Map.of());
      ghcjvm.rts.CasHiddenLoader.DefinedScc defined = loader.defineScc(
          String.format("%08x", i), internalName, internalName, smallest, data, false);
      if (!defined.clazz().isHidden()) {
        nonHidden++;
      }
      refs.add(new WeakReference<>(defined.clazz()));
      defined = null;
      data = null;
      if ((i & 511) == 511) {
        peak = Math.max(peak, metaspaceUsedBytes());
      }
    }
    check(nonHidden == 0, "all " + mutations + " mutation classes are hidden");
    peak = Math.max(peak, metaspaceUsedBytes());
    loader.dropCandidates();
    int cleared = 0;
    for (int round = 0; round < 15 && cleared < mutations; round++) {
      System.gc();
      Thread.sleep(200L);
      int n = 0;
      for (WeakReference<Class<?>> ref : refs) {
        if (ref.get() == null) {
          n++;
        }
      }
      cleared = n;
    }
    long m1 = metaspaceUsedBytes();
    System.out.println("gc: mutations=" + mutations + " unloaded=" + cleared
        + " metaspaceBefore=" + m0 + " metaspacePeak=" + peak + " metaspaceAfter=" + m1);
    check(cleared > 4_000,
        "weak hidden classes unload under GC (unloaded=" + cleared + " of " + mutations + ")");
    long transientGrowth = Math.max(0L, peak - m0);
    long retainedGrowth = Math.max(0L, m1 - m0);
    boolean driftOk = transientGrowth == 0
        || retainedGrowth * 4 < transientGrowth
        || retainedGrowth <= (1L << 20);
    check(driftOk, "Metaspace drift bounded (retained=" + retainedGrowth
        + " transient=" + transientGrowth + ")");
  }

  // ---------------------------------------------- C2 condy hot loop (assertion 4)

  static void condyHotLoop(List<CasCondyEmitter.EmittedScc> sccs) throws Exception {
    CasCondyEmitter.EmittedScc anchor = null;
    for (CasCondyEmitter.EmittedScc s : sccs) {
      if (!s.deps().isEmpty()) {
        anchor = s;
        break;
      }
    }
    check(anchor != null, "hot loop has a woven SCC to define");
    if (anchor == null) {
      return;
    }
    final int calls = 50_000;
    ghcjvm.rts.CasClassData data = new ghcjvm.rts.CasClassData(
        Map.of(), Map.of(0, "cas-hot-ok"), Map.of());
    ghcjvm.rts.CasHiddenLoader loader = new ghcjvm.rts.CasHiddenLoader(null);
    ghcjvm.rts.CasHiddenLoader.DefinedScc defined = loader.defineScc(
        "hotloop", anchor.internalName(), anchor.internalName(),
        anchor.classBytes(), data, false);
    java.lang.reflect.Method casVal0 =
        defined.clazz().getDeclaredMethod("casVal0");
    casVal0.setAccessible(true);
    Object first = casVal0.invoke(null);
    check("cas-hot-ok".equals(first), "condyClosure resolves settled value (got " + first + ")");
    for (int i = 0; i < 5_000; i++) {
      Object v = casVal0.invoke(null);
      if (!"cas-hot-ok".equals(v)) {
        check(false, "hot-loop warmup stable (got " + v + " at " + i + ")");
        return;
      }
    }
    long start = System.nanoTime();
    int ok = 0;
    for (int i = 0; i < calls; i++) {
      if ("cas-hot-ok".equals(casVal0.invoke(null))) {
        ok++;
      }
    }
    long elapsedNs = System.nanoTime() - start;
    System.out.println("hotloop: calls=" + calls + " ok=" + ok + " ms=" + elapsedNs / 1_000_000L
        + " nsPerCall=" + elapsedNs / Math.max(1, calls));
    check(ok == calls, "C2 condy hot loop resolves " + calls + " calls (ok=" + ok + ")");
    loader.dropCandidates();
  }

  // --------------------------------------------------- aot byte identity (assertion 5)

  static byte[] sha256(byte[] bytes) throws Exception {
    return MessageDigest.getInstance("SHA-256").digest(bytes);
  }

  static String hex(byte[] bytes) {
    StringBuilder sb = new StringBuilder(bytes.length * 2);
    for (byte b : bytes) {
      sb.append(Character.forDigit((b >> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  static void aotByteIdentity() throws Exception {
    Path repoRoot = Path.of(System.getProperty("user.dir"));
    Path fixture = repoRoot.resolve("frontend/test/scope/expected/ControlSameBA.jstg.json");
    check(Files.isRegularFile(fixture), "byte-identity fixture exists (" + fixture + ")");
    if (!Files.isRegularFile(fixture)) {
      return;
    }
    Path tmp = Files.createTempDirectory("cas-slice2-identity");
    Path aotJar = tmp.resolve("aot.jar");
    Path condyJar = tmp.resolve("condy.jar");
    Path casDir = tmp.resolve("cas");
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String cp = System.getProperty("java.class.path");
    ProcessBuilder aot = new ProcessBuilder(javaBin, "-cp", cp,
        "ghcjvm.compiler.Main", "--jar", aotJar.toString(), fixture.toString());
    aot.inheritIO();
    int aotRc = aot.start().waitFor();
    ProcessBuilder condy = new ProcessBuilder(javaBin, "-cp", cp,
        "ghcjvm.compiler.Main", "--jar", condyJar.toString(),
        "--link-mode=cas-condy", "--cas-dir", casDir.toString(), fixture.toString());
    condy.inheritIO();
    int condyRc = condy.start().waitFor();
    check(aotRc == 0, "--link-mode=aot compiles fixture (rc=" + aotRc + ")");
    check(condyRc == 0, "--link-mode=cas-condy compiles fixture (rc=" + condyRc + ")");
    if (aotRc != 0 || condyRc != 0) {
      return;
    }
    byte[] aotBytes = Files.readAllBytes(aotJar);
    byte[] condyBytes = Files.readAllBytes(condyJar);
    check(aotBytes.length == condyBytes.length
        && MessageDigest.isEqual(sha256(aotBytes), sha256(condyBytes)),
        "aot and cas-condy JARs byte-identical (sha256=" + hex(sha256(aotBytes)) + ")");
    boolean storePopulated = Files.isDirectory(casDir)
        && Files.list(casDir).findAny().isPresent();
    check(storePopulated, "cas-condy run populates the content-addressed store");
  }

  // ------------------------------------------------------------- entry point

  public static void main(String[] args) throws Exception {
    // Assertion 2 (which also feeds 1 and 4 with real woven bytes).
    parityAndIncremental();
    // Assertion 3.
    gcUnloading();
    // Assertion 4: fresh link for an independent hot-loop episode.
    CasStore hotStore = CasStore.inMemory();
    CasCondyEmitter.LinkResult hotLinked = CasCondyEmitter.linkDoc(parityDoc(0, 2), hotStore);
    condyHotLoop(hotLinked.sccs());
    // Assertion 5.
    aotByteIdentity();
    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " checks failed");
    }
  }
}
