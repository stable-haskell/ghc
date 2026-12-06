// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import ghcjvm.rts.Info;
import java.lang.classfile.ClassFile;
import java.util.ArrayList;
import java.util.List;

/**
 * Multi-save REF case-resume gate: a nested strict/join/worker
 * ({@code $wgo}-style) case resume may keep several saved references
 * live across an inner case, and an arm that only threads saved state
 * may deliver no fresh value. See Note [Multi-save nested case
 * resumes] in {@link ModuleCodeWriter} and {@link
 * FinishedModuleReplay}.
 *
 * <p>Builds a synthetic three-method REF case group (one FUNCTION entry
 * plus a two-save resume and a zero-result one-save resume, exactly the
 * producer idiom the Haskell lowering emits) through {@link
 * ModuleCodeWriter#buildCollection}, parses the bytes with the
 * HotSpot class-file API, defines and instantiates the class (linkage
 * runs the VM verifier), and pins the runtime {@link Info} banks.
 * Every malformed placement row must still refuse deterministically.
 */
public final class MultiSaveResumeCheck {
  private static final String OWNER = "hs/u/M";
  private static final String BINARY = "hs.u.M";
  private static final String DESCRIPTOR = "(Lghcjvm/rts/Fiber;)I";
  private static final String DOCHASH = "a".repeat(64);
  private static final String SRCHASH = "b".repeat(64);

  private MultiSaveResumeCheck() {}

  private static int checks = 0;
  private static int failures = 0;

  private static void check(String name, boolean cond) {
    checks++;
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    } else {
      System.out.println("ok " + name);
    }
  }

  private static void expectRefused(String name, Runnable build, String want) {
    checks++;
    try {
      build.run();
    } catch (FinishedModuleReplay.FinishedRefused r) {
      if (r.getMessage() != null && r.getMessage().contains(want)) {
        System.out.println("ok " + name);
        return;
      }
      failures++;
      System.out.println("FAIL " + name + ": wrong refusal: " + r.getMessage());
      return;
    }
    failures++;
    System.out.println("FAIL " + name + ": accepted a malformed placement");
  }

  private static FinishedModuleReplay.Binding binding() {
    return new FinishedModuleReplay.Binding(
        "binding", "u", "M", "v", "v", null, null);
  }

  private static FinishedModuleReplay.MethodInfo info(
      int index, FinishedModuleReplay.InfoKind kind, String name,
      int formal, int inW, int inR, int savedW, int savedR) {
    return new FinishedModuleReplay.MethodInfo(
        index, kind, name, formal, inW, inR, savedW, savedR, false);
  }

  private static FinishedModuleReplay.FinishedMethod method(
      FinishedModuleReplay.Binding bind, String name, int maxLocals,
      List<FinishedModuleReplay.MethodInfo> infos, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(
        bind, OWNER, name, DESCRIPTOR, DOCHASH, SRCHASH, maxLocals, infos, code);
  }

  private static FinishedModuleReplay.LoadOp aload(int slot) {
    return new FinishedModuleReplay.LoadOp("aload", slot);
  }

  private static FinishedModuleReplay.StoreOp astore(int slot) {
    return new FinishedModuleReplay.StoreOp("astore", slot);
  }

  private static FinishedModuleReplay.LdcIntOp ldc(int value) {
    return new FinishedModuleReplay.LdcIntOp(value);
  }

  private static FinishedModuleReplay.Op pop() {
    return new FinishedModuleReplay.PopOp();
  }

  private static FinishedModuleReplay.Op ireturn() {
    return new FinishedModuleReplay.IReturnOp();
  }

  private static FinishedModuleReplay.Op aaload() {
    return new FinishedModuleReplay.ArrayOp("aaload");
  }

  private static FinishedModuleReplay.Op aastore() {
    return new FinishedModuleReplay.ArrayOp("aastore");
  }

  private static FinishedModuleReplay.InvokeOp popR() {
    return new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;");
  }

  private static FinishedModuleReplay.InvokeOp pushInfo() {
    return new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V");
  }

  private static FinishedModuleReplay.InvokeOp reserveCurrentSegment() {
    return new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z");
  }

  private static FinishedModuleReplay.InvokeOp reserveFailed() {
    return new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "reserveFailed", "()I");
  }

  private static FinishedModuleReplay.FieldOp rBank() {
    return new FinishedModuleReplay.FieldOp(
        "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;");
  }

  /** Owned resume-edge window publishing the given info index. */
  private static List<FinishedModuleReplay.Op> edgeTo(int index) {
    return List.of(aload(1), aload(0),
        new FinishedModuleReplay.FieldOp(
            "getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        ldc(index), aaload(), pushInfo());
  }

  /** Stable current-segment reserve prefix with the untouched failure return. */
  private static List<FinishedModuleReplay.Op> stableReserve(String ready) {
    return List.of(aload(1), ldc(1), ldc(0), reserveCurrentSegment(),
        new FinishedModuleReplay.IfNeOp(ready), aload(1), reserveFailed(), ireturn(),
        new FinishedModuleReplay.LabelOp(ready));
  }

  /** Producer-idiom republish triple: {@code r[0] = local}. */
  private static List<FinishedModuleReplay.Op> republish(int local) {
    return List.of(aload(1), rBank(), ldc(0), aload(local), aastore());
  }

  private static FinishedModuleReplay.FinishedMethod entry(
      FinishedModuleReplay.Binding bind) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(stableReserve("ok"));
    code.addAll(edgeTo(1));
    code.addAll(edgeTo(2));
    code.addAll(List.of(ldc(0), ireturn()));
    return method(bind, "b0", 2,
        List.of(info(0, FinishedModuleReplay.InfoKind.FUNCTION, "e", 1, 0, 0, 0, 0)),
        List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod resume(
      FinishedModuleReplay.Binding bind, String ready,
      int label, int formal, int incoming, int saved, int maxLocals, int... locals) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(stableReserve(ready));
    code.addAll(List.of(aload(1), popR(), pop()));
    for (int local : locals) {
      code.addAll(List.of(aload(1), popR(), astore(local)));
      code.addAll(republish(local));
    }
    code.addAll(List.of(ldc(0), ireturn()));
    return method(bind, "b" + label, maxLocals,
        List.of(info(label, FinishedModuleReplay.InfoKind.RETURN_POINT, "s",
            formal, 0, incoming, 0, saved)),
        List.copyOf(code));
  }

  private static ModuleCodeWriter.ModuleSpec spec(
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<FinishedModuleReplay.Binding> bindings) {
    return new ModuleCodeWriter.ModuleSpec(BINARY, methods, bindings,
        List.of(), List.of(), List.of(), 0);
  }

  private static List<FinishedModuleReplay.FinishedMethod> validMethods(
      FinishedModuleReplay.Binding bind) {
    return List.of(
        entry(bind),
        resume(bind, "resume1", 1, 1, 1, 2, 4, 2, 3),
        resume(bind, "resume2", 2, 0, 0, 1, 3, 2));
  }

  /** Child-first loader: defines the generated module next to the RTS. */
  private static final class GeneratedLoader extends ClassLoader {
    GeneratedLoader() {
      super(MultiSaveResumeCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void positive() throws Exception {
    FinishedModuleReplay.Binding bind = binding();
    List<FinishedModuleReplay.Binding> bindings = List.of(bind, bind, bind);
    byte[] bytes = ModuleCodeWriter.buildCollection(spec(validMethods(bind), bindings));
    check("multi-save group builds", bytes.length > 0);
    // Structural parse plus linkage: defining and instantiating the
    // class runs the HotSpot verifier over the emitted bodies.
    check("multi-save group class parses",
        ClassFile.of().parse(bytes).thisClass().asInternalName().equals(OWNER));
    Class<?> generated = new GeneratedLoader().define(bytes);
    Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[3], new Object[0], new Info[0]);
    check("multi-save group defines and links", instance != null);
    Info one = (Info) generated.getMethod("info", int.class).invoke(instance, 1);
    check("two-save resume keeps formal 1", one.formalArity == 1);
    check("two-save resume keeps one incoming REF", one.refArgs == 1);
    check("two-save resume keeps two saved REFs", one.refSlots == 2);
    Info two = (Info) generated.getMethod("info", int.class).invoke(instance, 2);
    check("zero-result resume keeps formal 0", two.formalArity == 0);
    check("zero-result resume keeps one saved REF", two.refSlots == 1);
  }

  private static List<FinishedModuleReplay.FinishedMethod> withInfo(
      FinishedModuleReplay.Binding bind, int position, FinishedModuleReplay.MethodInfo mutated) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(validMethods(bind));
    FinishedModuleReplay.FinishedMethod m = methods.get(position);
    methods.set(position, method(bind, "b" + mutated.index(), m.maxLocals(),
        List.of(mutated), m.code()));
    return methods;
  }

  private static List<FinishedModuleReplay.FinishedMethod> withCode(
      FinishedModuleReplay.Binding bind, int position, List<FinishedModuleReplay.Op> code) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(validMethods(bind));
    FinishedModuleReplay.FinishedMethod m = methods.get(position);
    methods.set(position, method(bind, m.name(), m.maxLocals(), m.infos(), code));
    return methods;
  }

  private static List<FinishedModuleReplay.Op> resumeCode(String ready, int... locals) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(stableReserve(ready));
    code.addAll(List.of(aload(1), popR(), pop()));
    for (int local : locals) {
      code.addAll(List.of(aload(1), popR(), astore(local)));
      code.addAll(republish(local));
    }
    code.addAll(List.of(ldc(0), ireturn()));
    return code;
  }

  private static void perMethodNegatives() {
    FinishedModuleReplay.Binding bind = binding();
    List<FinishedModuleReplay.Binding> bindings = List.of(bind, bind, bind);
    List<FinishedModuleReplay.Op> shared = resumeCode("resume1", 2, 2);
    expectRefused("shared saved local refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withCode(bind, 1, shared), bindings)),
        "distinct bounded local");
    List<FinishedModuleReplay.Op> gapped = new ArrayList<>(resumeCode("resume1", 2, 3));
    gapped.add(12, pop());
    expectRefused("payload gap refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withCode(bind, 1, gapped), bindings)),
        "densely packed");
    List<FinishedModuleReplay.Op> unrooted = new ArrayList<>(resumeCode("resume1", 2, 3));
    unrooted.remove(27);
    expectRefused("missing republish refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withCode(bind, 1, unrooted), bindings)),
        "bounded republish window");
    expectRefused("saved/emitted count mismatch refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 3)),
            bindings)),
        "wrong pop/info count");
  }

  private static void negatives() {
    FinishedModuleReplay.Binding bind = binding();
    List<FinishedModuleReplay.Binding> bindings = List.of(bind, bind, bind);
    expectRefused("duplicate resume label refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 2,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 0, 0, 1)),
            bindings)),
        "not one ordered group");
    expectRefused("gapped resume label refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 2,
            info(5, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 0, 0, 1)),
            bindings)),
        "not one ordered group");
    expectRefused("saved count overflow refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 64)),
            bindings)),
        "resume geometry disagrees");
    expectRefused("incoming count overflow refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 64, 0, 64, 0, 2)),
            bindings)),
        "resume geometry disagrees");
    expectRefused("formal/incoming mismatch refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 2, 0, 1, 0, 2)),
            bindings)),
        "resume geometry disagrees");
    expectRefused("incoming word bank refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 1, 1, 0, 2)),
            bindings)),
        "resume geometry disagrees");
    expectRefused("saved word bank refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 1, 2)),
            bindings)),
        "resume geometry disagrees");
    expectRefused("function resume role refuses",
        () -> ModuleCodeWriter.buildCollection(spec(withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.FUNCTION, "s", 1, 0, 1, 0, 2)),
            bindings)),
        "resume geometry disagrees");
  }

  private static void verifyRefused(
      String name, FinishedModuleReplay.FinishedMethod mutant, String want) {
    checks++;
    try {
      FinishedModuleReplay.verify(mutant, List.of(mutant));
    } catch (FinishedModuleReplay.FinishedRefused r) {
      if (r.getMessage() != null && r.getMessage().contains(want)) {
        System.out.println("ok " + name);
        return;
      }
      failures++;
      System.out.println("FAIL " + name + ": wrong refusal: " + r.getMessage());
      return;
    }
    failures++;
    System.out.println("FAIL " + name + ": accepted a malformed placement");
  }

  /**
   * The per-method saved-pop gate fires before the group geometry
   * gate, so these rows pin its exact messages directly: count
   * agreement, formal/incoming agreement, and the multi-save role.
   * The incoming word bank is intentionally absent here — the
   * per-method pop gate does not inspect word banks, and the group
   * geometry gate above owns that refusal.
   */
  private static void methodNegatives() {
    FinishedModuleReplay.Binding bind = binding();
    verifyRefused("saved overflow method-gate refuses",
        withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 64))
            .get(1),
        "wrong pop/info count");
    verifyRefused("incoming overflow method-gate refuses",
        withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 64, 0, 64, 0, 2))
            .get(1),
        "formal disagrees with its incoming count");
    verifyRefused("formal mismatch method-gate refuses",
        withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 2, 0, 1, 0, 2))
            .get(1),
        "formal disagrees with its incoming count");
    verifyRefused("saved word bank method-gate refuses",
        withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 1, 2))
            .get(1),
        "multi-save REF resume info");
    verifyRefused("function role method-gate refuses",
        withInfo(bind, 1,
            info(1, FinishedModuleReplay.InfoKind.FUNCTION, "s", 1, 0, 1, 0, 2))
            .get(1),
        "multi-save REF resume info");
  }

  public static void main(String[] args) throws Exception {
    positive();
    negatives();
    perMethodNegatives();
    methodNegatives();
    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
