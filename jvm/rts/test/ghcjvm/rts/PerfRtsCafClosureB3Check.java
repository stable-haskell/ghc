// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.ClassFile;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 {@code perf} slice check: hot RTS apply / PAP / CAF / closure / info /
 * con fast paths under C2 {@code FreqInlineSize} (325 B).
 *
 * <p>The slice touches only {@code Pap.java} (shared {@code
 * alreadySaturated} / {@code saturationCapacityFault} / {@code
 * finishUnderFailure} / {@code ofFunctionArityFailure} / {@code
 * canonicalRepsLenFailure} / {@code canonicalRepsMaskFailure} / {@code
 * concatRepsLenFailure} cold builders plus the {@code Note [B3 Caf Closure
 * Inline Budget]} home), {@code CafRegistry.java} ({@code refuseNullKeyCell}
 * / {@code refuseNullKey} / {@code refuseStageActive} / {@code refuseNoStage}
 * cold builders), {@code CafBootstrap.java} (shared cold {@code slowKey}
 * builder for the back-compat entry and the per-site key), {@code
 * ApplyBootstrap.java} (cold {@code rejectLinkType} builder), {@code
 * Info.java} (shared cold {@code heapAttachedFailure} builder), and {@code
 * Code.java} (cold {@code unwindEmpty} builder). {@code Apply},
 * {@code ApplyFrame}, {@code ApStack}, {@code ApStackValOps}, {@code
 * CafEntryOps}, {@code Closure}, {@code Con}, and {@code PapSpecializer}
 * already carry their B3 splits and are pinned here, not re-edited.
 *
 * <p>Every split is a pure code motion: same faults, same messages, same
 * order, same fuel/register/explicit-stack discipline
 * (INV-STACK-001..005), same CAF ownership (INV-RTS-003: no
 * {@code <clinit>}, no sticky failure), same VarHandle/JMM ordering
 * (INV-RTS-004). Zero new flags, zero benchmark/symbol mentions
 * (INV-QUAL-006).
 *
 * <ul>
 *   <li>regression: the new cold helpers exist only with the slice; every
 *       hot tail fits C2 {@code FreqInlineSize} (325 B) with zero {@code
 *       invokedynamic} string concats.</li>
 *   <li>positive (+): function-value cache identity, flat word/ref/void
 *       extension, saturated fast entry (direct and {@code Closure}
 *       arms), the shared saturation-capacity fault, descriptor/
 *       canonical-reps sharing, CAF thunk-cell sharing plus Con-cell
 *       seal/reset plus back-compat key equality, registry roundtrip, and
 *       the ApStack value miss arm.</li>
 *   <li>negative (-): every outlined refusal fails closed with the exact
 *       pre-B3 class and message (over/under-application, capacity,
 *       formal-0, reps validation, null carrier, link-stage misuse,
 *       bootstrap type/null, missing cell, heap double-attach, empty
 *       unwind).</li>
 * </ul>
 *
 * <p>Mode-agnostic by construction: no timing, no allocation counters, no
 * property reads. Run in all four triad modes (default, {@code -Xint},
 * {@code -XX:+UseCompactObjectHeaders}, {@code
 * -Dghcjvm.allowUserFfi=true}).
 */
public final class PerfRtsCafClosureB3Check {
  private PerfRtsCafClosureB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3c-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3c-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ------------------------------------------------------------ scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------ bytecode inspection oracles

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    Class<?> lookup = cls;
    if (cls.getEnclosingClass() != null) {
      lookup = cls.getEnclosingClass();
      resource = lookup.getSimpleName() + "$" + cls.getSimpleName() + ".class";
    }
    try (InputStream in = lookup.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        var code = mm.code();
        if (code.isEmpty()) {
          continue;
        }
        final int[] shape = {0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                shape[1]++;
              }
            }
          }
        }
        out.put(mm.methodName().stringValue() + mm.methodType().stringValue(), shape);
      }
    }
    return out;
  }

  private static void budget(Map<String, int[]> shapes, String name, String tag, int bound) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      check("budget-present-" + tag, true);
      check("budget-" + tag, e.getValue()[0] <= bound,
          e.getKey() + "=" + e.getValue()[0] + "B (bound " + bound + "B)");
    }
    if (!found) {
      check("budget-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> pap = codeShapes(Pap.class);
    Map<String, int[]> cafr = codeShapes(CafRegistry.class);
    Map<String, int[]> cafb = codeShapes(CafBootstrap.class);
    Map<String, int[]> boot = codeShapes(ApplyBootstrap.class);
    Map<String, int[]> info = codeShapes(Info.class);
    Map<String, int[]> code = codeShapes(Code.class);
    // B3 hot core: every outlined hot tail fits HotSpot C2 FreqInlineSize.
    budget(pap, "applyWord", "pap-apply-word", 325);
    budget(pap, "applyRef", "pap-apply-ref", 325);
    budget(pap, "applyVoid", "pap-apply-void", 325);
    budget(pap, "ofFunction", "pap-of-function", 325);
    budget(pap, "canonicalReps", "pap-canonical", 325);
    budget(pap, "concatReps", "pap-concat", 325);
    budget(pap, "descriptor", "pap-descriptor", 325);
    budget(pap, "enter", "pap-enter", 325);
    budget(pap, "enterWithWordKnown", "pap-enter-w", 325);
    budget(pap, "enterWithRefKnown", "pap-enter-r", 325);
    budget(pap, "enterWithVoidKnown", "pap-enter-v", 325);
    budget(pap, "installCaptures", "pap-install", 325);
    budget(pap, "installCapturesInto", "pap-install-static", 325);
    budget(pap, "enterFromStack", "pap-enter-stack", 325);
    budget(pap, "finishUnder", "pap-finish-under", 325);
    budget(pap, "apply1W", "pap-closure-1w", 325);
    budget(pap, "apply1R", "pap-closure-1r", 325);
    budget(cafr, "get", "cafr-get", 325);
    budget(cafr, "putIfAbsent", "cafr-put", 325);
    budget(cafr, "lookup", "cafr-lookup", 325);
    budget(cafr, "register", "cafr-register", 325);
    budget(cafr, "commitLinkStage", "cafr-commit", 325);
    budget(cafb, "slowGetKeyed", "caf-slow", 325);
    budget(cafb, "slowGet", "caf-slow4", 325);
    budget(cafb, "bootstrap", "caf-link", 325);
    budget(boot, "expect", "boot-expect", 325);
    budget(info, "attachHeapInfo", "info-attach", 325);
    budget(info, "attachHeapInfoLazy", "info-attach-lazy", 325);
    budget(code, "unwind", "code-unwind", 325);
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, Map<String, int[]>> owners = new HashMap<>();
    owners.put("Pap", codeShapes(Pap.class));
    owners.put("CafRegistry", codeShapes(CafRegistry.class));
    owners.put("CafBootstrap", codeShapes(CafBootstrap.class));
    owners.put("ApplyBootstrap", codeShapes(ApplyBootstrap.class));
    owners.put("Info", codeShapes(Info.class));
    owners.put("Code", codeShapes(Code.class));
    String[] hot = {"applyWord", "applyRef", "applyVoid", "ofFunction",
        "canonicalReps", "concatReps", "descriptor", "enter",
        "enterWithWordKnown", "enterWithRefKnown", "enterWithVoidKnown",
        "installCaptures", "installCapturesInto", "enterFromStack",
        "finishUnder", "apply1W", "apply1R", "apply2WW", "apply2RR",
        "apply2WR", "apply2RW", "get", "putIfAbsent", "lookup", "register",
        "commitLinkStage", "slowGetKeyed", "slowGet", "bootstrap",
        "expect", "attachHeapInfo", "attachHeapInfoLazy", "unwind"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + " indy=" + e.getValue()[1]);
          }
        }
      }
    }
    check("hot-zero-indy", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"Pap#alreadySaturated",
        "Pap#saturationCapacityFault",
        "Pap#finishUnderFailure",
        "Pap#ofFunctionArityFailure",
        "Pap#canonicalRepsLenFailure",
        "Pap#canonicalRepsMaskFailure",
        "Pap#concatRepsLenFailure",
        "CafRegistry#refuseNullKeyCell",
        "CafRegistry#refuseNullKey",
        "CafRegistry#refuseStageActive",
        "CafRegistry#refuseNoStage",
        "CafBootstrap#slowKey",
        "ApplyBootstrap#rejectLinkType",
        "Info#heapAttachedFailure",
        "Code#unwindEmpty"};
    List<String> missing = new ArrayList<>();
    for (String helper : helpers) {
      String cls = helper.substring(0, helper.indexOf('#'));
      String method = helper.substring(helper.indexOf('#') + 1);
      boolean found = false;
      try {
        Class<?> c = Class.forName("ghcjvm.rts." + cls);
        for (Method m : c.getDeclaredMethods()) {
          if (m.getName().equals(method)) {
            found = true;
            break;
          }
        }
      } catch (ClassNotFoundException e) {
        // Falls through to missing below.
      }
      if (!found) {
        missing.add(helper);
      }
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  // ------------------------------------------------------- positive (+)

  private static boolean saturatedOk(int status, Fiber f) {
    return (status == Abi.CONTINUE || status == Abi.YIELD) && f.next != null;
  }

  private static void plusFunctionCache() {
    Info fun = funInfo("b3c-fun", 1, 0, 1);
    Pap a = Pap.ofFunction(fun);
    Pap b = Pap.ofFunction(fun);
    check("plus-offunction-cache", a == b && a.arityLeft == 1,
        "function value is cached per entry");
  }

  private static void plusFlatExtension() {
    Info fun = funInfo("b3c-flat", 1, 1, 3);
    Pap p0 = Pap.ofFunction(fun);
    Object r1 = p0.applyWord(7L);
    check("plus-extend-word",
        r1 instanceof Pap p1 && p1.arityLeft == 2 && p1.wordCount() == 1,
        "word extension stays a PAP");
    Object r2 = ((Pap) r1).applyRef(Con.of0(1));
    check("plus-extend-ref",
        r2 instanceof Pap p2 && p2.arityLeft == 1 && p2.refCount() == 1,
        "ref extension stays a PAP");
    Object r3 = ((Pap) r2).applyVoid();
    check("plus-extend-void",
        r3 instanceof Pap.Saturated sat && sat.words().length == 1 && sat.refs().length == 1,
        "void extension saturates with both lanes");
  }

  private static void plusSaturatedEnter() {
    Fiber f = fiber();
    Info fun = funInfo("b3c-sat", 1, 0, 1);
    Pap pap = Pap.ofFunction(fun);
    int st = Pap.enterWithWord(f, pap, 9L);
    check("plus-sat-enter-word", saturatedOk(st, f) && f.next == fun && f.w[0] == 9L,
        "saturating word enter installs the lane, status=" + st);
    f = fiber();
    Info funR = funInfo("b3c-satr", 0, 1, 1);
    Pap papR = Pap.ofFunction(funR);
    Object arg = Con.of0(4);
    int stR = Pap.enterWithRef(f, papR, arg);
    check("plus-sat-enter-ref", saturatedOk(stR, f) && f.next == funR && f.r[0] == arg,
        "saturating ref enter installs the lane, status=" + stR);
    f = fiber();
    int stC = pap.apply1W(f, 11L);
    check("plus-closure-1w", saturatedOk(stC, f) && f.next == fun,
        "Closure.apply1W saturates exactly, status=" + stC);
    f = fiber();
    int stC2 = papR.apply1R(f, arg);
    check("plus-closure-1r", saturatedOk(stC2, f) && f.next == funR,
        "Closure.apply1R saturates exactly, status=" + stC2);
  }

  private static void plusSaturationCapacityFault() {
    Fiber f = fiber();
    Info fun = funInfo("b3c-cap", 1, 0, 1);
    Pap.Saturated sat =
        new Pap.Saturated(fun, new long[Abi.REGISTER_CAPACITY + 1], new Object[0]);
    int st = Pap.enter(f, sat);
    check("plus-sat-capacity",
        st == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("register capacity"),
        "oversized saturation faults, got: " + f.faultMessage());
  }

  private static void plusDescriptorSharing() {
    Info a = Pap.descriptor("b3c-desc");
    Info b = Pap.descriptor("b3c-desc");
    check("plus-descriptor-cache", a == b, "descriptor is interned per name");
    check("plus-descriptor-anon", Pap.descriptor(null) == Pap.descriptor(null),
        "anonymous descriptor is canonical");
    byte[] reps = Pap.canonicalReps(0b11, 2);
    check("plus-canonical-reps",
        reps == Pap.canonicalReps(0b11, 2)
            && reps[0] == Abi.REP_REF && reps[1] == Abi.REP_REF,
        "canonical reps are shared per mask/len");
  }

  private static Thunk cafThunk(String name) {
    return Thunk.cafThunk(Info.thunk(new DoneCode(name), 0, name));
  }

  private static void plusCafRoundtrip() {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    Thunk cell = cafThunk("b3c-cell");
    check("plus-caf-register", CafRegistry.register("B3CM.b3c", cell) == cell,
        "first registration wins");
    check("plus-caf-lookup", CafRegistry.lookup("B3CM.b3c") == cell,
        "registry returns the resident");
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
  }

  private static void plusCafSealAndBackCompat() throws Exception {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    Con value = Con.of0(21);
    CafRegistry.register("B3CM.b3seal", value);
    CallSite site = CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
        CafBootstrap.CALLSITE_TYPE, "B3CU", "B3CM", "b3seal");
    check("plus-caf-seal-con", CafBootstrap.isSealedForTest(site),
        "manifest Con seals at link");
    Object viaKeyed =
        CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) site, "B3CM.b3seal");
    Object viaCompat =
        CafBootstrap.slowGet((CafBootstrap.CafSite) site, "B3CU", "B3CM", "b3seal");
    check("plus-caf-backcompat", viaKeyed == value && viaCompat == value,
        "four-arg slow path builds the identical key");
    CafBootstrap.resetAll();
    check("plus-caf-reset", !CafBootstrap.isSealedForTest(site),
        "resetAll returns the site to the slow path");
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
  }

  private static void plusApStackMiss() {
    Fiber f = fiber();
    Object input = Con.of0(5);
    int st = ApStackValOps.get(f, input, 0);
    check("plus-apstackval-miss",
        st == Abi.RETURN && f.w[0] == 0 && f.r[0] == input, "non-ApStack echoes");
  }

  // ------------------------------------------------------- negative (-)

  private static void negPapHelpers() throws Exception {
    Method already = Pap.class.getDeclaredMethod("alreadySaturated");
    already.setAccessible(true);
    // The builder returns the refusal for the call site to throw (so the
    // hot tails keep a single `athrow` with no message assembly inline).
    Object refusal = already.invoke(null);
    check("neg-already-saturated",
        refusal instanceof IllegalStateException
            && "PAP is already saturated".equals(((Throwable) refusal).getMessage()),
        "got: " + refusal);
    Method cap = Pap.class.getDeclaredMethod("saturationCapacityFault", Fiber.class);
    cap.setAccessible(true);
    Fiber f = fiber();
    Object st = cap.invoke(null, f);
    check("neg-sat-capacity-shared",
        Integer.valueOf(Abi.FAULT).equals(st) && f.faultMessage() != null
            && f.faultMessage().contains("PAP saturation exceeds register capacity"),
        "got: " + f.faultMessage());
    Method under = Pap.class.getDeclaredMethod("finishUnderFailure", Fiber.class, Object.class);
    under.setAccessible(true);
    Fiber f2 = fiber();
    Object st2 = under.invoke(null, f2, Integer.valueOf(9));
    check("neg-finish-under",
        Integer.valueOf(Abi.FAULT).equals(st2) && f2.faultMessage() != null
            && f2.faultMessage().contains("PAP apply returned unexpected"),
        "got: " + f2.faultMessage());
  }

  private static void negPapValidation() {
    try {
      Pap.ofFunction(funInfo("b3c-zero", 0, 0, 0));
      check("neg-offunction-formal0", false, "formal-0 must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-offunction-formal0",
          e.getMessage() != null && e.getMessage().contains("formal 0 is entered, never a value"),
          e.getMessage());
    }
    try {
      Pap.ofFunction(null);
      check("neg-offunction-null", false, "null must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-offunction-null",
          e.getMessage() != null && e.getMessage().contains("requires a FUNCTION Info"),
          e.getMessage());
    }
    try {
      Pap.canonicalReps(0, 9);
      check("neg-canonical-len", false, "len 9 must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-canonical-len",
          e.getMessage() != null && e.getMessage().contains("canonicalReps len out of range"),
          e.getMessage());
    }
    try {
      Pap.canonicalReps(0b100, 2);
      check("neg-canonical-mask", false, "wide mask must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-canonical-mask",
          e.getMessage() != null && e.getMessage().contains("canonicalReps bitmask out of range"),
          e.getMessage());
    }
    try {
      Pap.concatReps(Pap.EMPTY_REPS, 0, 9);
      check("neg-concat-len", false, "suffix len 9 must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-concat-len",
          e.getMessage() != null && e.getMessage().contains("concatReps suffixLen out of range"),
          e.getMessage());
    }
  }

  private static void negRegistryRefusals() {
    try {
      CafRegistry.lookup(null);
      check("neg-cafr-null-key", false, "null key must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-cafr-null-key", "CAF key".equals(e.getMessage()), e.getMessage());
    }
    try {
      CafRegistry.RUNTIME.putIfAbsent(null, Con.of0(1));
      check("neg-cafr-null-cell", false, "null key must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-cafr-null-cell", "CAF key and cell".equals(e.getMessage()), e.getMessage());
    }
    CafRegistry.beginLinkStage();
    try {
      CafRegistry.beginLinkStage();
      check("neg-link-stage-twice", false, "nested link stage must refuse");
    } catch (IllegalStateException e) {
      check("neg-link-stage-twice",
          e.getMessage() != null && e.getMessage().contains("already active"),
          e.getMessage());
    } finally {
      CafRegistry.abortLinkStageIfActive();
    }
    try {
      CafRegistry.commitLinkStage();
      check("neg-commit-no-stage", false, "commit without a stage must refuse");
    } catch (IllegalStateException e) {
      check("neg-commit-no-stage",
          e.getMessage() != null && e.getMessage().contains("no CAF link stage"),
          e.getMessage());
    }
    try {
      CafRegistry.abortLinkStage();
      check("neg-abort-no-stage", false, "abort without a stage must refuse");
    } catch (IllegalStateException e) {
      check("neg-abort-no-stage",
          e.getMessage() != null && e.getMessage().contains("no CAF link stage"),
          e.getMessage());
    }
  }

  private static void negBootstrapRefusals() throws Exception {
    try {
      CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
          MethodType.methodType(void.class), "B3CU", "B3CM", "b3x");
      check("neg-cafboot-type", false, "wrong call-site type must refuse");
    } catch (BootstrapMethodError e) {
      check("neg-cafboot-type",
          e.getMessage() != null && e.getMessage().contains("call-site type"),
          e.getMessage());
    }
    try {
      CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
          CafBootstrap.CALLSITE_TYPE, "B3CU", null, "b3x");
      check("neg-cafboot-null", false, "null module must refuse");
    } catch (BootstrapMethodError e) {
      check("neg-cafboot-null",
          e.getMessage() != null && e.getMessage().contains("requires (unit, module, symbol)"),
          e.getMessage());
    }
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    CallSite site = CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
        CafBootstrap.CALLSITE_TYPE, "B3CU", "B3CM", "b3missing");
    try {
      CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) site, "B3CM.b3missing");
      check("neg-caf-missing", false, "unknown cell must refuse");
    } catch (IllegalStateException e) {
      check("neg-caf-missing",
          e.getMessage() != null && e.getMessage().contains("no CAF cell for"),
          e.getMessage());
    } finally {
      CafRegistry.resetForTests();
      CafBootstrap.resetForTest();
    }
    Method expect = ApplyBootstrap.class.getDeclaredMethod("expect", MethodType.class,
        MethodType.class);
    expect.setAccessible(true);
    try {
      expect.invoke(null, MethodType.methodType(void.class),
          MethodType.methodType(int.class, Fiber.class, Object.class));
      check("neg-link-type", false, "wrong indy type must refuse");
    } catch (java.lang.reflect.InvocationTargetException e) {
      check("neg-link-type",
          e.getCause() instanceof IllegalArgumentException
              && e.getCause().getMessage() != null
              && e.getCause().getMessage().contains("bad indy type"),
          "got: " + e.getCause());
    }
  }

  private static void negInfoAndCodeRefusals() {
    Info info = funInfo("b3c-attach", 0, 0, 1);
    info.attachHeapInfoLazy(() -> null);
    try {
      info.attachHeapInfoLazy(() -> null);
      check("neg-heap-double-attach", false, "second attach must refuse");
    } catch (IllegalStateException e) {
      check("neg-heap-double-attach",
          e.getMessage() != null && e.getMessage().contains("already attached"),
          e.getMessage());
    }
    try {
      info.attachHeapInfo(null);
      check("neg-heap-null", false, "null attach must refuse");
    } catch (NullPointerException e) {
      check("neg-heap-null",
          e.getMessage() != null && e.getMessage().contains("attachHeapInfo null"),
          e.getMessage());
    }
    try {
      new DoneCode("b3c-unwind").unwind(fiber());
      check("neg-unwind-empty", false, "empty unwind must refuse");
    } catch (IllegalStateException e) {
      check("neg-unwind-empty", "unwind of empty stack".equals(e.getMessage()),
          e.getMessage());
    }
  }

  // ------------------------------------------------------------------ run

  static int run() {
    try {
      coldHelpersPresent();
    } catch (Throwable t) {
      check("refl-ran", false, t.toString());
      return finish();
    }
    try {
      inlineBudgets();
    } catch (Throwable t) {
      check("budgets-ran", false, t.toString());
    }
    try {
      hotZeroIndy();
    } catch (Throwable t) {
      check("indy-ran", false, t.toString());
    }
    try {
      plusFunctionCache();
      plusFlatExtension();
      plusSaturatedEnter();
      plusSaturationCapacityFault();
      plusDescriptorSharing();
      plusCafRoundtrip();
      plusCafSealAndBackCompat();
      plusApStackMiss();
    } catch (Throwable t) {
      check("plus-ran", false, t.toString());
    }
    try {
      negPapHelpers();
      negPapValidation();
      negRegistryRefusals();
      negBootstrapRefusals();
      negInfoAndCodeRefusals();
    } catch (Throwable t) {
      check("neg-ran", false, t.toString());
    }
    return finish();
  }

  private static int finish() {
    if (FAILURES.isEmpty()) {
      System.out.println("caf-closure-b3-cases ok (" + passed + " checks)");
      return 0;
    }
    System.out.println("caf-closure-b3-cases FAIL " + FAILURES);
    return 1;
  }

  public static void main(String[] args) {
    System.exit(run());
  }
}

