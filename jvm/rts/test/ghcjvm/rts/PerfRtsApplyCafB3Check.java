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
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf} B3 triad check: Apply/CAF fast-path cold-diagnostic outlining.
 *
 * <p>The slice touches only {@code Apply.java} (shared {@code
 * faultSaturationCapacity} cold arm for the four {@code enterSaturated*}
 * register tails) and {@code ApplyBootstrap.java} (the same shared cold arm
 * for the four {@code enter*Registers} tails, plus the {@code
 * rejectExactSiteType}/{@code rejectUnknownFastSite} link-time refusal
 * builders). The other six lane files ({@code ApplyFrame}, {@code ApStack},
 * {@code ApStackValOps}, {@code CafBootstrap}, {@code CafEntryOps}, {@code
 * CafRegistry}) already carry the B3 split (lane-reader {@code *Slow} twins,
 * {@code probeFrame}/fault builders, keyed CAF slow path, entry cold-fault
 * builders, staged-link fast path) and are pinned here, not re-edited.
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
 *   <li>positive (+): saturated void/ref/word/RR apply, RR/RW/WR/WW
 *       extension, CAF thunk-cell sharing plus Con-cell seal/reset, ApStack
 *       value miss arms, and ApplyFrame descriptor identity.</li>
 *   <li>negative (-): null targets, formal-0 and non-function faults with
 *       byte-identical messages, oversaturation refusal, the shared
 *       saturation-capacity fault, unknown-CAF-cell refusal, non-thunk entry
 *       refusal, double link-stage refusal, ApStack value refusals, and the
 *       link-time refusal-builder messages.</li>
 * </ul>
 *
 * <p>Mode-agnostic by construction: no timing, no allocation counters, no
 * property reads. Run in all four triad modes (default, {@code -Xint},
 * {@code -XX:+UseCompactObjectHeaders}, {@code
 * -Dghcjvm.allowUserFfi=true}).
 */
public final class PerfRtsApplyCafB3Check {
  private PerfRtsApplyCafB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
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
    Map<String, int[]> apply = codeShapes(Apply.class);
    Map<String, int[]> bootstrap = codeShapes(ApplyBootstrap.class);
    Map<String, int[]> frame = codeShapes(ApplyFrame.class);
    Map<String, int[]> apstack = codeShapes(ApStack.class);
    Map<String, int[]> apval = codeShapes(ApStackValOps.class);
    Map<String, int[]> cafb = codeShapes(CafBootstrap.class);
    Map<String, int[]> cafe = codeShapes(CafEntryOps.class);
    Map<String, int[]> cafr = codeShapes(CafRegistry.class);
    Class<?> enter = Class.forName("ghcjvm.rts.ApStack$Enter");
    Map<String, int[]> enterShapes = codeShapes(enter);
    Class<?> entry = Class.forName("ghcjvm.rts.CafEntryOps$Entry");
    Map<String, int[]> entryShapes = codeShapes(entry);
    Class<?> guard = Class.forName("ghcjvm.rts.CafEntryOps$Guard");
    Map<String, int[]> guardShapes = codeShapes(guard);
    // B3 hot core: every outlined hot tail fits HotSpot C2 FreqInlineSize.
    budget(apply, "enterSaturatedRR", "apply-sat-rr", 325);
    budget(apply, "enterSaturatedRW", "apply-sat-rw", 325);
    budget(apply, "enterSaturatedWR", "apply-sat-wr", 325);
    budget(apply, "enterSaturatedWW", "apply-sat-ww", 325);
    budget(apply, "drainApply", "apply-drain", 325);
    budget(apply, "applyVoid", "apply-void", 325);
    budget(apply, "applyRef", "apply-ref", 325);
    budget(apply, "applyWord", "apply-word", 325);
    budget(apply, "enterOrDrainVoid", "apply-drain-void", 325);
    budget(apply, "wordAt", "apply-wordat", 325);
    budget(apply, "refAt", "apply-refat", 325);
    budget(apply, "copyWordsInto", "apply-copyw", 325);
    budget(apply, "copyRefsInto", "apply-copyr", 325);
    budget(bootstrap, "enterRRRegisters", "boot-reg-rr", 325);
    budget(bootstrap, "enterRWRegisters", "boot-reg-rw", 325);
    budget(bootstrap, "enterWRRegisters", "boot-reg-wr", 325);
    budget(bootstrap, "enterWWRegisters", "boot-reg-ww", 325);
    budget(bootstrap, "fastVoid", "boot-fast-void", 325);
    budget(bootstrap, "fastRef", "boot-fast-ref", 325);
    budget(bootstrap, "fastWord", "boot-fast-word", 325);
    budget(frame, "run", "frame-run", 325);
    budget(apstack, "wordsToRestore", "apstack-words", 325);
    budget(apstack, "refsToRestore", "apstack-refs", 325);
    budget(enterShapes, "run", "apstack-enter-run", 325);
    budget(apval, "get", "apval-get", 325);
    budget(apval, "probeFrame", "apval-probe", 325);
    budget(cafb, "slowGetKeyed", "caf-slow", 325);
    budget(cafb, "bootstrap", "caf-link", 325);
    budget(cafe, "guardedApply", "caf-guard", 325);
    budget(entryShapes, "run", "caf-entry-run", 325);
    budget(guardShapes, "run", "caf-guard-run", 325);
    budget(cafr, "get", "cafr-get", 325);
    budget(cafr, "putIfAbsent", "cafr-put", 325);
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, Map<String, int[]>> owners = new HashMap<>();
    owners.put("Apply", codeShapes(Apply.class));
    owners.put("ApplyBootstrap", codeShapes(ApplyBootstrap.class));
    owners.put("ApStackValOps", codeShapes(ApStackValOps.class));
    owners.put("CafBootstrap", codeShapes(CafBootstrap.class));
    owners.put("CafEntryOps", codeShapes(CafEntryOps.class));
    owners.put("CafRegistry", codeShapes(CafRegistry.class));
    String[] hot = {"enterSaturatedRR", "enterSaturatedRW", "enterSaturatedWR",
        "enterSaturatedWW", "drainApply", "applyVoid", "applyRef", "applyWord",
        "enterOrDrainVoid", "wordAt", "refAt", "copyWordsInto", "copyRefsInto",
        "enterRRRegisters", "enterRWRegisters", "enterWRRegisters", "enterWWRegisters",
        "fastVoid", "fastRef", "fastWord", "slowGetKeyed", "get", "probeFrame",
        "guardedApply", "putIfAbsent"};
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
    String[] helpers = {"Apply#faultSaturationCapacity",
        "ApplyBootstrap#faultSaturationCapacity",
        "ApplyBootstrap#rejectExactSiteType",
        "ApplyBootstrap#rejectUnknownFastSite",
        "Apply#faultNonFunctionVoid", "Apply#faultFormalZero",
        "Apply#faultNonFunction", "Apply#faultUnexpectedResult",
        "Apply#rejectOversaturated",
        "ApStackValOps#probeFrame",
        "CafEntryOps#guardedApply",
        "CafBootstrap#missingCell"};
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

  private static void plusSaturatedApplies() {
    Fiber f = fiber();
    Pap voidPap = Pap.ofFunction(funInfo("b3-void", 0, 0, 1));
    check("plus-sat-void", saturatedOk(Apply.applyVoid(f, voidPap), f), "void saturate");
    f = fiber();
    Pap refPap = Pap.ofFunction(funInfo("b3-ref", 0, 1, 1));
    check("plus-sat-ref",
        saturatedOk(Apply.applyRef(f, refPap, Con.of0(3)), f), "ref saturate");
    f = fiber();
    Pap wordPap = Pap.ofFunction(funInfo("b3-word", 1, 0, 1));
    check("plus-sat-word", saturatedOk(Apply.applyWord(f, wordPap, 42L), f),
        "word saturate");
    f = fiber();
    Pap rrPap = Pap.ofFunction(funInfo("b3-rr", 0, 2, 2));
    check("plus-sat-rr",
        saturatedOk(Apply.applyRR(f, rrPap, Con.of0(1), Con.of0(2)), f), "rr saturate");
  }

  private static void plusExtensions() {
    Pap baseRR = Pap.ofFunction(funInfo("b3-xrr", 0, 3, 3));
    Object extRR = Apply.papExtendRR(baseRR, Con.of0(1), Con.of0(2));
    check("plus-extend-rr",
        extRR instanceof Pap p && p.arityLeft == 1, "rr extend folds two refs");
    Pap baseRW = Pap.ofFunction(funInfo("b3-xrw", 1, 2, 3));
    Object extRW = Apply.papExtendRW(baseRW, Con.of0(1), 7L);
    check("plus-extend-rw",
        extRW instanceof Pap p && p.arityLeft == 1, "rw extend folds ref+word");
    Pap baseWR = Pap.ofFunction(funInfo("b3-xwr", 1, 2, 3));
    Object extWR = Apply.papExtendWR(baseWR, 7L, Con.of0(1));
    check("plus-extend-wr",
        extWR instanceof Pap p && p.arityLeft == 1, "wr extend folds word+ref");
    Pap baseWW = Pap.ofFunction(funInfo("b3-xww", 3, 0, 3));
    Object extWW = Apply.papExtendWW(baseWW, 7L, 8L);
    check("plus-extend-ww",
        extWW instanceof Pap p && p.arityLeft == 1, "ww extend folds two words");
  }

  private static Thunk cafThunk(String name) {
    return Thunk.cafThunk(Info.thunk(new DoneCode(name), 0, name));
  }

  private static void plusCafSharing() throws Exception {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    Thunk cell = cafThunk("b3-sharing");
    check("plus-caf-register", CafRegistry.register("B3M.b3shr", cell) == cell,
        "first registration wins");
    check("plus-caf-lookup", CafRegistry.lookup("B3M.b3shr") == cell,
        "registry returns the resident");
    CallSite site = CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
        CafBootstrap.CALLSITE_TYPE, "B3U", "B3M", "b3shr");
    check("plus-caf-thunk-unsealed", !CafBootstrap.isSealedForTest(site),
        "thunk cell must not seal");
    Object got = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) site, "B3M.b3shr");
    check("plus-caf-thunk-cell", got == cell, "unevaluated thunk returns the cell");
    Object again = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) site, "B3M.b3shr");
    check("plus-caf-no-sticky", again == cell && !CafBootstrap.isSealedForTest(site),
        "repeat load still returns the cell, still unsealed");
  }

  private static void plusCafSealReset() throws Exception {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    Con value = Con.of0(11);
    CafRegistry.register("B3M.b3seal", value);
    CallSite site = CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
        CafBootstrap.CALLSITE_TYPE, "B3U", "B3M", "b3seal");
    check("plus-caf-seal-con", CafBootstrap.isSealedForTest(site),
        "manifest Con seals at link");
    Object got = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) site, "B3M.b3seal");
    check("plus-caf-seal-value", got == value, "sealed load returns the value");
    CafBootstrap.resetAll();
    check("plus-caf-reset", !CafBootstrap.isSealedForTest(site),
        "resetAll returns the site to the slow path");
    Object back = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) site, "B3M.b3seal");
    check("plus-caf-reseal", back == value && CafBootstrap.isSealedForTest(site),
        "slow load re-seals the manifest value");
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
  }

  private static void plusApStackVal() {
    Fiber f = fiber();
    Object input = Con.of0(5);
    int st = ApStackValOps.get(f, input, 0);
    check("plus-apstackval-miss",
        st == Abi.RETURN && f.w[0] == 0 && f.r[0] == input, "non-ApStack echoes");
    check("plus-frame-infos",
        ApplyFrame.word().name.equals("<apply/w>")
            && ApplyFrame.ref().name.equals("<apply/r>")
            && ApplyFrame.voidFrame().name.equals("<apply/v>"),
        "frame descriptors keep their ABI names");
  }

  // ------------------------------------------------------- negative (-)

  private static void negNullTargets() {
    check("neg-null-void", Apply.applyVoid(fiber(), null) == Abi.FAULT, "void null");
    check("neg-null-ref",
        Apply.applyRef(fiber(), null, Con.of0(1)) == Abi.FAULT, "ref null");
    check("neg-null-word", Apply.applyWord(fiber(), null, 1L) == Abi.FAULT, "word null");
  }

  private static void negShapeFaults() {
    Fiber f = fiber();
    Info zero = funInfo("b3-zero", 0, 0, 0);
    check("neg-formal0", Apply.applyRef(f, zero, Con.of0(1)) == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("formal-0"),
        "formal-0 refuses, got: " + f.faultMessage());
    f = fiber();
    check("neg-nonfunction", Apply.applyRef(f, Integer.valueOf(7), Con.of0(1)) == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("non-function"),
        "non-function refuses, got: " + f.faultMessage());
    f = fiber();
    check("neg-nonfunction-void", Apply.applyVoid(f, "nope") == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("non-function value"),
        "void non-function refuses, got: " + f.faultMessage());
  }

  private static void negOversaturate() {
    Pap p1 = Pap.ofFunction(funInfo("b3-one", 0, 2, 1));
    try {
      Apply.papExtendRR(p1, Con.of0(1), Con.of0(2));
      check("neg-oversaturate", false, "extension of arityLeft-1 must refuse");
    } catch (IllegalStateException e) {
      check("neg-oversaturate",
          e.getMessage() != null && e.getMessage().contains("oversaturates"), e.getMessage());
    }
  }

  private static void negSaturationCapacity() throws Exception {
    Method m = Apply.class.getDeclaredMethod("faultSaturationCapacity", Fiber.class);
    m.setAccessible(true);
    Object st = m.invoke(null, fiber());
    check("neg-saturation-capacity", Integer.valueOf(Abi.FAULT).equals(st),
        "shared Apply cold arm faults");
    Method b = ApplyBootstrap.class.getDeclaredMethod("faultSaturationCapacity", Fiber.class);
    b.setAccessible(true);
    Object bst = b.invoke(null, fiber());
    check("neg-bootstrap-capacity", Integer.valueOf(Abi.FAULT).equals(bst),
        "shared bootstrap cold arm faults");
  }

  private static void negCafRefusals() throws Exception {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    CallSite site = CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
        CafBootstrap.CALLSITE_TYPE, "B3U", "B3M", "b3missing");
    try {
      CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) site, "B3M.b3missing");
      check("neg-caf-missing", false, "unknown cell must refuse");
    } catch (IllegalStateException e) {
      check("neg-caf-missing",
          e.getMessage() != null && e.getMessage().contains("no CAF cell for"),
          e.getMessage());
    }
    try {
      CafEntryOps.entry("not-a-thunk", "B3Root");
      check("neg-caf-entry-arg", false, "non-thunk entry cell must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-caf-entry-arg",
          e.getMessage() != null && e.getMessage().contains("registry Thunk cell"),
          e.getMessage());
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
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
  }

  private static void negApStackVal() {
    Fiber f = fiber();
    ApStack empty = new ApStack(List.of());
    check("neg-apstackval-negative", ApStackValOps.get(f, empty, -1) == Abi.FAULT,
        "negative needle faults");
    f = fiber();
    check("neg-apstackval-oob", ApStackValOps.get(f, empty, 0) == Abi.FAULT,
        "empty capture faults");
  }

  private static void negBuilderMessages() throws Exception {
    Method u = ApplyBootstrap.class.getDeclaredMethod("rejectUnknownFastSite", String.class);
    u.setAccessible(true);
    Object e = u.invoke(null, "fastNope");
    check("neg-unknown-site",
        e instanceof IllegalArgumentException
            && ((IllegalArgumentException) e).getMessage().contains("unknown fast site: fastNope"),
        "builder message, got: " + e);
    Method x = ApplyBootstrap.class.getDeclaredMethod("rejectExactSiteType",
        java.lang.invoke.MethodType.class);
    x.setAccessible(true);
    Object n = x.invoke(null, java.lang.invoke.MethodType.methodType(void.class));
    check("neg-exact-site",
        n instanceof java.lang.NoSuchMethodException
            && ((java.lang.NoSuchMethodException) n).getMessage()
                .contains("unsupported exact PIC site type"),
        "builder message, got: " + n);
    Method g = CafEntryOps.class.getDeclaredMethod("guardedApply", Fiber.class, Object.class);
    g.setAccessible(true);
    Object st = g.invoke(null, fiber(), Integer.valueOf(9));
    check("neg-guarded-value", Integer.valueOf(Abi.FAULT).equals(st),
        "guarded non-action value faults");
  }

  // ------------------------------------------------------------------ run

  static int run() {
    try {
      coldHelpersPresent();
    } catch (Throwable t) {
      check("refl-ran", false, t.toString());
    }
    try {
      inlineBudgets();
    } catch (Throwable t) {
      check("budget-ran", false, t.toString());
    }
    try {
      hotZeroIndy();
    } catch (Throwable t) {
      check("indy-ran", false, t.toString());
    }
    try {
      plusSaturatedApplies();
    } catch (Throwable t) {
      check("plus-sat-ran", false, t.toString());
    }
    try {
      plusExtensions();
    } catch (Throwable t) {
      check("plus-ext-ran", false, t.toString());
    }
    try {
      plusCafSharing();
    } catch (Throwable t) {
      check("plus-caf-share-ran", false, t.toString());
    }
    try {
      plusCafSealReset();
    } catch (Throwable t) {
      check("plus-caf-seal-ran", false, t.toString());
    }
    try {
      plusApStackVal();
    } catch (Throwable t) {
      check("plus-apval-ran", false, t.toString());
    }
    try {
      negNullTargets();
    } catch (Throwable t) {
      check("neg-null-ran", false, t.toString());
    }
    try {
      negShapeFaults();
    } catch (Throwable t) {
      check("neg-shape-ran", false, t.toString());
    }
    try {
      negOversaturate();
    } catch (Throwable t) {
      check("neg-over-ran", false, t.toString());
    }
    try {
      negSaturationCapacity();
    } catch (Throwable t) {
      check("neg-cap-ran", false, t.toString());
    }
    try {
      negCafRefusals();
    } catch (Throwable t) {
      check("neg-caf-ran", false, t.toString());
    }
    try {
      negApStackVal();
    } catch (Throwable t) {
      check("neg-apval-ran", false, t.toString());
    }
    try {
      negBuilderMessages();
    } catch (Throwable t) {
      check("neg-builder-ran", false, t.toString());
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      return FAILURES.size();
    }
    System.out.println("apply-caf-b3-cases ok " + passed + " passed");
    return 0;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }
}
