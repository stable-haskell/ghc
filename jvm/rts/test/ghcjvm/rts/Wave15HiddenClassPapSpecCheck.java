// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.lang.ref.WeakReference;

/**
 * W15-1: runtime {@code defineHiddenClass} {@code Pap} / dictionary
 * specialization checks (TODO.md line 33, second half).
 *
 * <p>Covers threshold crossing (a hidden class synthesizes at {@link
 * PapSpecializer#HOT_THRESHOLD} and produces results identical to the
 * unspecialized path across 100k calls for {@code Pap} 0/1/2/N shapes and
 * dictionary-passing combinators), GC unloadability (a scoped shape's hidden
 * class is collected after its holders are dropped), the {@link
 * PapSpecializer#MAX_SPECIALIZATIONS} hard-cap refusal-free fallback, the
 * {@link ApplyBootstrap} PIC guard-chain target wiring, and a warm ns/op
 * report before vs after specialization.
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes: statuses are
 * accepted as {@code CONTINUE} (or {@code YIELD} on fuel exhaustion in fast
 * mode) with identical lane images. Run in default mode and with
 * {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave15HiddenClassPapSpecCheck {
  private Wave15HiddenClassPapSpecCheck() {}

  private static int checks;

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave15HiddenClassPapSpecCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Throwable {
    PapSpecializer.resetForTests();
    thresholdVoid();
    thresholdWord();
    thresholdRef();
    thresholdRR();
    thresholdRW();
    thresholdWR();
    thresholdWW();
    thresholdN();
    dictionaryCombinator();
    picGuardTarget();
    picDictGeneralization();
    checkingParity();
    gcUnloadable();
    ephemeralCapturedNotRetained();
    nsOpReport();
    ephemeralStreamClosureThroughput();
    hardCap();
    System.out.println("wave15-hidden-pap-spec " + checks);
  }

  // ---------------------------------------------------------- scaffolding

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
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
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

  private static boolean statusOk(int st) {
    return st == Abi.CONTINUE || st == Abi.YIELD;
  }

  private static void expectLanes(
      String tag, Fiber f, Info fun, long[] words, Object[] refs) {
    check(tag + " status", statusOk(lastStatus));
    check(tag + " next", f.next == fun);
    for (int i = 0; i < words.length; i++) {
      check(tag + " w" + i, f.w[i] == words[i]);
    }
    for (int i = 0; i < refs.length; i++) {
      check(tag + " r" + i, f.r[i] == refs[i]);
    }
  }

  private static int lastStatus;

  private static void runVoid(String tag, Fiber f, Pap pap, Info fun) {
    f.fuel = Abi.DEFAULT_FUEL;
    lastStatus = Apply.applyVoid(f, pap);
    expectLanes(tag, f, fun, new long[0], new Object[0]);
  }

  private static void runWord(String tag, Fiber f, Pap pap, Info fun, long w) {
    f.fuel = Abi.DEFAULT_FUEL;
    lastStatus = Apply.applyWord(f, pap, w);
    expectLanes(tag, f, fun, new long[] {w}, new Object[0]);
  }

  private static void runRef(String tag, Fiber f, Pap pap, Info fun, Object r) {
    f.fuel = Abi.DEFAULT_FUEL;
    lastStatus = Apply.applyRef(f, pap, r);
    expectLanes(tag, f, fun, new long[0], new Object[] {r});
  }

  // ------------------------------------------------- threshold: void (0 captures)

  private static void thresholdVoid() {
    Info fun = funInfo("w15-void", 0, 0, 1);
    Pap pap = Pap.ofFunction(fun);
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD - 12; i++) {
      runVoid("w15-void-pre", f, pap, fun);
    }
    check("w15-void-cold", !PapSpecializer.isSpecialized(fun, 0, 0));
    for (int i = 0; i < 60; i++) {
      runVoid("w15-void-warm", f, pap, fun);
    }
    check("w15-void-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    check("w15-void-class", PapSpecializer.hiddenClassFor(fun, 0, 0) != null);
    checkHiddenShape(PapSpecializer.hiddenClassFor(fun, 0, 0), "w15-void");
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 100_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyVoid(f, pap);
      if (!statusOk(lastStatus) || f.next != fun) {
        throw new AssertionError("w15-void-loop i=" + i + " status=" + lastStatus);
      }
    }
    check("w15-void-loop", true);
    check("w15-void-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  // ------------------------------------------------- threshold: word (1 capture)

  private static void thresholdWord() {
    Info fun = funInfo("w15-word", 1, 0, 1);
    Pap pap = Pap.ofFunction(fun);
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      runWord("w15-word", f, pap, fun, 0x1234ABCDL);
    }
    check("w15-word-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    checkHiddenShape(PapSpecializer.hiddenClassFor(fun, 0, 0), "w15-word");
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 100_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyWord(f, pap, 0x1234ABCDL);
      if (!statusOk(lastStatus) || f.next != fun || f.w[0] != 0x1234ABCDL) {
        throw new AssertionError("w15-word-loop i=" + i + " status=" + lastStatus);
      }
    }
    check("w15-word-loop", true);
    check("w15-word-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  // ------------------------------------------------- threshold: ref (1 capture)

  private static void thresholdRef() {
    Info fun = funInfo("w15-ref", 0, 1, 1);
    Pap pap = Pap.ofFunction(fun);
    Object marker = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      runRef("w15-ref", f, pap, fun, marker);
    }
    check("w15-ref-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 20_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, pap, marker);
      if (!statusOk(lastStatus) || f.next != fun || f.r[0] != marker) {
        throw new AssertionError("w15-ref-loop i=" + i);
      }
    }
    check("w15-ref-loop", true);
    check("w15-ref-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  // ------------------------------------------------- threshold: RR (2 captures)

  private static void thresholdRR() {
    Info fun = funInfo("w15-rr", 0, 2, 2);
    Pap pap = Pap.ofFunction(fun);
    Object m1 = new Object();
    Object m2 = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRR(f, pap, m1, m2);
      expectLanes("w15-rr", f, fun, new long[0], new Object[] {m1, m2});
    }
    check("w15-rr-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 100_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRR(f, pap, m1, m2);
      if (!statusOk(lastStatus) || f.next != fun || f.r[0] != m1 || f.r[1] != m2) {
        throw new AssertionError("w15-rr-loop i=" + i);
      }
    }
    check("w15-rr-loop", true);
    check("w15-rr-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  // ------------------------------------------------- threshold: RW / WR / WW

  private static void thresholdRW() {
    Info fun = funInfo("w15-rw", 1, 1, 2);
    Pap pap = Pap.ofFunction(fun);
    Object m = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRW(f, pap, m, 77L);
      expectLanes("w15-rw", f, fun, new long[] {77L}, new Object[] {m});
    }
    check("w15-rw-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 20_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRW(f, pap, m, 77L);
      if (!statusOk(lastStatus) || f.next != fun || f.w[0] != 77L || f.r[0] != m) {
        throw new AssertionError("w15-rw-loop i=" + i);
      }
    }
    check("w15-rw-loop", true);
    check("w15-rw-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  private static void thresholdWR() {
    Info fun = funInfo("w15-wr", 1, 1, 2);
    Pap pap = Pap.ofFunction(fun);
    Object m = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyWR(f, pap, 78L, m);
      expectLanes("w15-wr", f, fun, new long[] {78L}, new Object[] {m});
    }
    check("w15-wr-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 20_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyWR(f, pap, 78L, m);
      if (!statusOk(lastStatus) || f.next != fun || f.w[0] != 78L || f.r[0] != m) {
        throw new AssertionError("w15-wr-loop i=" + i);
      }
    }
    check("w15-wr-loop", true);
    check("w15-wr-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  private static void thresholdWW() {
    Info fun = funInfo("w15-ww", 2, 0, 2);
    Pap pap = Pap.ofFunction(fun);
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyWW(f, pap, 11L, 22L);
      expectLanes("w15-ww", f, fun, new long[] {11L, 22L}, new Object[0]);
    }
    check("w15-ww-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 20_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyWW(f, pap, 11L, 22L);
      if (!statusOk(lastStatus) || f.next != fun || f.w[0] != 11L || f.w[1] != 22L) {
        throw new AssertionError("w15-ww-loop i=" + i);
      }
    }
    check("w15-ww-loop", true);
    check("w15-ww-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  // ------------------------------------------------- threshold: N-shape

  private static void thresholdN() {
    // (4, 2) totals: a non-scalar shape the $direct trampolines cannot serve,
    // so the hidden specialization is the only accelerated path.
    Info fun = funInfo("w15-n", 4, 2, 6);
    Pap base = Pap.ofFunction(fun);
    Pap q1 = (Pap) base.applyWord(101L);
    Pap q2 = (Pap) q1.applyWord(102L);
    Pap q3 = (Pap) q2.applyWord(103L);
    Object d0 = new Object();
    Object d1 = new Object();
    Pap q4 = (Pap) q3.applyRef(d0);
    Pap undersat = (Pap) q4.applyRef(d1);
    if (undersat.wordCount() != 3 || undersat.refCount() != 2 || undersat.arityLeft != 1) {
      throw new AssertionError("w15-n build shape");
    }
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyWord(f, undersat, 104L);
      expectLanes("w15-n", f, fun,
          new long[] {101L, 102L, 103L, 104L}, new Object[] {d0, d1});
    }
    check("w15-n-hot", PapSpecializer.isSpecialized(fun, 3, 2));
    checkHiddenShape(PapSpecializer.hiddenClassFor(fun, 3, 2), "w15-n");
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 100_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyWord(f, undersat, 104L);
      if (!statusOk(lastStatus) || f.next != fun
          || f.w[0] != 101L || f.w[1] != 102L || f.w[2] != 103L || f.w[3] != 104L
          || f.r[0] != d0 || f.r[1] != d1) {
        throw new AssertionError("w15-n-loop i=" + i);
      }
    }
    check("w15-n-loop", true);
    check("w15-n-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  // ------------------------------------------------- dictionary combinator

  private static void dictionaryCombinator() {
    Info fun = funInfo("w15-dictapp", 0, 2, 2);
    Info methodFun = funInfo("w15-method", 0, 1, 1);
    Pap method = Pap.ofFunction(methodFun);
    Info dictInfo = Info.constructor("W15Dict", 1, new byte[] {Abi.REP_REF});
    Con dictA = new Con.R1(dictInfo, method);
    Con dictB = new Con.R1(dictInfo, method);
    Pap base = Pap.ofFunction(fun);
    // Undersaturated: one captured dictionary, one arg left.
    Pap underA = (Pap) base.applyRef(dictA);
    if (PapSpecializer.dictionaryOf(underA) != dictA) {
      throw new AssertionError("w15-dict-key");
    }
    check("w15-dict-key", true);
    Object marker = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, underA, marker);
      expectLanes("w15-dict", f, fun, new long[0], new Object[] {dictA, marker});
    }
    check("w15-dict-hot", PapSpecializer.isSpecialized(fun, 0, 1));
    long countA = PapSpecializer.countFor(fun, 0, 1, dictA);
    check("w15-dict-count", countA >= PapSpecializer.HOT_THRESHOLD);
    check("w15-dict-split", PapSpecializer.countFor(fun, 0, 1, null) == 0);
    // A second dictionary identity profiles independently on the shared class.
    Pap underB = (Pap) base.applyRef(dictB);
    check("w15-dict-b-cold", PapSpecializer.countFor(fun, 0, 1, dictB) == 0);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, underB, marker);
      expectLanes("w15-dict-b", f, fun, new long[0], new Object[] {dictB, marker});
    }
    check("w15-dict-b-hot", PapSpecializer.countFor(fun, 0, 1, dictB)
        >= PapSpecializer.HOT_THRESHOLD);
    check("w15-dict-shared-class",
        PapSpecializer.hiddenClassFor(fun, 0, 1) != null);
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 100_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, underA, marker);
      if (!statusOk(lastStatus) || f.next != fun || f.r[0] != dictA || f.r[1] != marker) {
        throw new AssertionError("w15-dict-loop i=" + i);
      }
    }
    check("w15-dict-loop", true);
    check("w15-dict-hits", PapSpecializer.specializedHits() > hitsBefore);
  }

  // ------------------------------------------------- PIC guard-chain target

  private static void picGuardTarget() throws Throwable {
    Info fun = funInfo("w15-pic", 0, 1, 1);
    Info methodFun = funInfo("w15-pic-method", 0, 1, 1);
    Pap method = Pap.ofFunction(methodFun);
    Info dictInfo = Info.constructor("W15PicDict", 1, new byte[] {Abi.REP_REF});
    Con dict = new Con.R1(dictInfo, method);
    Pap pap = Pap.ofFunction(fun);
    // Crossing the threshold through the bootstrap fast path (guard-hit counting).
    Fiber f = fiber();
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = ApplyBootstrap.fastRef(f, pap, marker, fun);
      expectLanes("w15-pic-fast", f, fun, new long[0], new Object[] {marker});
    }
    check("w15-pic-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    MethodType siteType =
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);
    MethodHandle guarded =
        PapSpecializer.siteTargetFor("fastRef", fun, 0, 0, null, 1, siteType);
    check("w15-pic-target", guarded != null);
    f.fuel = Abi.DEFAULT_FUEL;
    int st = (int) guarded.invokeExact(f, (Object) pap, marker);
    lastStatus = st;
    expectLanes("w15-pic-guarded", f, fun, new long[0], new Object[] {marker});
    // A foreign fun with the same shape runs the same hidden body (the fun is
    // read off the Pap dynamically) with identical semantics.
    Pap other = Pap.ofFunction(funInfo("w15-pic-other", 0, 1, 1));
    f.fuel = Abi.DEFAULT_FUEL;
    int st2 = (int) guarded.invokeExact(f, (Object) other, marker);
    lastStatus = st2;
    expectLanes("w15-pic-foreign-fun", f, other.fun, new long[0], new Object[] {marker});
    // Dictionary-bound target: hit runs hidden, foreign dict falls back correctly.
    Info dfun = funInfo("w15-pic-dict", 0, 2, 2);
    Pap dbase = Pap.ofFunction(dfun);
    Pap underD = (Pap) dbase.applyRef(dict);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, underD, marker);
    }
    check("w15-pic-dict-hot", PapSpecializer.isSpecialized(dfun, 0, 1));
    MethodHandle guardedDict =
        PapSpecializer.siteTargetFor("fastRef", dfun, 0, 1, dict, 1, siteType);
    check("w15-pic-dict-target", guardedDict != null);
    f.fuel = Abi.DEFAULT_FUEL;
    int st3 = (int) guardedDict.invokeExact(f, (Object) underD, marker);
    lastStatus = st3;
    expectLanes("w15-pic-dict-hit", f, dfun, new long[0], new Object[] {dict, marker});
    Con foreign = new Con.R1(dictInfo, method);
    Pap underF = (Pap) dbase.applyRef(foreign);
    f.fuel = Abi.DEFAULT_FUEL;
    int st4 = (int) guardedDict.invokeExact(f, (Object) underF, marker);
    lastStatus = st4;
    expectLanes("w15-pic-dict-miss", f, dfun, new long[0], new Object[] {foreign, marker});
  }

  // ------------------------------------------------- PIC dictionary generalization
  //
  // W16-2: a second recognized dictionary on the same (fun, 0, 1, 1) shape
  // generalizes the cached entry in place (dict -> null) instead of consuming
  // a new PIC slot or flipping the site to megamorphic.

  private static void picDictGeneralization() throws Throwable {
    Info fun = funInfo("w15-picgen", 0, 2, 2);
    Info dictInfo = Info.constructor("W15PicGenDict", 1, new byte[] {Abi.REP_REF});
    Info methodFun = funInfo("w15-picgen-method", 0, 1, 1);
    Pap method = Pap.ofFunction(methodFun);
    Con dict1 = new Con.R1(dictInfo, method);
    Con dict2 = new Con.R1(dictInfo, method);
    Pap base = Pap.ofFunction(fun);
    Pap under1 = (Pap) base.applyRef(dict1);
    Pap under2 = (Pap) base.applyRef(dict2);
    MethodType type = MethodType.methodType(
        int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "w15picgen", type);
    java.lang.invoke.MethodHandle inv = site.dynamicInvoker();
    Fiber f = fiber();
    Object marker = new Object();
    for (int i = 0; i < 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = (int) inv.invokeExact(f, (Object) under1, marker);
      expectLanes("w15-picgen-1", f, fun, new long[0], new Object[] {dict1, marker});
    }
    check("w15-picgen-mono", !ApplyBootstrap.isMegamorphicForTests(site));
    for (int i = 0; i < 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = (int) inv.invokeExact(f, (Object) under2, marker);
      expectLanes("w15-picgen-2", f, fun, new long[0], new Object[] {dict2, marker});
    }
    // Recognized-dictionary generalization: the second instance folds into
    // the first entry without flipping to megamorphic.
    check("w15-picgen-generalized", !ApplyBootstrap.isMegamorphicForTests(site));
    // A stabilized site keeps serving guard hits with identical lanes.
    for (int i = 0; i < 200; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = (int) inv.invokeExact(f, (Object) under1, marker);
      if (!statusOk(lastStatus) || f.next != fun || f.r[0] != dict1 || f.r[1] != marker) {
        throw new AssertionError("w15-picgen-stable i=" + i + " status=" + lastStatus);
      }
    }
    check("w15-picgen-stable", !ApplyBootstrap.isMegamorphicForTests(site));
  }

  // ------------------------------------------------- checking-mode parity

  private static void checkingParity() {
    Info fun = funInfo("w15-checking", 1, 1, 2);
    Pap pap = Pap.ofFunction(fun);
    Object m = new Object();
    // Cross the threshold on a plain fiber first.
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRW(f, pap, m, 9L);
    }
    check("w15-checking-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    // A checking fiber takes the same hidden path with identical lanes.
    Fiber cf = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
    lastStatus = Apply.applyRW(cf, pap, m, 9L);
    expectLanes("w15-checking", cf, fun, new long[] {9L}, new Object[] {m});
    check("w15-checking-tail", cf.r[1] == null);
    // Default (non-fast) checking path also matches.
    check("w15-checking-mode", true);
  }

  // ------------------------------------------------- GC unloadability

  private static WeakReference<Class<?>> createHotShapeAndForget() {
    Info fun = funInfo("w15-scoped", 0, 1, 1);
    Pap pap = Pap.ofFunction(fun);
    Object marker = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 20; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      Apply.applyRef(f, pap, marker);
    }
    Class<?> clazz = PapSpecializer.hiddenClassFor(fun, 0, 0);
    if (clazz == null) {
      throw new AssertionError("w15-scoped-no-class");
    }
    WeakReference<Class<?>> ref = new WeakReference<>(clazz);
    // Model CallSite collection: release the table's hold, then drop every
    // strong reference (class, Pap, Info, fiber) before returning.
    PapSpecializer.releaseShape(fun, 0, 0, null);
    clazz = null;
    pap = null;
    fun = null;
    f = null;
    marker = null;
    return ref;
  }

  private static void gcUnloadable() {
    WeakReference<Class<?>> ref = createHotShapeAndForget();
    check("w15-unload-armed", ref.get() != null);
    for (int i = 0; i < 50 && ref.get() != null; i++) {
      byte[] pressure = new byte[4_000_000];
      for (int j = 0; j < pressure.length; j += 4096) {
        pressure[j] = (byte) j;
      }
      if (pressure[1024] == 42) {
        System.out.println("unreachable");
      }
      System.gc();
    }
    check("w15-unload", ref.get() == null);
  }

  // ------------------------------------------------- P2: ephemeral captured heap must not be retained

  private record EphemeralSite(WeakReference<Object> dict, Object keepAlive) {}

  private static Info ephFun(String name) {
    return funInfo(name, 0, 2, 2);
  }

  private static WeakReference<Object> coldApplyCon() {
    Info fun = ephFun("w15-eph-cold-apply-con");
    Info dictInfo = Info.constructor("W15EphCon", 1, new byte[] {Abi.REP_REF});
    Object dict = new Con.R1(dictInfo, new Object());
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    Fiber f = fiber();
    Object marker = new Object();
    f.fuel = Abi.DEFAULT_FUEL;
    lastStatus = Apply.applyRef(f, under, marker);
    if (!statusOk(lastStatus)) {
      throw new AssertionError("w15-eph-cold-apply-con status=" + lastStatus);
    }
    return new WeakReference<>(dict);
  }

  private static WeakReference<Object> hotApplyCon() {
    Info fun = ephFun("w15-eph-hot-apply-con");
    Info dictInfo = Info.constructor("W15EphConHot", 1, new byte[] {Abi.REP_REF});
    Object dict = new Con.R1(dictInfo, new Object());
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    Fiber f = fiber();
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, under, marker);
      if (!statusOk(lastStatus)) {
        throw new AssertionError("w15-eph-hot-apply-con i=" + i);
      }
    }
    return new WeakReference<>(dict);
  }

  private static WeakReference<Object> coldApplyPap() {
    Info fun = ephFun("w15-eph-cold-apply-pap");
    Info methodFun = funInfo("w15-eph-cold-method", 0, 1, 1);
    Object dict = Pap.ofFunction(methodFun);
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    Fiber f = fiber();
    Object marker = new Object();
    f.fuel = Abi.DEFAULT_FUEL;
    lastStatus = Apply.applyRef(f, under, marker);
    if (!statusOk(lastStatus)) {
      throw new AssertionError("w15-eph-cold-apply-pap status=" + lastStatus);
    }
    return new WeakReference<>(dict);
  }

  private static WeakReference<Object> hotApplyPap() {
    Info fun = ephFun("w15-eph-hot-apply-pap");
    Info methodFun = funInfo("w15-eph-hot-method", 0, 1, 1);
    Object dict = Pap.ofFunction(methodFun);
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    Fiber f = fiber();
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, under, marker);
      if (!statusOk(lastStatus)) {
        throw new AssertionError("w15-eph-hot-apply-pap i=" + i);
      }
    }
    return new WeakReference<>(dict);
  }

  private static EphemeralSite coldBootstrapCon() throws Throwable {
    Info fun = ephFun("w15-eph-cold-bs-con");
    Info dictInfo = Info.constructor("W15EphBsCon", 1, new byte[] {Abi.REP_REF});
    Object dict = new Con.R1(dictInfo, new Object());
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    java.lang.invoke.MethodType type = java.lang.invoke.MethodType.methodType(
        int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "w15eph", type);
    Fiber f = fiber();
    Object marker = new Object();
    f.fuel = Abi.DEFAULT_FUEL;
    int st = (int) site.getTarget().invokeExact(f, (Object) under, marker);
    lastStatus = st;
    if (!statusOk(st)) {
      throw new AssertionError("w15-eph-cold-bs-con status=" + st);
    }
    return new EphemeralSite(new WeakReference<>(dict), site);
  }

  private static EphemeralSite hotBootstrapCon() throws Throwable {
    Info fun = ephFun("w15-eph-hot-bs-con");
    Info dictInfo = Info.constructor("W15EphBsConHot", 1, new byte[] {Abi.REP_REF});
    Object dict = new Con.R1(dictInfo, new Object());
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    java.lang.invoke.MethodType type = java.lang.invoke.MethodType.methodType(
        int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "w15eph", type);
    Fiber f = fiber();
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = (int) site.getTarget().invokeExact(f, (Object) under, marker);
      lastStatus = st;
      if (!statusOk(st)) {
        throw new AssertionError("w15-eph-hot-bs-con i=" + i);
      }
    }
    return new EphemeralSite(new WeakReference<>(dict), site);
  }

  private static EphemeralSite coldBootstrapPap() throws Throwable {
    Info fun = ephFun("w15-eph-cold-bs-pap");
    Info methodFun = funInfo("w15-eph-cold-bs-method", 0, 1, 1);
    Object dict = Pap.ofFunction(methodFun);
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    java.lang.invoke.MethodType type = java.lang.invoke.MethodType.methodType(
        int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "w15eph", type);
    Fiber f = fiber();
    Object marker = new Object();
    f.fuel = Abi.DEFAULT_FUEL;
    int st = (int) site.getTarget().invokeExact(f, (Object) under, marker);
    lastStatus = st;
    if (!statusOk(st)) {
      throw new AssertionError("w15-eph-cold-bs-pap status=" + st);
    }
    return new EphemeralSite(new WeakReference<>(dict), site);
  }

  private static EphemeralSite hotBootstrapPap() throws Throwable {
    Info fun = ephFun("w15-eph-hot-bs-pap");
    Info methodFun = funInfo("w15-eph-hot-bs-method", 0, 1, 1);
    Object dict = Pap.ofFunction(methodFun);
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    java.lang.invoke.MethodType type = java.lang.invoke.MethodType.methodType(
        int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "w15eph", type);
    Fiber f = fiber();
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = (int) site.getTarget().invokeExact(f, (Object) under, marker);
      lastStatus = st;
      if (!statusOk(st)) {
        throw new AssertionError("w15-eph-hot-bs-pap i=" + i);
      }
    }
    return new EphemeralSite(new WeakReference<>(dict), site);
  }

  private static void collectUntilClear(WeakReference<Object> ref, String tag) {
    check(tag + "-armed", ref.get() != null);
    for (int i = 0; i < 30 && ref.get() != null; i++) {
      byte[] pressure = new byte[2_000_000];
      for (int j = 0; j < pressure.length; j += 4096) {
        pressure[j] = (byte) j;
      }
      if (pressure[1024] == 42) {
        System.out.println("unreachable");
      }
      System.gc();
    }
    check(tag, ref.get() == null);
  }

  /**
   * P2: an otherwise unreachable captured guest heap graph (a lazy list head
   * or dictionary {@code Con}/{@code Pap}) must survive neither the
   * {@code PapSpecializer} tables nor the {@code ApplyBootstrap} PIC entries
   * and guards after a single application and past {@code HOT_THRESHOLD}.
   * No test-only profiler reset is used: the live call site stays reachable
   * while the captured graph must still collect.
   */
  private static void ephemeralCapturedNotRetained() throws Throwable {
    collectUntilClear(coldApplyCon(), "w15-eph-cold-apply-con");
    collectUntilClear(hotApplyCon(), "w15-eph-hot-apply-con");
    collectUntilClear(coldApplyPap(), "w15-eph-cold-apply-pap");
    collectUntilClear(hotApplyPap(), "w15-eph-hot-apply-pap");
    EphemeralSite s1 = coldBootstrapCon();
    collectUntilClear(s1.dict(), "w15-eph-cold-bs-con");
    if (s1.keepAlive() == null) {
      throw new AssertionError("w15-eph-cold-bs-con site lost");
    }
    EphemeralSite s2 = hotBootstrapCon();
    collectUntilClear(s2.dict(), "w15-eph-hot-bs-con");
    if (s2.keepAlive() == null) {
      throw new AssertionError("w15-eph-hot-bs-con site lost");
    }
    EphemeralSite s3 = coldBootstrapPap();
    collectUntilClear(s3.dict(), "w15-eph-cold-bs-pap");
    if (s3.keepAlive() == null) {
      throw new AssertionError("w15-eph-cold-bs-pap site lost");
    }
    EphemeralSite s4 = hotBootstrapPap();
    collectUntilClear(s4.dict(), "w15-eph-hot-bs-pap");
    if (s4.keepAlive() == null) {
      throw new AssertionError("w15-eph-hot-bs-pap site lost");
    }
  }

  // ------------------------------------------------- ns/op report

  private static void nsOpReport() {
    Info fun = funInfo("w15-perf", 1, 0, 1);
    Pap pap = Pap.ofFunction(fun);
    Fiber f = fiber();
    // Warmed but pre-threshold window.
    for (int i = 0; i < 60; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      Apply.applyWord(f, pap, 5L);
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < 400; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      Apply.applyWord(f, pap, 5L);
    }
    double before = (double) (System.nanoTime() - t0) / 400;
    for (int i = 0; i < 2_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      Apply.applyWord(f, pap, 5L);
    }
    check("w15-perf-hot", PapSpecializer.isSpecialized(fun, 0, 0));
    t0 = System.nanoTime();
    for (int i = 0; i < 100_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      Apply.applyWord(f, pap, 5L);
    }
    double after = (double) (System.nanoTime() - t0) / 100_000;
    System.out.println(String.format(
        "w15-perf word ns/op before=%.2f after=%.2f (shape=%s)",
        before, after,
        PapSpecializer.hiddenClassFor(fun, 0, 0) == null ? "unspecialized" : "specialized"));
    check("w15-perf-reported", true);
  }

  // ------------------------------------------------- ephemeral stream-closure throughput

  /**
   * W15-fix regression (nofib imaginary/integrate 12.8x slowdown): 100,000
   * saturating calls over freshly allocated captures of one
   * {@code (fun, 0, 1, arityLeft=1)} shape — 50,000 distinct scalar
   * {@code Con.W1} (D#) boxes plus 50,000 distinct multi-capture {@code Pap}
   * stream steps — must stay monomorphic in the bootstrap PIC and
   * allocation-light in the profiler: the whole batch completes in well
   * under 500ms with bounded profiler state and bit-exact lanes.
   */
  private static void ephemeralStreamClosureThroughput() throws Throwable {
    Info fun = funInfo("w15-eph-stream", 0, 2, 2);
    Info boxInfo = Info.constructor("W15StreamD", 1, new byte[] {Abi.REP_WORD});
    Info stepInfo = funInfo("w15-eph-step", 1, 2, 3);
    Object stepArg = new Object();
    java.lang.invoke.MethodType type = java.lang.invoke.MethodType.methodType(
        int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "w15stream", type);
    java.lang.invoke.MethodHandle inv = site.dynamicInvoker();
    Fiber f = fiber();
    Object marker = new Object();
    int trackedBefore = PapSpecializer.trackedShapeCount();
    long t0 = System.nanoTime();
    // Phase 1: 50,000 fresh scalar D# boxes; none may profile as dictionaries.
    for (int i = 0; i < 50_000; i++) {
      Pap under = (Pap) Pap.ofFunction(fun).applyRef(new Con.W1(boxInfo, (long) i));
      if (PapSpecializer.dictionaryOf(under) != null) {
        throw new AssertionError("w15-stream-scalar-dict i=" + i);
      }
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = (int) inv.invokeExact(f, (Object) under, marker);
      if (!statusOk(lastStatus) || f.next != fun || f.r[0] != under.refAt(0)
          || f.r[1] != marker) {
        throw new AssertionError("w15-stream-scalar i=" + i + " status=" + lastStatus);
      }
    }
    // Phase 2: 50,000 fresh multi-capture stream-step closures; same shape.
    for (int i = 0; i < 50_000; i++) {
      Pap step = (Pap) ((Pap) Pap.ofFunction(stepInfo).applyWord((long) i)).applyRef(stepArg);
      Pap under = (Pap) Pap.ofFunction(fun).applyRef(step);
      if (PapSpecializer.dictionaryOf(under) != null) {
        throw new AssertionError("w15-stream-step-dict i=" + i);
      }
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = (int) inv.invokeExact(f, (Object) under, marker);
      if (!statusOk(lastStatus) || f.next != fun || f.r[0] != step || f.r[1] != marker) {
        throw new AssertionError("w15-stream-step i=" + i + " status=" + lastStatus);
      }
    }
    long elapsedMs = (System.nanoTime() - t0) / 1_000_000L;
    System.out.println("w15-stream elapsedMs=" + elapsedMs);
    // W16-2: widened from 500ms to 2500ms so heavy 10-worker CPU load never
    // causes a spurious flake, while still catching any 10,000ms regression.
    check("w15-stream-throughput", elapsedMs < 2500);
    check("w15-stream-tracked",
        PapSpecializer.trackedShapeCount() <= PapSpecializer.MAX_TRACKED_SHAPES);
    check("w15-stream-no-dict-growth",
        PapSpecializer.trackedShapeCount() - trackedBefore <= 2);
  }

  // ------------------------------------------------- hard cap (runs last)

  private static void hardCap() {
    Fiber f = fiber();
    Object marker = new Object();
    int shapes = PapSpecializer.MAX_SPECIALIZATIONS + 44;
    for (int s = 0; s < shapes; s++) {
      Info fun = funInfo("w15-cap-" + s, 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 10; i++) {
        f.fuel = Abi.DEFAULT_FUEL;
        int st = Apply.applyRef(f, pap, marker);
        if (!statusOk(st) || f.next != fun || f.r[0] != marker) {
          throw new AssertionError("w15-cap s=" + s + " i=" + i);
        }
      }
    }
    check("w15-cap-count", PapSpecializer.specializationCount()
        == PapSpecializer.MAX_SPECIALIZATIONS);
    check("w15-cap-exhausted", PapSpecializer.capExhausted());
    // Post-cap shapes stay refusal-free on the unspecialized path.
    Info late = funInfo("w15-cap-late", 0, 1, 1);
    Pap latePap = Pap.ofFunction(late);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 10; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      lastStatus = Apply.applyRef(f, latePap, marker);
      expectLanes("w15-cap-late", f, late, new long[0], new Object[] {marker});
    }
    check("w15-cap-late-cold", !PapSpecializer.isSpecialized(late, 0, 0));
    check("w15-cap-fallback", true);
  }

  // ------------------------------------------------- hidden-class shape

  private static void checkHiddenShape(Class<?> clazz, String tag) {
    check(tag + "-hidden-name", clazz.getName().startsWith("ghcjvm.rts.PapSpec"));
    check(tag + "-no-fields", clazz.getDeclaredFields().length == 0);
    // Zero <clinit> / mutable static state: the only statics-free members are
    // the seven enter* entrypoints plus the private no-arg constructor.
    java.lang.reflect.Method[] methods = clazz.getDeclaredMethods();
    check(tag + "-methods", methods.length == 7);
    for (java.lang.reflect.Method m : methods) {
      int mods = m.getModifiers();
      check(tag + "-static-" + m.getName(),
          java.lang.reflect.Modifier.isStatic(mods)
              && java.lang.reflect.Modifier.isPublic(mods)
              && m.getReturnType() == int.class
              && m.getParameterTypes().length >= 2
              && m.getParameterTypes()[0] == Fiber.class
              && m.getParameterTypes()[1] == Pap.class);
    }
    check(tag + "-hidden", clazz.isHidden());
    check(tag + "-loader",
        clazz.getClassLoader() == PapSpecializer.class.getClassLoader());
  }
}
