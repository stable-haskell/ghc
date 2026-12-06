// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.invoke.MethodType;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS linker-adjacent,
 * prompt/tag, PAP-specializer, direct-support, libdw-disabled, and
 * launcher seams inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code PapSpecializer},
 * {@code PromptFrame}, {@code JvmDirectSupport}, {@code LibdwDisabled},
 * {@code JarMain}): every cold refusal/diagnostic string concatenation
 * moves out of the per-touch entries into small cold builders (messages
 * byte-identical), the {@code resolveHo} gate blocks split into the
 * {@code hoResolvablePap} / {@code hoShapeOk} / {@code bindHoCaptures}
 * helpers plus the {@code directWorkerName} renderer, and the seven
 * {@code testTypeFor} literal {@link MethodType} builders collapse into
 * one programmatic shape over {@code siteLaneKinds} (equal types, same
 * order). VarHandle/JMM ordering, the exact {@code resolveHo} miss
 * behavior, refusal classes and messages, guard-chain handle shapes, and
 * INV-STACK-001..005 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every hot
 *   per-touch entry in the owned classes is {@code <= 325} bytes of
 *   bytecode with zero {@code invokedynamic} string concats), plus the
 *   source-shape pins in the triad (cold builders present, no concat in
 *   hot entries, programmatic shapes present, scope frozen to the owned
 *   files, zero new flags, no benchmark literals);</li>
 *   <li>positive (+): site-lane tables for all seven sites, programmatic
 *   guard-test types equal to the literal shapes, resolveHo miss legs,
 *   prompt install shape and tag freshness, libdw disabled constants and
 *   stable addresses, launcher path resolution, IPE miss legs, monotonic
 *   pure seam, NAND/profile frame shape;</li>
 *   <li>negative (-): bad sites, bad prompt labels, null/mistyped libdw
 *   actuals, unknown-function addresses, unknown IPE keys, missing/invalid
 *   launcher paths, and resolveHo miss inputs fail closed with the exact
 *   pre-B3 refusal classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic units, modules, symbols, and descriptors
 * only, no workload identity. No leg reads flags or measures allocation,
 * so every verdict is identical in every ambient mode (default, {@code
 * -Xint}, compact headers, {@code -Dghcjvm.allowUserFfi=true}).
 * Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx1g -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsLinkerPromptB3Check}. Exit nonzero
 * on failure.
 */
public final class PerfRtsLinkerPromptB3Check {
  private PerfRtsLinkerPromptB3Check() {}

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

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesExact(
      String name, Class<? extends Throwable> type, String message, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure) && message.equals(failure.getMessage()),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Hot per-touch entries: gates, resolve, prompt install, guard tables,
   * and refusal-guard seams that must stay on the C2 {@code FreqInlineSize}
   * fast path ({@code <= 325} bytes, zero {@code invokedynamic}). Keyed
   * {@code Simple#name/arity} (overloads differ by arity everywhere they
   * share a name). Cold builders ({@code refuse*}, {@code
   * directWorkerName}, {@code bindHoCaptures}, {@code hoResolvablePap},
   * {@code hoShapeOk}), class-load initializers, lambdas, and the cold
   * launcher {@code main}/{@code run}/{@code checkEntryRecord} paths are
   * not hot entries: they still satisfy no-new-shape discipline via the
   * triad's scope pins, and their behavior is pinned by the retained
   * checks.
   */
  private static final Set<String> HOT_ZERO = Set.of(
      "PapSpecializer#siteNewWords/1",
      "PapSpecializer#siteNewRefs/1",
      "PapSpecializer#siteArity/1",
      "PapSpecializer#siteWordSlots/1",
      "PapSpecializer#siteRefSlots/1",
      "PapSpecializer#siteLaneKinds/1",
      "PapSpecializer#testTypeFor/1",
      "PapSpecializer#siteForFastName/1",
      "PapSpecializer#wordCountOf/1",
      "PapSpecializer#refCountOf/1",
      "PapSpecializer#refAt/2",
      "PapSpecializer#dictionaryOf/1",
      "PapSpecializer#observe/1",
      "PapSpecializer#countHot/5",
      "PapSpecializer#specFor/3",
      "PapSpecializer#observeTarget/1",
      "PapSpecializer#observeFun/1",
      "PapSpecializer#usableSite/5",
      "PapSpecializer#dictNeedsObserve/5",
      "PapSpecializer#tryEnterVoid/2",
      "PapSpecializer#tryEnterVoidKnown/4",
      "PapSpecializer#tryEnterRef/3",
      "PapSpecializer#tryEnterRefKnown/5",
      "PapSpecializer#tryEnterWord/3",
      "PapSpecializer#tryEnterWordKnown/5",
      "PapSpecializer#tryEnterRR/4",
      "PapSpecializer#tryEnterRW/4",
      "PapSpecializer#tryEnterWR/4",
      "PapSpecializer#tryEnterWW/4",
      "PapSpecializer#finishEnter/3",
      "PapSpecializer#drainGateOpenForSpec/1",
      "PapSpecializer#isSpecialized/3",
      "PapSpecializer#siteTargetFor/7",
      "PapSpecializer#countFor/4",
      "PapSpecializer#releaseShape/4",
      "PapSpecializer#resetForTests/0",
      "JvmDirectSupport#resolveHo/4",
      "JvmDirectSupport#shouldEnter/1",
      "JvmDirectSupport#mustBail/2",
      "JvmDirectSupport#peekWhnf/1",
      "JvmDirectSupport#isWhnf/1",
      "JvmDirectSupport#hoCallW/4",
      "JvmDirectSupport#hoCallWW/5",
      "JvmDirectSupport#hoCallR/4",
      "JvmDirectSupport#hoCallRR/5",
      "JvmDirectSupport#enabled/0",
      "JvmDirectSupport#maxDepth/0",
      "PromptFrame#frame/0",
      "PromptFrame#run/2",
      "PromptFrame#info/1",
      "PromptTagOps#prompt/3",
      "PromptTag#fresh/0",
      "ProfileFrame#frame/0",
      "ProfileFrame#push/2",
      "ProfileFrame#run/2",
      "ProfileFrame#info/1",
      "LibdwDisabled#poolTake/0",
      "LibdwDisabled#poolClear/0",
      "LibdwDisabled#getBacktrace/1",
      "LibdwDisabled#lookupLocation/3",
      "LibdwDisabled#poolReleaseAddress/0",
      "LibdwDisabled#backtraceFreeAddress/0",
      "LibdwDisabled#callPoolRelease/2",
      "LibdwDisabled#callBacktraceFree/2",
      "LibdwDisabled#requireAddr/2",
      "LibdwDisabled#requireFunction/3",
      "IpeRegistry#lookup/1",
      "IpeRegistry#publish/9",
      "NandResume#addrFrame/0",
      "NandResume#arrayFrame/0",
      "NandResume#info/0",
      "NandResume#info/1",
      "NandResume#run/2",
      "MonotonicClock#nowNanos/0",
      "MonotonicClock#elapsed/2",
      "JarMain#resolveAppJar/1",
      "JarMain#requireAppJar/2");

  private static final List<String> OWNED_CLASSES = List.of(
      "PapSpecializer",
      "JvmDirectSupport",
      "PromptFrame",
      "PromptTagOps",
      "PromptTag",
      "ProfileFrame",
      "LibdwDisabled",
      "IpeRegistry",
      "NandResume",
      "MonotonicClock",
      "JarMain");

  private static Path classFile(String simple) throws Exception {
    java.net.URL base = PerfRtsLinkerPromptB3Check.class.getResource("PromptTag.class");
    if (base == null || !"file".equals(base.getProtocol())) {
      throw new AssertionError("cannot locate real .class files (need file: cp, got " + base + ")");
    }
    Path dir = Path.of(base.toURI()).getParent();
    return dir.resolve(simple + ".class");
  }

  private static void sizeOracle() throws Exception {
    Map<String, List<String>> over = new HashMap<>();
    Map<String, List<String>> hotIndy = new HashMap<>();
    Set<String> observed = new HashSet<>();
    for (String simple : OWNED_CLASSES) {
      ClassModel cm = ClassFile.of().parse(classFile(simple));
      for (MethodModel mm : cm.methods()) {
        if (mm.code().isEmpty()) {
          continue;
        }
        String name = mm.methodName().stringValue();
        if (name.equals("<clinit>") || name.equals("<init>")) {
          continue;
        }
        final int[] size = {0};
        final int[] indy = {0};
        mm.code().ifPresent((CodeModel code) -> {
          for (CodeElement e : code.elementList()) {
            if (e instanceof Instruction ic) {
              size[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                indy[0]++;
              }
            }
          }
        });
        int arity = mm.methodTypeSymbol().parameterCount();
        String key = simple + "#" + name + "/" + arity;
        if (!HOT_ZERO.contains(key)) {
          continue;
        }
        observed.add(key);
        if (size[0] > 325) {
          over.computeIfAbsent(simple, k -> new ArrayList<>()).add(key + "=" + size[0]);
        }
        if (indy[0] != 0) {
          hotIndy.computeIfAbsent(simple, k -> new ArrayList<>()).add(key + " indy=" + indy[0]);
        }
      }
    }
    Set<String> missing = new HashSet<>(HOT_ZERO);
    missing.removeAll(observed);
    check("budget-hot-coverage", missing.isEmpty(), missing.toString());
    check("budget-hot-within-325B", over.isEmpty(), over.toString());
    check("budget-hot-zero-indy", hotIndy.isEmpty(), hotIndy.toString());
  }

  // --- Positive (+): PAP site tables. ---

  private static void papSiteArity() {
    int[] want = {1, 1, 1, 2, 2, 2, 2};
    for (int site = 0; site < 7; site++) {
      if (PapSpecializer.siteArity(site) != want[site]) {
        check("pap-site-arity", false, "site " + site);
        return;
      }
    }
    check("pap-site-arity", true);
  }

  private static void papSiteLanes() {
    // Order: VOID, REF, WORD, RR, RW, WR, WW.
    int[] wordWant = {0, 0, 1, 0, 1, 1, 2};
    int[] refWant = {0, 1, 0, 2, 1, 1, 0};
    for (int site = 0; site < 7; site++) {
      try {
        Method w = PapSpecializer.class.getDeclaredMethod("siteNewWords", int.class);
        Method r = PapSpecializer.class.getDeclaredMethod("siteNewRefs", int.class);
        w.setAccessible(true);
        r.setAccessible(true);
        int gotW = (int) w.invoke(null, site);
        int gotR = (int) r.invoke(null, site);
        if (gotW != wordWant[site] || gotR != refWant[site]) {
          check("pap-site-lanes", false, "site " + site + " got " + gotW + "/" + gotR);
          return;
        }
      } catch (ReflectiveOperationException e) {
        check("pap-site-lanes", false, "reflect " + e);
        return;
      }
    }
    check("pap-site-lanes", true);
  }

  private static void papSiteTypeShapes() {
    Class<?>[][] want = {
        {Fiber.class, Object.class, Object.class, int.class},
        {Fiber.class, Object.class, Object.class, Object.class, int.class},
        {Fiber.class, Object.class, long.class, Object.class, int.class},
        {Fiber.class, Object.class, Object.class, Object.class, Object.class, int.class},
        {Fiber.class, Object.class, Object.class, long.class, Object.class, int.class},
        {Fiber.class, Object.class, long.class, Object.class, Object.class, int.class},
        {Fiber.class, Object.class, long.class, long.class, Object.class, int.class},
    };
    try {
      Method m = PapSpecializer.class.getDeclaredMethod("testTypeFor", int.class);
      m.setAccessible(true);
      for (int site = 0; site < 7; site++) {
        MethodType got = (MethodType) m.invoke(null, site);
        MethodType literal = MethodType.methodType(boolean.class, want[site]);
        if (!got.equals(literal)) {
          check("pap-sitetype-shapes", false, "site " + site + " got " + got);
          return;
        }
      }
    } catch (ReflectiveOperationException e) {
      check("pap-sitetype-shapes", false, "reflect " + e);
      return;
    }
    check("pap-sitetype-shapes", true);
  }

  private static void papFastNameMiss() {
    check("pap-fastname-miss", PapSpecializer.siteForFastName("b3-no-such-fast") == -1);
    check("pap-fastname-hit",
        PapSpecializer.siteForFastName("fastVoid") == 0
            && PapSpecializer.siteForFastName("fastWW") == 6);
  }

  private static void papObserveNoop() {
    try {
      PapSpecializer.observe(null);
      check("pap-observe-noop", true);
    } catch (Throwable t) {
      check("pap-observe-noop", false, "threw " + t);
    }
  }

  // --- Positive (+): direct-support miss legs. ---

  private static void hoMissLegs() {
    check("ho-null-miss", JvmDirectSupport.resolveHo(null, 1, 0, true) == null);
    check("ho-nonpap-miss", JvmDirectSupport.resolveHo(new Object(), 1, 0, true) == null);
    check("ho-badshape-miss", JvmDirectSupport.resolveHo(new Object(), 9, 9, false) == null);
  }

  // --- Positive (+): prompt/tag shape. ---

  private static final class B3Action extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "b3-prompt-action", 0, 0, 0, 0);

    @Override public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void promptFreshTags() {
    PromptTag a = PromptTag.fresh();
    PromptTag b = PromptTag.fresh();
    check("prompt-fresh-distinct", a != null && b != null && a != b);
  }

  private static void promptFrameShape() {
    Info frame = PromptFrame.frame();
    check("prompt-frame-shape",
        frame != null && frame.code instanceof PromptFrame && frame.kind == Abi.RETURN_POINT
            && frame.wordArgs == 0 && frame.refArgs == 1 && frame.code.info(0) == frame);
  }

  private static void promptNullTagFault() {
    B3Action action = new B3Action();
    Fiber f = fiber(8);
    int st = PromptTagOps.prompt(f, null, action.entry);
    check("prompt-null-tag-fault",
        st == Abi.FAULT && f.stackDepthRefs() == 1 && f.next == null);
  }

  private static void promptBadActionFault() {
    Fiber f = fiber(8);
    int st = PromptTagOps.prompt(f, PromptTag.fresh(), new Object());
    check("prompt-bad-action-fault",
        st == Abi.FAULT && f.stackDepthRefs() == 1 && f.next == null);
  }

  // --- Positive (+): libdw disabled profile. ---

  private static void libdwConstants() {
    Addr a = Addr.nullAddr();
    check("libdw-pool-take-null", LibdwDisabled.poolTake() != null);
    try {
      LibdwDisabled.poolClear();
      check("libdw-pool-clear-noop", true);
    } catch (Throwable t) {
      check("libdw-pool-clear-noop", false, "threw " + t);
    }
    check("libdw-getbacktrace-null", LibdwDisabled.getBacktrace(a) != null);
    check("libdw-lookup-location",
        LibdwDisabled.lookupLocation(a, a, a) == 1);
  }

  private static void libdwStableAddresses() {
    check("libdw-addresses-stable",
        LibdwDisabled.poolReleaseAddress() == LibdwDisabled.poolReleaseAddress()
            && LibdwDisabled.backtraceFreeAddress() == LibdwDisabled.backtraceFreeAddress()
            && LibdwDisabled.poolReleaseAddress() != LibdwDisabled.backtraceFreeAddress());
    try {
      LibdwDisabled.callPoolRelease(LibdwDisabled.poolReleaseAddress(), Addr.nullAddr());
      LibdwDisabled.callBacktraceFree(LibdwDisabled.backtraceFreeAddress(), Addr.nullAddr());
      check("libdw-dispatch-noop", true);
    } catch (Throwable t) {
      check("libdw-dispatch-noop", false, "threw " + t);
    }
  }

  // --- Positive (+): launcher, IPE, clock, resume frames. ---

  private static void jarResolveSelf() {
    try {
      Path tmp = Files.createTempFile("b3-jar-", ".jar");
      try {
        check("jar-require-file", JarMain.requireAppJar("b3what", tmp.toString()).equals(tmp));
      } finally {
        Files.deleteIfExists(tmp);
      }
    } catch (Throwable t) {
      check("jar-require-file", false, "threw " + t);
    }
  }

  private static void ipeMissLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      check("ipe-miss-false", !IpeOps.lookup(Addr.pure(16), outBuf));
      check("ipe-lookup-unregistered", IpeRegistry.lookup(out) == null);
    } catch (Throwable t) {
      check("ipe-miss-false", false, "threw " + t);
      check("ipe-lookup-unregistered", false, "threw " + t);
    }
  }

  private static void clockSeam() {
    check("clock-elapsed", MonotonicClock.elapsed(10L, 3L) == 7L);
    try {
      MonotonicClock.nowNanos();
      check("clock-now", true);
    } catch (Throwable t) {
      check("clock-now", false, "threw " + t);
    }
  }

  private static void resumeFrames() {
    check("nand-frames",
        NandResume.addrFrame() != null && NandResume.arrayFrame() != null
            && NandResume.addrFrame().code.info(0) == NandResume.addrFrame()
            && NandResume.arrayFrame().code.info(1) == NandResume.arrayFrame());
    check("profile-frame", ProfileFrame.frame() != null
        && ProfileFrame.frame().code instanceof ProfileFrame
        && ProfileFrame.frame().code.info(99) == ProfileFrame.frame());
  }

  // --- Negative (-): refusals fail closed with exact messages. ---

  private static void negBadSites() {
    refusesExact("neg-site-arity", IllegalArgumentException.class, "bad site 99",
        () -> PapSpecializer.siteArity(99));
    try {
      Method w = PapSpecializer.class.getDeclaredMethod("siteNewWords", int.class);
      w.setAccessible(true);
      try {
        w.invoke(null, 7);
        check("neg-site-words", false, "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check("neg-site-words", e.getCause() instanceof IllegalArgumentException
            && "bad site 7".equals(e.getCause().getMessage()), "threw " + e.getCause());
      }
    } catch (ReflectiveOperationException e) {
      check("neg-site-words", false, "reflect " + e);
    }
    try {
      Method m = PapSpecializer.class.getDeclaredMethod("testTypeFor", int.class);
      m.setAccessible(true);
      try {
        m.invoke(null, 42);
        check("neg-site-type", false, "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check("neg-site-type", e.getCause() instanceof IllegalArgumentException
            && "bad site 42".equals(e.getCause().getMessage()), "threw " + e.getCause());
      }
    } catch (ReflectiveOperationException e) {
      check("neg-site-type", false, "reflect " + e);
    }
  }

  private static void negPromptLabel() {
    refusesExact("neg-prompt-label", IllegalArgumentException.class, "prompt-frame label 3",
        () -> PromptFrame.frame().code.info(3));
  }

  private static void negLibdw() {
    refusesExact("neg-libdw-session", IllegalStateException.class,
        "REFUSED: LibdwDisabled libdwGetBacktrace session is not an Addr",
        () -> LibdwDisabled.getBacktrace(null));
    refusesExact("neg-libdw-location", IllegalStateException.class,
        "REFUSED: LibdwDisabled libdwLookupLocation session is not an Addr",
        () -> LibdwDisabled.lookupLocation(null, Addr.nullAddr(), Addr.nullAddr()));
    refusesExact("neg-libdw-sibling", IllegalStateException.class,
        "REFUSED: LibdwDisabled libdwPoolRelease invoked through an unknown function address",
        () -> LibdwDisabled.callPoolRelease(
            LibdwDisabled.backtraceFreeAddress(), Addr.nullAddr()));
    refusesExact("neg-libdw-nullfn", IllegalStateException.class,
        "REFUSED: LibdwDisabled backtraceFree invoked through an unknown function address",
        () -> LibdwDisabled.callBacktraceFree(null, Addr.nullAddr()));
  }

  private static void negJarPaths() {
    refusesExact("neg-jar-missing", IllegalStateException.class,
        "REFUSED: b3what is not an existing regular file: /definitely/not/here-b3.jar",
        () -> JarMain.requireAppJar("b3what", "/definitely/not/here-b3.jar"));
    refusesMsg("neg-jar-badpath", IllegalStateException.class,
        "REFUSED: b3what is not a valid path: ",
        () -> JarMain.requireAppJar("b3what", "a\0b"));
  }

  private static void negIpePublish() {
    refusesMsg("neg-ipe-publish", IllegalStateException.class,
        "unknown, foreign, closed, or wrong-token",
        () -> IpeRegistry.publish(
            Addr.pure(16), "", "", "", "", "", "", "", 0));
  }

  private static void negNandLabel() {
    refusesExact("neg-nand-label", IllegalArgumentException.class, "NandResume label 9",
        () -> NandResume.addrFrame().code.info(9));
  }

  private static void negPromptFiber() {
    refuses("neg-prompt-fiber", NullPointerException.class,
        () -> PromptTagOps.prompt(null, PromptTag.fresh(), new Object()));
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: PerfRtsLinkerPromptB3Check");
    }
    sizeOracle();
    papSiteArity();
    papSiteLanes();
    papSiteTypeShapes();
    papFastNameMiss();
    papObserveNoop();
    hoMissLegs();
    promptFreshTags();
    promptFrameShape();
    promptNullTagFault();
    promptBadActionFault();
    libdwConstants();
    libdwStableAddresses();
    jarResolveSelf();
    ipeMissLegs();
    clockSeam();
    resumeFrames();
    negBadSites();
    negPromptLabel();
    negLibdw();
    negJarPaths();
    negIpePublish();
    negNandLabel();
    negPromptFiber();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES " + FAILURES);
      System.exit(1);
    }
    System.out.println("PerfRtsLinkerPromptB3Check PASS " + passed);
  }
}
