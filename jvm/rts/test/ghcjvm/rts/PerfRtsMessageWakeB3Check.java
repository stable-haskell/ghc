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
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: JVM RTS message and wakeup
 * hot-path slice.
 *
 * <p>The task names only the ten {@code Message*.java} files
 * ({@code Message} plus its nine permitted records). B3 moves every cold
 * refusal construction ({@code rejectNull*} builders) and every diagnostic
 * rendering ({@code describe} builders behind each record's {@code toString})
 * out of the hot constructors and accessors, so a post allocates exactly the
 * one record object: hot methods carry zero {@code invokedynamic} string
 * concatenation and zero {@code new} allocations on the success path, and
 * every hot constructor/accessor fits HotSpot C2 {@code FreqInlineSize}
 * (325 B), measured from the real compiled {@code .class} bytes below.
 * {@code toString} output stays byte-identical to the generated record
 * rendering; components, order, nullability, and token-identity ABA checks
 * are unchanged, so {@code throwTo} delivery semantics (INV-RTS-002) and
 * VarHandle/JMM publication ordering (INV-RTS-004) are untouched. 100%
 * general-purpose: synthetic fibers, tokens, and exceptions only, zero
 * benchmark, symbol, or constant special-casing (INV-QUAL-006), zero new
 * flags.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every hot
 *   constructor/accessor {@code <= 325} B, zero concats, zero {@code new} on
 *   the success path), the cold-helper pins ({@code rejectNull*} plus {@code
 *   describe} present on every record), the frozen {@code permits} list and
 *   record-component shapes;</li>
 *   <li>positive (+): every construction shape (including the legacy
 *   tokenless overloads, all four {@code Outcome} values, the fdReady
 *   tri-state, and both {@code maskAware} values), accessor identity (same
 *   instance back: no copies, no re-boxing), {@code toString} shape and
 *   recipe identity, the {@code Message} interface contract, and a post-rate
 *   smoke;</li>
 *   <li>negative (-): every null refusal fails closed with the exact
 *   pre-slice class and message in every mode including
 *   {@code allowUserFfi}.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic fibers, plain
 * {@code Object} tokens, and {@code USER} exceptions only, one standard
 * {@code java.vm.info} read for the interpreter label. Harness protocol:
 * {@code ok b3-<name>} per leg; any failure prints {@code FAIL b3-<name>}
 * and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsMessageWakeB3Check}.
 */
public final class PerfRtsMessageWakeB3Check {
  private PerfRtsMessageWakeB3Check() {}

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

  /** Single standard-VM read used only to label interpreter runs. */
  private static final String VM_INFO =
      System.getProperty("java.vm.info", "");

  private static boolean interpretedMode() {
    return VM_INFO.contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static HsException userEx(String payload) {
    return new HsException(HsException.USER, payload);
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Shape per method key: {@code [codeBytes, invokedynamicCount,
   * newCount]}.
   */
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
        final int[] shape = {0, 0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                shape[1]++;
              }
              if (ic.opcode() == Opcode.NEW) {
                shape[2]++;
              }
            }
          }
        }
        String key = mm.methodName().stringValue() + mm.methodType().stringValue();
        out.put(key, shape);
      }
    }
    return out;
  }

  private static final Class<?>[] RECORDS = {
      MessageWakeup.class,
      MessageThrowTo.class,
      MessageBlackHoleWake.class,
      MessageBlockedIndefinitely.class,
      MessageFdComplete.class,
      MessageFdReadyComplete.class,
      MessageHandOffComplete.class,
      MessageSafeIoComplete.class,
      MessageShutdown.class,
  };

  /** Hot entry points: constructors, component accessors, and toString. */
  private static boolean isHotEntry(String methodKey) {
    String name = methodKey.substring(0, methodKey.indexOf('('));
    return name.equals("<init>")
        || name.equals("target")
        || name.equals("token")
        || name.equals("sender")
        || name.equals("exception")
        || name.equals("maskAware")
        || name.equals("outcome")
        || name.equals("failureText")
        || name.equals("result")
        || name.equals("errno")
        || name.equals("payloadSlot")
        || name.equals("toString");
  }

  private static String shortTag(Class<?> cls, String methodKey) {
    return cls.getSimpleName() + "#" + methodKey.substring(0, methodKey.indexOf('('));
  }

  private static void inlineBudgets() throws Exception {
    boolean anyMissing = false;
    for (Class<?> cls : RECORDS) {
      Map<String, int[]> shapes = codeShapes(cls);
      boolean hotSeen = false;
      for (Map.Entry<String, int[]> e : shapes.entrySet()) {
        if (!isHotEntry(e.getKey())) {
          continue;
        }
        hotSeen = true;
        check("budget-present-" + shortTag(cls, e.getKey()), true);
        check("budget-" + shortTag(cls, e.getKey()), e.getValue()[0] <= 325,
            e.getKey() + "=" + e.getValue()[0] + "B (bound 325B)");
      }
      if (!hotSeen) {
        anyMissing = true;
        check("budget-present-" + cls.getSimpleName(), false, "no hot Code found");
      }
    }
    check("budget-all-under-325", !anyMissing && FAILURES.isEmpty(), "see per-method legs");
  }

  private static void hotZeroIndyAndNew() throws Exception {
    List<String> indyOffenders = new ArrayList<>();
    List<String> newOffenders = new ArrayList<>();
    for (Class<?> cls : RECORDS) {
      for (Map.Entry<String, int[]> e : codeShapes(cls).entrySet()) {
        if (!isHotEntry(e.getKey())) {
          continue;
        }
        if (e.getValue()[1] != 0) {
          indyOffenders.add(shortTag(cls, e.getKey()) + " indy=" + e.getValue()[1]);
        }
        if (e.getValue()[2] != 0) {
          newOffenders.add(shortTag(cls, e.getKey()) + " new=" + e.getValue()[2]);
        }
      }
    }
    check("hot-zero-indy", indyOffenders.isEmpty(), indyOffenders.toString());
    check("hot-zero-new", newOffenders.isEmpty(), newOffenders.toString());
  }

  private static void coldHelpersPresent() {
    Map<String, String[]> expected = Map.of(
        "MessageWakeup", new String[]{"rejectNullTarget", "rejectNullToken", "describe"},
        "MessageThrowTo", new String[]{"rejectNullTarget", "rejectNullSender",
            "rejectNullException", "describe"},
        "MessageBlackHoleWake", new String[]{"rejectNullTarget", "rejectNullToken", "describe"},
        "MessageBlockedIndefinitely", new String[]{"rejectNullTarget", "rejectNullException",
            "describe"},
        "MessageFdComplete", new String[]{"rejectNullTarget", "rejectNullToken",
            "rejectNullOutcome", "describe"},
        "MessageFdReadyComplete", new String[]{"rejectNullTarget", "rejectNullToken", "describe"},
        "MessageHandOffComplete", new String[]{"rejectNullTarget", "rejectNullToken", "describe"},
        "MessageSafeIoComplete", new String[]{"rejectNullTarget", "rejectNullToken", "describe"},
        "MessageShutdown", new String[]{"rejectNullTarget", "describe"});
    List<String> missing = new ArrayList<>();
    for (Class<?> cls : RECORDS) {
      Set<String> declared = new HashSet<>();
      for (Method m : cls.getDeclaredMethods()) {
        declared.add(m.getName());
      }
      for (String helper : expected.get(cls.getSimpleName())) {
        if (!declared.contains(helper)) {
          missing.add(cls.getSimpleName() + "#" + helper);
        }
      }
      if (!declared.contains("toString")) {
        missing.add(cls.getSimpleName() + "#toString");
      }
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  private static void permitsAndShapesFrozen() {
    Class<?>[] permitted = Message.class.getPermittedSubclasses();
    Set<String> names = new HashSet<>();
    if (permitted != null) {
      for (Class<?> c : permitted) {
        names.add(c.getSimpleName());
      }
    }
    Set<String> want = new HashSet<>();
    for (Class<?> c : RECORDS) {
      want.add(c.getSimpleName());
    }
    check("permits-frozen", names.equals(want) && permitted != null && permitted.length == 9,
        "permits=" + names);
    Map<String, Integer> arities = Map.of(
        "MessageWakeup", 2,
        "MessageThrowTo", 4,
        "MessageBlackHoleWake", 2,
        "MessageBlockedIndefinitely", 3,
        "MessageFdComplete", 4,
        "MessageFdReadyComplete", 4,
        "MessageHandOffComplete", 3,
        "MessageSafeIoComplete", 5,
        "MessageShutdown", 1);
    boolean recordsOk = true;
    boolean arityOk = true;
    for (Class<?> cls : RECORDS) {
      recordsOk &= cls.isRecord();
      arityOk &= cls.getRecordComponents() != null
          && cls.getRecordComponents().length == arities.get(cls.getSimpleName());
    }
    check("records-pinned", recordsOk, "all nine must stay records");
    check("components-frozen", arityOk, "record arities changed");
  }

  // --- Positive (+): every construction shape, identity, diagnostics. ---

  private static void constructRows() {
    Fiber f = bareFiber();
    Object tok = new Object();
    HsException ex = userEx("pos-1");

    MessageWakeup wake = new MessageWakeup(f, tok);
    check("pos-construct-wakeup", wake.target() == f && wake.token() == tok, "shape");

    MessageBlackHoleWake bh = new MessageBlackHoleWake(f, tok);
    check("pos-construct-blackhole", bh.target() == f && bh.token() == tok, "shape");

    MessageHandOffComplete ho = new MessageHandOffComplete(f, tok, MVar.HANDOFF_SLOT_ZERO);
    check("pos-construct-handoff", ho.target() == f && ho.token() == tok
        && ho.payloadSlot() == (Object) MVar.HANDOFF_SLOT_ZERO, "shape");
    MessageHandOffComplete hoNull = new MessageHandOffComplete(f, tok, null);
    check("pos-construct-handoff-null", hoNull.payloadSlot() == null, "shape");

    MessageShutdown sh = new MessageShutdown(f);
    check("pos-construct-shutdown", sh.target() == f, "shape");

    Fiber sender = bareFiber();
    MessageThrowTo masked = new MessageThrowTo(f, sender, ex, true);
    check("pos-construct-throwto-mask", masked.target() == f && masked.sender() == sender
        && masked.exception() == ex && masked.maskAware(), "shape");
    MessageThrowTo nomask = new MessageThrowTo(f, sender, ex, false);
    check("pos-construct-throwto-nomask", !nomask.maskAware()
        && nomask.sender() == sender && nomask.exception() == ex, "shape");

    MessageBlockedIndefinitely bi = new MessageBlockedIndefinitely(f, ex, tok);
    check("pos-construct-blocked-exact", bi.target() == f && bi.exception() == ex
        && bi.token() == tok, "shape");
    MessageBlockedIndefinitely biLegacy = new MessageBlockedIndefinitely(f, ex);
    check("pos-construct-blocked-legacy", biLegacy.target() == f && biLegacy.exception() == ex
        && biLegacy.token() == null, "shape");

    for (MessageFdComplete.Outcome o : MessageFdComplete.Outcome.values()) {
      MessageFdComplete m = new MessageFdComplete(f, tok, o, o == MessageFdComplete.Outcome.FAILED
          ? "lane died" : null);
      check("pos-construct-fdcomplete-" + o.name().toLowerCase(),
          m.target() == f && m.token() == tok && m.outcome() == o
              && (o == MessageFdComplete.Outcome.FAILED
                  ? "lane died".equals(m.failureText()) : m.failureText() == null),
          "outcome=" + o);
    }
    MessageFdComplete legacy = new MessageFdComplete(f, tok, MessageFdComplete.Outcome.READY);
    check("pos-construct-fdcomplete-legacy",
        legacy.outcome() == MessageFdComplete.Outcome.READY && legacy.failureText() == null,
        "shape");

    int[][] tri = {{1, 0}, {0, 0}, {-1, 9}};
    for (int[] row : tri) {
      MessageFdReadyComplete m = new MessageFdReadyComplete(f, tok, row[0], row[1]);
      check("pos-construct-fdready-" + row[0],
          m.result() == row[0] && m.errno() == row[1] && m.target() == f && m.token() == tok,
          "result=" + row[0]);
    }

    MessageSafeIoComplete down = new MessageSafeIoComplete(f, tok, 7L, 0, null);
    check("pos-construct-safeio-downcall", down.result() == 7L && down.errno() == 0
        && down.failureText() == null && down.target() == f && down.token() == tok, "shape");
    MessageSafeIoComplete fail =
        new MessageSafeIoComplete(f, tok, -1L, 0, "pool died");
    check("pos-construct-safeio-failure", "pool died".equals(fail.failureText())
        && fail.result() == -1L, "shape");
  }

  private static void identityRows() {
    Fiber f = bareFiber();
    Object tok = new Object();
    HsException ex = userEx("id-1");
    Fiber sender = bareFiber();
    // Accessors hand back the identical instance: no copies, no re-boxing.
    check("pos-identity-target", new MessageWakeup(f, tok).target() == f, "wakeup");
    check("pos-identity-token", new MessageWakeup(f, tok).token() == tok, "wakeup");
    check("pos-identity-sender", new MessageThrowTo(f, sender, ex, true).sender() == sender,
        "throwto");
    check("pos-identity-exception", new MessageThrowTo(f, sender, ex, true).exception() == ex
        && new MessageBlockedIndefinitely(f, ex, tok).exception() == ex, "throwto+blocked");
    Integer slot = 42;
    check("pos-identity-slot", new MessageHandOffComplete(f, tok, slot).payloadSlot() == slot,
        "no re-boxing");
    String text = "lane died";
    check("pos-identity-failuretext",
        new MessageFdComplete(f, tok, MessageFdComplete.Outcome.FAILED, text).failureText()
            == text,
        "no copy");
  }

  private static void toStringRows() {
    Fiber f = bareFiber();
    Object tok = new Object();
    HsException ex = userEx("str-1");
    MessageWakeup m1 = new MessageWakeup(f, tok);
    check("pos-tostring-wakeup",
        m1.toString().equals("MessageWakeup[target=" + f + ", token=" + tok + "]")
            && m1.toString().startsWith("MessageWakeup[target=")
            && m1.toString().endsWith("]"),
        m1.toString());
    Message m2 = new MessageShutdown(f);
    check("pos-tostring-shutdown", m2.toString().equals("MessageShutdown[target=" + f + "]"),
        m2.toString());
    Message m3 = new MessageThrowTo(f, bareFiber(), ex, true);
    MessageThrowTo th = (MessageThrowTo) m3;
    check("pos-tostring-throwto",
        m3.toString().equals("MessageThrowTo[target=" + th.target() + ", sender=" + th.sender()
            + ", exception=" + th.exception() + ", maskAware=" + th.maskAware() + "]")
            && m3.toString().contains("maskAware=true"),
        m3.toString());
    Message m4 = new MessageFdReadyComplete(f, tok, -1, 9);
    check("pos-tostring-fdready",
        m4.toString().contains("result=-1") && m4.toString().contains("errno=9")
            && m4.toString().startsWith("MessageFdReadyComplete["),
        m4.toString());
    Message m5 = new MessageSafeIoComplete(f, tok, 3L, 0, null);
    check("pos-tostring-safeio",
        m5.toString().contains("result=3") && m5.toString().contains("failureText=null"),
        m5.toString());
    // Pure: diagnostics never mutate the message.
    check("pos-tostring-pure", m1.toString().equals(m1.toString())
        && m1.target() == f && m1.token() == tok, "repeatable");
  }

  private static void ifaceRows() {
    Fiber f = bareFiber();
    Object tok = new Object();
    HsException ex = userEx("iface-1");
    Message[] all = {
        new MessageWakeup(f, tok),
        new MessageThrowTo(f, bareFiber(), ex, true),
        new MessageBlackHoleWake(f, tok),
        new MessageBlockedIndefinitely(f, ex, tok),
        new MessageFdComplete(f, tok, MessageFdComplete.Outcome.READY),
        new MessageFdReadyComplete(f, tok, 1, 0),
        new MessageHandOffComplete(f, tok, null),
        new MessageSafeIoComplete(f, tok, 0L, 0, null),
        new MessageShutdown(f),
    };
    boolean ok = all.length == 9;
    for (Message m : all) {
      ok &= m.target() == f;
    }
    check("pos-message-iface", ok, "all nine route target()");
  }

  private static void timingRows() {
    if (interpretedMode()) {
      skip("pos-timing-wakeup-ns", "interpreter timing; pinned by default mode");
      return;
    }
    Fiber f = bareFiber();
    Object tok = new Object();
    for (int i = 0; i < 20_000; i++) {
      new MessageWakeup(f, tok);
    }
    long start = System.nanoTime();
    int n = 20_000;
    for (int i = 0; i < n; i++) {
      new MessageWakeup(f, tok);
    }
    long avg = (System.nanoTime() - start) / n;
    check("pos-timing-wakeup-ns", avg < 20_000, avg + "ns/op");
  }

  // --- Negative (-): exact pre-slice refusals. ---

  private static void expectNpe(String name, Runnable r, String message) {
    try {
      r.run();
      check(name, false, "no refusal");
    } catch (NullPointerException npe) {
      check(name, message.equals(npe.getMessage()),
          "class=NullPointerException message=" + npe.getMessage());
    } catch (Throwable t) {
      check(name, false, "wrong class " + t.getClass().getName());
    }
  }

  private static void negativeRefusalRows() {
    Fiber f = bareFiber();
    Object tok = new Object();
    HsException ex = userEx("neg-1");
    Fiber sender = bareFiber();

    expectNpe("neg-null-target-wakeup", () -> new MessageWakeup(null, tok), "target");
    expectNpe("neg-null-target-throwto", () -> new MessageThrowTo(null, sender, ex, true),
        "target");
    expectNpe("neg-null-target-blackhole", () -> new MessageBlackHoleWake(null, tok), "target");
    expectNpe("neg-null-target-blocked", () -> new MessageBlockedIndefinitely(null, ex, tok),
        "target");
    expectNpe("neg-null-target-blocked-legacy", () -> new MessageBlockedIndefinitely(null, ex),
        "target");
    expectNpe("neg-null-target-fdcomplete",
        () -> new MessageFdComplete(null, tok, MessageFdComplete.Outcome.READY), "target");
    expectNpe("neg-null-target-fdcomplete-legacy",
        () -> new MessageFdComplete(null, tok, MessageFdComplete.Outcome.READY, null), "target");
    expectNpe("neg-null-target-fdready", () -> new MessageFdReadyComplete(null, tok, 1, 0),
        "target");
    expectNpe("neg-null-target-handoff", () -> new MessageHandOffComplete(null, tok, null),
        "target");
    expectNpe("neg-null-target-safeio", () -> new MessageSafeIoComplete(null, tok, 0L, 0, null),
        "target");
    expectNpe("neg-null-target-shutdown", () -> new MessageShutdown(null), "target");

    expectNpe("neg-null-token-wakeup", () -> new MessageWakeup(f, null), "token");
    expectNpe("neg-null-token-blackhole", () -> new MessageBlackHoleWake(f, null), "token");
    expectNpe("neg-null-token-fdcomplete",
        () -> new MessageFdComplete(f, null, MessageFdComplete.Outcome.READY), "token");
    expectNpe("neg-null-token-fdready", () -> new MessageFdReadyComplete(f, null, 1, 0), "token");
    expectNpe("neg-null-token-handoff", () -> new MessageHandOffComplete(f, null, null), "token");
    expectNpe("neg-null-token-safeio", () -> new MessageSafeIoComplete(f, null, 0L, 0, null),
        "token");

    expectNpe("neg-null-sender-throwto", () -> new MessageThrowTo(f, null, ex, true), "sender");
    expectNpe("neg-null-exception-throwto", () -> new MessageThrowTo(f, sender, null, true),
        "exception");
    expectNpe("neg-null-exception-blocked", () -> new MessageBlockedIndefinitely(f, null, tok),
        "exception");
    expectNpe("neg-null-exception-blocked-legacy",
        () -> new MessageBlockedIndefinitely(f, null), "exception");
    expectNpe("neg-null-outcome-fdcomplete", () -> new MessageFdComplete(f, tok, null), "outcome");
    expectNpe("neg-null-outcome-fdcomplete-full",
        () -> new MessageFdComplete(f, tok, null, null), "outcome");
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroIndyAndNew();
    coldHelpersPresent();
    permitsAndShapesFrozen();
    constructRows();
    identityRows();
    toStringRows();
    ifaceRows();
    timingRows();
    negativeRefusalRows();
    if (FAILURES.isEmpty()) {
      System.out.println("perf-rts-message-wake-b3-cases ok " + passed + " passed"
          + " (vm.info=" + VM_INFO + ")");
    } else {
      System.out.println("perf-rts-message-wake-b3 FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
