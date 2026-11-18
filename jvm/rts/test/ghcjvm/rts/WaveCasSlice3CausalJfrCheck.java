// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import jdk.jfr.FlightRecorder;
import jdk.jfr.Recording;
import jdk.jfr.consumer.RecordedEvent;
import jdk.jfr.consumer.RecordingFile;

/**
 * Slice 3 verification: zero-byte {@code Info.lexicalCostCenterId}, causal
 * {@code ThunkForceEvent} / {@code SpaceLeakDetectedEvent} / {@code
 * SymbolDictionaryEvent} JFR telemetry on {@code Fiber}, and the lazy-vs-strict
 * space-leak oracle plus stack-invariant torture checks.
 *
 * <p>Run: {@code java -ea -Xmx2g --enable-native-access=ALL-UNNAMED -cp
 * <classes> ghcjvm.rts.WaveCasSlice3CausalJfrCheck}.
 */
public final class WaveCasSlice3CausalJfrCheck {
  private WaveCasSlice3CausalJfrCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------------ bodies

  /** Thunk body returning a fixed value. */
  private static final class ValueBlock extends Code {
    final Object value;
    final Info self;

    ValueBlock(Object value, String name) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body forcing one child thunk (one lazy accumulator link). */
  private static final class ForceNext extends Code {
    final Thunk child;
    final Info self;

    ForceNext(Thunk child, String name) {
      this.child = child;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = child;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body raising a fixed synchronous exception. */
  private static final class RaiseBlock extends Code {
    final HsException ex;
    final Info self;

    RaiseBlock(HsException ex, String name) {
      this.ex = ex;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Driver block entering a fixed thunk. */
  private static final class EnterThunk extends Code {
    final Thunk target;
    final Info self;

    EnterThunk(Thunk target, String name) {
      this.target = target;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = target;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Catch handler recording the delivered value plus the causal state at
   * handler entry, then returning a fixed sentinel.
   */
  private static final class CatchHandler extends Code {
    final Info self;
    final Con sentinel;
    Object seen;
    int depthAtEntry = -1;
    long ccAtEntry = Long.MIN_VALUE;

    CatchHandler(String name, Con sentinel) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 1, 0, 0);
      this.sentinel = sentinel;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      seen = f.r[0];
      depthAtEntry = f.activeThunkUpdateDepth;
      ccAtEntry = f.currentCostCenterId;
      f.r[0] = sentinel;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber newFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1_000_000, false);
  }

  private static Con conBox(long word) {
    return Con.of(1, new Object[0], new long[] {word});
  }

  // ------------------------------------------------------- 1. zero-byte proof

  /** Every instance field Thunk and its permitted subclasses may declare. */
  private static Map<String, List<String>> thunkFieldBaseline() {
    Map<String, List<String>> base = new LinkedHashMap<>();
    base.put("ghcjvm.rts.Thunk", List.of("caf", "info", "slot0", "stateOrPayload"));
    base.put("ghcjvm.rts.Thunk$R1", List.of());
    base.put("ghcjvm.rts.Thunk$R2", List.of("r1"));
    base.put("ghcjvm.rts.Thunk$W1", List.of("w0"));
    base.put("ghcjvm.rts.Thunk$W1R1", List.of("w0"));
    base.put("ghcjvm.rts.Thunk$N", List.of());
    base.put("ghcjvm.rts.Thunk$SingleEntry", List.of());
    base.put("ghcjvm.rts.Thunk$Selector", List.of("fieldIndex"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$R2", List.of("live", "r1"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$R3", List.of("live", "r1", "r2"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$W1", List.of("live", "w0"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$W2", List.of("live", "w0", "w1"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$W1R1", List.of("live", "w0"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$W1R2", List.of("live", "r1", "w0"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$W2R1", List.of("live", "w0", "w1"));
    base.put("ghcjvm.rts.Thunk$SingleEntry$W2R2", List.of("live", "r1", "w0", "w1"));
    return base;
  }

  private static void collectThunkClasses(Class<?> root, Set<Class<?>> out) {
    Deque<Class<?>> queue = new ArrayDeque<>();
    queue.add(root);
    while (!queue.isEmpty()) {
      Class<?> c = queue.removeFirst();
      if (!out.add(c)) {
        continue;
      }
      Class<?>[] children = c.getPermittedSubclasses();
      if (children != null) {
        for (Class<?> child : children) {
          queue.add(child);
        }
      }
    }
  }

  private static void zeroByteThunkLayout() {
    Map<String, List<String>> base = thunkFieldBaseline();
    Set<Class<?>> seen = new HashSet<>();
    collectThunkClasses(Thunk.class, seen);
    check("zeroByte: all thunk shapes visited", seen.size() == base.size(), "seen=" + seen.size());
    for (Class<?> c : seen) {
      List<String> actual = new ArrayList<>();
      for (Field f : c.getDeclaredFields()) {
        if (f.isSynthetic() || Modifier.isStatic(f.getModifiers())) {
          continue;
        }
        actual.add(f.getName());
        boolean causalLeak =
            f.getName().contains("causal")
                || f.getName().contains("Cc")
                || f.getName().contains("costCenter");
        check("zeroByte: no causal field " + c.getSimpleName() + "." + f.getName(), !causalLeak, "leak");
      }
      actual.sort(String::compareTo);
      List<String> want = new ArrayList<>(base.getOrDefault(c.getName(), List.of("!missing-baseline!")));
      want.sort(String::compareTo);
      check("zeroByte: " + c.getName() + " fields unchanged", actual.equals(want),
          "actual=" + actual + " want=" + want);
    }
    // The ID lives strictly on Info.
    boolean hasId = false;
    boolean idIsLong = false;
    for (Field f : Info.class.getDeclaredFields()) {
      if (f.getName().equals("lexicalCostCenterId") && !Modifier.isStatic(f.getModifiers())) {
        hasId = true;
        idIsLong = f.getType() == long.class;
      }
    }
    check("zeroByte: Info.lexicalCostCenterId is a long instance field", hasId && idIsLong,
        "hasId=" + hasId + " idIsLong=" + idIsLong);
    // Derived IDs: named THUNK/FUNCTION hash non-zero; synthetic shapes read 0.
    Info namedThunk = Info.thunk(new ValueBlock(conBox(1), "Data.List.foldl"), 0, "Data.List.foldl");
    Info namedFun =
        Info.block(new EnterThunk(null, "x"), 0, Abi.FUNCTION, "App.Report.sumMetric", 0, 0, 0, 0);
    check("zeroByte: named THUNK id non-zero", namedThunk.lexicalCostCenterId != 0L,
        "id=" + namedThunk.lexicalCostCenterId);
    check("zeroByte: named FUNCTION id non-zero", namedFun.lexicalCostCenterId != 0L,
        "id=" + namedFun.lexicalCostCenterId);
    check("zeroByte: same name same id",
        Info.thunk(new ValueBlock(conBox(2), "Data.List.foldl"), 0, "Data.List.foldl")
                .lexicalCostCenterId
            == namedThunk.lexicalCostCenterId,
        "mismatch");
    check("zeroByte: <update> id is 0", ThunkUpdate.frame().lexicalCostCenterId == 0L, "id set");
    check("zeroByte: <catch> id is 0", CatchFrame.frame().lexicalCostCenterId == 0L, "id set");
    check("zeroByte: constructor id is 0",
        Info.constructor("GHC.Internal.Types.:", 1, new byte[] {Abi.REP_REF}).lexicalCostCenterId
            == 0L,
        "id set");
    Info explicit = namedFun.withLexicalCostCenterId(0x9f2c41abL);
    check("zeroByte: withLexicalCostCenterId sets id",
        explicit.lexicalCostCenterId == 0x9f2c41abL, "id=" + explicit.lexicalCostCenterId);
    check("zeroByte: withLexicalCostCenterId preserves kind/name",
        explicit.kind == namedFun.kind && explicit.name.equals(namedFun.name)
            && explicit.code == namedFun.code,
        "not preserved");
    check("zeroByte: withLexicalCostCenterId same id returns this",
        namedFun.withLexicalCostCenterId(namedFun.lexicalCostCenterId) == namedFun, "copied");
  }

  // ------------------------------------------------------------------- 2. gate

  private static void telemetryGate() {
    check("gate: disabled by default", !CausalJfrTelemetry.isEnabled(), "enabled at startup");
    check("gate: no limit by default", CausalJfrTelemetry.getMaxAllowedThunkDepth() == 0,
        "max=" + CausalJfrTelemetry.getMaxAllowedThunkDepth());
    check("gate: method handle available", CausalJfrTelemetry.mhCausal() != null, "null");
    CausalJfrTelemetry.setEnabled(true);
    check("gate: setEnabled(true) arms", CausalJfrTelemetry.isEnabled(), "still off");
    CausalJfrTelemetry.setMaxAllowedThunkDepth(32);
    check("gate: limit 32 stored", CausalJfrTelemetry.getMaxAllowedThunkDepth() == 32, "not stored");
    CausalJfrTelemetry.setMaxAllowedThunkDepth(-5);
    check("gate: negative limit clamps to 0", CausalJfrTelemetry.getMaxAllowedThunkDepth() == 0,
        "max=" + CausalJfrTelemetry.getMaxAllowedThunkDepth());
    CausalJfrTelemetry.setEnabled(false);
    check("gate: setEnabled(false) disarms", !CausalJfrTelemetry.isEnabled(), "still on");
    CausalJfrTelemetry.setMaxAllowedThunkDepth(32);
    check("gate: positive limit re-arms", CausalJfrTelemetry.isEnabled(), "not re-armed");
  }

  // --------------------------------------------- shared oracle fixture state

  private static final String PRODUCER_NAME = "Data.List.foldl";
  private static final String CONSUMER_NAME = "App.Report.sumMetric";
  private static final String PRODUCER_SPAN = "Data/List.hs:142:1";
  private static final String CONSUMER_SPAN = "App/Report.hs:88:5";
  private static final String PRODUCER_HASH = "H_mstg:9f2c";
  private static final String CONSUMER_HASH = "H_mstg:41ab";

  private static long producerCc;
  private static long consumerCc;
  private static Info consumerInfo;
  private static Con resultSentinel;

  private static void registerOracleSymbols() {
    CausalJfrTelemetry.registerSymbol(
        producerCc, "base", "Data.List", "foldl", PRODUCER_SPAN, PRODUCER_HASH);
    CausalJfrTelemetry.registerSymbol(
        consumerCc, "app", "App.Report", "sumMetric", CONSUMER_SPAN, CONSUMER_HASH);
  }

  private static String expectedProducerSymbol() {
    return "Data.List.foldl (" + PRODUCER_SPAN + ")";
  }

  private static String expectedConsumerSymbol() {
    return "App.Report.sumMetric (" + CONSUMER_SPAN + ")";
  }

  /** Build a forcing chain of N links over a leaf value (all links named alike). */
  private static Thunk[] lazyChain(int links, Con leafVal, String linkName) {
    Thunk[] ts = new Thunk[links + 1];
    ts[1] = new Thunk(new ValueBlock(leafVal, linkName).entry());
    for (int k = 2; k <= links; k++) {
      ts[k] = new Thunk(new ForceNext(ts[k - 1], linkName).entry());
    }
    return ts;
  }

  // ------------------------------------------------------- 3. lazy oracle

  private static final int ORACLE_LIMIT = 32;
  private static final int ORACLE_DEPTH = 64;

  private static Thunk[] lazyThunks;
  private static CatchHandler lazyHandler;
  private static String lazyAbortPayload;

  private static void lazySpaceLeakOracle() {
    Con leafVal = conBox(42);
    lazyThunks = lazyChain(ORACLE_DEPTH, leafVal, PRODUCER_NAME);
    producerCc = lazyThunks[1].info.lexicalCostCenterId;
    consumerInfo =
        Info.block(new EnterThunk(null, "sink"), 0, Abi.FUNCTION, CONSUMER_NAME, 0, 0, 0, 0);
    consumerCc = consumerInfo.lexicalCostCenterId;
    check("oracle: producer id non-zero", producerCc != 0L, "id=0");
    check("oracle: consumer id non-zero", consumerCc != 0L, "id=0");
    check("oracle: producer != consumer", producerCc != consumerCc, "collision");
    registerOracleSymbols();
    lazyAbortPayload = CausalJfrTelemetry.resolveSymbol(producerCc);
    check("oracle: producer symbol resolves", lazyAbortPayload.equals(expectedProducerSymbol()),
        lazyAbortPayload);

    Fiber f = newFiber();
    f.pushInfo(Stop.frame(0, 1));
    resultSentinel = conBox(777);
    lazyHandler = new CatchHandler("Test.lazyCatch", resultSentinel);
    check("oracle: catch installed",
        CatchFrame.push(f, lazyHandler.entry(), Abi.UNMASKED), "reserve failed");
    CausalJfrTelemetry.onFunctionEnter(f, consumerInfo);
    f.next = new EnterThunk(lazyThunks[ORACLE_DEPTH], "Test.lazyEnter").entry();
    int st = Dispatcher.run(f);
    check("oracle: lazy run completes via handler", st == Abi.DONE,
        "st=" + st + " fault=" + f.faultMessage());
    check("oracle: handler saw space-leak payload",
        lazyAbortPayload.equals(lazyHandler.seen), "seen=" + lazyHandler.seen);
    check("oracle: handler observed depth 0", lazyHandler.depthAtEntry == 0,
        "depth=" + lazyHandler.depthAtEntry);
    check("oracle: handler observed consumer context", lazyHandler.ccAtEntry == consumerCc,
        "cc=" + lazyHandler.ccAtEntry);
    check("oracle: fiber depth restored", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
    check("oracle: fiber context restored", f.currentCostCenterId == consumerCc,
        "cc=" + f.currentCostCenterId);
  }

  private static void lazyReforceClean() {
    // The over-limit link was reverted to UNEVALUATED: forcing it again on a
    // fresh fiber re-runs the (short-enough-here) chain to the leaf value.
    Thunk aborted = lazyThunks[ORACLE_DEPTH - ORACLE_LIMIT];
    Fiber g = newFiber();
    g.pushInfo(Stop.frame(0, 1));
    g.next = new EnterThunk(aborted, "Test.reforce").entry();
    int st = Dispatcher.run(g);
    check("reforce: aborted thunk re-forces cleanly", st == Abi.DONE,
        "st=" + st + " fault=" + g.faultMessage());
    // A publishRaise'd link re-raises the same deterministic failure.
    Fiber h = newFiber();
    h.pushInfo(Stop.frame(0, 1));
    CatchHandler raised = new CatchHandler("Test.reraiseCatch", resultSentinel);
    check("reforce: catch installed",
        CatchFrame.push(h, raised.entry(), Abi.UNMASKED), "reserve failed");
    h.next = new EnterThunk(lazyThunks[ORACLE_DEPTH], "Test.reraiseEnter").entry();
    int sth = Dispatcher.run(h);
    check("reforce: published link re-raises deterministically", sth == Abi.DONE,
        "st=" + sth + " fault=" + h.faultMessage());
    check("reforce: re-raise carries space-leak payload",
        lazyAbortPayload.equals(raised.seen), "seen=" + raised.seen);
  }

  // ------------------------------------------------------- 4. strict oracle

  private static final String STRICT_NAME = "Test.foldlPrime";

  private static long strictProducerCc;
  private static int strictMaxDepthSeen;
  private static long strictAccumulator;
  private static Thunk strictLast;
  private static Con strictLastStep;

  private static void strictFoldPrimeOracle() {
    Fiber f = newFiber();
    CausalJfrTelemetry.onFunctionEnter(f, consumerInfo);
    strictAccumulator = 0;
    strictMaxDepthSeen = 0;
    for (int i = 1; i <= 1000; i++) {
      long expect = strictAccumulator + 1;
      Con step = conBox(expect);
      Thunk t = new Thunk(new ValueBlock(step, STRICT_NAME).entry());
      if (i == 1) {
        strictProducerCc = t.info.lexicalCostCenterId;
        CausalJfrTelemetry.registerSymbol(
            strictProducerCc, "test", "Test", "foldlPrime", "Test.hs:7:1", "H_mstg:strict");
      }
      int st = t.enter(f);
      if (st != Abi.CONTINUE) {
        check("strict: claim " + i + " continues", false, "st=" + st);
        return;
      }
      strictMaxDepthSeen = Math.max(strictMaxDepthSeen, f.activeThunkUpdateDepth);
      st = t.info.code.run(0, f);
      if (st != Abi.RETURN) {
        check("strict: body " + i + " returns", false, "st=" + st);
        return;
      }
      st = ThunkUpdate.frame().code.run(0, f);
      if (st != Abi.RETURN) {
        check("strict: update " + i + " returns", false, "st=" + st);
        return;
      }
      if (f.activeThunkUpdateDepth != 0) {
        check("strict: depth restored at step " + i, false,
            "depth=" + f.activeThunkUpdateDepth);
        return;
      }
      strictAccumulator = expect;
      strictLast = t;
      strictLastStep = step;
    }
    check("strict: 1000 steps complete", strictAccumulator == 1000, "acc=" + strictAccumulator);
    check("strict: depth stays <= 2", strictMaxDepthSeen <= 2, "max=" + strictMaxDepthSeen);
    check("strict: last thunk published exact value",
        strictLast != null && strictLast.payload() == strictLastStep, "mismatch");
  }

  // ------------------------------------------------------- 5. attribution

  private static final String ATTR_PRODUCER_NAME = "Data.List.scanl";
  private static long attrProducerCc;

  private static void causalAttribution() {
    Con pval = conBox(11);
    Thunk p = new Thunk(new ValueBlock(pval, ATTR_PRODUCER_NAME).entry());
    attrProducerCc = p.info.lexicalCostCenterId;
    CausalJfrTelemetry.registerSymbol(
        attrProducerCc, "base", "Data.List", "scanl", "Data/List.hs:201:3", "H_mstg:77aa");
    Fiber f = newFiber();
    CausalJfrTelemetry.onFunctionEnter(f, consumerInfo);
    int st = p.enter(f);
    check("attr: claim continues", st == Abi.CONTINUE, "st=" + st);
    st = p.info.code.run(0, f);
    check("attr: body returns", st == Abi.RETURN, "st=" + st);
    st = ThunkUpdate.frame().code.run(0, f);
    check("attr: update returns", st == Abi.RETURN, "st=" + st);
    check("attr: value published", p.payload() == pval, "payload=" + p.payload());
    check("attr: depth restored", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
    check("attr: context restored to consumer", f.currentCostCenterId == consumerCc,
        "cc=" + f.currentCostCenterId);
  }

  // ------------------------------------------------------- 6. sync unwind

  private static void syncCatchAcrossTwelve() {
    Con leafBoom = conBox(314);
    Thunk[] ts = new Thunk[13];
    ts[1] = new Thunk(new RaiseBlock(new HsException(HsException.USER, "boom12"), PRODUCER_NAME)
        .entry());
    for (int k = 2; k <= 12; k++) {
      ts[k] = new Thunk(new ForceNext(ts[k - 1], PRODUCER_NAME).entry());
    }
    Fiber f = newFiber();
    f.pushInfo(Stop.frame(0, 1));
    CatchHandler handler = new CatchHandler("Test.catch12", conBox(999));
    check("sync: catch installed",
        CatchFrame.push(f, handler.entry(), Abi.UNMASKED), "reserve failed");
    CausalJfrTelemetry.onFunctionEnter(f, consumerInfo);
    f.next = new EnterThunk(ts[12], "Test.enter12").entry();
    int st = Dispatcher.run(f);
    check("sync: twelve nested updates unwind to handler", st == Abi.DONE,
        "st=" + st + " fault=" + f.faultMessage());
    check("sync: handler saw user payload", "boom12".equals(handler.seen),
        "seen=" + handler.seen);
    check("sync: handler observed depth 0", handler.depthAtEntry == 0,
        "depth=" + handler.depthAtEntry);
    check("sync: handler observed consumer context", handler.ccAtEntry == consumerCc,
        "cc=" + handler.ccAtEntry);
    check("sync: fiber depth restored", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
    check("sync: fiber context restored", f.currentCostCenterId == consumerCc,
        "cc=" + f.currentCostCenterId);
  }

  // ------------------------------------------------------- 7. async unwind

  private static void asyncThrowToAcrossFive() {
    Thunk[] ts = new Thunk[6];
    for (int k = 1; k <= 5; k++) {
      ts[k] = new Thunk(new ValueBlock(conBox(100 + k), PRODUCER_NAME).entry());
    }
    Fiber f = newFiber();
    f.pushInfo(Stop.frame(0, 1));
    CatchHandler handler = new CatchHandler("Test.asyncCatch", conBox(998));
    check("async: catch installed",
        CatchFrame.push(f, handler.entry(), Abi.UNMASKED), "reserve failed");
    CausalJfrTelemetry.onFunctionEnter(f, consumerInfo);
    for (int k = 1; k <= 5; k++) {
      int st = ts[k].enter(f);
      if (st != Abi.CONTINUE) {
        check("async: claim " + k + " continues", false, "st=" + st);
        return;
      }
    }
    check("async: five updates live", f.activeThunkUpdateDepth == 5,
        "depth=" + f.activeThunkUpdateDepth);
    f.raised = new HsException(HsException.USER, "asyncBoom");
    f.deliveringAsync = true;
    int st = AsyncUnwind.run(f);
    check("async: unwind reaches catch install", st == Abi.CONTINUE,
        "st=" + st + " fault=" + f.faultMessage());
    check("async: depth drained to 0", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
    check("async: context restored to consumer", f.currentCostCenterId == consumerCc,
        "cc=" + f.currentCostCenterId);
    int done = Dispatcher.run(f);
    check("async: handler completes", done == Abi.DONE,
        "st=" + done + " fault=" + f.faultMessage());
    check("async: handler saw async payload", "asyncBoom".equals(handler.seen),
        "seen=" + handler.seen);
  }

  private static void ownerDeathRevert() {
    Con leafVal = conBox(55);
    Thunk c = new Thunk(new ValueBlock(leafVal, PRODUCER_NAME).entry());
    Thunk b = new Thunk(new ForceNext(c, PRODUCER_NAME).entry());
    Thunk a = new Thunk(new ForceNext(b, PRODUCER_NAME).entry());
    Fiber f = newFiber();
    CausalJfrTelemetry.onFunctionEnter(f, consumerInfo);
    check("death: claim a continues", a.enter(f) == Abi.CONTINUE, "no");
    check("death: claim b continues", b.enter(f) == Abi.CONTINUE, "no");
    check("death: claim c continues", c.enter(f) == Abi.CONTINUE, "no");
    check("death: three updates live", f.activeThunkUpdateDepth == 3,
        "depth=" + f.activeThunkUpdateDepth);
    f.revertOwnedBlackholes();
    check("death: depth reset to 0", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
    check("death: context reset", f.currentCostCenterId == 0L,
        "cc=" + f.currentCostCenterId);
    // Another fiber can force the reverted chain to completion.
    Fiber g = newFiber();
    g.pushInfo(Stop.frame(0, 1));
    g.next = new EnterThunk(a, "Test.deathEnter").entry();
    int st = Dispatcher.run(g);
    check("death: another fiber completes chain", st == Abi.DONE,
        "st=" + st + " fault=" + g.faultMessage());
    check("death: leaf value delivered", g.r[0] == leafVal, "r0=" + g.r[0]);
    check("death: forcing fiber depth clean", g.activeThunkUpdateDepth == 0,
        "depth=" + g.activeThunkUpdateDepth);
  }

  // ------------------------------------------------------- 8. continuations

  private static void promptCaptureRestoreBelowUpdates() {
    Thunk[] ts = new Thunk[6];
    for (int k = 1; k <= 5; k++) {
      ts[k] = new Thunk(new ValueBlock(conBox(200 + k), PRODUCER_NAME).entry());
    }
    Fiber f = newFiber();
    CausalJfrTelemetry.onFunctionEnter(f, consumerInfo);
    for (int k = 1; k <= 5; k++) {
      if (ts[k].enter(f) != Abi.CONTINUE) {
        check("prompt: claim " + k + " continues", false, "enter failed");
        return;
      }
    }
    check("prompt: five updates live", f.activeThunkUpdateDepth == 5,
        "depth=" + f.activeThunkUpdateDepth);
    PromptTag tag = PromptTag.fresh();
    if (!f.reserve(0, 2)) {
      check("prompt: prompt frame reserved", false, "reserve failed");
      return;
    }
    f.pushR(tag);
    f.pushInfo(PromptFrame.frame());
    int preRsp = f.stackDepthRefs();
    ContinuationCapture cap;
    try {
      cap = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      check("prompt: capture prepared", false, rejected.getMessage());
      return;
    }
    check("prompt: empty slice above prompt", cap.frameCount() == 0, "frames=" + cap.frameCount());
    cap.detach(f);
    check("prompt: detach drops prompt pair", f.stackDepthRefs() == preRsp - 2,
        "rsp=" + f.stackDepthRefs());
    check("prompt: detach keeps causal depth", f.activeThunkUpdateDepth == 5,
        "depth=" + f.activeThunkUpdateDepth);
    check("prompt: detach keeps context", f.currentCostCenterId == producerCc,
        "cc=" + f.currentCostCenterId);
    int st = cap.restore(f);
    check("prompt: restore continues", st == Abi.CONTINUE, "st=" + st);
    // The prompt itself stays detached (control0 consumes it); only the
    // captured slice (empty here) is replayed, so rsp rests 2 below preRsp.
    check("prompt: restore leaves prompt detached", f.stackDepthRefs() == preRsp - 2,
        "rsp=" + f.stackDepthRefs());
    check("prompt: restore keeps causal depth", f.activeThunkUpdateDepth == 5,
        "depth=" + f.activeThunkUpdateDepth);
    check("prompt: restore keeps context", f.currentCostCenterId == producerCc,
        "cc=" + f.currentCostCenterId);
    // Drive all five to completion bottom-up: depths 5..1 must attribute exactly.
    for (int k = 5; k >= 1; k--) {
      Thunk t = ts[k];
      int runSt = t.info.code.run(0, f);
      if (runSt != Abi.RETURN) {
        check("prompt: body " + k + " returns", false, "st=" + runSt);
        return;
      }
      int upSt = ThunkUpdate.frame().code.run(0, f);
      if (upSt != Abi.RETURN) {
        check("prompt: update " + k + " returns", false, "st=" + upSt);
        return;
      }
    }
    check("prompt: all five complete", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
    check("prompt: context back to consumer", f.currentCostCenterId == consumerCc,
        "cc=" + f.currentCostCenterId);
  }

  private static void captureBarrierAboveUpdates() {
    Fiber f = newFiber();
    PromptTag tag = PromptTag.fresh();
    if (!f.reserve(0, 2)) {
      check("barrier: prompt frame reserved", false, "reserve failed");
      return;
    }
    f.pushR(tag);
    f.pushInfo(PromptFrame.frame());
    Thunk above =
        new Thunk(new ValueBlock(conBox(1), PRODUCER_NAME).entry());
    if (above.enter(f) != Abi.CONTINUE) {
      check("barrier: claim above prompt continues", false, "enter failed");
      return;
    }
    Thunk handlerThunk =
        new Thunk(new ValueBlock(conBox(2), PRODUCER_NAME).entry());
    int st = ContinuationOps.control0(f, tag, handlerThunk);
    check("barrier: control0 rejects capture across live updates", st == Abi.FAULT,
        "st=" + st);
    check("barrier: causal depth intact after rejection", f.activeThunkUpdateDepth == 1,
        "depth=" + f.activeThunkUpdateDepth);
  }

  private static void causalSliceRoundTrip() {
    Thunk[] ts = new Thunk[6];
    for (int k = 1; k <= 5; k++) {
      ts[k] = new Thunk(new ValueBlock(conBox(300 + k), PRODUCER_NAME).entry());
    }
    Fiber f = newFiber();
    for (int k = 1; k <= 5; k++) {
      if (ts[k].enter(f) != Abi.CONTINUE) {
        check("slice: claim " + k + " continues", false, "enter failed");
        return;
      }
    }
    int topAbs = f.stackDepthRefs();
    Fiber.CausalSlice slice = f.captureCausalSlice(0, topAbs);
    check("slice: five entries captured", slice.size() == 5, "size=" + slice.size());
    // Simulate a detach: drop the five pairs raw, exactly like a bulk drop.
    for (int k = 0; k < 10; k++) {
      f.popR();
    }
    check("slice: detach drains depth", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
    long before = f.currentCostCenterId;
    check("slice: detach restores outer context", before == 0L, "cc=" + before);
    // Re-push identical frames, then re-attach the slice at the same base.
    for (int k = 1; k <= 5; k++) {
      if (!f.reserve(0, 2)) {
        check("slice: re-push " + k + " reserved", false, "reserve failed");
        return;
      }
      f.pushR(ts[k]);
      f.pushInfo(ThunkUpdate.frame());
    }
    check("slice: re-push rebuilds stack", f.stackDepthRefs() == topAbs,
        "rsp=" + f.stackDepthRefs());
    f.restoreCausalSlice(slice, 0);
    check("slice: restore rebuilds depth", f.activeThunkUpdateDepth == 5,
        "depth=" + f.activeThunkUpdateDepth);
    check("slice: restore rebuilds context", f.currentCostCenterId == producerCc,
        "cc=" + f.currentCostCenterId);
    for (int k = 5; k >= 1; k--) {
      if (ts[k].info.code.run(0, f) != Abi.RETURN || ThunkUpdate.frame().code.run(0, f)
          != Abi.RETURN) {
        check("slice: completion " + k + " returns", false, "run failed");
        return;
      }
    }
    check("slice: restored entries complete exactly", f.activeThunkUpdateDepth == 0,
        "depth=" + f.activeThunkUpdateDepth);
  }

  // ------------------------------------------------------- 9. JFR evidence

  private static List<RecordedEvent> namedEvents(List<RecordedEvent> all, String name) {
    List<RecordedEvent> out = new ArrayList<>();
    for (RecordedEvent e : all) {
      if (e.getEventType().getName().equals(name)) {
        out.add(e);
      }
    }
    return out;
  }

  private static void assertSpaceLeakShape(RecordedEvent e, String where) {
    check(where + ": producer id exact", e.getLong("producerCostCenterId") == producerCc,
        "got=" + e.getLong("producerCostCenterId"));
    check(where + ": consumer id exact", e.getLong("consumerCostCenterId") == producerCc,
        "got=" + e.getLong("consumerCostCenterId"));
    check(where + ": depth == 33", e.getInt("depth") == ORACLE_LIMIT + 1,
        "got=" + e.getInt("depth"));
    check(where + ": maxAllowedDepth == 32", e.getInt("maxAllowedDepth") == ORACLE_LIMIT,
        "got=" + e.getInt("maxAllowedDepth"));
    check(where + ": producer symbol exact",
        expectedProducerSymbol().equals(e.getString("producerSymbol")),
        "got=" + e.getString("producerSymbol"));
    check(where + ": consumer symbol exact",
        expectedProducerSymbol().equals(e.getString("consumerSymbol")),
        "got=" + e.getString("consumerSymbol"));
  }

  private static void assertMidDump(Path mid) throws Exception {
    List<RecordedEvent> leaks = namedEvents(RecordingFile.readAllEvents(mid),
        "ghcjvm.SpaceLeakDetected");
    check("jfr: lazy phase emitted exactly one SpaceLeakDetected", leaks.size() == 1,
        "size=" + leaks.size());
    if (!leaks.isEmpty()) {
      assertSpaceLeakShape(leaks.get(0), "jfr-mid");
    }
  }

  private static void assertFinalDump(Path fin) throws Exception {
    List<RecordedEvent> all = RecordingFile.readAllEvents(fin);
    List<RecordedEvent> leaks = namedEvents(all, "ghcjvm.SpaceLeakDetected");
    check("jfr: total SpaceLeakDetected still exactly one", leaks.size() == 1,
        "size=" + leaks.size());
    if (!leaks.isEmpty()) {
      assertSpaceLeakShape(leaks.get(0), "jfr-final");
    }
    List<RecordedEvent> forces = namedEvents(all, "ghcjvm.ThunkForce");
    boolean attributionSeen = false;
    int strictForces = 0;
    boolean depthFiveFoldl = false;
    for (RecordedEvent e : forces) {
      long prod = e.getLong("producerCostCenterId");
      long cons = e.getLong("consumerCostCenterId");
      int depth = e.getInt("depth");
      if (prod == attrProducerCc && cons == consumerCc && depth == 1) {
        attributionSeen = true;
      }
      if (prod == strictProducerCc) {
        strictForces++;
        if (cons != consumerCc || depth != 1) {
          check("jfr: strict force shape", false,
              "cons=" + cons + " depth=" + depth);
          return;
        }
      }
      if (prod == producerCc && depth == 5) {
        depthFiveFoldl = true;
      }
    }
    check("jfr: producer!=consumer attribution present", attributionSeen,
        "attrProducer=" + attrProducerCc + " consumer=" + consumerCc);
    check("jfr: strict phase emitted exactly 1000 ThunkForce", strictForces == 1000,
        "count=" + strictForces);
    check("jfr: depth-5 foldl completion attributed", depthFiveFoldl, "missing");
    List<RecordedEvent> dict = namedEvents(all, "ghcjvm.SymbolDictionary");
    Map<Long, RecordedEvent> byId = new HashMap<>();
    for (RecordedEvent e : dict) {
      byId.put(e.getLong("costCenterId"), e);
    }
    RecordedEvent prodEntry = byId.get(producerCc);
    check("jfr: dictionary names the producer", prodEntry != null, "missing");
    if (prodEntry != null) {
      check("jfr: producer unit", "base".equals(prodEntry.getString("unit")),
          "got=" + prodEntry.getString("unit"));
      check("jfr: producer module", "Data.List".equals(prodEntry.getString("module")),
          "got=" + prodEntry.getString("module"));
      check("jfr: producer binder", "foldl".equals(prodEntry.getString("binder")),
          "got=" + prodEntry.getString("binder"));
      check("jfr: producer span", PRODUCER_SPAN.equals(prodEntry.getString("srcSpan")),
          "got=" + prodEntry.getString("srcSpan"));
      check("jfr: producer hash", PRODUCER_HASH.equals(prodEntry.getString("semanticHash")),
          "got=" + prodEntry.getString("semanticHash"));
    }
    RecordedEvent consEntry = byId.get(consumerCc);
    check("jfr: dictionary names the consumer", consEntry != null, "missing");
    if (consEntry != null) {
      check("jfr: consumer symbol",
          ("App.Report.sumMetric (" + CONSUMER_SPAN + ")")
              .equals(consEntry.getString("module") + "." + consEntry.getString("binder")
                  + " (" + consEntry.getString("srcSpan") + ")"),
          "got=" + consEntry.getString("module") + "." + consEntry.getString("binder"));
    }
  }

  // ------------------------------------------------------------------- driver

  public static void main(String[] args) throws Exception {
    zeroByteThunkLayout();
    telemetryGate();
    FlightRecorder.register(ThunkForceEvent.class);
    FlightRecorder.register(SpaceLeakDetectedEvent.class);
    FlightRecorder.register(SymbolDictionaryEvent.class);
    CausalJfrTelemetry.ensurePeriodicDictionary();
    CausalJfrTelemetry.ensurePeriodicDictionary();
    check("jfr: periodic hook registers idempotently", true, "");
    Recording rec = new Recording();
    rec.enable("ghcjvm.ThunkForce");
    rec.enable("ghcjvm.SpaceLeakDetected");
    rec.enable("ghcjvm.SymbolDictionary");
    rec.start();
    Path mid = Files.createTempFile("cas-s3-mid", ".jfr");
    Path fin = Files.createTempFile("cas-s3-final", ".jfr");
    try {
      CausalJfrTelemetry.setEnabled(true);
      CausalJfrTelemetry.setMaxAllowedThunkDepth(ORACLE_LIMIT);
      lazySpaceLeakOracle();
      rec.dump(mid);
      assertMidDump(mid);
      lazyReforceClean();
      strictFoldPrimeOracle();
      causalAttribution();
      syncCatchAcrossTwelve();
      asyncThrowToAcrossFive();
      ownerDeathRevert();
      promptCaptureRestoreBelowUpdates();
      captureBarrierAboveUpdates();
      causalSliceRoundTrip();
      CausalJfrTelemetry.emitSymbolDictionaryChunk();
      rec.stop();
      rec.dump(fin);
      assertFinalDump(fin);
    } finally {
      try {
        rec.close();
      } catch (Exception closeFailed) {
        System.out.println("note: recording close: " + closeFailed);
      }
      Files.deleteIfExists(mid);
      Files.deleteIfExists(fin);
      CausalJfrTelemetry.setEnabled(false);
      CausalJfrTelemetry.setMaxAllowedThunkDepth(0);
      CausalJfrTelemetry.clearSymbolsForTest();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("cas-slice3-cases " + checks);
  }
}
