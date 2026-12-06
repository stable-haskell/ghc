// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * INV-QUAL-007 triad for the T4030 RTS defect ({@code concurrent/should_run}
 * {@code T4030}: {@code mask $ \_ -> forkIO (let x = x in x)} followed by
 * {@code killThread}).
 *
 * <p>Every {@code forkIO} child runs as {@code catch action childHandler}
 * with a {@code SomeException}-typed handler, so the self-blackhole
 * {@code <<loop>} raise ({@link RtsExceptions#nonTermination}) is delivered
 * to a Haskell handler compiled against the REAL (wide) exception shape.
 * The delivery paths used to resolve the {@code Con.C0} placeholder to its
 * linked CAF only under the {@code ghcjvm.allowUserFfi} grant (and the base
 * {@code catch#} install never), while the extra-root linkage that makes
 * resolution possible was gated the same way. A pure program launch (no
 * FFI grant) therefore delivered the raw nullary placeholder to the typed
 * handler, whose entry checkcast faulted with {@code ClassCastException:
 * Con$C0 cannot be cast to Con$ConN} instead of reporting
 * {@code <<loop>>}.
 *
 * <p>See Note [RTS exception placeholders resolve independently of the FFI
 * gate] in {@link CatchFrame}.
 *
 * <p>Layout: regression (fails before the fix, passes after), positive
 * (end-to-end delivery and rendering), negative (fail-closed edges).
 */
public final class T4030BlackholeMaskingResumeCheck {
  private T4030BlackholeMaskingResumeCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** The exact hardcoded registry key the RTS resolve uses for nonTermination. */
  static String nonTerminationKey() {
    return "GHC.Internal.Control.Exception.Base.{\"entity\":\"binding\","
        + "\"module\":\"GHC.Internal.Control.Exception.Base\","
        + "\"name\":\"nonTermination\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
  }

  /** A linked nonTermination CAF: the wide shape compiled handlers expect. */
  static Con linkedNonTermination() {
    Info info = Info.constructor("ghc-internal:NonTermination", 1, new byte[0]);
    return new Con.ConN(info, new long[0], new Object[0]);
  }

  /** The exact hardcoded registry key the RTS resolve uses for blockedIndefinitelyOnSTM. */
  static String blockedIndefinitelyOnSTMKey() {
    return "GHC.Internal.IO.Exception.{\"entity\":\"binding\","
        + "\"module\":\"GHC.Internal.IO.Exception\","
        + "\"name\":\"blockedIndefinitelyOnSTM\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
  }

  /** A linked blockedIndefinitelyOnSTM CAF: never Con.C0, so probes are idempotent. */
  static Con linkedBlockedStm() {
    Info info = Info.constructor("ghc-internal:BlockedIndefinitelyOnSTM", 1, new byte[0]);
    return new Con.ConN(info, new long[0], new Object[0]);
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /** Raises the blackhole placeholder, like the self-looping thunk does. */
  private static final class LoopRaiser extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "t4030-loop-raiser", 0, 0, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Mimics the compiled {@code childHandler :: SomeException -> IO ()}
   * entry: the handler takes the wide constructor shape on entry.
   */
  private static final class SomeExceptionHandler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "t4030-some-handler", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      Con.ConN se = (Con.ConN) f.r[0];
      got = se;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Custom compiled trampoline doing the same wide checkcast (keeps the
   * compiled-frame leg on the legacy install deterministically).
   */
  private static final class CastingTrampoline extends Code {
    final Info entry =
        Info.block(this, 0, Abi.FUNCTION, "t4030-casting-trampoline", 0, 2, 0, 0);
    Object got;

    @Override
    public int run(int label, Fiber f) {
      Con.ConN se = (Con.ConN) f.r[0];
      got = se;
      f.r[1] = null;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Raise-only pop for the compiled layout (unwinds, never runs). */
  private static final class PopRaiseOnly extends Code {
    static final PopRaiseOnly CODE = new PopRaiseOnly();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("raise-only pop ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  public static void main(String[] args) {
    // Hermetic FFI-grant state: the defect bit exactly when no grant was
    // present, and the fix must hold with or without one.
    System.clearProperty("ghcjvm.allowUserFfi");
    System.clearProperty("ghcjvm.fastRuntime");
    try {
      regressionBaseFrameResolves();
      regressionCompiledFrameResolves();
      regressionLinkerReachesCafWithoutFfiGrant();
      positiveResolvedIsShapeFaithful();
      positiveUncaughtRendersLoop();
      positivePlainPayloadUntouched();
      negativeMissingCafFaultsLoudly();
      negativeNullPayloadDeliversNull();
      positiveCatchStmResolves();
      negativeCatchStmMissingCafDeliversRaw();
    } finally {
      CafRegistry.resetForTests();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("t4030-blackhole-masking-resume-cases " + passed);
  }

  /**
   * Regression: base-geometry catch# install resolves the placeholder to
   * the linked CAF. Before the fix the raw C0 reached the handler and the
   * wide checkcast faulted.
   */
  private static void regressionBaseFrameResolves() {
    CafRegistry.resetForTests();
    Con linked = linkedNonTermination();
    CafRegistry.register(nonTerminationKey(), linked);
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    SomeExceptionHandler h = new SomeExceptionHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("regr base push", false, "reserve failed");
      return;
    }
    f.next = new LoopRaiser().self();
    int st = Abi.FAULT;
    try {
      st = Dispatcher.run(f);
    } catch (ClassCastException cce) {
      check("regr base resolves linked CAF", false, "ClassCastException: " + cce.getMessage());
      return;
    }
    check("regr base resolves linked CAF",
        st == Abi.DONE && h.got == linked, "st=" + st + " got=" + h.got);
  }

  /**
   * Regression: compiled-geometry catch# install resolves without any FFI
   * grant. Before the fix the lazy/legacy legs skipped resolution when the
   * grant was absent and the handler faulted on the raw placeholder.
   */
  private static void regressionCompiledFrameResolves() {
    CafRegistry.resetForTests();
    Con linked = linkedNonTermination();
    CafRegistry.register(nonTerminationKey(), linked);
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    CastingTrampoline trampoline = new CastingTrampoline();
    Object closure = new Object();
    if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, Abi.UNMASKED)) {
      check("regr compiled push", false, "reserve failed");
      return;
    }
    if (!f.reserve(0, 1)) {
      check("regr compiled pop reserve", false, "reserve failed");
      return;
    }
    f.pushInfo(PopRaiseOnly.FRAME);
    f.next = new LoopRaiser().self();
    int st = Abi.FAULT;
    try {
      st = Dispatcher.run(f);
    } catch (ClassCastException cce) {
      check("regr compiled resolves linked CAF without FFI grant", false,
          "ClassCastException: " + cce.getMessage());
      return;
    }
    check("regr compiled resolves linked CAF without FFI grant",
        st == Abi.DONE && trampoline.got == linked, "st=" + st + " got=" + trampoline.got);
  }

  /**
   * Regression: the production extra-root walk links the nonTermination
   * CAF even when user FFI is refused. Before the fix the walk returned
   * empty without the grant, so resolution could never hit in pure
   * programs. Uses a synthetic two-module image (an IO entry plus a module
   * carrying the caf-kind nonTermination binding) driven through the
   * production {@code linkRoot} path.
   */
  private static void regressionLinkerReachesCafWithoutFfiGrant() {
    CafRegistry.resetForTests();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    System.clearProperty("ghcjvm.allowUserFfi");
    Map<String, byte[]> jar = new HashMap<>(entryModule());
    jar.putAll(exceptionModule());
    try {
      Linker linker = new Linker(jar);
      linker.linkRoot(entryBindingId(), "A", 1, List.of(), List.of("lifted"));
    } catch (Linker.Refused | Loader.Rejected | Json.Refused problem) {
      check("regr linker reaches nonTermination CAF without FFI grant", false,
          "link refused: " + problem.getMessage());
      return;
    } finally {
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
    }
    Object cell = CafRegistry.lookup(nonTerminationKey());
    check("regr linker reaches nonTermination CAF without FFI grant", cell instanceof Thunk,
        "cell=" + cell);
  }

  /** Positive: the resolved cell has the wide shape handlers checkcast to. */
  private static void positiveResolvedIsShapeFaithful() {
    CafRegistry.resetForTests();
    Con linked = linkedNonTermination();
    CafRegistry.register(nonTerminationKey(), linked);
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    SomeExceptionHandler h = new SomeExceptionHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("pos resolved push", false, "reserve failed");
      return;
    }
    f.next = new LoopRaiser().self();
    int st = Dispatcher.run(f);
    check("pos resolved cell is shape-faithful",
        st == Abi.DONE && h.got instanceof Con.ConN && h.got == linked,
        "st=" + st + " got=" + h.got);
  }

  /** Positive: the uncaught path still reports <<loop>> by identity. */
  private static void positiveUncaughtRendersLoop() {
    CafRegistry.resetForTests();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    f.next = new LoopRaiser().self();
    int st = Dispatcher.run(f);
    boolean raised =
        f.raised != null && f.raised.payload() == RtsExceptions.nonTermination();
    String report = TopHandler.report("T4030", f.raised == null ? null : f.raised.payload());
    check("pos uncaught renders <<loop>>",
        st == Abi.FAULT && raised && report.contains("NonTermination") && report.contains("<<loop>>"),
        "st=" + st + " report=" + report);
  }

  /** Positive: ordinary (non-placeholder) payloads pass through untouched. */
  private static void positivePlainPayloadUntouched() {
    CafRegistry.resetForTests();
    Info info = Info.constructor("pos:Plain", 7, new byte[0]);
    Con.W1 plain = new Con.W1(info, 42L);
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("pos plain push", false, "reserve failed");
      return;
    }
    f.next = new RaiseValue(plain).self();
    int st = Dispatcher.run(f);
    check("pos plain payload untouched",
        st == Abi.DONE && h.got == plain, "st=" + st + " got=" + h.got);
  }

  /**
   * Negative: a pruned image (no linked CAF) still delivers the raw
   * placeholder, so the packaging defect surfaces as the handler's own
   * deterministic fault — never a silent wrong value and never a hang.
   */
  private static void negativeMissingCafFaultsLoudly() {
    CafRegistry.resetForTests();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    SomeExceptionHandler h = new SomeExceptionHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("neg missing push", false, "reserve failed");
      return;
    }
    f.next = new LoopRaiser().self();
    try {
      Dispatcher.run(f);
    } catch (ClassCastException expected) {
      check("neg missing CAF faults loudly", h.got == null, "handler observed a value");
      return;
    }
    check("neg missing CAF faults loudly", false, "no fault: got=" + h.got);
  }

  /** Negative: a null USER payload delivers null without tripping resolve. */
  private static void negativeNullPayloadDeliversNull() {
    CafRegistry.resetForTests();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("neg null push", false, "reserve failed");
      return;
    }
    f.next = new RaiseValue(null).self();
    int st = Dispatcher.run(f);
    check("neg null payload delivers null",
        st == Abi.DONE && h.got == null, "st=" + st + " got=" + h.got);
  }

  /**
   * Positive: the catchSTM# delivery resolves the STM deadlock
   * placeholder to the linked CAF (same defect class as catch#: the
   * empty-read-set abort raises the raw Con.C0 to a typed handler).
   * Driven through the production {@link CatchStmFrame#unwind} path,
   * which reaches the fixed {@link StmCatchOps#enterHandler} leg.
   */
  private static void positiveCatchStmResolves() {
    CafRegistry.resetForTests();
    Con linked = linkedBlockedStm();
    CafRegistry.register(blockedIndefinitelyOnSTMKey(), linked);
    List<String> trace = new ArrayList<>();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    StmRecordingHandler h = new StmRecordingHandler("t4030-stm-handler");
    if (!CatchStmFrame.push(f, Pap.ofFunction(new StmDummyAction().self()),
        Pap.ofFunction(h.self()))) {
      check("pos catchSTM push", false, String.valueOf(f.faultMessage()));
      return;
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.raise(new HsException(HsException.USER, RtsExceptions.blockedIndefinitelyOnSTM()));
    int st = CatchStmFrame.frame().code.unwind(f);
    if (st != Abi.RETURN) {
      check("pos catchSTM resolves linked CAF", false, "unwind st=" + st);
      return;
    }
    st = f.topInfo().code.run(0, f);
    if (st != Abi.CONTINUE || f.next != h.self() || f.r[0] != linked) {
      check("pos catchSTM resolves linked CAF", false,
          "st=" + st + " next=" + f.next + " r0=" + f.r[0]);
      return;
    }
    st = h.self().code.run(0, f);
    check("pos catchSTM resolves linked CAF",
        st == Abi.RETURN && h.got == linked, "st=" + st + " got=" + h.got);
  }

  /**
   * Negative: with no linked CAF the catchSTM# leg still delivers the
   * raw placeholder deterministically (packaging defect stays loud,
   * never a silent wrong value and never a hang).
   */
  private static void negativeCatchStmMissingCafDeliversRaw() {
    CafRegistry.resetForTests();
    List<String> trace = new ArrayList<>();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    StmRecordingHandler h = new StmRecordingHandler("t4030-stm-missing");
    if (!CatchStmFrame.push(f, Pap.ofFunction(new StmDummyAction().self()),
        Pap.ofFunction(h.self()))) {
      check("neg catchSTM push", false, String.valueOf(f.faultMessage()));
      return;
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Object raw = RtsExceptions.blockedIndefinitelyOnSTM();
    f.raise(new HsException(HsException.USER, raw));
    int st = CatchStmFrame.frame().code.unwind(f);
    if (st != Abi.RETURN) {
      check("neg catchSTM missing CAF delivers raw", false, "unwind st=" + st);
      return;
    }
    st = f.topInfo().code.run(0, f);
    if (st != Abi.CONTINUE || f.next != h.self() || f.r[0] != raw) {
      check("neg catchSTM missing CAF delivers raw", false,
          "st=" + st + " next=" + f.next + " r0=" + f.r[0]);
      return;
    }
    st = h.self().code.run(0, f);
    check("neg catchSTM missing CAF delivers raw",
        st == Abi.RETURN && h.got == raw, "st=" + st + " got=" + h.got);
  }

  /** Never-entered STM action placeholder for the catchSTM frame. Formal 1 (void only). */
  private static final class StmDummyAction extends Code {
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "t4030-stm-action", 0, 0, 1, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("t4030 dummy action ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Arity-1 STM handler: records the delivered exception, then returns. */
  private static final class StmRecordingHandler extends Code {
    final Info self;
    Object got;

    StmRecordingHandler(String name) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 2, 0, 0);
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      f.r[0] = null;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Non-casting recorder for shape-agnostic legs. */
  private static final class RecordingHandler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "t4030-recorder", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Raises an arbitrary USER payload with no stack effect. */
  private static final class RaiseValue extends Code {
    final Object value;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "t4030-raise-value", 0, 0, 0, 0);

    RaiseValue(Object value) {
      this.value = value;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(new HsException(HsException.USER, value));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // --- Synthetic link image for the linker regression leg. ---

  private static Map<String, Object> excBindingId() {
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding");
    id.put("module", "GHC.Internal.Control.Exception.Base");
    id.put("name", "nonTermination");
    id.put("ns", "v");
    id.put("unit", "ghc-internal");
    return id;
  }

  private static Map<String, Object> entryBindingId() {
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding");
    id.put("module", "A");
    id.put("name", "entry");
    id.put("ns", "v");
    id.put("unit", "main");
    return id;
  }

  private static Map<String, byte[]> entryModule() {
    Map<String, Object> entry = new HashMap<>();
    entry.put("id", entryBindingId());
    entry.put("refs", List.of());
    entry.put("kind", "function");
    entry.put("label", 0);
    entry.put("arity", 1);
    entry.put("arg_reps", List.of());
    entry.put("result_reps", List.of("lifted"));
    Map<String, Object> manifest = new HashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 2);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", "main");
    manifest.put("module", "A");
    manifest.put("class", "hs/main/A");
    manifest.put("bindings", List.of(entry));
    manifest.put("imports", List.of());
    manifest.put("constructors", List.of());
    manifest.put("statics", List.of());
    manifest.put("static_defs", List.of());
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.link.json",
        Json.render(manifest).getBytes(StandardCharsets.UTF_8));
    jar.put("hs/main/A.class", entryClassBytes());
    return jar;
  }

  private static Map<String, byte[]> exceptionModule() {
    Map<String, Object> caf = new HashMap<>();
    caf.put("id", excBindingId());
    caf.put("refs", List.of());
    caf.put("kind", "caf");
    caf.put("label", 1);
    Map<String, Object> manifest = new HashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 2);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", "ghc-internal");
    manifest.put("module", "GHC.Internal.Control.Exception.Base");
    manifest.put("class", "hs/ghc-internal/GHC/Internal/Control/Exception/Base");
    manifest.put("bindings", List.of(caf));
    manifest.put("imports", List.of());
    manifest.put("constructors", List.of());
    manifest.put("statics", List.of());
    manifest.put("static_defs", List.of());
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/ghc-internal/GHC/Internal/Control/Exception/Base.link.json",
        Json.render(manifest).getBytes(StandardCharsets.UTF_8));
    jar.put("hs/ghc-internal/GHC/Internal/Control/Exception/Base.class",
        thunkClassBytes("hs/ghc-internal/GHC/Internal/Control/Exception/Base"));
    return jar;
  }

  /** Minimal runnable module class: label 0 is the entry function. */
  private static byte[] entryClassBytes() {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init =
        MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
            ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc block = MethodTypeDesc.of(info, code,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_int, ConstantDescs.CD_int);
    return ClassFile.of().build(ClassDesc.ofInternalName("hs/main/A"), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")), ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc("A.entry");
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(info, "blockWithFormal", block);
            cb.areturn();
          });
    });
  }

  /** Minimal module class exposing one THUNK info at label 1. */
  private static byte[] thunkClassBytes(String internalName) {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init =
        MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
            ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo =
        MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    return ClassFile.of().build(ClassDesc.ofInternalName(internalName), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")), ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            var missing = cb.newLabel();
            cb.iload(1);
            cb.iconst_1();
            cb.if_icmpne(missing);
            cb.aload(0);
            cb.iload(1);
            cb.ldc("GHC.Internal.Control.Exception.Base.nonTermination");
            cb.invokestatic(info, "thunk", thunkInfo);
            cb.areturn();
            cb.labelBinding(missing);
            cb.aconst_null();
            cb.areturn();
          });
    });
  }
}
