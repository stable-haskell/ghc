// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import ghcjvm.rts.TraceSink;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * The Etc trace trio ({@code traceEvent#}, {@code traceBinaryEvent#},
 * {@code traceMarker#}): the family emitters lower to one out-of-line
 * primcall each, and the compiled stubs post exactly the addressed bytes
 * to {@link TraceSink}.
 *
 * <p>Modes (exact; anything else prints usage to stderr and exits 2):
 * direct family-emitter emit/verify/run (default, green before wiring);
 * {@code --registered} proves the 3 registered Spec shapes, admission,
 * and end-to-end execution through the real pipeline. {@code
 * --registered} fails until the coordinator wires the Spec rows
 * (failing-first red: {@code Primops.supported} is false for the unknown
 * names; the pipeline legs additionally need the {@code TraceSink} loader
 * reference the coordinator owns).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.compiler.EtcTraceCheck [--registered]}.
 */
public final class EtcTraceCheck {
  private EtcTraceCheck() {}
  private static int checks;
  private static int failures;

  private static final EtcTraceFamily FAMILY = new EtcTraceFamily();

  private static final List<String> STRING_OPS = List.of("traceEvent#", "traceMarker#");
  private static final String BINARY_OP = "traceBinaryEvent#";

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final MethodTypeDesc MT_INIT =
      MethodTypeDesc.of(ConstantDescs.CD_void);
  private static final MethodTypeDesc MT_STRING_STUB =
      MethodTypeDesc.of(ConstantDescs.CD_void, CD_FIBER, ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_BINARY_STUB =
      MethodTypeDesc.of(ConstantDescs.CD_void, CD_FIBER, ConstantDescs.CD_Object,
          ConstantDescs.CD_long);

  public static void main(String[] args) throws Throwable {
    if (args.length == 0) {
      direct();
    } else if (args.length == 1 && "--registered".equals(args[0])) {
      registered();
    } else {
      System.err.println("usage: EtcTraceCheck [--registered]");
      System.exit(2);
    }
    sinkQuiet();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("EtcTraceCheck: " + checks + " checks passed"
        + (args.length == 1 ? " --registered" : ""));
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static Fiber fiber(int cap) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.capId = cap;
    return f;
  }

  /**
   * Host-side bridge to the package-private sink controls. The Loader
   * allowlist is class-only, so the controls cannot stay public (guest
   * bytecode would reach them); this check runs on the host classpath
   * and opens them reflectively instead. Same-package checks call them
   * directly; only the three primop facades stay public for guests.
   */
  private static final Method SINK_SET_ENABLED = sinkMethod("setEnabled", boolean.class);
  private static final Method SINK_DRAIN = sinkMethod("drain");
  private static final Method SINK_DROPPED = sinkMethod("dropped");
  private static final Method SINK_DRAIN_DROPPED = sinkMethod("drainDropped");
  private static final Method SINK_REJECTED = sinkMethod("rejectedOversize");
  private static final Method SINK_DRAIN_REJECTED = sinkMethod("drainRejectedOversize");
  private static final int SINK_CAP = sinkCap();

  private static Method sinkMethod(String name, Class<?>... params) {
    try {
      Method m = TraceSink.class.getDeclaredMethod(name, params);
      m.setAccessible(true);
      return m;
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("sink control missing: " + name, e);
    }
  }

  private static int sinkCap() {
    try {
      Field f = TraceSink.class.getDeclaredField("MAX_PAYLOAD_BYTES");
      f.setAccessible(true);
      return f.getInt(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("sink cap missing", e);
    }
  }

  private static void sinkSetEnabled(boolean on) {
    try {
      SINK_SET_ENABLED.invoke(null, on);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  @SuppressWarnings("unchecked")
  private static List<TraceSink.Event> sinkDrain() {
    try {
      return (List<TraceSink.Event>) SINK_DRAIN.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkDropped() {
    try {
      return (long) SINK_DROPPED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkDrainDropped() {
    try {
      return (long) SINK_DRAIN_DROPPED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkRejected() {
    try {
      return (long) SINK_REJECTED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long sinkDrainRejected() {
    try {
      return (long) SINK_DRAIN_REJECTED.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  /** Compiler-side cleanup (no test reset here): disable, drain, counter drains. */
  private static void sinkQuiet() {
    sinkSetEnabled(false);
    sinkDrain();
    sinkDrainDropped();
    sinkDrainRejected();
  }

  private static boolean sinkEmpty() {
    return sinkDrain().isEmpty() && sinkDropped() == 0 && sinkRejected() == 0;
  }

  private static Addr lit(String text) {
    return Addr.staticBytes(text.getBytes(StandardCharsets.UTF_8));
  }

  // Direct mode: the family class alone, no registration. -------------------

  private static void direct() throws Throwable {
    check("family id", "etctrace".equals(FAMILY.id()));
    check("no handlers", FAMILY.handlers().isEmpty());
    check("nothing codegen-owned", FAMILY.codegenOwned().isEmpty());
    check("no control effects", FAMILY.controlEffects().isEmpty());
    Map<String, Primops.Emitter> e = FAMILY.emitters();
    check("3 emitters", e.size() == 3
        && e.keySet().containsAll(STRING_OPS)
        && e.containsKey(BINARY_OP));
    for (String name : STRING_OPS) {
      directStringOp(name);
    }
    directBinaryOp();
  }

  /**
   * Instance-method stub with the fiber at slot 1, the block-method
   * layout the emitters assume ({@code aload(1)}): {@code op(Fiber,
   * Object)} carries the address reference at slot 2, {@code op(Fiber,
   * Object, long)} the length at slot 3. The reference lane is {@code
   * Object}, exactly as in generated blocks, so the stubs also prove
   * the emitter's {@code checkcast} narrowing verifies.
   */
  private static byte[] stub(String tag, Primops.Emitter emitter, boolean binary) {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.EtcTraceStub" + tag);
    MethodTypeDesc mt = binary ? MT_BINARY_STUB : MT_STRING_STUB;
    int[] args = binary ? new int[] {2, 3} : new int[] {2};
    return ClassFile.of().build(cd, clb -> {
      clb.withMethodBody("<init>", MT_INIT, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(ConstantDescs.CD_Object, "<init>", MT_INIT);
        cb.return_();
      });
      clb.withMethodBody("op", mt, ClassFile.ACC_PUBLIC, cb -> {
        emitter.emit(cb, args, new int[] {});
        cb.return_();
      });
    });
  }

  /** A bound stub {@code op}. The address lane is {@code Object}. */
  private record BoundOp(java.lang.invoke.MethodHandle bound) {
    void invoke(Fiber f, Object a) throws Throwable {
      bound.invoke(f, a);
    }

    void invoke(Fiber f, Object a, long len) throws Throwable {
      bound.invoke(f, a, len);
    }
  }

  private static BoundOp bind(byte[] bytes, boolean binary) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    Object recv = lookup.lookupClass().getConstructor().newInstance();
    MethodType mt = binary
        ? MethodType.methodType(void.class, Fiber.class, Object.class, long.class)
        : MethodType.methodType(void.class, Fiber.class, Object.class);
    return new BoundOp(lookup.findVirtual(lookup.lookupClass(), "op", mt).bindTo(recv));
  }

  /** Invalid addresses for the paired gate: every profile failure shape. */
  private static List<Addr> invalidAddrs(NativeSegment closedSeg, NativeSegment oobSeg) {
    Addr closedAddr = closedSeg.addr(0);
    closedSeg.close();
    Addr oobBase = oobSeg.addr(0);
    for (int i = 0; i < 4; i++) {
      oobBase.writeInt8Off(i, (byte) 'z');
    }
    return Arrays.asList(null, Addr.pure(1), Addr.nullAddr(), closedAddr, oobSeg.addr(0),
        oobSeg.addr(9), Addr.staticBytes(new byte[] {1}).plus(5));
  }

  private static void directStringOp(String name) throws Throwable {
    Primops.Emitter emitter = FAMILY.emitters().get(name);
    check(name + " emitter present", emitter != null);
    byte[] bytes = stub(name.equals("traceEvent#") ? "Event" : "Marker", emitter, false);
    check(name + " verifies", ClassFile.of().verify(bytes).isEmpty());
    BoundOp op = bind(bytes, false);
    TraceSink.Kind wantKind =
        name.equals("traceEvent#") ? TraceSink.Kind.EVENT : TraceSink.Kind.MARKER;

    // Gate-before-read through compiled code: disabled + invalid is quiet.
    sinkQuiet();
    boolean quiet = true;
    String detail = "";
    try (NativeSegment closedSeg = new NativeSegment(8);
        NativeSegment oobSeg = new NativeSegment(4)) {
      for (Addr bad : invalidAddrs(closedSeg, oobSeg)) {
        try {
          op.invoke(fiber(3), bad);
        } catch (Throwable t) {
          quiet = false;
          detail = " addr=" + describe(bad) + " threw " + t;
        }
      }
    }
    check(name + " disabled-quiet on 7 invalid addrs" + detail, quiet && sinkEmpty());

    // Enabled post through compiled code: static literal bytes, kind, cap.
    sinkQuiet();
    sinkSetEnabled(true);
    op.invoke(fiber(7), lit("hello-trace"));
    op.invoke(fiber(7), lit("second"));
    List<TraceSink.Event> got = sinkDrain();
    check(name + " drains 2", got.size() == 2, got);
    if (got.size() == 2) {
      check(name + " kinds", got.get(0).kind() == wantKind && got.get(1).kind() == wantKind,
          got);
      check(name + " bytes",
          Arrays.equals(got.get(0).bytes(), "hello-trace".getBytes(StandardCharsets.UTF_8))
              && Arrays.equals(got.get(1).bytes(), "second".getBytes(StandardCharsets.UTF_8)),
          got);
      check(name + " caps", got.get(0).cap() == 7 && got.get(1).cap() == 7, got);
      check(name + " seqs consecutive", got.get(0).seq() + 1 == got.get(1).seq(), got);
    }

    // Enabled fault through compiled code: the same invalid addresses fault.
    boolean allFault = true;
    detail = "";
    try (NativeSegment closedSeg = new NativeSegment(8);
        NativeSegment oobSeg = new NativeSegment(4)) {
      for (Addr bad : invalidAddrs(closedSeg, oobSeg)) {
        try {
          op.invoke(fiber(7), bad);
          allFault = false;
          detail = " addr=" + describe(bad) + " silent";
        } catch (Throwable expected) {
          // Expected: the RTS fault surfaces through the compiled stub.
        }
      }
    }
    check(name + " enabled-faults on 7 invalid addrs" + detail, allFault);
    // A mistyped reference fails closed at the narrowing (unreachable in
    // the real pipeline: Admission owns the ADDR lane).
    boolean cce = false;
    try {
      op.invoke(fiber(7), "wrong-type");
    } catch (ClassCastException expected) {
      cce = true;
    }
    check(name + " wrong-type checkcasts", cce);
    sinkQuiet();

    // Native string + copy-on-emit through compiled code.
    sinkQuiet();
    sinkSetEnabled(true);
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      byte[] hello = {'h', 'e', 'l', 'l', 'o', 0};
      for (int i = 0; i < hello.length; i++) {
        base.writeInt8Off(i, hello[i]);
      }
      op.invoke(fiber(1), base);
      for (int i = 0; i < 16; i++) {
        base.writeInt8Off(i, (byte) 'X');
      }
      List<TraceSink.Event> copies = sinkDrain();
      check(name + " native copy-on-emit",
          copies.size() == 1
              && Arrays.equals(copies.get(0).bytes(),
                  new byte[] {'h', 'e', 'l', 'l', 'o'}),
          copies);
    }
    sinkQuiet();

    // Oversize drops with the counter through compiled code; the cap
    // boundary (65535) emits whole.
    sinkQuiet();
    sinkSetEnabled(true);
    byte[] big = new byte[70000];
    Arrays.fill(big, (byte) 'q');
    op.invoke(fiber(0), Addr.staticBytes(big));
    check(name + " oversize no event", sinkDrain().isEmpty(), "an event leaked");
    check(name + " oversize rejects x1", sinkRejected() == 1,
        "rejects=" + sinkRejected());
    byte[] capExact = new byte[SINK_CAP];
    Arrays.fill(capExact, (byte) 'r');
    op.invoke(fiber(0), Addr.staticBytes(capExact));
    List<TraceSink.Event> bound = sinkDrain();
    check(name + " 65535 emits whole",
        bound.size() == 1 && bound.get(0).bytes().length == SINK_CAP,
        bound);
    sinkQuiet();
  }

  private static void directBinaryOp() throws Throwable {
    Primops.Emitter emitter = FAMILY.emitters().get(BINARY_OP);
    check(BINARY_OP + " emitter present", emitter != null);
    byte[] bytes = stub("Binary", emitter, true);
    check(BINARY_OP + " verifies", ClassFile.of().verify(bytes).isEmpty());
    BoundOp op = bind(bytes, true);

    // Gate-before-read through compiled code, across hostile lengths too.
    sinkQuiet();
    boolean quiet = true;
    String detail = "";
    long[] lens = {0L, 1L, 3L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 65536L, 65537L, 70000L};
    try (NativeSegment closedSeg = new NativeSegment(8);
        NativeSegment oobSeg = new NativeSegment(4)) {
      List<Addr> bads = invalidAddrs(closedSeg, oobSeg);
      for (Addr bad : bads) {
        for (long len : lens) {
          try {
            op.invoke(fiber(3), bad, len);
          } catch (Throwable t) {
            quiet = false;
            detail = " addr=" + describe(bad) + " len=" + len + " threw " + t;
          }
        }
      }
      check(BINARY_OP + " disabled-quiet on " + (bads.size() * lens.length)
          + " hostile addr/len pairs" + detail, quiet && sinkEmpty());
    }

    // Enabled posts: static bytes, zero length, cap-exact 65535.
    sinkQuiet();
    sinkSetEnabled(true);
    op.invoke(fiber(5), lit("bindata"), 7);
    op.invoke(fiber(5), lit("bindata"), 0);
    try (NativeSegment seg = new NativeSegment(70000)) {
      Addr base = seg.addr(0);
      for (int i = 0; i < 70000; i++) {
        base.writeInt8Off(i, (byte) ('a' + (i % 26)));
      }
      op.invoke(fiber(5), base, (long) SINK_CAP);
      List<TraceSink.Event> got = sinkDrain();
      check(BINARY_OP + " drains 3", got.size() == 3, got);
      if (got.size() == 3) {
        check(BINARY_OP + " static bytes",
            got.get(0).kind() == TraceSink.Kind.BINARY
                && Arrays.equals(got.get(0).bytes(),
                    "bindata".getBytes(StandardCharsets.UTF_8)),
            got);
        check(BINARY_OP + " zero empty", got.get(1).bytes().length == 0, got);
        check(BINARY_OP + " 65535 whole",
            got.get(2).bytes().length == SINK_CAP, got);
        check(BINARY_OP + " caps",
            got.get(0).cap() == 5 && got.get(2).cap() == 5, got);
        boolean seqs = got.get(0).seq() + 1 == got.get(1).seq()
            && got.get(1).seq() + 1 == got.get(2).seq();
        check(BINARY_OP + " seqs consecutive", seqs, got);
      }
      // Copy-on-emit: clobber after the emit, the drained record stands.
      op.invoke(fiber(5), base, 8);
      for (int i = 0; i < 70000; i++) {
        base.writeInt8Off(i, (byte) 'Z');
      }
      List<TraceSink.Event> copies = sinkDrain();
      byte[] want = {'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'};
      check(BINARY_OP + " copy-on-emit",
          copies.size() == 1 && Arrays.equals(copies.get(0).bytes(), want), copies);
    }
    // Oversize and negative lengths reject: no event, no fault, +1 each.
    // A null address stays quiet too: the reject path never contacts it.
    op.invoke(fiber(5), lit("x"), 70000);
    op.invoke(fiber(5), lit("x"), (long) SINK_CAP + 1L);
    op.invoke(fiber(5), lit("x"), -1);
    op.invoke(fiber(5), lit("x"), Long.MIN_VALUE);
    op.invoke(fiber(5), null, 70000);
    check(BINARY_OP + " oversize+negative no events", sinkDrain().isEmpty(),
        "an event leaked");
    check(BINARY_OP + " oversize+negative rejects x5", sinkRejected() == 5,
        "rejects=" + sinkRejected());
    boolean addrsFault = true;
    detail = "";
    try (NativeSegment closedSeg = new NativeSegment(8);
        NativeSegment oobSeg = new NativeSegment(4)) {
      List<Addr> bads = invalidAddrs(closedSeg, oobSeg);
      // Lengths aligned to invalidAddrs order: the oob-scan entry (index
      // 4) needs a length past its 4-byte span (len 3 is a valid in-span
      // read and stays silent by design); every other entry faults at 3.
      long[] faultLens = {3L, 3L, 3L, 3L, 8L, 3L, 3L};
      addrsFault = bads.size() == faultLens.length;
      for (int i = 0; addrsFault && i < bads.size(); i++) {
        try {
          op.invoke(fiber(5), bads.get(i), faultLens[i]);
          addrsFault = false;
          detail = " addr=" + describe(bads.get(i)) + " silent";
        } catch (Throwable expected) {
          // Expected.
        }
      }
    }
    check(BINARY_OP + " enabled-faults on 7 invalid addrs" + detail, addrsFault);
    // A mistyped reference fails closed at the narrowing (unreachable in
    // the real pipeline: Admission owns the ADDR lane).
    boolean cce = false;
    try {
      op.invoke(fiber(5), "wrong-type", 3);
    } catch (ClassCastException expected) {
      cce = true;
    }
    check(BINARY_OP + " wrong-type checkcasts", cce);
    sinkQuiet();
  }

  private static void check(String name, boolean ok, Object detail) {
    check(name + (ok ? "" : " " + detail), ok);
  }

  private static String describe(Addr a) {
    if (a == null) {
      return "null";
    }
    return a.profile() + ":" + a.token;
  }

  // Registered mode: Spec pins + pipeline admission + exec + refusals. -------

  private static void registered() throws Exception {
    specPins();
    if (failures != 0) {
      throw new AssertionError(failures + " failed spec pins of " + checks);
    }
    Path work = Files.createTempDirectory("etctrace-check-");
    stringExec(work, "traceEvent#", TraceSink.Kind.EVENT, "EtcTraceEvent");
    stringExec(work, "traceMarker#", TraceSink.Kind.MARKER, "EtcTraceMarker");
    binaryExec(work);
    refusals(work);
  }

  private static void specPins() {
    specPin("traceEvent#", 2, 1,
        List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        List.of(false, false));
    specPin("traceBinaryEvent#", 3, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        List.of(false, false, false));
    specPin("traceMarker#", 2, 1,
        List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        List.of(false, false));
  }

  private static void specPin(String name, int arity, int results,
      List<Rep> argReps, List<Rep> resultReps, List<Boolean> poly) {
    check(name + " supported", Primops.supported(name));
    if (!Primops.supported(name)) {
      return;
    }
    Primops.Spec spec = Primops.spec(name);
    check(name + " spec shape " + arity + "|" + results,
        spec.arity() == arity && spec.results() == results
            && spec.argReps().equals(argReps) && spec.resultReps().equals(resultReps));
    boolean ap = true;
    for (int i = 0; i < arity; i++) {
      ap &= Primops.argRepPoly(name, i) == poly.get(i);
    }
    boolean rp = true;
    for (int i = 0; i < results; i++) {
      rp &= !Primops.resultRepPoly(name, i);
    }
    check(name + " argRepPoly " + poly, ap);
    check(name + " no resultRepPoly/control", rp && !Primops.isControlEffect(name));
  }

  private static Map<String, Object> id(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", id(name));
  }

  /** Expression-position variable: nullary application (frontend shape). */
  private static Map<String, Object> appOf(String name) {
    return Map.of("args", List.of(), "e", "app", "fun", id(name));
  }

  private static Map<String, Object> binder(String name, List<String> reps) {
    return Map.of("id", id(name), "reps", reps);
  }

  private static Map<String, Object> op(String name, List<?> args, List<String> results) {
    return Map.of("e", "op", "op", Map.of("k", "primop", "name", name),
        "args", args, "result_reps", results);
  }

  private static Map<String, Object> unitDecl() {
    return Map.of("id", Map.of("entity", "constructor", "module", "GHC.Internal.Types",
        "name", "(##)", "ns", "d", "unit", "ghc-internal"),
        "rep_arity", 0, "tag", 1,
        "tycon", Map.of("entity", "tycon", "module", "GHC.Internal.Types",
            "name", "Unit#", "ns", "t", "unit", "ghc-internal"),
        "unboxed", "tuple");
  }

  /** Case of a state-only primop on (# #), continuing with {@code rhs}. */
  private static Map<String, Object> stateCase(Object scrut, String tag, Object rhs) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder("ds" + tag, List.of()),
        "alt_type", Map.of("t", "multi", "arity", 0), "alts", List.of(Map.of(
            "con", Map.of("c", "data", "con", Map.of("entity", "constructor",
                "module", "GHC.Internal.Types", "name", "(##)", "ns", "d",
                "unit", "ghc-internal")),
            "binders", List.of(),
            "rhs", rhs)));
  }

  private static Map<String, Object> binding(
      String module, String name, List<?> formals, Object body, Object results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure",
        "update", "reentrant", "ccs", "dont-care", "free", List.of(),
        "args", formals, "body", body));
    if (results != null) {
      rhs.put("type_reps", results);
    }
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", Map.of("entity", "binding", "unit", "main", "module", module,
            "ns", "v", "name", name),
            "reps", List.of("lifted"), "exported", true),
        "rhs", rhs)));
  }

  private static Map<String, Object> document(String module, List<Object> bindings) {
    return Map.ofEntries(
        Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "etctrace-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14",
            "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft",
            "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee",
            "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", List.of(unitDecl())),
        Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc)
      throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static String manifestOf(Map<String, byte[]> files, String module) {
    return new String(files.get("hs/main/" + module + ".link.json"), StandardCharsets.UTF_8);
  }

  private static void stringExec(Path work, String name, TraceSink.Kind wantKind, String module)
      throws Exception {
    Object body = stateCase(
        op(name, List.of(var("addr"), var("state")), List.of()),
        module, appOf("addr"));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("addr", List.of("addr")), binder("state", List.of())),
        body, List.of("addr"))));
    Map<String, byte[]> files = compile(work, module, doc);
    check(name + " admits to function",
        manifestOf(files, module).contains("\"kind\":\"function\""));
    Info entry = new Linker(files).link(module, "entry", 2,
        List.of("addr"), List.of("addr"));
    byte[] payload = (name + "-payload").getBytes(StandardCharsets.UTF_8);
    sinkQuiet();
    sinkSetEnabled(true);
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.capId = 2;
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = Addr.staticBytes(payload);
    f.next = entry;
    int status = Dispatcher.run(f);
    List<TraceSink.Event> got = sinkDrain();
    sinkQuiet();
    check(name + " pipeline DONE, stack clean (status=" + status
        + " fault=" + f.faultMessage() + ")",
        status == Abi.DONE && f.faultMessage() == null
            && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
    check(name + " drained bytes equal the literal",
        got.size() == 1 && Arrays.equals(got.get(0).bytes(), payload)
            && got.get(0).kind() == wantKind && got.get(0).cap() == 2,
        got);
  }

  private static void binaryExec(Path work) throws Exception {
    String name = BINARY_OP;
    String module = "EtcTraceBinary";
    Object body = stateCase(
        op(name, List.of(var("addr"), var("len"), var("state")), List.of()),
        module, appOf("addr"));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("addr", List.of("addr")), binder("len", List.of("int")),
            binder("state", List.of())),
        body, List.of("addr"))));
    Map<String, byte[]> files = compile(work, module, doc);
    check(name + " admits to function",
        manifestOf(files, module).contains("\"kind\":\"function\""));
    Info entry = new Linker(files).link(module, "entry", 3,
        List.of("addr", "int"), List.of("addr"));
    byte[] payload = "binary-payload".getBytes(StandardCharsets.UTF_8);
    sinkQuiet();
    sinkSetEnabled(true);
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.capId = 2;
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = Addr.staticBytes(payload);
    f.w[0] = payload.length;
    f.next = entry;
    int status = Dispatcher.run(f);
    List<TraceSink.Event> got = sinkDrain();
    sinkQuiet();
    check(name + " pipeline DONE, stack clean (status=" + status
        + " fault=" + f.faultMessage() + ")",
        status == Abi.DONE && f.faultMessage() == null
            && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
    check(name + " drained bytes equal the literal",
        got.size() == 1 && Arrays.equals(got.get(0).bytes(), payload)
            && got.get(0).kind() == TraceSink.Kind.BINARY && got.get(0).cap() == 2,
        got);
  }

  private static void refusals(Path work) throws Exception {
    // Wrong arity on a 2-arg row.
    refuseArity(work, "EtcTraceRefArity", "traceEvent#",
        List.of(var("addr"), var("state"), var("addr")),
        "with 3 arguments, arity 2", "arity 3");
    // Non-void result count on a state-only row.
    refuseResults(work, "EtcTraceRefResults", BINARY_OP,
        List.of("int"), "with 1 results, expected 0 non-void", "result count");
    // Word literal where the ADDR carrier goes.
    refuseLane(work, "EtcTraceRefLane", "traceEvent#", 0,
        Map.of("lit", Map.of("l", "number", "type", "int", "value", "7")),
        "argument 0 expects ADDR, got [INT]", "carrier lane");
    // Address variable where the INT length goes.
    refuseBinaryLane(work, "EtcTraceRefLen",
        "argument 1 expects INT, got [ADDR]", "length lane");
    // Multi binder count must match the 0 non-void results.
    refuseMultiBinder(work, "EtcTraceRefMulti");
  }

  private static Map<String, Object> stringDoc(String opName, String module,
      List<?> args, List<String> results) {
    Object body = stateCase(op(opName, args, results), module, appOf("addr"));
    return document(module, List.of(binding(module, "entry",
        List.of(binder("addr", List.of("addr")), binder("state", List.of())),
        body, List.of("addr"))));
  }

  private static Map<String, Object> binaryDoc(String opName, String module,
      List<?> args, List<String> results) {
    Object body = stateCase(op(opName, args, results), module, appOf("addr"));
    return document(module, List.of(binding(module, "entry",
        List.of(binder("addr", List.of("addr")), binder("len", List.of("int")),
            binder("state", List.of())),
        body, List.of("addr"))));
  }

  private static void refuseArity(Path work, String module, String opName,
      List<?> args, String needle, String label) throws Exception {
    Map<String, Object> doc = stringDoc(opName, module, args, List.of());
    refuseDoc(work, module, doc, needle, label, () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 2,
            List.of("addr"), List.of("addr")));
  }

  private static void refuseResults(Path work, String module, String opName,
      List<String> results, String needle, String label) throws Exception {
    Map<String, Object> doc = binaryDoc(opName, module,
        List.of(var("addr"), var("len"), var("state")), results);
    refuseDoc(work, module, doc, needle, label, () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 3,
            List.of("addr", "int"), List.of("addr")));
  }

  private static void refuseLane(Path work, String module, String opName, int index,
      Object badArg, String needle, String label) throws Exception {
    List<Object> args =
        new java.util.ArrayList<>(List.of(var("addr"), var("state")));
    args.set(index, badArg);
    Map<String, Object> doc = stringDoc(opName, module, args, List.of());
    refuseDoc(work, module, doc, needle, label, () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 2,
            List.of("addr"), List.of("addr")));
  }

  private static void refuseBinaryLane(Path work, String module, String needle, String label)
      throws Exception {
    List<Object> args =
        new java.util.ArrayList<>(List.of(var("addr"), var("addr"), var("state")));
    Map<String, Object> doc = binaryDoc(BINARY_OP, module, args, List.of());
    refuseDoc(work, module, doc, needle, label, () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 3,
            List.of("addr", "int"), List.of("addr")));
  }

  private static void refuseMultiBinder(Path work, String module) throws Exception {
    String opName = "traceEvent#";
    Map<String, Object> scrut = op(opName,
        List.of(var("addr"), var("state")), List.of());
    Object body = Map.of("e", "case", "scrut", scrut, "binder", binder("ds" + module, List.of()),
        "alt_type", Map.of("t", "multi", "arity", 0), "alts", List.of(Map.of(
            "con", Map.of("c", "data", "con", Map.of("entity", "constructor",
                "module", "GHC.Internal.Types", "name", "(##)", "ns", "d",
                "unit", "ghc-internal")),
            "binders", List.of(binder("x", List.of("int"))),
            "rhs", appOf("addr"))));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("addr", List.of("addr")), binder("state", List.of())),
        body, List.of("addr"))));
    refuseDoc(work, module, doc,
        "multi alternative has 1 binders, expected 0 results", "multi binder", () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 2,
            List.of("addr"), List.of("addr")));
  }

  private interface LinkCall {
    Info call() throws Exception;
  }

  private static void refuseDoc(Path work, String module, Map<String, Object> doc,
      String needle, String label, LinkCall link) throws Exception {
    Map<String, byte[]> files = compile(work, module, doc);
    check("refusal recorded " + label, manifestOf(files, module).contains(needle));
    try {
      link.call();
      check("refusal refuses link " + label, false);
    } catch (Linker.Refused r) {
      check("refusal refuses link " + label, true);
    }
  }
}
