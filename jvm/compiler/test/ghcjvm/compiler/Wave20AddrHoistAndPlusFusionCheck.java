// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteStringPackOps;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * W20-5 counted-loop {@code NativeSegment} validation hoisting, direct
 * primop-operand {@code plusAddr#} fusion, and the {@code ByteString.pack}
 * short-list intrinsic.
 *
 * <p>Verifies: (1) zero {@code new Addr} allocations in
 * {@code plusAddr# -> readWord8OffAddr# / writeWord8OffAddr#} loops
 * (bytecode inspection plus execution of a pointer-walking loop);
 * (2) exact bounds/use-after-free/read-only refusal preservation of
 * {@code validateSpan} and the fast lanes against the scalar paths;
 * (3) a measured {@code >= 2x} microbenchmark speedup on an 8M-byte
 * {@code NativeSegment} scan+copy of the hoisted fast lanes over the
 * per-operation validated path.
 */
public final class Wave20AddrHoistAndPlusFusionCheck {
  private Wave20AddrHoistAndPlusFusionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private interface Thunk {
    Object run() throws Throwable;
  }

  private static String outcome(Thunk t) {
    try {
      Object v = t.run();
      if (v instanceof byte[] b) {
        return "ok:" + java.util.Arrays.toString(b);
      }
      return "ok:" + v;
    } catch (Throwable e) {
      String msg = String.valueOf(e.getMessage()).replaceAll("address: 0x[0-9a-f]+", "address: ADDR");
      return e.getClass().getName() + ":" + msg;
    }
  }

  private static void expectSame(String name, Thunk fast, Thunk scalar) {
    String a = outcome(fast);
    String b = outcome(scalar);
    check(name, a.equals(b), "fast=" + a + " scalar=" + b);
  }

  /**
   * Type-level differential: same value or same exception type. Used where
   * the fast/span path and the scalar path report the same refusal with
   * different diagnostics (FFM span messages embed addresses).
   */
  private static void expectSameType(String name, Thunk fast, Thunk scalar) {
    String a = outcome(fast);
    String b = outcome(scalar);
    boolean ok;
    if (a.startsWith("ok:") && b.startsWith("ok:")) {
      ok = a.equals(b);
    } else {
      String ta = a.contains(":") ? a.substring(0, a.indexOf(':')) : a;
      String tb = b.contains(":") ? b.substring(0, b.indexOf(':')) : b;
      ok = ta.equals(tb) && a.startsWith("ok:") == b.startsWith("ok:");
    }
    check(name, ok, "fast=" + a + " scalar=" + b);
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    // The microbenchmark A/B needs the single-capability speculation on for
    // the fast arm, so it runs before anything that could invalidate it
    // (schedulers, foreign entries). Later parts tolerate either state.
    try {
      microbenchScanCopy();
    } catch (Throwable t) {
      check("w20: microbench runs", false, String.valueOf(t));
    }
    try {
      spanRefusals();
    } catch (Throwable t) {
      check("w20: span refusals run", false, String.valueOf(t));
    }
    try {
      fastLaneEquivalence();
    } catch (Throwable t) {
      check("w20: fast equivalence runs", false, String.valueOf(t));
    }
    try {
      packHelper();
    } catch (Throwable t) {
      check("w20: pack helper runs", false, String.valueOf(t));
    }
    try {
      emissionBoxedPin();
    } catch (Throwable t) {
      check("w20: boxed pin runs", false, String.valueOf(t));
    }
    try {
      emissionLaneLoop();
    } catch (Throwable t) {
      check("w20: lane loop runs", false, String.valueOf(t));
    }
    try {
      emissionLaneWriteLoop();
    } catch (Throwable t) {
      check("w20: lane write loop runs", false, String.valueOf(t));
    }
    try {
      emissionPackIntrinsic();
    } catch (Throwable t) {
      check("w20: pack intrinsic runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave20-addr-hoist-and-plus-fusion-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- microbench

  private static final int BENCH_BYTES = 8_000_000;

  private static void microbenchScanCopy() throws Exception {
    check("w20: single capability holds at bench start",
        RtsSwitchPoints.isSingleCapability(), "speculation already invalidated");
    byte[] pattern = new byte[BENCH_BYTES];
    for (int i = 0; i < BENCH_BYTES; i++) {
      pattern[i] = (byte) (i * 31 + 7);
    }
    NativeSegment srcSeg = new NativeSegment(BENCH_BYTES);
    NativeSegment dstFast = new NativeSegment(BENCH_BYTES);
    NativeSegment dstLegacy = new NativeSegment(BENCH_BYTES);
    Object srcOwner = srcSeg;
    Object dstFastOwner = dstFast;
    Object dstLegacyOwner = dstLegacy;
    for (int i = 0; i < BENCH_BYTES; i++) {
      srcSeg.addr(i).writeInt8Off(0, pattern[i]);
    }
    // Warmup both arms so C2 compiles them before measuring.
    for (int r = 0; r < 3; r++) {
      copyHoisted(srcOwner, dstFastOwner, BENCH_BYTES);
    }
    long fastNs = mediansNs(() -> copyHoisted(srcOwner, dstFastOwner, BENCH_BYTES), 5);
    RtsSwitchPoints.invalidateSingleCapability();
    for (int r = 0; r < 3; r++) {
      copyLegacy(srcOwner, dstLegacyOwner, BENCH_BYTES);
    }
    long legacyNs = mediansNs(() -> copyLegacy(srcOwner, dstLegacyOwner, BENCH_BYTES), 5);
    check("w20: hoisted copy matches bytes",
        segmentEquals(dstFast, pattern) && segmentEquals(dstLegacy, pattern), "copy mismatch");
    double speedup = (double) legacyNs / (double) fastNs;
    System.out.println("w20: scan+copy 8M legacyNs=" + legacyNs + " fastNs=" + fastNs
        + " speedup=" + String.format("%.2f", speedup));
    check("w20: hoisted scan+copy >= 2x", speedup >= 2.0, "speedup=" + speedup);
    srcSeg.close();
    dstFast.close();
    dstLegacy.close();
  }

  private interface Nanos {
    void run() throws Throwable;
  }

  private static long mediansNs(Nanos body, int reps) throws Exception {
    long[] samples = new long[reps];
    for (int i = 0; i < reps; i++) {
      long t0 = System.nanoTime();
      try {
        body.run();
      } catch (Throwable t) {
        throw new Exception(t);
      }
      samples[i] = System.nanoTime() - t0;
    }
    java.util.Arrays.sort(samples);
    return samples[reps / 2];
  }

  /** W20-5 hoisted shape: one span validation, then fast lanes per byte. */
  private static void copyHoisted(Object src, Object dst, int n) {
    Addr.validateSpan(src, 0, n, false);
    Addr.validateSpan(dst, 0, n, true);
    for (int i = 0; i < n; i++) {
      Addr.fastWriteWord8(dst, i, Addr.fastReadWord8(src, i));
    }
  }

  /**
   * Pre-W20 shape: what the current compiler emits for pointer-walking
   * loops (boxed {@code *Plus} fusion, zero transients but full
   * per-operation validation: carrier check plus open/lifted/bounds checks
   * on every byte).
   */
  private static void copyLegacy(Object src, Object dst, int n) {
    Addr s = ((NativeSegment) src).addr(0);
    Addr d = ((NativeSegment) dst).addr(0);
    for (int i = 0; i < n; i++) {
      d.writeInt8OffPlus(i, 0, s.readInt8OffPlus(i, 0));
    }
  }

  private static boolean segmentEquals(NativeSegment seg, byte[] want) {
    for (int i = 0; i < want.length; i++) {
      if (seg.addr(i).readInt8Off(0) != want[i]) {
        return false;
      }
    }
    return true;
  }

  // ---------------------------------------------------------- span refusals

  private static void spanRefusals() throws Exception {
    try (NativeSegment seg = new NativeSegment(64)) {
      Object owner = seg;
      for (int i = 0; i < 64; i++) {
        seg.addr(i).writeInt8Off(0, (byte) (i + 1));
      }
      // Accepted spans (no throw).
      Addr.validateSpan(owner, 0, 64, false);
      Addr.validateSpan(owner, 0, 64, true);
      Addr.validateSpan(owner, 64, 0, false);
      Addr.validateSpan(owner, 64, 0, true);
      Addr.validateSpan(owner, 8, 0, false);
      check("w20: span accepts in-bounds", true, "");
      // Negative base refuses exactly like a negative scalar access.
      expectSameType("w20: span negative base",
          () -> { Addr.validateSpan(owner, -1, 8, false); return "ok"; },
          () -> { seg.addr(-1).readInt8Off(0); return "ok"; });
      // Past-end refuses; end-exact zero-length accepts (scalar parity).
      expectSameType("w20: span past end",
          () -> { Addr.validateSpan(owner, 60, 8, false); return "ok"; },
          () -> { seg.addr(60).readInt8Off(8); return "ok"; });
      check("w20: span negative length refuses",
          throwsType(() -> Addr.validateSpan(owner, 0, -1, false),
              IndexOutOfBoundsException.class),
          "no IOOBE");
      // Overflow refuses as IndexOutOfBounds (scalar addExact parity type).
      check("w20: span overflow refuses",
          throwsType(() -> Addr.validateSpan(owner, Long.MAX_VALUE, 8, false),
              IndexOutOfBoundsException.class),
          "no IOOBE");
      check("w20: span overflow write refuses",
          throwsType(() -> Addr.validateSpan(owner, Long.MAX_VALUE, 8, true),
              IndexOutOfBoundsException.class),
          "no IOOBE");
    }
    // Use-after-free refuses with REFUSED diagnostics on both paths.
    NativeSegment doomed = new NativeSegment(16);
    Object doomedOwner = doomed;
    doomed.close();
    check("w20: span use-after-free refuses",
        throwsRefused(() -> Addr.validateSpan(doomedOwner, 0, 8, false)), "no REFUSED");
    check("w20: fast read use-after-close fails closed",
        throwsAny(() -> { Addr.fastReadWord8(doomedOwner, 0); return null; }), "read survived close");
    // Read-only native: writes refuse (span and fast), reads validate.
    // `readOnlyBytes` is same-package API; reflective call matches the
    // lifted-table helpers below (test-only).
    NativeSegment ro = readOnlyBytes(new byte[] {1, 2, 3, 4});
    Object roOwner = ro;
    Addr.validateSpan(roOwner, 0, 4, false);
    check("w20: span read-only write refuses",
        throwsRefused(() -> Addr.validateSpan(roOwner, 0, 4, true)), "no REFUSED");
    check("w20: fast write read-only refuses",
        throwsRefused(() -> Addr.fastWriteWord8(roOwner, 0, (byte) 9)), "no REFUSED");
    check("w20: fast read read-only serves",
        Addr.fastReadWord8(roOwner, 2) == (byte) 3, "bad byte");
    // Pure and managed owners refuse the span (profile parity).
    check("w20: span pure refuses",
        throwsRefused(() -> Addr.validateSpan(Addr.pure(0), 0, 1, false)), "no REFUSED");
    check("w20: span managed refuses",
        throwsRefused(() -> Addr.validateSpan(Addr.managedAddr(new Object()), 0, 1, false)),
        "no REFUSED");
    check("w20: fast read pure refuses",
        throwsRefused(() -> { Addr.fastReadWord8(Addr.pure(0), 0); return null; }), "no REFUSED");
    // Static bytes: reads validate (NUL end-exact), writes refuse.
    byte[] lit = new byte[] {10, 20, 30};
    Object litOwner = Addr.staticBytes(lit);
    Addr.validateSpan(litOwner, 0, 3, false);
    Addr.validateSpan(litOwner, 3, 0, false);
    check("w20: span static past end refuses",
        throwsType(() -> Addr.validateSpan(litOwner, 2, 2, false),
            IndexOutOfBoundsException.class),
        "no IOOBE");
    check("w20: span static write refuses",
        throwsRefused(() -> Addr.validateSpan(litOwner, 0, 1, true)), "no REFUSED");
    check("w20: fast write static refuses",
        throwsRefused(() -> Addr.fastWriteWord8(litOwner, 0, (byte) 1)), "no REFUSED");
    check("w20: fast read static NUL end",
        Addr.fastReadWord8(litOwner, 3) == (byte) 0, "no NUL");
    // Lifted-cell intersection refuses via reflection-installed tables.
    try (NativeSegment lifted = new NativeSegment(16)) {
      long carrierId = installLiftedCell(lifted, 5L);
      try {
        Object lo = lifted;
        check("w20: span lifted intersection refuses",
            throwsRefused(() -> Addr.validateSpan(lo, 0, 16, false)), "no REFUSED");
        check("w20: span lifted outside cell validates",
            returnsOk(() -> Addr.validateSpan(lo, 14, 2, false)), "outside span refused");
        check("w20: legacy write lifted refuses",
            throwsRefused(() -> lifted.addr(5).writeInt8Off(0, (byte) 1)), "no REFUSED");
        check("w20: fast write lifted refuses identically",
            throwsRefused(() -> Addr.writeInt8Off(lo, 5, 0, (byte) 1)), "no REFUSED");
      } finally {
        clearLiftedCells(lifted);
        ghcjvm.rts.StableTable.RUNTIME.free(carrierId);
      }
    }
  }

  private interface Action {
    void run() throws Throwable;
  }

  private static Thunk thunk(Action a) {
    return () -> {
      a.run();
      return null;
    };
  }

  private static boolean throwsType(Action a, Class<? extends Throwable> want) {
    return throwsType(thunk(a), want);
  }

  private static boolean throwsRefused(Action a) {
    return throwsRefused(thunk(a));
  }

  private static boolean throwsAny(Action a) {
    return throwsAny(thunk(a));
  }

  private static boolean returnsOk(Action a) {
    return returnsOk(thunk(a));
  }

  private static boolean throwsType(Thunk t, Class<? extends Throwable> want) {
    try {
      t.run();
    } catch (Throwable e) {
      return want.isInstance(e);
    }
    return false;
  }

  private static boolean throwsRefused(Thunk t) {
    try {
      t.run();
    } catch (Throwable e) {
      return e instanceof IllegalStateException
          && String.valueOf(e.getMessage()).startsWith("REFUSED:");
    }
    return false;
  }

  private static boolean throwsAny(Thunk t) {
    try {
      t.run();
    } catch (Throwable e) {
      return true;
    }
    return false;
  }

  private static boolean returnsOk(Thunk t) {
    try {
      t.run();
      return true;
    } catch (Throwable e) {
      return false;
    }
  }

  /** Reflective lifted-table install (same-package API, test-only). Returns the carrier id. */
  private static long installLiftedCell(NativeSegment seg, long at) throws Exception {
    Class<?> tableClass = Class.forName("ghcjvm.rts.NativeSegment$StablePtrCellTable");
    Class<?> cellClass = Class.forName("ghcjvm.rts.NativeSegment$StablePtrCell");
    java.lang.reflect.Constructor<?> cellCtor = cellClass.getDeclaredConstructors()[0];
    cellCtor.setAccessible(true);
    ghcjvm.rts.StableTable.StablePtr carrier =
        ghcjvm.rts.StableTable.RUNTIME.mkPtr(new Object());
    Object cell = cellCtor.newInstance(carrier);
    java.lang.reflect.Constructor<?> tableCtor = tableClass.getDeclaredConstructors()[0];
    tableCtor.setAccessible(true);
    Object table = tableCtor.newInstance(Map.of(at, cell));
    java.lang.reflect.Method setter =
        NativeSegment.class.getDeclaredMethod("setLiftedCells", tableClass);
    setter.setAccessible(true);
    setter.invoke(seg, table);
    return carrier.id;
  }

  /** Reflective same-package `NativeSegment.readOnlyBytes` (test-only). */
  private static NativeSegment readOnlyBytes(byte[] bytes) throws Exception {
    java.lang.reflect.Method factory =
        NativeSegment.class.getDeclaredMethod("readOnlyBytes", byte[].class);
    factory.setAccessible(true);
    return (NativeSegment) factory.invoke(null, (Object) bytes);
  }

  private static void clearLiftedCells(NativeSegment seg) throws Exception {
    Class<?> tableClass = Class.forName("ghcjvm.rts.NativeSegment$StablePtrCellTable");
    java.lang.reflect.Method setter =
        NativeSegment.class.getDeclaredMethod("setLiftedCells", tableClass);
    setter.setAccessible(true);
    setter.invoke(seg, (Object) null);
  }

  // ---------------------------------------------------------- fast equivalence

  private static void fastLaneEquivalence() throws Exception {
    try (NativeSegment seg = new NativeSegment(64)) {
      Object owner = seg;
      for (int i = 0; i < 64; i++) {
        seg.addr(i).writeInt8Off(0, (byte) (i * 5 + 3));
      }
      Addr.validateSpan(owner, 0, 64, false);
      Addr.validateSpan(owner, 0, 64, true);
      for (long at : new long[] {0L, 1L, 7L, 31L, 62L, 63L}) {
        final long a = at;
        expectSame("w20: fast byte read " + a,
            () -> (long) Addr.fastReadWord8(owner, a),
            () -> (long) seg.addr(a).readInt8Off(0));
        expectSame("w20: fast byte read unsigned " + a,
            () -> Addr.fastReadWord8AsLong(owner, a),
            () -> ((long) seg.addr(a).readInt8Off(0)) & 0xFFL);
      }
      seg.addr(8).writeInt32OffAt(0, 0x11223344L);
      seg.addr(16).writeInt64OffAt(0, 0x0102030405060708L);
      expectSame("w20: fast int32",
          () -> Addr.fastReadInt32(owner, 8),
          () -> seg.addr(8).readInt32OffAt(0));
      expectSame("w20: fast int64",
          () -> Addr.fastReadInt64(owner, 16),
          () -> seg.addr(16).readInt64OffAt(0));
      expectSameType("w20: fast byte OOB",
          () -> { Addr.fastReadWord8(owner, 64); return "ok"; },
          () -> { seg.addr(64).readInt8Off(0); return "ok"; });
      expectSameType("w20: fast int32 OOB",
          () -> { Addr.fastReadInt32(owner, 61); return "ok"; },
          () -> { seg.addr(61).readInt32OffAt(0); return "ok"; });
      expectSameType("w20: fast byte negative",
          () -> { Addr.fastReadWord8(owner, -1); return "ok"; },
          () -> { seg.addr(-1).readInt8Off(0); return "ok"; });
      // Writes through the fast lane, verified through the scalar path.
      Addr.fastWriteWord8(owner, 0, (byte) 0x7F);
      Addr.fastWriteInt32(owner, 8, 0xAABBCCDDL);
      Addr.fastWriteInt64(owner, 16, 0x0807060504030201L);
      check("w20: fast byte write lands",
          seg.addr(0).readInt8Off(0) == (byte) 0x7F,
          "got=" + seg.addr(0).readInt8Off(0));
      check("w20: fast int32 write lands",
          (seg.addr(8).readInt32OffAt(0) & 0xFFFFFFFFL) == 0xAABBCCDDL,
          "got=" + Long.toHexString(seg.addr(8).readInt32OffAt(0)));
      check("w20: fast int64 write lands",
          seg.addr(16).readInt64OffAt(0) == 0x0807060504030201L,
          "got=" + Long.toHexString(seg.addr(16).readInt64OffAt(0)));
    }
    Object litOwner = Addr.staticBytes(new byte[] {9, 8, 7});
    expectSame("w20: fast static read",
        () -> (long) Addr.fastReadWord8(litOwner, 1),
        () -> (long) ((Addr) litOwner).readInt8Off(1));
  }

  // ---------------------------------------------------------- pack helper

  private record PackDescriptors(Info cons, Info nil, Object nilVal, Info w8, Info bs, Info fptr,
      Info plain) {}

  /** Minimal THUNK-info body for the pack-fallback probes (never entered). */
  private static final class ThunkBody extends Code {
    final Info self;

    ThunkBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w20-pack-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static PackDescriptors packDescriptors() {
    Con consProto = Con.ofRef2(1, null, null);
    Con nilProto = Con.of(0, new Object[0], new long[0]);
    Con w8Proto = Con.ofWord1(0, 0L);
    Con bsProto = Con.ofRef1Word1(0, null, 0L);
    Con fptrProto = Con.ofRef2(1, null, null);
    Con plainProto = Con.ofRef1(0, null);
    return new PackDescriptors(consProto.info, nilProto.info, nilProto, w8Proto.info,
        bsProto.info, fptrProto.info, plainProto.info);
  }

  /** Read the packed payload back through the ForeignPtr contents address. */
  private static boolean packPayloadEquals(Object bsVal, byte[] want) {
    try {
      Con.W1R1 bs = (Con.W1R1) bsVal;
      Con.R2 fptr = (Con.R2) bs.r0;
      Addr contents = (Addr) fptr.r0;
      for (int i = 0; i < want.length; i++) {
        if (Addr.fastReadWord8(contents.owner, contents.token + i) != want[i]) {
          return false;
        }
      }
      return true;
    } catch (Throwable t) {
      return false;
    }
  }

  private static Object packSpine(PackDescriptors d, byte[] bytes, Object tail) {
    Object spine = tail;
    for (int i = bytes.length - 1; i >= 0; i--) {
      Object head = Con.make(d.w8(), new long[] {bytes[i] & 0xFFL}, null);
      spine = Con.make(d.cons(), null, new Object[] {head, spine});
    }
    return spine;
  }

  private static void packHelper() throws Exception {
    PackDescriptors d = packDescriptors();
    Scheduler sched = new Scheduler(1);
    // Short WHNF spine packs in one pass.
    byte[] payload = new byte[] {1, 2, 3, (byte) 200, (byte) 255};
    Object spine = packSpine(d, payload, d.nilVal());
    Fiber f = sched.newFiber(0);
    int st = ByteStringPackOps.tryPackShort(f, spine, Con.ofWord1(0, payload.length),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack short DONE", st == ByteStringPackOps.DONE, "status=" + st);
    check("w20: pack result is BS-shaped", f.r[0] instanceof Con.W1R1 bs
        && bs.w0 == payload.length && bs.r0 instanceof Con.R2, "shape=" + f.r[0]);
    check("w20: pack payload bytes match", packPayloadEquals(f.r[0], payload),
        "payload=" + f.r[0]);
    // Empty spine packs to length zero.
    Fiber f0 = sched.newFiber(0);
    int st0 = ByteStringPackOps.tryPackShort(f0, d.nilVal(), Con.ofWord1(0, 0),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack empty DONE", st0 == ByteStringPackOps.DONE
        && f0.r[0] instanceof Con.W1R1 empty && empty.w0 == 0, "status=" + st0);
    // Thunk spine element declines to the fallback (which evaluates).
    Fiber f1 = sched.newFiber(0);
    Object thunkSpine = Con.make(d.cons(), null,
        new Object[] {new ghcjvm.rts.Thunk(new ThunkBody("w20-pack-thunk").self), d.nilVal()});
    int st1 = ByteStringPackOps.tryPackShort(f1, thunkSpine, Con.ofWord1(0, 1),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack thunk element falls back", st1 == ByteStringPackOps.NO_PROGRESS,
        "status=" + st1);
    // Thunk spine itself declines.
    Fiber f2 = sched.newFiber(0);
    int st2 = ByteStringPackOps.tryPackShort(f2,
        new ghcjvm.rts.Thunk(new ThunkBody("w20-pack-thunk-spine").self), Con.ofWord1(0, 1),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack thunk spine falls back", st2 == ByteStringPackOps.NO_PROGRESS,
        "status=" + st2);
    // Non-W1 element and length mismatch decline.
    Fiber f3 = sched.newFiber(0);
    Object badElem = Con.make(d.cons(), null,
        new Object[] {Con.ofRef1(0, null), d.nilVal()});
    int st3 = ByteStringPackOps.tryPackShort(f3, badElem, Con.ofWord1(0, 1),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack non-Word8 falls back", st3 == ByteStringPackOps.NO_PROGRESS,
        "status=" + st3);
    Fiber f4 = sched.newFiber(0);
    int st4 = ByteStringPackOps.tryPackShort(f4, spine, Con.ofWord1(0, payload.length + 1),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack length mismatch falls back", st4 == ByteStringPackOps.NO_PROGRESS,
        "status=" + st4);
    Fiber f5 = sched.newFiber(0);
    int st5 = ByteStringPackOps.tryPackShort(f5, spine, Con.ofWord1(0, payload.length - 1),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack short length falls back", st5 == ByteStringPackOps.NO_PROGRESS,
        "status=" + st5);
    // Over-long spine declines (cap).
    byte[] big = new byte[ByteStringPackOps.MAX_PACK + 1];
    Object bigSpine = packSpine(d, big, d.nilVal());
    Fiber f6 = sched.newFiber(0);
    int st6 = ByteStringPackOps.tryPackShort(f6, bigSpine, Con.ofWord1(0, big.length),
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack over cap falls back", st6 == ByteStringPackOps.NO_PROGRESS,
        "status=" + st6);
    // One-argument shape (null length box) counts then packs.
    Fiber f7 = sched.newFiber(0);
    int st7 = ByteStringPackOps.tryPackShort(f7, spine, null,
        d.cons(), d.nil(), d.nilVal(), d.w8(), d.bs(), d.fptr(), d.plain(), false);
    check("w20: pack one-arg DONE", st7 == ByteStringPackOps.DONE
        && f7.r[0] instanceof Con.W1R1 one && one.w0 == payload.length, "status=" + st7);
  }

  // ---------------------------------------------------------- doc builders

  private static final String MODULE = "W20A";
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> ADDR = List.of(Rep.ADDR);
  private static final List<Rep> WORD8 = List.of(Rep.WORD8);

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident voidToken(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit word8Lit(String value) {
    return new Lit("number", "word8", value, null, null, null, null, null);
  }

  private static Op op(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave20AddrHoistAndPlusFusionCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void verifyBytes(Compiled c, String tag) {
    byte[] bytes = c.bytes();
    String self = c.cg().className;
    try {
      ProbeLoader loader = new ProbeLoader();
      loader.define(bytes);
      java.util.List<VerifyError> errors = ClassFile.of(
          ClassFile.ClassHierarchyResolverOption.of(
              ClassHierarchyResolver.ofClassLoading(loader)))
          .verify(bytes);
      check(tag + ": ClassFile.verify passes", errors.isEmpty(), "errors=" + errors);
    } catch (Throwable t) {
      check(tag + ": ClassFile.verify passes", false, String.valueOf(t));
    }
    try {
      Loader.check(self, self, bytes);
      check(tag + ": Loader.check passes (no <clinit>)", true, "");
    } catch (Loader.Rejected rej) {
      check(tag + ": Loader.check passes (no <clinit>)", false, String.valueOf(rej));
    }
  }

  private static long countInvokeAddrAll(byte[] bytes, String addrMethod) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Addr")
            && ii.method().name().stringValue().equals(addrMethod)) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Count literal {@code new Addr} allocations in the class bytes. Lane
   * emission never materializes via {@code new} (reboxing routes through
   * the single cold-arm {@code Addr.box} spill), so this is the
   * task-literal zero-alloc gate.
   */
  private static long countNewAddr(byte[] bytes) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof NewObjectInstruction noi
            && noi.className().asInternalName().equals("ghcjvm/rts/Addr")) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countInvokeAll(byte[] bytes, String owner, String method) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals(owner)
            && ii.method().name().stringValue().equals(method)) {
          n++;
        }
      }
    }
    return n;
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(MODULE, entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Fiber fiber, int status, int yields) {}

  private static RunOutcome runToDone(Info entry, Object[] refs, long[] words, long fuel) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    if (refs != null) {
      System.arraycopy(refs, 0, f.r, 0, refs.length);
    }
    if (words != null) {
      System.arraycopy(words, 0, f.w, 0, words.length);
    }
    f.fuel = fuel;
    f.next = entry;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunOutcome(f, status, yields);
  }

  /** Frontend-style {@code Word8# -> Int#} widening. */
  private static Expr widened(Expr body) {
    Ident w = lid("w");
    Ident ww = lid("ww");
    Ident w2 = lid("w2");
    return new CaseE(
        new OpE(op("word8ToWord#"), List.of(new VarArg(w)), List.of(Rep.WORD), null),
        localBinder(ww, List.of(Rep.WORD)), new AltType("prim", 0, null, Rep.WORD),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(op("word2Int#"), List.of(new VarArg(ww)), List.of(Rep.INT), null),
                localBinder(w2, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(), body))))));
  }

  // ---------------------------------------------------------- boxed pin

  /**
   * Regression pin: the pre-existing boxed fusion still fires with zero
   * transients (guards the W20-5 dispatch reorder in
   * {@code tryScalarPlusOp}).
   */
  private static void emissionBoxedPin() throws Exception {
    Ident base = lid("base");
    Ident i = lid("i");
    Ident r = lid("r");
    Ident w = lid("w");
    Ident st = voidToken(MODULE, "st");
    CaseE inner = new CaseE(
        new OpE(op("readWord8OffAddr#"),
            List.of(new VarArg(r), new LitArg(intLit("0")), new VarArg(st)),
            List.of(Rep.WORD8), null),
        localBinder(w, WORD8), new AltType("prim", 0, null, Rep.WORD8),
        List.of(new Alt("default", null, null, List.of(),
            widened(new App(lid("w2"), List.of())))));
    CaseE outer = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(base), new VarArg(i)),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), inner)));
    Bind f = fun(gid(MODULE, "f"), List.of(localBinder(base, ADDR), localBinder(i, INT)),
        List.of(Rep.INT), outer);
    Doc doc = new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(f))),
        Map.of(), Map.of(),
        Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("x".repeat(32), Map.of()));
    Compiled c = compileDoc(doc);
    verifyBytes(c, "w20: boxed pin");
    check("w20: boxed fusion allocates no transient",
        countInvokeAddrAll(c.bytes(), "plus") == 0,
        "plus calls=" + countInvokeAddrAll(c.bytes(), "plus"));
    check("w20: boxed fusion still calls readInt8OffPlus",
        countInvokeAddrAll(c.bytes(), "readInt8OffPlus") == 1,
        "calls=" + countInvokeAddrAll(c.bytes(), "readInt8OffPlus"));
  }

  // ---------------------------------------------------------- lane loop

  /**
   * Pointer-walking checksum loop carrying the pointer itself:
   * {@code go p i n acc = if i >= n then acc else go (p+1) (i+1) n (acc + peek p)}.
   * The lane backedge must forward {@code (owner, offset)} with zero
   * {@code new Addr} transients module-wide, and the loop must compute the
   * exact checksum.
   */
  private static Doc laneLoopDoc(String entryName) {
    Ident base = lid("base");
    Ident n = lid("n");
    Ident go = lid("go");
    Ident p = lid("p");
    Ident i = lid("i");
    Ident acc = lid("acc");
    Ident r = lid("r");
    Ident w = lid("w");
    Ident acc2 = lid("acc2");
    Ident i2 = lid("i2");
    Ident c8 = lid("c8");
    CaseE back = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
        localBinder(i2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(op("+#"), List.of(new VarArg(acc), new VarArg(lid("w2"))), INT, null),
                localBinder(acc2, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(go, List.of(new VarArg(r), new VarArg(i2), new VarArg(n),
                        new VarArg(acc2)))))))));
    CaseE read = new CaseE(
        new OpE(op("indexWord8OffAddr#"), List.of(new VarArg(p), new LitArg(intLit("0"))),
            List.of(Rep.WORD8), null),
        localBinder(w, WORD8), new AltType("prim", 0, null, Rep.WORD8),
        List.of(new Alt("default", null, null, List.of(), widened(back))));
    CaseE plus = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(p), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), read)));
    CaseE dispatch = new CaseE(
        new OpE(op(">=#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
        localBinder(c8, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), plus)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(p, ADDR),
            localBinder(i, INT), localBinder(n, INT), localBinder(acc, INT)), dispatch,
            List.of(Rep.INT), false));
    Bind entry = fun(gid(MODULE, entryName),
        List.of(localBinder(base, ADDR), localBinder(n, INT)), List.of(Rep.INT),
        new App(go, List.of(new VarArg(base), new LitArg(intLit("0")), new VarArg(n),
            new LitArg(intLit("0")))));
    Bind entryWithGo = new Bind(entry.binder(),
        new Closure("reentrant", "none", List.of(),
            ((Closure) entry.rhs()).args(),
            new LetE(false, true, List.of(goBind), ((Closure) entry.rhs()).body()),
            ((Closure) entry.rhs()).typeReps(), false));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entryWithGo))),
        Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void emissionLaneLoop() throws Exception {
    Compiled c = compileDoc(laneLoopDoc("walksum"));
    verifyBytes(c, "w20: lane loop");
    // plus=0: no boxed plus chain. newAddr=0: no `new Addr` bytecode at
    // all. box=2: exactly the fuel-exhausted yield spill and Wave 10's
    // cold `$addr2` entry wrapper; the hot backedge forwards lanes with
    // neither (any resync/materialization leak would raise this count).
    check("w20: lane loop allocates no Addr transient",
        countInvokeAddrAll(c.bytes(), "plus") == 0
            && countNewAddr(c.bytes()) == 0
            && countInvokeAddrAll(c.bytes(), "box") == 2,
        "plus=" + countInvokeAddrAll(c.bytes(), "plus")
            + " newAddr=" + countNewAddr(c.bytes())
            + " box=" + countInvokeAddrAll(c.bytes(), "box"));
    check("w20: lane loop lowers to static 2-lane reads",
        countInvokeAddrAll(c.bytes(), "readInt8Off") >= 1,
        "readInt8Off=" + countInvokeAddrAll(c.bytes(), "readInt8Off"));
    try (NativeSegment seg = new NativeSegment(128)) {
      long want = 0;
      for (int k = 0; k < 64; k++) {
        byte v = (byte) (k * 3 + 1);
        seg.addr(k).writeInt8Off(0, v);
        want += Byte.toUnsignedLong(v);
      }
      Info entry = linkEntry(c, "walksum", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out =
          runToDone(entry, new Object[] {seg.addr(0)}, new long[] {64L}, 1_000_000L);
      check("w20: lane loop runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w20: lane loop checksum exact", out.fiber().w[0] == want,
          "w0=" + out.fiber().w[0] + " want=" + want);
    }
  }

  // ---------------------------------------------------------- write loop

  /**
   * Pointer-walking fill loop carrying the pointer itself:
   * {@code go p i n = if i >= n then i else do poke p v; go (p+1) (i+1) n}.
   * Exercises the lane write path plus the lane backedge under state
   * threading.
   */
  private static Doc laneWriteDoc(String entryName) {
    Ident st0 = voidToken(MODULE, "st");
    Ident base = lid("base");
    Ident n = lid("n");
    Ident go = lid("go");
    Ident p = lid("p");
    Ident i = lid("i");
    Ident r = lid("r");
    Ident i2 = lid("i2");
    Ident c8 = lid("c8");
    Ident s2 = lid("s2");
    CaseE bump = new CaseE(
        new OpE(op("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
        localBinder(i2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(go, List.of(new VarArg(r), new VarArg(i2), new VarArg(n))))));
    CaseE poke = new CaseE(
        new OpE(op("writeWord8OffAddr#"),
            List.of(new VarArg(p), new LitArg(intLit("0")), new LitArg(word8Lit("171")),
                new VarArg(st0)),
            List.of(), null),
        voidBinder(s2), new AltType("multi", 2, null, null),
        List.of(new Alt("default", null, null, List.of(), bump)));
    CaseE plus = new CaseE(
        new OpE(op("plusAddr#"), List.of(new VarArg(p), new LitArg(intLit("1"))),
            List.of(Rep.ADDR), null),
        localBinder(r, ADDR), new AltType("prim", 0, null, Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), poke)));
    CaseE dispatch = new CaseE(
        new OpE(op(">=#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
        localBinder(c8, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(i, List.of())),
            new Alt("default", null, null, List.of(), plus)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(p, ADDR),
            localBinder(i, INT), localBinder(n, INT)), dispatch,
            List.of(Rep.INT), false));
    Bind entry = fun(gid(MODULE, entryName),
        List.of(localBinder(base, ADDR), localBinder(n, INT)), List.of(Rep.INT),
        new App(go, List.of(new VarArg(base), new LitArg(intLit("0")), new VarArg(n))));
    Bind entryWithGo = new Bind(entry.binder(),
        new Closure("reentrant", "none", List.of(),
            ((Closure) entry.rhs()).args(),
            new LetE(false, true, List.of(goBind), ((Closure) entry.rhs()).body()),
            ((Closure) entry.rhs()).typeReps(), false));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entryWithGo))),
        Map.of(), Map.of(),
        Map.of(st0.key(), new External(st0, 0, "", "", List.of(), false)),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void emissionLaneWriteLoop() throws Exception {
    Compiled c = compileDoc(laneWriteDoc("walkfill"));
    verifyBytes(c, "w20: lane write loop");
    // Same accounting as the read loop: yield spill + `$addr2` wrapper.
    check("w20: lane write loop allocates no Addr transient",
        countInvokeAddrAll(c.bytes(), "plus") == 0
            && countNewAddr(c.bytes()) == 0
            && countInvokeAddrAll(c.bytes(), "box") == 2,
        "plus=" + countInvokeAddrAll(c.bytes(), "plus")
            + " newAddr=" + countNewAddr(c.bytes())
            + " box=" + countInvokeAddrAll(c.bytes(), "box"));
    check("w20: lane write loop lowers to static 2-lane writes",
        countInvokeAddrAll(c.bytes(), "writeInt8Off") >= 1,
        "writeInt8Off=" + countInvokeAddrAll(c.bytes(), "writeInt8Off"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Info entry = linkEntry(c, "walkfill", 2, List.of("addr", "int"), List.of("int"));
      RunOutcome out =
          runToDone(entry, new Object[] {seg.addr(0)}, new long[] {64L}, 1_000_000L);
      check("w20: lane write loop runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w20: lane write loop answers n", out.fiber().w[0] == 64L,
          "w0=" + out.fiber().w[0]);
      boolean filled = true;
      for (int k = 0; k < 64; k++) {
        if (seg.addr(k).readInt8Off(0) != (byte) 171) {
          filled = false;
          break;
        }
      }
      check("w20: lane write loop fills exact bytes", filled, "bytes differ");
    }
  }

  // ---------------------------------------------------------- pack intrinsic emission

  /** Synthetic bytestring-shaped worker exercising the pack preamble gate. */
  private static void emissionPackIntrinsic() throws Exception {
    String typeModule = "Data.ByteString.Internal.Type";
    Ident spine = lid("spine");
    Ident lenBox = lid("lenBox");
    // Body is irrelevant to the preamble gate (identity); the fallback
    // still compiles as the ordinary STG body.
    Bind pack = fun(gid(typeModule, "unsafePackLenBytes"),
        List.of(localBinder(lenBox, List.of(Rep.LIFTED)),
            localBinder(spine, List.of(Rep.LIFTED))),
        List.of(Rep.LIFTED), new App(spine, List.of()));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(ctorKey("u", "GHC.Internal.Types", ":"),
        new Constructor(ctorId("u", "GHC.Internal.Types", ":"),
            ctorId("u", "GHC.Internal.Types", "[]"), 1, 2,
            List.of(Rep.LIFTED, Rep.LIFTED), null));
    ctors.put(ctorKey("u", "GHC.Internal.Types", "[]"),
        new Constructor(ctorId("u", "GHC.Internal.Types", "[]"),
            ctorId("u", "GHC.Internal.Types", "[]"), 0, 0, List.of(), null));
    ctors.put(ctorKey("u", "GHC.Internal.Word", "W8#"),
        new Constructor(ctorId("u", "GHC.Internal.Word", "W8#"),
            ctorId("u", "GHC.Internal.Word", "Word8"), 0, 1, List.of(Rep.WORD), null));
    ctors.put(ctorKey("u", "GHC.ForeignPtr", "ForeignPtr"),
        new Constructor(ctorId("u", "GHC.ForeignPtr", "ForeignPtr"),
            ctorId("u", "GHC.ForeignPtr", "ForeignPtr"), 0, 2,
            List.of(Rep.ADDR, Rep.LIFTED), null));
    ctors.put(ctorKey("u", "GHC.ForeignPtr", "PlainPtr"),
        new Constructor(ctorId("u", "GHC.ForeignPtr", "PlainPtr"),
            ctorId("u", "GHC.ForeignPtr", "ForeignPtrContents"), 0, 1,
            List.of(Rep.LIFTED), null));
    ctors.put(ctorKey("u", typeModule, "BS"),
        new Constructor(ctorId("u", typeModule, "BS"),
            ctorId("u", typeModule, "ByteString"), 0, 2,
            List.of(Rep.LIFTED, Rep.INT), null));
    Doc doc = new Doc("bytestring", typeModule, List.of(),
        List.of(new BindGroup(false, List.of(pack))), ctors, Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    Compiled c;
    try {
      c = compileDoc(doc);
    } catch (Throwable t) {
      check("w20: pack doc compiles", false, String.valueOf(t));
      return;
    }
    verifyBytes(c, "w20: pack intrinsic");
    check("w20: pack preamble calls tryPackShort",
        countInvokeAll(c.bytes(), "ghcjvm/rts/ByteStringPackOps", "tryPackShort") == 1,
        "tryPackShort calls="
            + countInvokeAll(c.bytes(), "ghcjvm/rts/ByteStringPackOps", "tryPackShort"));
  }

  private static Ident ctorId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static String ctorKey(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return Json.render(m);
  }
}
