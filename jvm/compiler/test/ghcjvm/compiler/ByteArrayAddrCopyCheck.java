// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.jar.JarFile;

/**
 * Focused S3 bytearrayaddrcopy slice check (Goal 0024 W5): the three {@code
 * copyByteArrayToAddr#} / {@code copyMutableByteArrayToAddr#} / {@code
 * copyAddrToByteArray#} emitters over the frozen entries {@code
 * ghcjvm/rts/ByteArrayAddrCopyOps.toAddr} ({@code
 * (Ljava/lang/Object;JLjava/lang/Object;J)V}, shared by both source rows)
 * and {@code fromAddr} ({@code (Ljava/lang/Object;Ljava/lang/Object;JJ)V}).
 *
 * <p>Modes (exact; anything else prints usage to stderr and exits 2):
 * {@code family} (default) pins the local Spec shapes {@code
 * (5,1,[UNLIFTED,INT,ADDR,INT,VOID],[VOID])} (both {@code toAddr} rows) and
 * {@code (5,1,[ADDR,UNLIFTED,INT,INT,VOID],[VOID])} ({@code fromAddr}),
 * pins every arity/result-count/wrong-lane mutant as distinct from the
 * pin (plus {@code Spec} by-construction count guards), emits the
 * production {@link ByteArrayAddrCopyFamily} emitters into stubs with
 * relocated slots and decoys, classfile-verifies the stubs, pins exactly
 * one {@code INVOKESTATIC} of the frozen entry per stub, and behaviorally
 * probes the stubs through the new RTS entries (heap/pinned/frozen
 * sources, heap/pinned destinations, STATIC incl NUL, PURE refusal,
 * STATIC-dst refusal, frozen-dst refusal, zero-len end-exact/past-end,
 * logical-length bounds, negative offsets/lengths, closed owners, wrong
 * carriers), plus an ADR 0022 D2 atomic source-bound/snapshot probe for
 * {@code toAddr} (stable, racing-writer, and stable-shrunk phases over
 * nonzero canary backgrounds compared byte-exact). {@code registered}
 * proves the live {@code Primops.spec}
 * shapes plus admission (one positive and refusal plants per row);
 * pre-wiring it fails on the admission refusal / unknown primop, which is
 * the failing-first red.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes> ghcjvm.compiler.ByteArrayAddrCopyCheck [family|registered]}.
 */
public final class ByteArrayAddrCopyCheck {
  private ByteArrayAddrCopyCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final String TO_FROZEN = "copyByteArrayToAddr#";
  private static final String TO_MUT = "copyMutableByteArrayToAddr#";
  private static final String FROM = "copyAddrToByteArray#";

  private static final List<Rep> PIN_TO_ARGS =
      List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.INT, Rep.VOID);
  private static final List<Rep> PIN_FROM_ARGS =
      List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID);
  private static final List<Rep> PIN_RESULTS = List.of(Rep.VOID);

  private static void familyIdentity() {
    ByteArrayAddrCopyFamily family = new ByteArrayAddrCopyFamily();
    check("family-identity", family.id().equals("bytearrayaddrcopy"));
    check("family-3-emitters",
        family.emitters().keySet().equals(Set.of(TO_FROZEN, TO_MUT, FROM)));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static List<Rep> pinArgs(String name) {
    return FROM.equals(name) ? PIN_FROM_ARGS : PIN_TO_ARGS;
  }

  private static Primops.Spec localSpec(String name) {
    Primops.Emitter e = new ByteArrayAddrCopyFamily().emitters().get(name);
    if (e == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return new Primops.Spec(5, 1, pinArgs(name), PIN_RESULTS, e);
  }

  private static void specShape(String tag, String name) {
    Primops.Spec s = localSpec(name);
    check(tag + "-shape-arity-results", s.arity() == 5 && s.results() == 1);
    check(tag + "-shape-arg-reps", s.argReps().equals(pinArgs(name)));
    check(tag + "-shape-result-reps", s.resultReps().equals(PIN_RESULTS));
    check(tag + "-shape-slots", s.argSlots() == 4 && s.resultSlots() == 0);
    boolean lanes;
    if (FROM.equals(name)) {
      lanes = s.argIsRef(0) && s.argIsRef(1) && !s.argIsRef(2) && !s.argIsRef(3)
          && !s.argIsRef(4) && !s.resultIsRef(0);
    } else {
      lanes = s.argIsRef(0) && !s.argIsRef(1) && s.argIsRef(2) && !s.argIsRef(3)
          && !s.argIsRef(4) && !s.resultIsRef(0);
    }
    check(tag + "-shape-lanes", lanes);
  }

  private record Mutant(String tag, List<Rep> args, List<Rep> results) {}

  private static List<Mutant> mutants(List<Rep> pin) {
    boolean from = pin == PIN_FROM_ARGS;
    // Position 0 is UNLIFTED (toAddr rows) or ADDR (fromAddr); skew it.
    List<Rep> skew0 = new ArrayList<>(pin);
    skew0.set(0, from ? Rep.INT : Rep.ADDR);
    // Position 1 is INT (toAddr rows) or UNLIFTED (fromAddr); skew it.
    List<Rep> skew1 = new ArrayList<>(pin);
    skew1.set(1, from ? Rep.ADDR : Rep.WORD);
    // Position 2 is ADDR (toAddr rows) or INT (fromAddr); skew it.
    List<Rep> skew2 = new ArrayList<>(pin);
    skew2.set(2, from ? Rep.ADDR : Rep.INT);
    return List.of(
        new Mutant("short-args", pin.subList(0, 4), PIN_RESULTS),
        new Mutant("surplus-args",
            List.of(pin.get(0), pin.get(1), pin.get(2), pin.get(3), pin.get(4), Rep.INT),
            PIN_RESULTS),
        new Mutant("surplus-results", pin, List.of(Rep.VOID, Rep.INT)),
        new Mutant("missing-results", pin, List.of()),
        new Mutant("wrong-lane-0", skew0, PIN_RESULTS),
        new Mutant("wrong-lane-1", skew1, PIN_RESULTS),
        new Mutant("wrong-lane-2", skew2, PIN_RESULTS),
        new Mutant("wrong-result", pin, List.of(Rep.INT)));
  }

  /** Every single-mutant shape must differ from the pin. */
  private static void shapeNegatives(String tag, String name) {
    List<Rep> pin = pinArgs(name);
    Primops.Emitter e = new ByteArrayAddrCopyFamily().emitters().get(name);
    for (Mutant m : mutants(pin)) {
      check(tag + "-neg-" + m.tag(),
          !m.args().equals(pin) || !m.results().equals(PIN_RESULTS));
    }
    // Count-skewed shapes are refused by Spec construction itself.
    for (Mutant m : mutants(pin)) {
      if (m.args().size() == 5 && m.results().size() == 1) {
        continue;
      }
      try {
        new Primops.Spec(5, 1, m.args(), m.results(), e);
        throw new AssertionError("ctor admitted " + tag + " " + m.tag());
      } catch (IllegalArgumentException expected) {
        check(tag + "-ctor-" + m.tag(), true);
      }
    }
  }

  /** Emit a (ref, long, ref, long) -> void toAddr stub with relocated slots. */
  private static byte[] emitToAddr(String tag, Primops.Spec spec) {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.ByteArrayAddrCopyStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("toAddr", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0);
          code.astore(7);
          code.lload(1);
          code.lstore(9);
          code.aload(3);
          code.astore(11);
          code.lload(4);
          code.lstore(12);
          code.aconst_null();
          code.astore(0);
          code.lconst_0();
          code.lstore(1);
          code.aconst_null();
          code.astore(3);
          code.lconst_0();
          code.lstore(4);
          spec.emitter().emit(code, new int[] {7, 9, 11, 12}, new int[0]);
          code.return_();
        }));
    check(tag + "-verify", ClassFile.of().verify(bytes).isEmpty());
    return bytes;
  }

  /** Emit a (ref, ref, long, long) -> void fromAddr stub with relocated slots. */
  private static byte[] emitFromAddr(String tag, Primops.Spec spec) {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.ByteArrayAddrCopyStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"),
        ClassDesc.ofDescriptor("J"), ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("fromAddr", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0);
          code.astore(7);
          code.aload(1);
          code.astore(8);
          code.lload(2);
          code.lstore(9);
          code.lload(4);
          code.lstore(12);
          code.aconst_null();
          code.astore(0);
          code.aconst_null();
          code.astore(1);
          code.lconst_0();
          code.lstore(2);
          code.lconst_0();
          code.lstore(4);
          spec.emitter().emit(code, new int[] {7, 8, 9, 12}, new int[0]);
          code.return_();
        }));
    check(tag + "-verify", ClassFile.of().verify(bytes).isEmpty());
    return bytes;
  }

  /** The emitted stub must call exactly the frozen RTS entry, once. */
  private static void emitShape(String tag, byte[] bytes, String method, MethodTypeDesc want) {
    long hits = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(el -> el instanceof InvokeInstruction invoke
            && invoke.opcode() == Opcode.INVOKESTATIC
            && invoke.method().owner().asInternalName().equals("ghcjvm/rts/ByteArrayAddrCopyOps")
            && invoke.method().name().stringValue().equals(method)
            && invoke.typeSymbol().equals(want))
        .count();
    check(tag + "-one-" + method + "-call", hits == 1);
  }

  private static MethodTypeDesc mtToAddr() {
    ClassDesc o = ClassDesc.of("java.lang.Object");
    return MethodTypeDesc.of(CD_void, o, CD_long, o, CD_long);
  }

  private static MethodTypeDesc mtFromAddr() {
    ClassDesc o = ClassDesc.of("java.lang.Object");
    return MethodTypeDesc.of(CD_void, o, o, CD_long, CD_long);
  }

  private static byte[] segBytes(NativeSegment seg, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  private static byte[] baBytes(ByteArray ba, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = ba.readInt8(i);
    }
    return out;
  }

  private static boolean bytesEqual(byte[] a, byte[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  private static void expectToAddr(String name, MethodHandle mh, Object src, long off,
      Object dst, long len, Class<? extends Throwable> type) throws Throwable {
    try {
      mh.invokeExact(src, off, dst, len);
    } catch (Throwable t) {
      check(name, type.isInstance(t));
      return;
    }
    throw new AssertionError(name + ": admitted");
  }

  private static void expectFromAddr(String name, MethodHandle mh, Object src, Object dst,
      long off, long len, Class<? extends Throwable> type) throws Throwable {
    try {
      mh.invokeExact(src, dst, off, len);
    } catch (Throwable t) {
      check(name, type.isInstance(t));
      return;
    }
    throw new AssertionError(name + ": admitted");
  }

  /** Behavioral probe of one toAddr stub (heap/pinned/frozen sources). */
  private static void toAddrProbe(String tag, byte[] bytes) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle mh = lookup.findStatic(lookup.lookupClass(), "toAddr",
        MethodType.methodType(void.class, Object.class, long.class, Object.class, long.class));
    // Heap source [10,20,30,40], off 1 len 2, zeroed 4B native dst => [20,30,0,0].
    ByteArray heap = new ByteArray(4);
    byte[] vals = {10, 20, 30, 40};
    for (int i = 0; i < 4; i++) {
      heap.writeInt8(i, vals[i]);
    }
    try (NativeSegment seg = new NativeSegment(4)) {
      Addr p = seg.addr(0);
      mh.invokeExact((Object) heap, 1L, (Object) p, 2L);
      check(tag + "-heap-range", bytesEqual(segBytes(seg, 4), new byte[] {20, 30, 0, 0}));
      // Full copy over the same dst zeroes the tail expectation first.
      for (int i = 0; i < 4; i++) {
        seg.setByte(i, (byte) 9);
      }
      mh.invokeExact((Object) heap, 0L, (Object) p, 4L);
      check(tag + "-heap-full", bytesEqual(segBytes(seg, 4), new byte[] {10, 20, 30, 40}));
      // Frozen source shares the entry and copies identically.
      ByteArray frozen = heap.freeze();
      for (int i = 0; i < 4; i++) {
        seg.setByte(i, (byte) 0);
      }
      mh.invokeExact((Object) frozen, 1L, (Object) p, 2L);
      check(tag + "-frozen-range", bytesEqual(segBytes(seg, 4), new byte[] {20, 30, 0, 0}));
      // Zero-len: end-exact on both sides is a no-op.
      mh.invokeExact((Object) heap, 4L, (Object) p.plus(4), 0L);
      check(tag + "-zero-len-noop", bytesEqual(segBytes(seg, 4), new byte[] {20, 30, 0, 0}));
      expectToAddr(tag + "-zero-src-past-end", mh, heap, 5L, p, 0L,
          IndexOutOfBoundsException.class);
      expectToAddr(tag + "-zero-dst-past-end", mh, heap, 0L, p.plus(5), 0L,
          IndexOutOfBoundsException.class);
      expectToAddr(tag + "-neg-off", mh, heap, -1L, p, 1L, IndexOutOfBoundsException.class);
      expectToAddr(tag + "-neg-len", mh, heap, 0L, p, -1L, IndexOutOfBoundsException.class);
      expectToAddr(tag + "-src-overrun", mh, heap, 3L, p, 2L,
          IndexOutOfBoundsException.class);
      expectToAddr(tag + "-dst-overrun", mh, heap, 0L, p.plus(3), 2L,
          IndexOutOfBoundsException.class);
      expectToAddr(tag + "-pure-dst", mh, heap, 0L, Addr.pure(0), 1L,
          IllegalStateException.class);
      expectToAddr(tag + "-static-dst", mh, heap, 0L,
          Addr.staticBytes(new byte[] {1}), 1L, IllegalStateException.class);
      expectToAddr(tag + "-wrong-src", mh, "nope", 0L, p, 1L,
          IllegalArgumentException.class);
      expectToAddr(tag + "-wrong-dst", mh, heap, 0L, "nope", 1L,
          IllegalArgumentException.class);
      // Shrunk source: logical length (not capacity) bounds the range.
      ByteArray shrunk = new ByteArray(4);
      for (int i = 0; i < 4; i++) {
        shrunk.writeInt8(i, vals[i]);
      }
      shrunk.shrink(2);
      expectToAddr(tag + "-shrunk-overrun", mh, shrunk, 0L, p, 4L,
          IndexOutOfBoundsException.class);
      mh.invokeExact((Object) shrunk, 0L, (Object) p, 2L);
      check(tag + "-shrunk-range", seg.getByte(0) == 10 && seg.getByte(1) == 20);
    }
    // Pinned source with a materialized native view snapshots the live view.
    ByteArray pinned = new ByteArray(4, true);
    pinned.pin();
    for (int i = 0; i < 4; i++) {
      pinned.writeInt8(i, vals[i]);
    }
    try (NativeSegment seg = new NativeSegment(4)) {
      mh.invokeExact((Object) pinned, 0L, (Object) seg.addr(0), 4L);
      check(tag + "-pinned-full", bytesEqual(segBytes(seg, 4), new byte[] {10, 20, 30, 40}));
    }
    // Closed native destination refuses.
    NativeSegment c = new NativeSegment(4);
    Addr dst = c.addr(0);
    c.close();
    expectToAddr(tag + "-closed-dst", mh, heap, 0L, dst, 1L, IllegalStateException.class);
    expectToAddr(tag + "-closed-zero-len", mh, heap, 0L, dst, 0L, IllegalStateException.class);
  }

  /**
   * ADR 0022 D2 atomic-bound regression probe for {@code toAddr}: the
   * source span bound and the source snapshot share one source-Pin
   * acquisition (staged through {@code ByteArray.copy}), so a racing
   * shrink/resize can only surface as a clean refusal or a coherent
   * snapshot — never a torn bound/snapshot mix, a raw carrier fault, or
   * a partial destination write. Phase A (stable) pins zero spurious
   * refusals; phase B (racing writer) pins outcome legality; phase C
   * (stable shrunk) pins the logical-length bound plus
   * refusal-then-untouched. Destination backgrounds are nonzero canaries
   * compared byte-exact, so a missing or partial write fails.
   */
  private static void toAddrAtomicProbe(String tag, byte[] bytes) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle mh = lookup.findStatic(lookup.lookupClass(), "toAddr",
        MethodType.methodType(void.class, Object.class, long.class, Object.class, long.class));
    byte[] fullA = {0x11, 0x11, 0x11, 0x11, 0x11, 0x11, 0x11, 0x11};
    byte[] grownB = {0x22, 0x22, 0x22, 0x22, 0, 0, 0, 0};
    byte[] wantStable = {
      (byte) 0x5A, (byte) 0x5A, (byte) 0x5A, (byte) 0x5A,
      (byte) 0x5A, (byte) 0x5A, (byte) 0x5A, (byte) 0x5A};
    ByteArray stable = new ByteArray(8);
    for (int i = 0; i < 8; i++) {
      stable.writeInt8(i, (byte) 0x5A);
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr p = seg.addr(0);
      // Phase A: stable full array; every call succeeds with exact bytes.
      int coherent = 0;
      for (int k = 0; k < 200; k++) {
        for (int i = 0; i < 8; i++) {
          seg.setByte(i, (byte) 0xA5);
        }
        mh.invokeExact((Object) stable, 0L, (Object) p, 8L);
        if (bytesEqual(segBytes(seg, 8), wantStable)) {
          coherent++;
        }
      }
      check(tag + "-stable-coherent", coherent == 200);
      // Phase B: a writer cycles setRange(A,8) -> shrink(4) ->
      // setRange(B,4) -> resize(8) while the reader copies (0,8). At a
      // logical-8 instant the only coherent snapshots are fullA (fresh
      // setRange) and grownB (post-resize zero tail); at logical 4 the
      // copy must refuse with the destination untouched.
      ByteArray race = new ByteArray(8);
      for (int i = 0; i < 8; i++) {
        race.writeInt8(i, (byte) 0x11);
      }
      AtomicBoolean stop = new AtomicBoolean(false);
      AtomicInteger loops = new AtomicInteger(0);
      AtomicReference<Throwable> writerFault = new AtomicReference<>();
      Thread writer = new Thread(() -> {
        try {
          while (!stop.get()) {
            race.setRange(0, 8, (byte) 0x11);
            race.shrink(4);
            race.setRange(0, 4, (byte) 0x22);
            race.resize(8);
            loops.incrementAndGet();
          }
        } catch (Throwable t) {
          writerFault.set(t);
        }
      });
      writer.start();
      int wins = 0;
      int refusals = 0;
      int bad = 0;
      byte[] before = new byte[8];
      for (int k = 0; k < 3000; k++) {
        for (int i = 0; i < 8; i++) {
          seg.setByte(i, (byte) (0xA5 + (k & 1)));
          before[i] = seg.getByte(i);
        }
        try {
          mh.invokeExact((Object) race, 0L, (Object) p, 8L);
          wins++;
          byte[] got = segBytes(seg, 8);
          if (!bytesEqual(got, fullA) && !bytesEqual(got, grownB)) {
            bad++;
          }
        } catch (IndexOutOfBoundsException expected) {
          refusals++;
          if (!bytesEqual(segBytes(seg, 8), before)) {
            bad++;
          }
        }
      }
      stop.set(true);
      writer.join(30000);
      check(tag + "-race-writer-clean", writerFault.get() == null && !writer.isAlive());
      check(tag + "-race-overlapped", loops.get() > 0);
      check(tag + "-race-outcomes", wins + refusals == 3000 && bad == 0);
      check(tag + "-race-hit-both", wins > 0 && refusals > 0);
      // Phase C: stable shrunk array; the full range refuses (bound is
      // the logical length, not capacity) and the canary survives.
      ByteArray shrunk = new ByteArray(8);
      for (int i = 0; i < 8; i++) {
        shrunk.writeInt8(i, (byte) (i + 1));
      }
      shrunk.shrink(4);
      int refused = 0;
      boolean touched = false;
      for (int k = 0; k < 200; k++) {
        for (int i = 0; i < 8; i++) {
          seg.setByte(i, (byte) 0xC7);
        }
        try {
          mh.invokeExact((Object) shrunk, 0L, (Object) p, 8L);
        } catch (IndexOutOfBoundsException expected) {
          refused++;
        }
        for (int i = 0; i < 8; i++) {
          if (seg.getByte(i) != (byte) 0xC7) {
            touched = true;
          }
        }
      }
      check(tag + "-shrunk-refuses", refused == 200);
      check(tag + "-shrunk-untouched", !touched);
      mh.invokeExact((Object) shrunk, 4L, (Object) p.plus(4), 0L);
      check(tag + "-shrunk-end-exact", true);
      expectToAddr(tag + "-shrunk-past-end", mh, shrunk, 5L, p, 0L,
          IndexOutOfBoundsException.class);
    }
  }

  /** Behavioral probe of the fromAddr stub (native/STATIC sources). */
  private static void fromAddrProbe(String tag, byte[] bytes) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle mh = lookup.findStatic(lookup.lookupClass(), "fromAddr",
        MethodType.methodType(void.class, Object.class, Object.class, long.class, long.class));
    try (NativeSegment seg = new NativeSegment(4)) {
      byte[] vals = {7, 8, 9, 10};
      for (int i = 0; i < 4; i++) {
        seg.setByte(i, vals[i]);
      }
      Addr p = seg.addr(0);
      // Heap dst [0,0,0,0], off 1 len 2 => [0,7,8,0] (no src offset).
      ByteArray heap = new ByteArray(4);
      mh.invokeExact((Object) p, (Object) heap, 1L, 2L);
      check(tag + "-heap-range", bytesEqual(baBytes(heap, 4), new byte[] {0, 7, 8, 0}));
      // Full copy into a pinned dst.
      ByteArray pinned = new ByteArray(4, true);
      mh.invokeExact((Object) p, (Object) pinned, 0L, 4L);
      check(tag + "-pinned-full", bytesEqual(baBytes(pinned, 4), new byte[] {7, 8, 9, 10}));
      // STATIC source incl NUL over a zeroed dst => [97,98,0,0].
      ByteArray zeroed = new ByteArray(4);
      Addr lit = Addr.staticBytes(new byte[] {97, 98});
      mh.invokeExact((Object) lit, (Object) zeroed, 0L, 3L);
      check(tag + "-static-nul", bytesEqual(baBytes(zeroed, 4), new byte[] {97, 98, 0, 0}));
      mh.invokeExact((Object) lit.plus(1), (Object) zeroed, 0L, 2L);
      check(tag + "-static-off", zeroed.readInt8(0) == 98 && zeroed.readInt8(1) == 0);
      // Zero-len: end-exact on both sides is a no-op.
      mh.invokeExact((Object) p.plus(4), (Object) heap, 4L, 0L);
      check(tag + "-zero-len-noop",
          bytesEqual(baBytes(heap, 4), new byte[] {0, 7, 8, 0}));
      expectFromAddr(tag + "-zero-src-past-end", mh, p.plus(5), heap, 0L, 0L,
          IndexOutOfBoundsException.class);
      expectFromAddr(tag + "-zero-dst-past-end", mh, p, heap, 5L, 0L,
          IndexOutOfBoundsException.class);
      expectFromAddr(tag + "-neg-off", mh, p, heap, -1L, 1L,
          IndexOutOfBoundsException.class);
      expectFromAddr(tag + "-neg-len", mh, p, heap, 0L, -1L,
          IndexOutOfBoundsException.class);
      expectFromAddr(tag + "-src-overrun", mh, p.plus(3), heap, 0L, 2L,
          IndexOutOfBoundsException.class);
      expectFromAddr(tag + "-dst-overrun", mh, p, heap, 3L, 2L,
          IndexOutOfBoundsException.class);
      expectFromAddr(tag + "-static-overrun", mh, lit, heap, 0L, 4L,
          IndexOutOfBoundsException.class);
      expectFromAddr(tag + "-pure-src", mh, Addr.pure(0), heap, 0L, 1L,
          IllegalStateException.class);
      expectFromAddr(tag + "-wrong-src", mh, "nope", heap, 0L, 1L,
          IllegalArgumentException.class);
      expectFromAddr(tag + "-wrong-dst", mh, p, "nope", 0L, 1L,
          IllegalArgumentException.class);
      // Frozen destination refuses; the source bytes stay unread-observable.
      ByteArray frozen = heap.freeze();
      expectFromAddr(tag + "-frozen-dst", mh, p, frozen, 0L, 1L,
          IllegalStateException.class);
      check(tag + "-frozen-untouched",
          bytesEqual(baBytes(heap, 4), new byte[] {0, 7, 8, 0}));
    }
    // Closed native source refuses.
    NativeSegment c = new NativeSegment(4);
    Addr src = c.addr(0);
    c.close();
    ByteArray dst = new ByteArray(4);
    expectFromAddr(tag + "-closed-src", mh, src, dst, 0L, 1L, IllegalStateException.class);
    expectFromAddr(tag + "-closed-zero-len", mh, src, dst, 0L, 0L, IllegalStateException.class);
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShape("ToFrozen", TO_FROZEN);
    shapeNegatives("ToFrozen", TO_FROZEN);
    byte[] frozenBytes = emitToAddr("ToFrozen", localSpec(TO_FROZEN));
    emitShape("ToFrozen", frozenBytes, "toAddr", mtToAddr());
    toAddrProbe("ToFrozen", frozenBytes);
    toAddrAtomicProbe("ToAddrAtomic", frozenBytes);
    specShape("ToMut", TO_MUT);
    shapeNegatives("ToMut", TO_MUT);
    byte[] mutBytes = emitToAddr("ToMut", localSpec(TO_MUT));
    emitShape("ToMut", mutBytes, "toAddr", mtToAddr());
    toAddrProbe("ToMut", mutBytes);
    specShape("From", FROM);
    shapeNegatives("From", FROM);
    byte[] fromBytes = emitFromAddr("From", localSpec(FROM));
    emitShape("From", fromBytes, "fromAddr", mtFromAddr());
    fromAddrProbe("From", fromBytes);
    System.out.println("bytearrayaddrcopy-checks " + checks);
  }

  /**
   * Admission probe over the full Spec arity (void positions are zero-width
   * binders with empty reps); the document lists non-void results only, per
   * the frontend void elision (Admission PR-3).
   */
  private static Admission.Verdict admit(String name, List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void plant(String name, List<Rep> argReps, List<Rep> docResults, String tag) {
    Admission.Verdict v = admit(name, argReps, docResults);
    if (v.refusal() == null) {
      throw new AssertionError("plant admitted: " + name + " " + tag);
    }
    System.out.println("ok registered-plant-" + tag + "-" + name);
  }

  private static void registeredRow(String name) {
    List<Rep> pin = pinArgs(name);
    // State-only: the document lists zero results (VOID State# elided, PR-3).
    List<Rep> docResults = List.of();
    // Admission first: on an unwired parent this refuses the unknown name
    // (failing-first red); the Spec pin below only runs once admitted.
    Admission.Verdict ok = admit(name, pin, docResults);
    if (ok.refusal() != null) {
      throw new AssertionError("positive admission refused: " + name
          + " (" + ok.refusal() + ")");
    }
    System.out.println("ok registered-admission-good-" + name);
    Primops.Spec s = Primops.spec(name);
    Primops.Spec local = localSpec(name);
    if (s.arity() != local.arity() || s.results() != local.results()
        || !s.argReps().equals(local.argReps())
        || !s.resultReps().equals(local.resultReps())) {
      throw new AssertionError("registered shape skew " + name);
    }
    System.out.println("ok registered-spec-pin-" + name);
    plant(name, pin.subList(0, pin.size() - 1), docResults, "short-arity");
    List<Rep> longArgs = new ArrayList<>(pin);
    longArgs.add(Rep.INT);
    plant(name, longArgs, docResults, "surplus-arity");
    plant(name, pin, List.of(Rep.INT), "surplus-result");
    plant(name, pin, List.of(Rep.INT, Rep.INT), "surplus-results");
    List<Rep> wrong0 = new ArrayList<>(pin);
    wrong0.set(0, Rep.INT);
    plant(name, wrong0, docResults, "wrong-lane-0");
    List<Rep> wrong2 = new ArrayList<>(pin);
    wrong2.set(2, FROM.equals(name) ? Rep.ADDR : Rep.INT);
    plant(name, wrong2, docResults, "wrong-lane-2");
    List<Rep> wrong3 = new ArrayList<>(pin);
    wrong3.set(3, Rep.WORD);
    plant(name, wrong3, docResults, "wrong-lane-3");
  }

  private static void registeredMode() {
    registeredRow(TO_FROZEN);
    registeredRow(TO_MUT);
    registeredRow(FROM);
    System.out.println("bytearrayaddrcopy-registered 3");
  }

  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var jarEntry = entries.nextElement();
        if (!jarEntry.isDirectory()) {
          try (var input = jar.getInputStream(jarEntry)) {
            files.put(jarEntry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry =
        linker.link("ByteArrayAddrCopyEntry", "entry", 1, List.of("int"), List.of("int"));
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] parts = line.split(" ");
      long arg = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      Fiber fiber = new Fiber(100_000, 1000, true);
      if (!fiber.reserve(0, 1)) {
        throw new AssertionError("cannot reserve STOP frame");
      }
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = arg;
      fiber.next = entry;
      if (Dispatcher.run(fiber) != Abi.DONE) {
        throw new AssertionError("Haskell execution failed: " + line);
      }
      if (fiber.w[0] != expected) {
        throw new AssertionError("native/JVM mismatch: " + line + " got " + fiber.w[0]);
      }
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    if (count != 12) {
      throw new AssertionError("incomplete native corpus: " + count);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args.length == 1 ? args[0] : null;
    if ("family".equals(mode)) {
      familyMode();
    } else if ("registered".equals(mode)) {
      registeredMode();
    } else {
      System.err.println("usage: ByteArrayAddrCopyCheck [family|registered]");
      System.exit(2);
    }
  }
}
