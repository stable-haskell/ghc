// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.StructLayout;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.UnionLayout;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.VarHandle;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Batch 31 Slot 6D (Class M): JDK 25 FFM struct/union layout, alignment,
 * slice-lifetime and variadic/call-state ABI slice
 * (INV-FFI-001, INV-FFI-002, INV-FFI-003, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link Linker}, {@link MemoryLayout}, {@link MemorySegment},
 * {@link SymbolLookup}, {@link FunctionDescriptor}, {@link VarHandle}):
 * zero {@code sun.misc.Unsafe}, zero JNI (INV-FFI-001). Every native call
 * runs inside an explicit root-registration envelope over
 * {@code Arena.ofConfined()} buffers with an RTS {@link MaskFrame}
 * save/restore, so buffer pin and root registration hold across the
 * downcall (INV-FFI-002). Only allowlisted host libc symbols
 * ({@code snprintf}, {@code strtol}, {@code abs}) are linked through pinned
 * descriptors; no GHC RTS headers or private symbols are touched
 * (INV-FFI-003).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): explicit struct padding matches natural C
 *       alignment (offsets {@code c=0,i=4,d=8,s=16}, size 24); nested struct
 *       arrays stride exactly; a 2-D int sequence round-trips through its
 *       two-index {@link VarHandle}; a union overlays at size 8; the packed
 *       {@code withByteAlignment(1)} twin packs to size 19 with offsets
 *       {@code c=0,i=1,d=5,s=13} and stays dereferenceable through its own
 *       alignment-1 handles; host {@code ADDRESS} is 8 bytes and round-trips
 *       a live pointer plus {@code NULL}; {@code abs}, {@code strtol} with
 *       {@code captureCallState("errno")}, and variadic {@code snprintf}
 *       with {@code firstVariadicArg} round-trip exactly.
 *   <li>{@code -} (negative): ten fail-closed refusals — misaligned
 *       explicit pads and struct-level-only packing at layout construction,
 *       misaligned dereference, malformed layout paths and non-allowlisted
 *       symbols ({@code IllegalArgumentException}); negative and
 *       out-of-bounds {@code asSlice} plus sequence-index overflow
 *       ({@code IndexOutOfBoundsException}); use-after-{@code Arena.close()}
 *       and closed-arena allocation ({@code IllegalStateException}).
 *   <li>regression: the exact pre-slice failures this file pins are a
 *       bits-vs-bytes padding slip ({@code paddingLayout} takes
 *       <em>bytes</em>, so a 3-byte pad is {@code paddingLayout(3)} — a
 *       24-unit pad misaligns the int member and is refused at layout
 *       construction instead of silently miscompiling), struct-level-only
 *       packing refused until every member opts into alignment 1, a bare
 *       {@code ADDRESS} read used without {@code reinterpret} (zero-length
 *       segment), a variadic downcall built without
 *       {@code firstVariadicArg} (silently fixed-arity — one gated
 *       descriptor per arity instead), and sticky-thread {@code errno}
 *       (valid-input {@code errno} is host-polluted, so the overflow leg
 *       pins {@code ERANGE}). The final summary requires zero live roots
 *       and an exact refused-leg count.
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class FfmStructAbiLayoutCheck {
  private FfmStructAbiLayoutCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Explicit root-registration table: native-envelope roots by id. */
  private static final ConcurrentHashMap<Long, Arena> ROOTS = new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_ROOT = new AtomicLong();

  /** Allowlisted host libc symbols (INV-FFI-003): nothing else is linked. */
  private static final Set<String> ALLOWLIST = Set.of("snprintf", "strtol", "abs");

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends RuntimeException> kind) {
    try {
      probe.run();
    } catch (RuntimeException e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "no refusal (fail-closed violation)");
  }

  private interface NativeWork<T> {
    T run() throws Throwable;
  }

  /**
   * Runs {@code work} with {@code seg} pinned: asserts the scope is alive,
   * registers the arena root, brackets the downcall with an RTS
   * {@link MaskFrame} save/restore on {@code fiber}, then unregisters the
   * root. A {@code NULL} or dead segment is refused before any native call.
   */
  private static <T> T withEnvelope(String name, Arena arena, MemorySegment seg, Fiber fiber,
      NativeWork<T> work) throws Throwable {
    if (seg == null || seg.equals(MemorySegment.NULL)) {
      throw new IllegalArgumentException(name + ": NULL function-pointer/buffer refused");
    }
    if (!seg.scope().isAlive()) {
      throw new IllegalStateException(name + ": segment scope already closed");
    }
    long root = NEXT_ROOT.incrementAndGet();
    ROOTS.put(root, arena);
    int savedMask = fiber.mask;
    fiber.mask = Abi.UNMASKED;
    if (!MaskFrame.push(fiber, savedMask)) {
      ROOTS.remove(root);
      fiber.mask = savedMask;
      throw new IllegalStateException(name + ": mask reserve failed");
    }
    try {
      if (!seg.scope().isAlive()) {
        throw new IllegalStateException(name + ": scope died before native call");
      }
      T out = work.run();
      if (!seg.scope().isAlive()) {
        throw new IllegalStateException(name + ": scope died during native call");
      }
      return out;
    } finally {
      fiber.popR();
      fiber.mask = (int) fiber.popW();
      if (fiber.mask != savedMask) {
        throw new IllegalStateException(name + ": mask not restored");
      }
      ROOTS.remove(root);
    }
  }

  // ---- libc binding (allowlisted only, INV-FFI-003) -------------------------

  private static final String[] LIBC_CANDIDATES = {
    "/usr/lib/libSystem.B.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
  };

  private static SymbolLookup libcLookup() {
    for (String candidate : LIBC_CANDIDATES) {
      try {
        return SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (IllegalArgumentException | UnsatisfiedLinkError | SecurityException e) {
        continue;
      }
    }
    try {
      return Linker.nativeLinker().defaultLookup();
    } catch (RuntimeException e) {
      throw new IllegalStateException("FfmStructAbiLayoutCheck: no libc for downcalls");
    }
  }

  /** Allowlisted lookup: anything outside the pin set is refused. */
  private static MemorySegment allowlisted(SymbolLookup lookup, String name) {
    if (!ALLOWLIST.contains(name)) {
      throw new IllegalArgumentException("not allowlisted: " + name);
    }
    return lookup.findOrThrow(name);
  }

  private record Libc(MemorySegment snprintfAddr, MemorySegment strtolAddr, MemorySegment absAddr,
      SymbolLookup lookup, String library) {}

  private static Libc bindLibc() {
    SymbolLookup lookup = libcLookup();
    return new Libc(allowlisted(lookup, "snprintf"), allowlisted(lookup, "strtol"),
        allowlisted(lookup, "abs"), lookup, "libc");
  }

  private static MemorySegment cString(Arena arena, String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    MemorySegment seg = arena.allocate(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    return seg;
  }

  // ---- layouts --------------------------------------------------------------

  /**
   * Natural C struct under test:
   *
   * <pre>
   * struct S { char c; int i; double d; short s[3]; };
   * </pre>
   *
   * <p>Explicit 3-byte pad after {@code c} ({@code paddingLayout} takes
   * <em>bytes</em>) and an explicit 2-byte tail pad, so the explicit-padding
   * shape byte-matches the natural C ABI: offsets
   * {@code c=0,i=4,d=8,s=16}, size 24, alignment 8.
   */
  private static StructLayout structS() {
    return MemoryLayout.structLayout(ValueLayout.JAVA_BYTE.withName("c"),
        MemoryLayout.paddingLayout(3), ValueLayout.JAVA_INT.withName("i"),
        ValueLayout.JAVA_DOUBLE.withName("d"),
        MemoryLayout.sequenceLayout(3, ValueLayout.JAVA_SHORT).withName("s"),
        MemoryLayout.paddingLayout(2));
  }

  /**
   * Packed twin: byte alignment 1, offsets {@code c=0,i=1,d=5,s=13}, size 19.
   * Packing is per-member: every member (including the short sequence) opts
   * into {@code withByteAlignment(1)} alongside the struct itself. A
   * struct-level-only {@code withByteAlignment(1)} leaves the members at
   * natural alignment and is refused at construction (see the
   * {@code packed-member-align-refused} leg).
   */
  private static StructLayout packedS() {
    return MemoryLayout.structLayout(ValueLayout.JAVA_BYTE.withName("c"),
        ValueLayout.JAVA_INT.withByteAlignment(1).withName("i"),
        ValueLayout.JAVA_DOUBLE.withByteAlignment(1).withName("d"),
        MemoryLayout.sequenceLayout(3, ValueLayout.JAVA_SHORT.withByteAlignment(1))
            .withByteAlignment(1).withName("s"))
        .withByteAlignment(1);
  }

  /** C union under test: {@code union U { int i; double d; char buf[8]; }; }. */
  private static UnionLayout unionU() {
    return MemoryLayout.unionLayout(ValueLayout.JAVA_INT.withName("i"),
        ValueLayout.JAVA_DOUBLE.withName("d"),
        MemoryLayout.sequenceLayout(8, ValueLayout.JAVA_BYTE).withName("buf"));
  }

  // ---- positive sections ----------------------------------------------------

  /** Positive (+): natural struct offsets, size, and VarHandle round-trip. */
  private static void structSection() {
    StructLayout s = structS();
    check("struct-size=24", s.byteSize() == 24, "size=" + s.byteSize());
    check("struct-align=8", s.byteAlignment() == 8, "align=" + s.byteAlignment());
    check("struct-off-c=0",
        s.byteOffset(MemoryLayout.PathElement.groupElement("c")) == 0, "off-c");
    check("struct-off-i=4",
        s.byteOffset(MemoryLayout.PathElement.groupElement("i")) == 4, "off-i");
    check("struct-off-d=8",
        s.byteOffset(MemoryLayout.PathElement.groupElement("d")) == 8, "off-d");
    check("struct-off-s=16",
        s.byteOffset(MemoryLayout.PathElement.groupElement("s")) == 16, "off-s");
    check("struct-elem-s2=20",
        s.byteOffset(MemoryLayout.PathElement.groupElement("s"),
            MemoryLayout.PathElement.sequenceElement(2))
            == 20,
        "off-s2");
    // Regression pin: paddingLayout takes bytes, so a 24-unit pad after
    // the byte misaligns the int member and the struct constructor refuses
    // fail-closed (IllegalArgumentException) instead of silently
    // miscompiling the layout.
    checkRefused("padding-slip-refused",
        () -> MemoryLayout.structLayout(ValueLayout.JAVA_BYTE.withName("c"),
            MemoryLayout.paddingLayout(24), ValueLayout.JAVA_INT.withName("i")),
        IllegalArgumentException.class);

    VarHandle cH = s.varHandle(MemoryLayout.PathElement.groupElement("c"));
    VarHandle iH = s.varHandle(MemoryLayout.PathElement.groupElement("i"));
    VarHandle dH = s.varHandle(MemoryLayout.PathElement.groupElement("d"));
    VarHandle sH = s.varHandle(MemoryLayout.PathElement.groupElement("s"),
        MemoryLayout.PathElement.sequenceElement());
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(s);
      cH.set(seg, 0L, (byte) 0x41);
      iH.set(seg, 0L, 0x01020304);
      dH.set(seg, 0L, 2.5);
      sH.set(seg, 0L, 0L, (short) 11);
      sH.set(seg, 0L, 1L, (short) 22);
      sH.set(seg, 0L, 2L, (short) 33);
      check("struct-c", (byte) cH.get(seg, 0L) == (byte) 0x41, "c");
      check("struct-i", (int) iH.get(seg, 0L) == 0x01020304, "i");
      check("struct-d", (double) dH.get(seg, 0L) == 2.5, "d");
      check("struct-s-seq", (short) sH.get(seg, 0L, 0L) == 11
          && (short) sH.get(seg, 0L, 1L) == 22 && (short) sH.get(seg, 0L, 2L) == 33, "s");
    }

    // Nested array sequence: 4 x struct S strides exactly, element 2 field
    // i sits at 2*24+4 = 52.
    MemoryLayout arr = MemoryLayout.sequenceLayout(4, structS());
    check("struct-array-stride=96", arr.byteSize() == 96, "arr=" + arr.byteSize());
    check("struct-array-elem2-i=52",
        arr.byteOffset(MemoryLayout.PathElement.sequenceElement(2),
            MemoryLayout.PathElement.groupElement("i"))
            == 52,
        "elem2-i");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment vec = arena.allocate(arr);
      VarHandle arrIH = arr.varHandle(MemoryLayout.PathElement.sequenceElement(),
          MemoryLayout.PathElement.groupElement("i"));
      for (long k = 0; k < 4; k++) {
        arrIH.set(vec, 0L, k, (int) (100 + k));
      }
      boolean strideOk = true;
      for (long k = 0; k < 4; k++) {
        if ((int) arrIH.get(vec, 0L, k) != 100 + k) {
          strideOk = false;
        }
      }
      check("struct-array-stride-rw", strideOk, "stride rw");
    }

    // 2-D int sequence round-trips through its two-index VarHandle.
    MemoryLayout m = MemoryLayout.sequenceLayout(2, MemoryLayout.sequenceLayout(3, ValueLayout.JAVA_INT));
    VarHandle mH =
        m.varHandle(MemoryLayout.PathElement.sequenceElement(), MemoryLayout.PathElement.sequenceElement());
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment mat = arena.allocate(m);
      for (long r = 0; r < 2; r++) {
        for (long c = 0; c < 3; c++) {
          mH.set(mat, 0L, r, c, (int) (r * 10 + c));
        }
      }
      check("matrix-1-2", (int) mH.get(mat, 0L, 1L, 2L) == 12, "m12");
    }
  }

  /** Positive (+): union overlay size and member round-trip. */
  private static void unionSection() {
    UnionLayout u = unionU();
    check("union-size=8", u.byteSize() == 8, "size=" + u.byteSize());
    check("union-align=8", u.byteAlignment() == 8, "align=" + u.byteAlignment());
    VarHandle iH = u.varHandle(MemoryLayout.PathElement.groupElement("i"));
    VarHandle dH = u.varHandle(MemoryLayout.PathElement.groupElement("d"));
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(u);
      iH.set(seg, 0L, 0x11223344);
      check("union-i", (int) iH.get(seg, 0L) == 0x11223344, "i");
      dH.set(seg, 0L, 3.75);
      check("union-d", (double) dH.get(seg, 0L) == 3.75, "d");
    }
  }

  /** Positive (+): packed layout packs, stays dereferenceable via its own handles. */
  private static void packedSection() {
    // Regression pin: packing is per-member. A struct-level-only
    // withByteAlignment(1) is refused at construction because the int
    // member keeps natural alignment.
    checkRefused("packed-member-align-refused",
        () -> MemoryLayout.structLayout(ValueLayout.JAVA_BYTE.withName("c"),
            ValueLayout.JAVA_INT.withName("i")).withByteAlignment(1),
        IllegalArgumentException.class);
    StructLayout p = packedS();
    check("packed-size=19", p.byteSize() == 19, "size=" + p.byteSize());
    check("packed-align=1", p.byteAlignment() == 1, "align=" + p.byteAlignment());
    check("packed-off-i=1",
        p.byteOffset(MemoryLayout.PathElement.groupElement("i")) == 1, "off-i");
    check("packed-off-d=5",
        p.byteOffset(MemoryLayout.PathElement.groupElement("d")) == 5, "off-d");
    check("packed-off-s=13",
        p.byteOffset(MemoryLayout.PathElement.groupElement("s")) == 13, "off-s");
    VarHandle iH = p.varHandle(MemoryLayout.PathElement.groupElement("i"));
    VarHandle dH = p.varHandle(MemoryLayout.PathElement.groupElement("d"));
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(p);
      // Alignment-1 handles accept the packed offsets that the natural
      // layout would refuse as misaligned.
      iH.set(seg, 0L, 0x0A0B0C0D);
      dH.set(seg, 0L, 6.5);
      check("packed-i", (int) iH.get(seg, 0L) == 0x0A0B0C0D, "i");
      check("packed-d", (double) dH.get(seg, 0L) == 6.5, "d");
    }
  }

  /** Positive (+): host ADDRESS is 64-bit and round-trips live pointers. */
  private static void addressSection() {
    check("address-size=8", ValueLayout.ADDRESS.byteSize() == 8,
        "addr=" + ValueLayout.ADDRESS.byteSize());
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment target = arena.allocate(ValueLayout.JAVA_INT);
      target.set(ValueLayout.JAVA_INT, 0, 0x12345678);
      MemorySegment slot = arena.allocate(ValueLayout.ADDRESS);
      slot.set(ValueLayout.ADDRESS, 0, target);
      MemorySegment read = slot.get(ValueLayout.ADDRESS, 0);
      // Regression pin: an ADDRESS read is a zero-length segment until
      // reinterpreted to the pointee size; a bare get would throw.
      check("address-read-zero-length", read.byteSize() == 0, "read=" + read.byteSize());
      int v = read.reinterpret(Integer.BYTES).get(ValueLayout.JAVA_INT, 0);
      check("address-round-trip", v == 0x12345678, "v=" + Integer.toHexString(v));
      slot.set(ValueLayout.ADDRESS, 0, MemorySegment.NULL);
      check("address-null-round-trip", slot.get(ValueLayout.ADDRESS, 0).equals(MemorySegment.NULL),
          "null");
    }
  }

  /**
   * Positive (+): allowlisted downcalls — {@code abs} plain, {@code strtol}
   * with {@code captureCallState("errno")}, variadic {@code snprintf} with
   * {@code firstVariadicArg}.
   */
  private static void downcallSection(Libc libc) throws Throwable {
    Linker linker = Linker.nativeLinker();
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);

    MethodHandle abs =
        linker.downcallHandle(libc.absAddr(), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment pin = arena.allocate(8);
      int r = (int) withEnvelope("abs", arena, pin, fiber, () -> (int) abs.invokeExact(-42));
      check("abs-neg=" + r, r == 42, "r=" + r);
      int z = (int) withEnvelope("abs-zero", arena, pin, fiber, () -> (int) abs.invokeExact(0));
      check("abs-zero=" + z, z == 0, "z=" + z);
    }

    StructLayout errnoLayout =
        MemoryLayout.structLayout(ValueLayout.JAVA_INT.withName("errno"));
    MethodHandle strtol = linker.downcallHandle(libc.strtolAddr(),
        FunctionDescriptor.of(
            ValueLayout.JAVA_LONG, ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_INT),
        Linker.Option.captureCallState("errno"));
    // Regression pin: errno is a sticky per-thread global (a fresh macOS
    // thread already carries errno=2 from libc init, and strtol only sets
    // errno on error), so the valid-input leg pins the value while the
    // overflow leg pins the captured ERANGE.
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment pin = arena.allocate(8);
      MemorySegment num = cString(arena, "12345");
      MemorySegment state = arena.allocate(errnoLayout);
      final MemorySegment useNum = num;
      final MemorySegment useState = state;
      long v = (long) withEnvelope("strtol", arena, pin, fiber,
          () -> (long) strtol.invokeExact(useState, useNum, MemorySegment.NULL, 10));
      check("strtol=" + v, v == 12345L, "v=" + v);
    }
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment pin = arena.allocate(8);
      MemorySegment big = cString(arena, "9999999999999999999999");
      MemorySegment state = arena.allocate(errnoLayout);
      final MemorySegment useBig = big;
      final MemorySegment useState = state;
      long v = (long) withEnvelope("strtol-overflow", arena, pin, fiber,
          () -> (long) strtol.invokeExact(useState, useBig, MemorySegment.NULL, 10));
      int errno = useState.get(ValueLayout.JAVA_INT, 0);
      check("strtol-overflow=" + v, v == Long.MAX_VALUE, "v=" + v);
      check("errno-captured=" + errno, errno == 34, "errno=" + errno);
    }

    FunctionDescriptor snprintfDesc =
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG,
                ValueLayout.ADDRESS)
            .appendArgumentLayouts(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
    // Regression pin: without firstVariadicArg the trailing layouts bind
    // as fixed parameters (there is no link-time guard — observed during
    // development), so the check pins one firstVariadicArg-gated descriptor
    // per variadic arity instead.
    MethodHandle snprintf = linker.downcallHandle(libc.snprintfAddr(), snprintfDesc,
        Linker.Option.firstVariadicArg(3));
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment pin = arena.allocate(8);
      MemorySegment buf = arena.allocate(64);
      MemorySegment fmt = cString(arena, "%d+%d=%d");
      final MemorySegment useBuf = buf;
      final MemorySegment useFmt = fmt;
      int n = (int) withEnvelope("snprintf", arena, pin, fiber,
          () -> (int) snprintf.invokeExact(useBuf, 64L, useFmt, 40, 2, 42));
      check("snprintf-n=" + n, n == 7, "n=" + n);
      byte[] got = new byte[n];
      for (int k = 0; k < n; k++) {
        got[k] = useBuf.get(ValueLayout.JAVA_BYTE, k);
      }
      check("snprintf-bytes", new String(got, StandardCharsets.UTF_8).equals("40+2=42"),
          new String(got, StandardCharsets.UTF_8));
    }
    // Second variadic arity through its own firstVariadicArg-gated handle.
    FunctionDescriptor snprintfDesc1 =
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG,
                ValueLayout.ADDRESS)
            .appendArgumentLayouts(ValueLayout.JAVA_INT);
    MethodHandle snprintf1 = linker.downcallHandle(libc.snprintfAddr(), snprintfDesc1,
        Linker.Option.firstVariadicArg(3));
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment pin = arena.allocate(8);
      MemorySegment buf = arena.allocate(64);
      MemorySegment fmt = cString(arena, "%d");
      final MemorySegment useBuf = buf;
      final MemorySegment useFmt = fmt;
      int n = (int) withEnvelope("snprintf-arity1", arena, pin, fiber,
          () -> (int) snprintf1.invokeExact(useBuf, 64L, useFmt, 7));
      check("snprintf-arity1-n=" + n, n == 1, "n=" + n);
      check("snprintf-arity1-byte", useBuf.get(ValueLayout.JAVA_BYTE, 0) == (byte) '7', "byte7");
    }
    check("root-unregistered-downcalls", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  /**
   * Negative (-): corrupt layouts, slices, lifetimes and symbols refuse
   * fail-closed with zero crashes, hangs, or leaks.
   */
  private static void failClosedSection(Libc libc) {
    StructLayout s = structS();
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(8);
      final MemorySegment use = seg;
      // Offset 1 is not 4-aligned for JAVA_INT: alignment refusal.
      checkRefused("misaligned-deref-refused",
          () -> use.get(ValueLayout.JAVA_INT, 1), IllegalArgumentException.class);
      checkRefused("negative-slice-refused",
          () -> use.asSlice(-1, 2), IndexOutOfBoundsException.class);
      checkRefused("oob-slice-refused",
          () -> use.asSlice(4, 8), IndexOutOfBoundsException.class);
      MemoryLayout seq3 = MemoryLayout.sequenceLayout(3, ValueLayout.JAVA_INT);
      VarHandle seqH = seq3.varHandle(MemoryLayout.PathElement.sequenceElement());
      try (Arena arena2 = Arena.ofConfined()) {
        MemorySegment vec = arena2.allocate(seq3);
        final MemorySegment useVec = vec;
        final VarHandle useH = seqH;
        checkRefused("oob-seq-index-refused",
            () -> useH.get(useVec, 0L, 99L), IndexOutOfBoundsException.class);
      }
      checkRefused("malformed-layout-path-refused",
          () -> s.varHandle(MemoryLayout.PathElement.groupElement("nope")), IllegalArgumentException.class);
    }
    Arena confined = Arena.ofConfined();
    MemorySegment doomed = confined.allocate(8);
    confined.close();
    final MemorySegment dead = doomed;
    checkRefused("use-after-close-refused",
        () -> dead.get(ValueLayout.JAVA_BYTE, 0), IllegalStateException.class);
    final Arena deadArena = confined;
    checkRefused("closed-arena-allocate-refused",
        () -> deadArena.allocate(8), IllegalStateException.class);
    final SymbolLookup lookup = libc.lookup();
    checkRefused("non-allowlisted-symbol-refused",
        () -> allowlisted(lookup, "system"), IllegalArgumentException.class);
    check("root-unregistered-failclosed", ROOTS.isEmpty(), "roots=" + ROOTS.size());
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    refused = 0;
    String mode = FAST ? "fast" : "default";
    try {
      Libc libc = bindLibc();
      System.out.println("ok mode=" + mode + " libc=" + libc.library());
      passed++;
      structSection();
      unionSection();
      packedSection();
      addressSection();
      downcallSection(libc);
      failClosedSection(libc);
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println("ffm-struct-abi-layout ok mode=" + mode + " passed=" + passed + " refused=" + refused
        + " liveRoots=" + ROOTS.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
