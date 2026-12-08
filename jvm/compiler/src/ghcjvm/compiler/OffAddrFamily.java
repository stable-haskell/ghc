// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code offaddr} family (Goal 0024 P3, C3 GO/GO-R): 18 OffAddr
 * read/write/index emitters over the frozen native-memory helpers.
 *
 * <p>8-bit group (byte offset, no scaling): {@code readInt8OffAddr#},
 * {@code writeInt8OffAddr#}, {@code readCharOffAddr#}, {@code
 * writeCharOffAddr#}, {@code readWord8OffAddrAsChar#}, {@code
 * writeWord8OffAddrAsChar#}, {@code indexInt8OffAddr#}, {@code
 * indexWord8OffAddr#}, {@code indexWord8OffAddrAsChar#}. All delegate to
 * {@code Addr.readInt8Off}/{@code writeInt8Off} with emitter-side
 * sign/zero extension (Int8 sign-extends via {@code i2l}; Char/Word8
 * zero-extend via {@code & 0xFF}).
 *
 * <p>32-bit group (element index scaled x4 inside the helper, R-32): {@code
 * readInt32OffAddr#}, {@code readWord32OffAddr#}, {@code
 * writeInt32OffAddr#}, {@code writeWord32OffAddr#}, {@code
 * readFloatOffAddr#}, {@code writeFloatOffAddr#}, {@code
 * indexInt32OffAddr#}, {@code indexWord32OffAddr#}, {@code
 * indexFloatOffAddr#}. All delegate to {@code Addr.readWideCharOff}/{@code
 * writeWideCharOff} (frozen LE-unaligned 4-byte layout, F-E1). Int32
 * sign-extends via {@code l2i/i2l}; Word32 passes the zero-extended bits
 * through; Float passes raw IEEE-754 bits through bit-exact (FLOAT lane
 * is zero-extended raw bits, so the reinterpret is the identity, same as
 * the {@code castWord32ToFloat#} precedent; no arithmetic).
 *
 * <p>Pure {@code index*} emitters issue the same load as the stateful
 * {@code read*} (F-P1; effect difference is sequencing-only). Bounds are
 * fail-closed (F-B1): overflow-checked index scaling and token addition
 * plus FFM span faults; pure/closed profiles refuse inside {@code Addr}
 * and static writes refuse, while static 1-byte reads are served by
 * the shared {@code Addr.readInt8Off} path (H2b adoption). Claims:
 * {@code primops/families/offaddr.json}. {@code Primops} keeps the
 * Spec shapes (coordinator wires at READY).
 *
 * <p>Note [B3 Mem Families Perf]
 *
 * <p>Memory/Addr/ByteArray primop lowering stays allocation-free on the
 * hot path and small enough to inline under the C2 {@code FreqInlineSize}
 * (325 B) budget: every constant descriptor ({@code ClassDesc},
 * {@code MethodTypeDesc}), lookup table, and empty registry set is a
 * {@code static final} built once at class load, never rebuilt per
 * emitted instruction; duplicated emit shapes live in exactly one shared
 * emitter instance (read/index twins and same-layout rows share
 * identity, not just shape); and every refusal's string formatting plus
 * exception construction sits in an outlined cold builder off the hot
 * path, so hot entries carry only the length tests plus the throw.
 * Valid arities emit byte-identical code to the pre-slice shapes; no
 * flag, no workload, no symbol, and no constant recognition
 * participates.
 */
public final class OffAddrFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "offaddr";
  }

  /**
   * B3 hoisted empty registries: the no-handler / no-owned / no-effect
   * answers are single shared instances, so repeated registry queries
   * allocate nothing per call.
   */
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_NAMES = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ_INT8 =
      MethodTypeDesc.of(CD_byte, CD_long);
  private static final MethodTypeDesc MT_WRITE_INT8 =
      MethodTypeDesc.of(CD_void, CD_long, CD_byte);
  private static final MethodTypeDesc MT_READ_WIDE =
      MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE_WIDE =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);

  /**
   * B3 cold arity-refusal builder shared by all offaddr lanes (see Note
   * [B3 Mem Families Perf]). The {@code checked} guard keeps only the
   * length tests plus the throw on the hot path; the message concat and
   * the {@code IllegalArgumentException} construction live here so every
   * hot entry stays well under the 325 B C2 inline budget. Previously a
   * short slot array surfaced as the JVM's own bounds refusal; valid
   * arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddr " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /**
   * B3 cold null-slot refusal shared by all offaddr lanes (see Note [B3 Mem
   * Families Perf] above for the hot-path budget): a null carrier or slot
   * array is a malformed emitter invocation, so it refuses with the
   * attributed family text instead of surfacing the JVM's own {@code
   * NullPointerException} with no op attribution. The message keeps the
   * family id and the {@code physical slot arity} marker so the
   * arity-refusal pins keep matching; valid arities emit byte-identical
   * code (the check lives in the host-side guard, never in the stub).
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddr " + op + " emitter physical slot arity: saw null carrier or slots, want ("
            + wantArgs + "," + wantResults + ")");
  }

  /**
   * Slot count with a null-hostile sentinel (the ArrayFamily precedent): a
   * null array saws -1, never 0, so a null carrier cannot alias a valid
   * zero-slot shape in the arity diagnostic below.
   */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder (W193-02): a negative or past-limit slot
   * value names no allocated method local, so it refuses with the lane
   * label shared by its rows, the lane kind, and the saw value instead of
   * emitting a corrupt classfile far from the offending primop site. The
   * upper method-frame bound stays the verifier's domain (plain emitters
   * carry no frame). Negative/overflowing offsets and misaligned or
   * out-of-span element indexes stay refused at runtime inside {@code
   * Addr} (overflow-checked index scaling plus FFM span faults); the
   * emitter pins the exact read/write entry targets so that audit stays
   * bound. Shares the cold-builder discipline of the arity refusals above
   * (see Note [B3 Mem Families Perf]).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "offaddr ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate (W193-02): every physical slot must name a
   * plausible method local. Runs after the null/arity gates, so refused
   * shapes keep their existing diagnostics and only exact-arity calls
   * reach the value scan; valid arities emit byte-identical code.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /**
   * Arity guard: fail closed on malformed slots, delegate unchanged
   * otherwise. The audit probe ({@code null}, {@code []}, {@code []})
   * refuses closed here via the null arm (fail-closed parity with the
   * ArrayFamily precedent: no emission, an attributed diagnostic).
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        () -> "offaddr ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, slotCount(a), slotCount(r), wantArgs, wantResults);
      }
      if (cb == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  // B3 fused shapes (see Note [B3 Mem Families Perf]): the 18 rows below
  // collapse to 6 shared checked instances. Read/index twins (F-P1 same
  // load) and same-layout rows share one instance; emission is
  // byte-identical to the pre-slice per-row lambdas.
  /** Sign-extending 1-byte load ({@code readInt8Off} + {@code i2l}). */
  private static final Primops.Emitter INT8_READ = checked("read:int8", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
    cb.i2l();
    cb.lstore(r[0]);
  });

  /** Zero-extending 1-byte load ({@code readInt8Off} + {@code & 0xFF}). */
  private static final Primops.Emitter CHAR_READ = checked("read:char", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
    cb.sipush(0xFF);
    cb.iand();
    cb.i2l();
    cb.lstore(r[0]);
  });

  /** Low-8-bit store ({@code l2i}/{@code i2b} truncation). */
  private static final Primops.Emitter INT8_WRITE = checked("write:int8", 3, 0, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.lload(a[2]);
    cb.l2i();
    cb.i2b();
    cb.invokevirtual(CD_ADDR, "writeInt8Off", MT_WRITE_INT8);
  });

  /** Sign-extending 4-byte load ({@code readWideCharOff} + {@code l2i}/{@code i2l}). */
  private static final Primops.Emitter WIDE_SIGN = checked("read:wide-sign", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
    cb.l2i();
    cb.i2l();
    cb.lstore(r[0]);
  });

  /** Bit-exact 4-byte load (zero-extended raw bits pass through). */
  private static final Primops.Emitter WIDE_PASS = checked("read:wide-pass", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
    cb.lstore(r[0]);
  });

  /** Low-32-bit store via {@code writeWideCharOff}. */
  private static final Primops.Emitter WIDE_WRITE = checked("write:wide", 3, 0, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.lload(a[2]);
    cb.invokevirtual(CD_ADDR, "writeWideCharOff", MT_WRITE_WIDE);
  });

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // readInt8OffAddr#: Addr# -> Int# -> State# s -> (# State# s, Int8# #)
    // (3, 2); invokevirtual leaves the sign-extended byte as int; i2l
    // sign-extends to the INT8 canonical form.
    out.put("readInt8OffAddr#", INT8_READ);
    // writeInt8OffAddr#: Addr# -> Int# -> Int8# -> State# s -> State# s
    // (4, 1); l2i+i2b truncates to the low 8 bits (same store GHC lowers).
    out.put("writeInt8OffAddr#", INT8_WRITE);
    // readCharOffAddr#: Addr# -> Int# -> State# s -> (# State# s, Char# #)
    // (3, 2); NATIVE 1-byte load zero-extended into the WORD lane (Char#
    // rides WORD; STATIC-only indexCharOffAddr# is a different primop).
    out.put("readCharOffAddr#", CHAR_READ);
    // writeCharOffAddr#: Addr# -> Int# -> Char# -> State# s -> State# s
    // (4, 1); identical 8-bit store; Char# value rides WORD lane.
    out.put("writeCharOffAddr#", INT8_WRITE);
    // readWord8OffAddrAsChar#: layout-identical to readCharOffAddr#
    // (1-byte, byte offset); distinct table row T562.
    out.put("readWord8OffAddrAsChar#", CHAR_READ);
    // writeWord8OffAddrAsChar#: layout-identical to writeCharOffAddr#.
    out.put("writeWord8OffAddrAsChar#", INT8_WRITE);
    // readInt32OffAddr#: Addr# -> Int# -> State# s -> (# State# s, Int32# #)
    // (3, 2); element index scaled x4 in readWideCharOff (R-32); l2i/i2l
    // re-establishes the sign-extended INT32 canonical form.
    out.put("readInt32OffAddr#", WIDE_SIGN);
    // readWord32OffAddr#: (3, 2); readWideCharOff already zero-extends.
    out.put("readWord32OffAddr#", WIDE_PASS);
    // writeInt32OffAddr#: (4, 1); low32 store via writeWideCharOff.
    out.put("writeInt32OffAddr#", WIDE_WRITE);
    // writeWord32OffAddr#: (4, 1); same low32 store.
    out.put("writeWord32OffAddr#", WIDE_WRITE);
    // readFloatOffAddr#: (3, 2); raw LE bits zero-extended = FLOAT lane.
    // Bit-exact reinterpret is the identity (castWord32ToFloat# precedent);
    // no arithmetic, no Loader change (Float is allowlisted for oracles).
    out.put("readFloatOffAddr#", WIDE_PASS);
    // writeFloatOffAddr#: (4, 1); low32 raw-bits store, bit-exact.
    out.put("writeFloatOffAddr#", WIDE_WRITE);
    // indexInt8OffAddr#: Addr# -> Int# -> Int8# (2, 1); F-P1 same load.
    out.put("indexInt8OffAddr#", INT8_READ);
    // indexWord8OffAddr#: (2, 1); same zero-extending load.
    out.put("indexWord8OffAddr#", CHAR_READ);
    // indexWord8OffAddrAsChar#: (2, 1); same load, WORD result.
    out.put("indexWord8OffAddrAsChar#", CHAR_READ);
    // indexInt32OffAddr#: (2, 1); element-indexed, sign-extended.
    out.put("indexInt32OffAddr#", WIDE_SIGN);
    // indexWord32OffAddr#: (2, 1); element-indexed, zero-extended.
    out.put("indexWord32OffAddr#", WIDE_PASS);
    // indexFloatOffAddr#: (2, 1); element-indexed raw bits, bit-exact.
    out.put("indexFloatOffAddr#", WIDE_PASS);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_NAMES;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_NAMES;
  }
}
