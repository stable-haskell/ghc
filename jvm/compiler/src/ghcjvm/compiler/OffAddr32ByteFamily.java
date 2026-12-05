// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code offaddr32byte} family (Goal 0024 P7, BUILD policy): 13 OffAddr
 * 32-bit read/write/index emitters over the frozen native-memory helpers.
 *
 * <p>Byte-offset group (12, unaligned-tolerant LE 4-byte cells, no scaling):
 * {@code readWord8OffAddrAsWideChar#}, {@code writeWord8OffAddrAsWideChar#},
 * {@code indexWord8OffAddrAsWideChar#}, {@code readWord8OffAddrAsInt32#},
 * {@code writeWord8OffAddrAsInt32#}, {@code indexWord8OffAddrAsInt32#},
 * {@code readWord8OffAddrAsWord32#}, {@code writeWord8OffAddrAsWord32#},
 * {@code indexWord8OffAddrAsWord32#}, {@code readWord8OffAddrAsFloat#},
 * {@code writeWord8OffAddrAsFloat#}, {@code indexWord8OffAddrAsFloat#}. All
 * delegate to {@code Addr.readInt32OffAt}/{@code writeInt32OffAt} (frozen
 * LE-unaligned layout, F-E1). Int32 re-establishes the sign-extended
 * canonical form via {@code l2i/i2l}; Word32/Float/WideChar zero-extend the
 * helper's sign-extended result into the WORD/WORD32/FLOAT lane via
 * {@code & 0xFFFFFFFFL} (bitwise mask, not arithmetic; Float reinterpret
 * stays bit-exact, same as the {@code castWord32ToFloat#} precedent).
 *
 * <p>Element group (1, R-32): {@code indexWideCharOffAddr#} delegates to the
 * existing {@code Addr.readWideCharOff} (element index scaled x4 inside the
 * helper, P3 precedent; helper already zero-extends, so the emitter is a
 * pure passthrough).
 *
 * <p>Pure {@code index*} emitters issue the same load as the stateful
 * {@code read*} (F-P1; effect difference is sequencing-only). Bounds are
 * fail-closed (F-B1): checked token addition plus FFM span faults; overflow
 * in element scaling refuses; pure/static/closed profiles refuse inside
 * {@code Addr}. Emitters call only {@code Addr.*Off*} methods, never
 * {@code NativeSegment} directly, and add no extra keep-alive (F-L1).
 * Claims: {@code primops/families/offaddr32byte.json}. {@code Primops}
 * keeps the Spec shapes (coordinator wires at READY).
 */
public final class OffAddr32ByteFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "offaddr32byte";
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
  private static final MethodTypeDesc MT_READ_32 =
      MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE_32 =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);

  /**
   * B3 cold arity-refusal builder shared by all offaddr32byte lanes (see
   * Note [B3 Mem Families Perf] in {@code OffAddrFamily}). The {@code
   * checked} guard keeps only the length tests plus the throw on the hot
   * path; the message concat and the {@code IllegalArgumentException}
   * construction live here so every hot entry stays well under the 325 B
   * C2 inline budget. Previously a short slot array surfaced as the
   * JVM's own bounds refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddr32byte " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  // B3 fused shapes (see Note [B3 Mem Families Perf] in {@code
  // OffAddrFamily}): the 13 rows below collapse to 4 shared checked
  // instances. Masked 4-byte loads (WideChar/Word32/Float share the
  // zero-extending mask), sign-extending Int32 loads, low-32 stores, and
  // the element passthrough share identity; emission is byte-identical
  // to the pre-slice per-row lambdas.
  /** Zero-extending 4-byte load ({@code readInt32OffAt} + {@code & 0xFFFFFFFFL}). */
  private static final Primops.Emitter MASK_READ = checked("read:mask32", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readInt32OffAt", MT_READ_32);
    cb.ldc(0xFFFF_FFFFL);
    cb.land();
    cb.lstore(r[0]);
  });

  /** Sign-extending 4-byte load ({@code readInt32OffAt} + {@code l2i}/{@code i2l}). */
  private static final Primops.Emitter SIGN_READ = checked("read:sign32", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readInt32OffAt", MT_READ_32);
    cb.l2i();
    cb.i2l();
    cb.lstore(r[0]);
  });

  /** Low-32-bit store via {@code writeInt32OffAt}. */
  private static final Primops.Emitter WRITE32 = checked("write:low32", 3, 0, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.lload(a[2]);
    cb.invokevirtual(CD_ADDR, "writeInt32OffAt", MT_WRITE_32);
  });

  /** Element passthrough ({@code readWideCharOff}, already zero-extended). */
  private static final Primops.Emitter WIDE_PASS = checked("read:wide-pass", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_32);
    cb.lstore(r[0]);
  });

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // readWord8OffAddrAsWideChar#: Addr# -> Int# -> State# s -> (# State# s, Char# #)
    // (3, 2); byte offset, no scaling; Char# rides WORD (zero-extended).
    out.put("readWord8OffAddrAsWideChar#", MASK_READ);
    // writeWord8OffAddrAsWideChar#: Addr# -> Int# -> Char# -> State# s -> State# s
    // (4, 1); low32 store via writeInt32OffAt.
    out.put("writeWord8OffAddrAsWideChar#", WRITE32);
    // indexWord8OffAddrAsWideChar#: Addr# -> Int# -> Char# (2, 1); F-P1 same load.
    out.put("indexWord8OffAddrAsWideChar#", MASK_READ);
    // readWord8OffAddrAsInt32#: Addr# -> Int# -> State# s -> (# State# s, Int32# #)
    // (3, 2); byte offset; l2i/i2l re-establishes sign-extended INT32 form.
    out.put("readWord8OffAddrAsInt32#", SIGN_READ);
    // writeWord8OffAddrAsInt32#: (4, 1); low32 store.
    out.put("writeWord8OffAddrAsInt32#", WRITE32);
    // indexWord8OffAddrAsInt32#: (2, 1); F-P1 same load, sign-extended.
    out.put("indexWord8OffAddrAsInt32#", SIGN_READ);
    // readWord8OffAddrAsWord32#: (3, 2); byte offset; zero-extended WORD32 lane.
    out.put("readWord8OffAddrAsWord32#", MASK_READ);
    // writeWord8OffAddrAsWord32#: (4, 1); low32 store.
    out.put("writeWord8OffAddrAsWord32#", WRITE32);
    // indexWord8OffAddrAsWord32#: (2, 1); F-P1 same load, zero-extended.
    out.put("indexWord8OffAddrAsWord32#", MASK_READ);
    // readWord8OffAddrAsFloat#: (3, 2); raw LE bits zero-extended = FLOAT lane.
    // Bit-exact reinterpret is the identity plus the lane mask
    // (castWord32ToFloat# precedent); no arithmetic, no Loader change.
    out.put("readWord8OffAddrAsFloat#", MASK_READ);
    // writeWord8OffAddrAsFloat#: (4, 1); low32 raw-bits store, bit-exact.
    out.put("writeWord8OffAddrAsFloat#", WRITE32);
    // indexWord8OffAddrAsFloat#: (2, 1); F-P1 same load, bit-exact.
    out.put("indexWord8OffAddrAsFloat#", MASK_READ);
    // indexWideCharOffAddr#: Addr# -> Int# -> Char# (2, 1); element index
    // scaled x4 in readWideCharOff (R-32, P3 precedent); helper already
    // zero-extends, so the emitter passes the WORD-lane value through.
    out.put("indexWideCharOffAddr#", WIDE_PASS);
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
