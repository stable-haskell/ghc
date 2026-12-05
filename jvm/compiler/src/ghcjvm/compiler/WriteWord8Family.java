// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code writeword8} family (WRITEWORD8, post-S2b): the {@code
 * writeWord8OffAddr#} plain emitter. {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/writeword8.json}.
 *
 * <p>Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): the
 * reference-lane operand is the {@code Addr} object, the first word lane
 * the byte offset, the second word lane the value whose low 8 bits are
 * stored ({@code l2i+i2b} truncation, mirroring {@code
 * ByteArrayOps.writeWord8}'s {@code (byte) v}). There is no Word8 OffAddr
 * RTS entry point, so the emitter calls {@code Addr.writeInt8Off}: the
 * same single-byte store at {@code base+offset} (GHC lowers both primops
 * to the same 8-bit write), including its native-only profile contract —
 * pure and static addresses refuse inside {@code Addr.writeInt8Off}
 * (target-defined).
 */
public final class WriteWord8Family implements PrimopFamilySpi {
  @Override
  public String id() {
    return "writeword8";
  }

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /** WRITEWORD8: the {@code Addr} carrier for OffAddr emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_WRITE_INT8 =
      MethodTypeDesc.of(CD_void, CD_long, CD_byte);

  /**
   * B3 prim-misc slice: the row table stays {@code static final}; the
   * registries are static instances (no per-call {@code Map.of}/{@code
   * Set.of}); and the physical-slot arity refusal is a shared cold builder
   * so the hot entry stays well under the C2 {@code FreqInlineSize}
   * (325 B) budget.
   */

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /**
   * B3 cold arity-refusal builder. The {@code checked} guard keeps only the
   * length tests plus the throw on the hot path; the message concat and the
   * {@code IllegalArgumentException} construction live here so the hot
   * entry stays well under the 325 B C2 inline budget. Previously a short
   * slot array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "writeword8 " + op + " emitter physical slot arity: saw ("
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

  /**
   * B3 spec table: the write-word8 rows (today one) share the single
   * reference-plus-offset-plus-value store shape; the {@code l2i}/{@code
   * i2b} narrowing keeps the low-8-bit truncation contract of {@code
   * ByteArrayOps.writeWord8}.
   */
  private record Word8WriteSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<Word8WriteSpec> WRITEWORD8_SPECS = List.of(
      new Word8WriteSpec("writeWord8OffAddr#", "writeInt8Off", MT_ADDR_WRITE_INT8));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // writeWord8OffAddr#: Addr# -> Int# -> Word8# -> State# s -> State# s
    // (saturated shape (4, 1); the State# positions are zero-width and elided
    // from the slot arrays).
    for (Word8WriteSpec spec : WRITEWORD8_SPECS) {
      out.put(spec.op(), checked(spec.op(), 3, 0, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(a[1]);
        cb.lload(a[2]);
        cb.l2i();
        cb.i2b();
        cb.invokevirtual(CD_ADDR, spec.method(), spec.desc());
      }));
    }
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
