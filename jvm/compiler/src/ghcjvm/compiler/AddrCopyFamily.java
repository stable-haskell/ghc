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
 * The {@code addrcopy} family (Goal 0024 W5, S2): Addr-to-Addr copies over
 * the frozen S2/S3 copy-profile binding.
 *
 * <p>TWO rows: {@code copyAddrToAddr#} ({@code CopyAddrToAddrOp}) and {@code
 * copyAddrToAddrNonOverlapping#} ({@code CopyAddrToAddrNonOverlappingOp},
 * pinned {@code primops/vendor/primops.txt.pp}:2200-2234): {@code Addr# ->
 * Addr# -> Int# -> State# RealWorld -> State# RealWorld}, Spec {@code (4,1,
 * [ADDR,ADDR,INT,VOID],[VOID])}, no poly, no control effect, parks false.
 * The emitters load the two reference lanes plus the length word and invoke
 * the frozen entries {@code ghcjvm/rts/AddrCopyOps.copy} /
 * {@code copyNonOverlapping} with JVM descriptor {@code
 * (Ljava/lang/Object;Ljava/lang/Object;J)V} (native destinations; STATIC
 * source incl NUL lawful; PURE refused; closed/bounds refused; zero-len
 * end-exact OK and past-end refused; cross-owner lawful; both rows
 * overlap-correct). Reference lanes pass as {@code Object} locals with no
 * {@code checkcast} (the {@code ByteArrayFamily} copy precedent: the callee
 * takes {@code Object}).
 *
 * <p>Claims: {@code primops/families/addrcopy.json}. {@code Primops} keeps
 * the Spec shapes (coordinator wires at READY).
 */
public final class AddrCopyFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addrcopy";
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

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.AddrCopyOps");
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_COPY =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_OBJECT, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [B3 AddrCopy Emitter Slot Arity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter indexes the physical slot arrays directly (a[0..2] for
   * src, dst, len), so a short array used to surface as the JVM's own
   * bounds refusal with no op attribution, a null array as a raw
   * NullPointerException, a negative slot value was silently emitted,
   * and a long array was silently admitted. Every row is therefore
   * wrapped in checked3(op, body) (the ArrayFamily
   * precedent): a null carrier/slots refuses with the attributed null
   * diagnostic, an off-arity array with an IllegalArgumentException
   * naming the op and the saw/want shapes, and a negative or past-limit
   * slot value with the op-attributed slot diagnostic; an exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "addrcopy ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal (W193-02): a null carrier or slot array is a
   * malformed emitter invocation, so it refuses with the attributed family
   * text instead of surfacing the JVM's own NullPointerException with no
   * op attribution. Previously a null array escaped as the raw NPE. The
   * message keeps the family id and the {@code physical slot arity}
   * marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "addrcopy ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder (W193-02): a negative or past-limit slot
   * value names no allocated method local, so it refuses with the op, the
   * lane, and the saw value instead of emitting a corrupt classfile far
   * from the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame). Negative copy
   * lengths and span overruns stay refused at runtime inside {@code
   * AddrCopyOps.copyImpl} (negative length, overflow-checked length,
   * end-exact/past-end span gates); the emitter pins the exact {@code
   * copy}/{@code copyNonOverlapping} entry targets so that audit stays
   * bound.
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "addrcopy ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /*
   * Note [W292 AddrCopy specialized (3,0) wrapper]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Both registered rows share the single physical shape (3,0), so the
   * wrapper is specialized to it: the emit hot path pays the null and
   * arity gates plus three inline slot compares, with no want-shape
   * branch, no generic slot scan, and no helper call (w292-e10). Refusal
   * texts are byte-identical to the generic wrapper (same refuse*
   * builders, same (3,0) want shape), and valid calls delegate unchanged.
   */
  private static Primops.Emitter checked3(String op, Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "addrcopy ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, 3, 0);
      }
      if (a.length != 3 || r.length != 0) {
        throw refuseArity(op, a.length, r.length, 3, 0);
      }
      if (a[0] < 0 || a[0] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", 0, a[0]);
      }
      if (a[1] < 0 || a[1] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", 1, a[1]);
      }
      if (a[2] < 0 || a[2] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", 2, a[2]);
      }
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // copyAddrToAddr#: Addr# -> Addr# -> Int# -> State# RealWorld -> State# RealWorld
    // W288: explicit per-row emitters (no factory hop at
    // registration); emitted bytes are the three loads plus the one
    // frozen invokestatic, unchanged. Zero-length copies deliberately
    // keep routing through AddrCopyOps: copyImpl validates carrier
    // profiles, closure, spans and checked length BEFORE its zero
    // return, so an emitter-side zero skip (the copyAddrToByteArray#
    // flag-gated RTS lane) would drop those refusals here. Each row
    // keeps its own name in the arity refusal.
    out.put("copyAddrToAddr#", checked3("copyAddrToAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.lload(a[2]);
      cb.invokestatic(CD_OPS, "copy", MT_COPY);
    }));
    // copyAddrToAddrNonOverlapping#: same shape, disjoint-spans promise (unchecked).
    out.put("copyAddrToAddrNonOverlapping#",
        checked3("copyAddrToAddrNonOverlapping#", (cb, a, r) -> {
          cb.aload(a[0]);
          cb.aload(a[1]);
          cb.lload(a[2]);
          cb.invokestatic(CD_OPS, "copyNonOverlapping", MT_COPY);
        }));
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
