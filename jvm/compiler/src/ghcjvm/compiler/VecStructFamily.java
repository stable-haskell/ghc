// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.classfile.TypeKind;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Five pinned SIMD struct templates expanded to 150 exact external names.
 *
 * <p>The logical vector rep remains {@code vec:N:E}; its physical lane is one
 * object reference per vector operand and result (F-VEC-REF-001). Scalar
 * lanes (broadcast/pack elements, insert scalar, shuffle indices, unpack
 * results) are word-lane {@code long} locals in canonical raw form: integer
 * lanes truncated to {@code elemBits} then sign/zero-extended, Float lanes
 * raw binary32 bits zero-extended, Double lanes raw binary64 bits. These
 * emitters perform no numeric conversion; canonicalization lives in {@code
 * ghcjvm.rts.VecCarrier} behind {@code ghcjvm.rts.VecStructOps}.
 *
 * <p>Unboxed tuples flatten to N slot positions (the frozen multi-result
 * precedent): {@code pack} takes N word-lane args, {@code unpack} yields N
 * word-lane results, {@code shuffle} takes 2 vector refs plus N
 * {@code Int#} word lanes. Emitter slot contracts (non-void positions):
 * broadcast {@code (1,[W],[V])}, pack {@code (N,[W*N],[V])}, unpack
 * {@code (1,[V],[W*N])}, insert {@code (3,[V,W,W],[V])}, shuffle
 * {@code (2+N,[V,V,W*N],[V])}. Intended Specs add exact reps (scalar
 * reps per element, {@code vec:N:E} on vector lanes, no State#/VOID
 * position): broadcast {@code (1,1)}, pack {@code (N,1)}, unpack
 * {@code (1,N)}, insert {@code (3,1)}, shuffle {@code (2+N,1)}; Spec
 * generation and registration are owned by integration.
 *
 * <p>Each emitter supplies its expected immutable carrier Kind to the
 * runtime, so a mismatched vector cannot reach lane arithmetic. Index
 * lanes narrow with {@code Math.toIntExact} (AR-7/AS-6: never a silent
 * {@code l2i}); the helper bounds-checks the int. This family introduces
 * no Handler, control effect, park, RTS safe point, or ENTER: one bounded
 * synchronous helper call per emission ({@code unpack} issues one pure
 * lane read per result lane, temp-free). Vendor {@code CanFail} metadata
 * (insert/shuffle) is retained in the pinned catalog. Template claims are
 * integrator-owned; shared Spec generation and registration are owned by
 * integration.
 *
 * <p>64-wide hold (explicit): these emitters are shape-parametric and emit
 * for all widths including N=64; Haskell-level 64-result transport and
 * 64-bank entry wiring are the integrator-owned 64 seam (current {@code
 * Abi.REGISTER_CAPACITY} is 32). No native-vector claim.
 */
public final class VecStructFamily implements PrimopFamilySpi {
  /**
   * B3-CODEGEN-SIMD-VEC: shared empty views plus prebuilt cold refusal
   * messages. The hot struct emitters keep only the slot-length tests
   * plus the throw; the five refusal messages live here as statics so
   * the cold builder performs no per-refusal string concatenation, and
   * the shared empty {@code handlers()}/{@code codegenOwned()}/
   * {@code controlEffects()} views remove per-call factory calls.
   * All messages stay byte-identical to the pre-slice inline throws.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> EMPTY_SET = Set.of();
  private static final String MSG_BROADCAST = "vector struct broadcast emitter physical slot arity";
  private static final String MSG_PACK = "vector struct pack emitter physical slot arity";
  private static final String MSG_UNPACK = "vector struct unpack emitter physical slot arity";
  private static final String MSG_INSERT = "vector struct insert emitter physical slot arity";
  private static final String MSG_SHUFFLE = "vector struct shuffle emitter physical slot arity";

  private static final ClassDesc CD_VEC = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.VecStructOps");
  private static final MethodTypeDesc MT_BROADCAST =
      MethodTypeDesc.of(CD_VEC, CD_KIND, CD_long);
  private static final MethodTypeDesc MT_PACK =
      MethodTypeDesc.of(CD_VEC, CD_KIND, CD_long.arrayType());
  private static final MethodTypeDesc MT_LANE =
      MethodTypeDesc.of(CD_long, CD_KIND, CD_VEC, CD_int);
  private static final MethodTypeDesc MT_INSERT =
      MethodTypeDesc.of(CD_VEC, CD_KIND, CD_VEC, CD_long, CD_int);
  private static final MethodTypeDesc MT_SHUFFLE =
      MethodTypeDesc.of(CD_VEC, CD_KIND, CD_VEC, CD_VEC, CD_int.arrayType());

  private record Shape(String element, int lanes, String kind) {}

  // Pinned ALL_VECTOR_TYPES, preserving its element spelling and width tiers.
  private static final Shape[] SHAPES = {
      new Shape("Int8", 16, "I8x16"), new Shape("Int16", 8, "I16x8"),
      new Shape("Int32", 4, "I32x4"), new Shape("Int64", 2, "I64x2"),
      new Shape("Int8", 32, "I8x32"), new Shape("Int16", 16, "I16x16"),
      new Shape("Int32", 8, "I32x8"), new Shape("Int64", 4, "I64x4"),
      new Shape("Int8", 64, "I8x64"), new Shape("Int16", 32, "I16x32"),
      new Shape("Int32", 16, "I32x16"), new Shape("Int64", 8, "I64x8"),
      new Shape("Word8", 16, "W8x16"), new Shape("Word16", 8, "W16x8"),
      new Shape("Word32", 4, "W32x4"), new Shape("Word64", 2, "W64x2"),
      new Shape("Word8", 32, "W8x32"), new Shape("Word16", 16, "W16x16"),
      new Shape("Word32", 8, "W32x8"), new Shape("Word64", 4, "W64x4"),
      new Shape("Word8", 64, "W8x64"), new Shape("Word16", 32, "W16x32"),
      new Shape("Word32", 16, "W32x16"), new Shape("Word64", 8, "W64x8"),
      new Shape("Float", 4, "F32x4"), new Shape("Double", 2, "F64x2"),
      new Shape("Float", 8, "F32x8"), new Shape("Double", 4, "F64x4"),
      new Shape("Float", 16, "F32x16"), new Shape("Double", 8, "F64x8")
  };

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (Shape shape : SHAPES) {
      String vector = shape.element() + "X" + shape.lanes();
      out.put("broadcast" + vector + "#",
          broadcastEmitter("broadcast" + vector + "#", shape.kind()));
      out.put("pack" + vector + "#",
          packEmitter("pack" + vector + "#", shape.kind(), shape.lanes()));
      out.put("unpack" + vector + "#",
          unpackEmitter("unpack" + vector + "#", shape.kind(), shape.lanes()));
      out.put("insert" + vector + "#",
          insertEmitter("insert" + vector + "#", shape.kind()));
      out.put("shuffle" + vector + "#",
          shuffleEmitter("shuffle" + vector + "#", shape.kind(), shape.lanes()));
    }
    return Map.copyOf(out);
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal: a null {@code CodeBuilder} refuses with
   * an attributed {@code IllegalArgumentException} naming the op instead
   * of escaping as a raw {@code NullPointerException} inside the classfile
   * API. Outlined so hot entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "vecstruct ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site.
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "vecstruct ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] args, int[] results) {
    for (int i = 0; i < args.length; i++) {
      if (args[i] < 0 || args[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, args[i]);
      }
    }
    for (int i = 0; i < results.length; i++) {
      if (results[i] < 0 || results[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, results[i]);
      }
    }
  }

  /**
   * B3: cold arity-refusal builder shared by all five struct emitters
   * (no per-width duplication). Each hot emitter keeps only the
   * slot-count tests plus the throw; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. The template marker
   * leads the message (pinned by the PerfCodegenSimdVecB3Check arity
   * legs); the op follows so the refusal names the exact external
   * primop.
   */
  private static IllegalArgumentException refuseArity(String op, String verb,
      int args, int results, int wantArgs, int wantResults) {
    String template = switch (verb) {
      case "broadcast" -> MSG_BROADCAST;
      case "pack" -> MSG_PACK;
      case "unpack" -> MSG_UNPACK;
      case "insert" -> MSG_INSERT;
      case "shuffle" -> MSG_SHUFFLE;
      default -> "vector struct ".concat(verb).concat(" emitter physical slot arity");
    };
    return new IllegalArgumentException(
        template.concat(": ").concat(op).concat(" saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The arity gate runs ahead of the null-builder
   * gate on the null-hostile counts (a null side saws -1, never 0, so it
   * cannot alias a valid shape), keeping the template-attributed arity
   * diagnostic on every off-arity shape; a null builder with valid shapes
   * refuses with the op-naming null-builder diagnostic. An exact-arity,
   * in-bounds shape delegates unchanged, so valid arities emit
   * byte-identical bodies.
   */
  private static Primops.Emitter checked(String op, String verb, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "vecstruct emitter op must not be null");
    Objects.requireNonNull(body,
        "vecstruct ".concat(op).concat(" emitter body must not be null"));
    return (cb, args, results) -> {
      int sawArgs = slotCount(args);
      int sawResults = slotCount(results);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, verb, sawArgs, sawResults, wantArgs, wantResults);
      }
      if (cb == null) {
        throw refuseBuilder(op);
      }
      checkSlots(op, args, results);
      body.emit(cb, args, results);
    };
  }

  private static Primops.Emitter broadcastEmitter(String op, String kind) {
    return checked(op, "broadcast", 1, 1, (cb, args, results) -> {
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.lload(args[0]);
      cb.invokestatic(CD_OPS, "broadcast", MT_BROADCAST);
      cb.astore(results[0]);
    });
  }

  private static Primops.Emitter packEmitter(String op, String kind, int lanes) {
    return checked(op, "pack", lanes, 1, (cb, args, results) -> {
      cb.getstatic(CD_KIND, kind, CD_KIND);
      // B3: canonical short-int pushes (iconst/bipush/sipush) instead of
      // constant-pool ldc for lane indices and the array size: bit-identical
      // values with fewer pool entries and smaller straight-line bodies
      // (see EmitterSupport.pushInt; no call/branch/getstatic counts move).
      EmitterSupport.pushInt(cb, lanes);
      cb.newarray(TypeKind.LONG);
      for (int i = 0; i < lanes; i++) {
        cb.dup();
        EmitterSupport.pushInt(cb, i);
        cb.lload(args[i]);
        cb.lastore();
      }
      cb.invokestatic(CD_OPS, "pack", MT_PACK);
      cb.astore(results[0]);
    });
  }

  private static Primops.Emitter unpackEmitter(String op, String kind, int lanes) {
    return checked(op, "unpack", 1, lanes, (cb, args, results) -> {
      for (int i = 0; i < lanes; i++) {
        cb.getstatic(CD_KIND, kind, CD_KIND);
        cb.aload(args[0]);
        cb.checkcast(CD_VEC);
        // B3: canonical short-int lane index (see packEmitter).
        EmitterSupport.pushInt(cb, i);
        cb.invokestatic(CD_OPS, "lane", MT_LANE);
        cb.lstore(results[i]);
      }
    });
  }

  private static Primops.Emitter insertEmitter(String op, String kind) {
    return checked(op, "insert", 3, 1, (cb, args, results) -> {
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.aload(args[0]);
      cb.checkcast(CD_VEC);
      cb.lload(args[1]);
      EmitterSupport.emitExactInt(cb, args[2]);
      cb.invokestatic(CD_OPS, "insert", MT_INSERT);
      cb.astore(results[0]);
    });
  }

  private static Primops.Emitter shuffleEmitter(String op, String kind, int lanes) {
    return checked(op, "shuffle", 2 + lanes, 1, (cb, args, results) -> {
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.aload(args[0]);
      cb.checkcast(CD_VEC);
      cb.aload(args[1]);
      cb.checkcast(CD_VEC);
      // B3: canonical short-int pushes (see packEmitter).
      EmitterSupport.pushInt(cb, lanes);
      cb.newarray(TypeKind.INT);
      for (int i = 0; i < lanes; i++) {
        cb.dup();
        EmitterSupport.pushInt(cb, i);
        EmitterSupport.emitExactInt(cb, args[2 + i]);
        cb.iastore();
      }
      cb.invokestatic(CD_OPS, "shuffle", MT_SHUFFLE);
      cb.astore(results[0]);
    });
  }

  @Override public String id() { return "vecstruct"; }
  @Override public Map<String, Handler> handlers() { return EMPTY_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return EMPTY_SET; }
  @Override public Set<String> controlEffects() { return EMPTY_SET; }
}
