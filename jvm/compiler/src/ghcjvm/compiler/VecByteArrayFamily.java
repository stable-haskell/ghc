// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * Six pinned ByteArray vector templates expanded to 180 exact external names.
 *
 * <p>The logical vector rep remains {@code vec:N:E}; its physical lane is one
 * reference. State positions remain in Specs, but are erased from emitter
 * slot arrays. Each emitter supplies its expected immutable carrier Kind to
 * the runtime, including stores, so a mismatched vector cannot mutate bytes.
 * Floating lanes stay raw bits; these emitters perform no numeric conversion.
 *
 * <p>Ordinary indices scale by the full vector width; ArrayAs indices scale by
 * the matching scalar element width. The helper validates the complete vector
 * span. This family introduces no Addr operation, control effect or park.
 * Template claims are in {@code primops/families/vecbytearray.json}; shared
 * Spec generation and registration are owned by integration.
 */
public final class VecByteArrayFamily implements PrimopFamilySpi {
  /**
   * B3-CODEGEN-SIMD-VEC: shared verb table and empty views. The builder
   * previously allocated a fresh {@code {"index", "read", "write"}} array
   * per shape (30 allocations at map build); the single {@code VERBS}
   * static removes all of them with identical iteration order. Empty
   * {@code handlers()}/{@code codegenOwned()}/{@code controlEffects()}
   * views are shared statics as well.
   */
  private static final String[] VERBS = {"index", "read", "write"};
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> EMPTY_SET = Set.of();

  private static final ClassDesc CD_VEC = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.VecByteArrayOps");
  private static final MethodTypeDesc READ =
      MethodTypeDesc.of(CD_VEC, CD_Object, CD_long, CD_KIND);
  private static final MethodTypeDesc WRITE =
      MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_VEC, CD_KIND);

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
      for (String verb : VERBS) {
        boolean write = verb.equals("write");
        out.put(verb + vector + "Array#", emitter(verb + "Array", shape.kind(), write));
        out.put(verb + shape.element() + "ArrayAs" + vector + "#",
            emitter(verb + "ArrayAs", shape.kind(), write));
      }
    }
    return Map.copyOf(out);
  }

  /**
   * B3: cold arity-refusal builder. The hot emitter keeps only the two
   * length tests plus the throw; the {@code IllegalArgumentException}
   * construction (message, allocation, stack fill) lives here so every
   * hot entry stays well under the 325 B C2 inline budget. The message
   * is byte-identical to the pre-slice inline throw.
   */
  private static IllegalArgumentException refuseArity() {
    return new IllegalArgumentException("vector ByteArray emitter physical slot arity");
  }

  private static Primops.Emitter emitter(String helper, String kind, boolean write) {
    return (cb, args, results) -> {
      if (args.length != (write ? 3 : 2) || results.length != (write ? 0 : 1)) {
        throw refuseArity();
      }
      cb.aload(args[0]);
      cb.lload(args[1]);
      if (write) {
        cb.aload(args[2]);
        cb.checkcast(CD_VEC);
      }
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.invokestatic(CD_OPS, helper, write ? WRITE : READ);
      if (!write) {
        cb.astore(results[0]);
      }
    };
  }

  @Override public String id() { return "vecbytearray"; }
  @Override public Map<String, Handler> handlers() { return EMPTY_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return EMPTY_SET; }
  @Override public Set<String> controlEffects() { return EMPTY_SET; }
}
