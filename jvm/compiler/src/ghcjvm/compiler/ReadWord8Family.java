// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code readword8} family (PRIMOP-FAM-READWORD8, post-S2b): the {@code
 * readWord8OffAddr#} plain emitter. {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/readword8.json}.
 *
 * <p>Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): the
 * reference-lane operand is the {@code Addr} object, the word lane the
 * element index, and the {@code Word8#} result rides the word lane (long
 * slot, like {@code readWord8Array#}). Word8 width is 1, so the element
 * index is the byte offset (no scaling) and the read delegates to the
 * shared 1-byte native path {@code Addr.readInt8Off}; the emitter
 * zero-extends ({@code & 0xFF}) into the word lane. Pure addresses
 * refuse inside {@code Addr.readInt8Off} (target-defined); static
 * regions are served there as immutable readonly loads (H2b fix), so
 * this emitter needs no static branch and its behavior is unchanged.
 * {@code jvm/rts/src} is owned elsewhere; this note tracks the
 * delegation contract only.
 */
public final class ReadWord8Family implements PrimopFamilySpi {
  @Override
  public String id() {
    return "readword8";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  /** PRIMOP-FAM-READWORD8: the {@code Addr} carrier for OffAddr emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_READ_INT8 =
      MethodTypeDesc.of(CD_byte, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // readWord8OffAddr#: Addr# -> Int# -> State# s -> (# State# s, Word8# #)
    // (saturated shape (3, 2); the State# positions are zero-width and elided
    // from the slot arrays). The invokevirtual leaves the sign-extended byte
    // as an int; sipush+iand zero-extends to the Word8# value, i2l widens to
    // the word lane.
    out.put("readWord8OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_ADDR_READ_INT8);
      cb.sipush(0xFF);
      cb.iand();
      cb.i2l();
      cb.lstore(r[0]);
    });
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }
}
