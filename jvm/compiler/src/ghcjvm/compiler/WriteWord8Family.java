// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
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
    return Map.of();
  }

  /** WRITEWORD8: the {@code Addr} carrier for OffAddr emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_WRITE_INT8 =
      MethodTypeDesc.of(CD_void, CD_long, CD_byte);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // writeWord8OffAddr#: Addr# -> Int# -> Word8# -> State# s -> State# s
    // (saturated shape (4, 1); the State# positions are zero-width and elided
    // from the slot arrays).
    out.put("writeWord8OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.l2i();
      cb.i2b();
      cb.invokevirtual(CD_ADDR, "writeInt8Off", MT_ADDR_WRITE_INT8);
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
