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
 * The {@code bytearraypointer} family (Goal 0024 Q2 memory/pointer lane, L2b):
 * 6 bytearray-carrier Addr-target pointer ops on the frozen F-A2-BA
 * source-scoped trusted-cell contract. Pinned-table evidence: {@code
 * primops/generated/table.tsv} rows {@code IndexByteArrayOp_Addr} (395),
 * {@code IndexByteArrayOp_Word8AsAddr} (411), {@code ReadByteArrayOp_Addr}
 * (425), {@code ReadByteArrayOp_Word8AsAddr} (441), {@code
 * WriteByteArrayOp_Addr} (455), {@code WriteByteArrayOp_Word8AsAddr} (471).
 * Claims: {@code primops/families/bytearraypointer.json}. {@code Primops}
 * keeps the Spec shapes (coordinator wires at READY).
 *
 * <p>Per-name emitter paths (all single-block, no control effect, no park):
 *
 * <ul>
 *   <li>{@code indexAddrArray#} {@code (2,1,[UNLIFTED,INT],[ADDR])} and
 *   {@code readAddrArray#} {@code (3,2,[UNLIFTED,INT,VOID],[VOID,ADDR])}:
 *   element reads — {@code invokestatic
 *   ByteArrayPointerOps.indexAddrArray/readAddrArray(Object;J)LAddr;}.
 *   Unlike the L2a F-P1 shared load, index and read are distinct emitters:
 *   the index form resolves frozen pinned carriers while the read form
 *   resolves mutable pinned carriers, and each refuses the other's carrier
 *   through the validated contents path.</li>
 *   <li>{@code indexWord8ArrayAsAddr#} {@code (2,1,[UNLIFTED,INT],[ADDR])}
 *   and {@code readWord8ArrayAsAddr#} {@code
 *   (3,2,[UNLIFTED,INT,VOID],[VOID,ADDR])}: byte-offset views — {@code
 *   invokestatic
 *   ByteArrayPointerOps.indexWord8ArrayAsAddr/readWord8ArrayAsAddr(Object;J)LAddr;},
 *   which delegate to the same F-A2 load on 8-aligned offsets and loudly
 *   refuse unaligned offsets (target-defined restriction of the frozen
 *   contract, as in L2a).</li>
 *   <li>{@code writeAddrArray#} and {@code writeWord8ArrayAsAddr#} {@code
 *   (4,1,[UNLIFTED,INT,ADDR,VOID],[VOID])}: raw-word stores — {@code
 *   invokestatic
 *   ByteArrayPointerOps.writeAddrArray/writeWord8ArrayAsAddr(Object;J,LAddr;)V},
 *   which store the value's machine word through the existing {@code
 *   Addr.writeInt64Off/writeInt64OffAt} primitives, so a later F-A2 load
 *   stale-refuses honestly unless the trusted producer registered the
 *   cell.</li>
 * </ul>
 */
public final class ByteArrayPointerFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "bytearraypointer";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayPointerOps");
  private static final ClassDesc CD_OBJ = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_READ =
      MethodTypeDesc.of(CD_ADDR, CD_OBJ, CD_long);
  private static final MethodTypeDesc MT_WRITE =
      MethodTypeDesc.of(CD_void, CD_OBJ, CD_long, CD_ADDR);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // indexAddrArray#: ByteArray# -> Int# -> Addr# (2, 1); frozen pinned
    // carrier, resolved through the immutable-contents path.
    out.put("indexAddrArray#", readEmitter("indexAddrArray"));
    // readAddrArray#: MutableByteArray# s -> Int# -> State# s -> Addr#
    // (3, 2); mutable pinned carrier, resolved through the
    // mutable-contents path.
    out.put("readAddrArray#", readEmitter("readAddrArray"));
    // indexWord8ArrayAsAddr#: byte-offset view over a frozen pinned
    // carrier; aligned-only delegation, unaligned offsets refuse.
    out.put("indexWord8ArrayAsAddr#", readEmitter("indexWord8ArrayAsAddr"));
    // readWord8ArrayAsAddr#: byte-offset view over a mutable pinned
    // carrier; aligned-only delegation, unaligned offsets refuse.
    out.put("readWord8ArrayAsAddr#", readEmitter("readWord8ArrayAsAddr"));
    // writeAddrArray#: MutableByteArray# s -> Int# -> Addr# -> State# s ->
    // State# s (4, 1); raw-word store at base + index*8.
    out.put("writeAddrArray#", writeEmitter("writeAddrArray"));
    // writeWord8ArrayAsAddr#: raw-word store at base + byteOffset.
    out.put("writeWord8ArrayAsAddr#", writeEmitter("writeWord8ArrayAsAddr"));
    return Map.copyOf(out);
  }

  /**
   * Shared (carrier, index) pointer-load lowering. Each row keeps its own
   * emitter instance (immutable- vs mutable-contents paths refuse each
   * other's carrier). B3 table-driven shape; exact RTS targets kept.
   */
  private static Primops.Emitter readEmitter(String method) {
    return (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_OPS, method, MT_READ);
      cb.astore(r[0]);
    };
  }

  /**
   * Shared (carrier, index, address) pointer-store lowering. B3
   * table-driven shape; exact RTS targets kept.
   */
  private static Primops.Emitter writeEmitter(String method) {
    return (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_OPS, method, MT_WRITE);
    };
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
