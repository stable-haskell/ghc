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
 * The {@code offaddrpointer} family (Goal 0024 Q2 memory/pointer lane, L2a):
 * 5 offaddr-carrier Addr-target pointer ops on the frozen F-A2
 * source-scoped trusted-cell contract plus the 2 pure Addr/Int coercions.
 * Pinned-table evidence: {@code primops/generated/table.tsv} rows {@code
 * AddrToIntOp} (508), {@code IntToAddrOp} (509), {@code
 * IndexOffAddrOp_Addr} (520), {@code IndexOffAddrOp_Word8AsAddr} (536),
 * {@code ReadOffAddrOp_Word8AsAddr} (566), {@code WriteOffAddrOp_Addr}
 * (580), {@code WriteOffAddrOp_Word8AsAddr} (596). Claims: {@code
 * primops/families/offaddrpointer.json}. {@code Primops} keeps the Spec
 * shapes (coordinator wires at READY); {@code readAddrOffAddr#} (row 550)
 * is coordinator-owned registration, not this family.
 *
 * <p>Per-name emitter paths (all single-block, no control effect, no park):
 *
 * <ul>
 *   <li>{@code indexAddrOffAddr#} {@code (2,1,[ADDR,INT],[ADDR])}: pure
 *   element read, the F-P1 same load as the stateful sibling — {@code
 *   invokevirtual Addr.readAddrOff(J)LAddr;} (volatile acquire before the
 *   raw load, zero rule, registered-bits equality).</li>
 *   <li>{@code readWord8OffAddrAsAddr#} {@code (3,2,[ADDR,INT,VOID],
 *   [VOID,ADDR])} and {@code indexWord8OffAddrAsAddr#} {@code
 *   (2,1,[ADDR,INT],[ADDR])}: byte-offset views — {@code invokestatic
 *   OffAddrPointerOps.readAddrOffAt(LAddr;J)LAddr;}, which delegates to
 *   the same F-A2 load on 8-aligned offsets and loudly refuses unaligned
 *   offsets (target-defined restriction of the frozen contract).</li>
 *   <li>{@code writeAddrOffAddr#} and {@code writeWord8OffAddrAsAddr#}
 *   {@code (4,1,[ADDR,INT,ADDR,VOID],[VOID])}: raw-word stores — {@code
 *   invokestatic OffAddrPointerOps.writeAddrOff/writeAddrOffAt}, which
 *   store the value's machine word through the existing {@code
 *   Addr.writeInt64Off/writeInt64OffAt} primitives, so a later F-A2 load
 *   stale-refuses honestly unless the trusted producer registered the
 *   cell.</li>
 *   <li>{@code addr2Int#} {@code (1,1,[ADDR],[INT])}: bit-preserving
 *   coercion with no RTS call — {@code checkcast Addr} + {@code getfield
 *   Addr.token J}. Yields the identity token exactly; for native/static
 *   addresses that token is the relocation-independent offset, not a
 *   machine address (target-defined; the machine word needs a call this
 *   emitter deliberately omits).</li>
 *   <li>{@code int2Addr#} {@code (1,1,[INT],[ADDR])}: bit-preserving
 *   coercion — {@code invokestatic Addr.pure(J)LAddr;} (existing pure
 *   factory only; no trusted-cell call). Every long maps to the pure
 *   token with identical bits.</li>
 * </ul>
 */
public final class OffAddrPointerFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "offaddrpointer";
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
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.OffAddrPointerOps");
  private static final MethodTypeDesc MT_READ_ADDR =
      MethodTypeDesc.of(CD_ADDR, CD_long);
  private static final MethodTypeDesc MT_READ_AT =
      MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_long);
  private static final MethodTypeDesc MT_WRITE =
      MethodTypeDesc.of(CD_void, CD_ADDR, CD_long, CD_ADDR);
  private static final MethodTypeDesc MT_PURE =
      MethodTypeDesc.of(CD_ADDR, CD_long);

  /**
   * B3 cold arity-refusal builder shared by all offaddrpointer lanes (see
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
        "offaddrpointer " + op + " emitter physical slot arity: saw ("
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
   * Shared (address, index, address) raw-word store lowering over the
   * frozen pointer ops. The element and byte-offset rows differ only in
   * the entry name; each row keeps its own checked instance. B3
   * table-driven shape; exact RTS targets kept.
   */
  private static Primops.Emitter writeEmitter(String method) {
    return checked("write:" + method, 3, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_OPS, method, MT_WRITE);
    });
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // indexAddrOffAddr#: Addr# -> Int# -> Addr# (2, 1); F-P1 same F-A2 load
    // as the stateful element sibling.
    Primops.Emitter elemIndex = checked("read:elem-addr", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readAddrOff", MT_READ_ADDR);
      cb.astore(r[0]);
    });
    // readWord8OffAddrAsAddr# / indexWord8OffAddrAsAddr#: byte-offset views
    // (F-P1: index issues the same load as read).
    Primops.Emitter atRead = checked("read:at-addr", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokestatic(CD_OPS, "readAddrOffAt", MT_READ_AT);
      cb.astore(r[0]);
    });
    // addr2Int#: Addr# -> Int# (1, 1); bit-preserving token read, no call.
    Primops.Emitter addr2Int = checked("coerce:addr2int", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.getfield(CD_ADDR, "token", CD_long);
      cb.lstore(r[0]);
    });
    // int2Addr#: Int# -> Addr# (1, 1); bit-preserving pure token factory.
    Primops.Emitter int2Addr = checked("coerce:int2addr", 1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_ADDR, "pure", MT_PURE);
      cb.astore(r[0]);
    });
    out.put("indexAddrOffAddr#", elemIndex);
    out.put("writeAddrOffAddr#", writeEmitter("writeAddrOff"));
    out.put("indexWord8OffAddrAsAddr#", atRead);
    out.put("readWord8OffAddrAsAddr#", atRead);
    out.put("writeWord8OffAddrAsAddr#", writeEmitter("writeAddrOffAt"));
    out.put("addr2Int#", addr2Int);
    out.put("int2Addr#", int2Addr);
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
