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
 *
 * <p>B3 intword slice: the read/write row tables below are {@code static
 * final} (zero per-emit collection allocation); the registries are static
 * instances; and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class ByteArrayPointerFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "bytearraypointer";
  }

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayPointerOps");
  private static final ClassDesc CD_OBJ = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_READ =
      MethodTypeDesc.of(CD_ADDR, CD_OBJ, CD_long);
  private static final MethodTypeDesc MT_WRITE =
      MethodTypeDesc.of(CD_void, CD_OBJ, CD_long, CD_ADDR);

  /** B3 pointer row tables: element-load rows (carrier, index) -> Addr. */
  private static final String[][] READ_ROWS = {
    {"indexAddrArray#", "indexAddrArray"},
    {"readAddrArray#", "readAddrArray"},
    {"indexWord8ArrayAsAddr#", "indexWord8ArrayAsAddr"},
    {"readWord8ArrayAsAddr#", "readWord8ArrayAsAddr"},
  };

  /** B3 pointer row tables: raw-word store rows (carrier, index, addr). */
  private static final String[][] WRITE_ROWS = {
    {"writeAddrArray#", "writeAddrArray"},
    {"writeWord8ArrayAsAddr#", "writeWord8ArrayAsAddr"},
  };

  /**
   * B3 cold arity-refusal builder shared by all pointer lanes (no per-name
   * duplication). The {@code checked} guard keeps only the length tests
   * plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. The assembly uses {@code
   * .concat} chains, never {@code +}: zero {@code invokedynamic} in the
   * checked helpers (ArrayFamily precedent). Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bytearraypointer ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // B3: one shared load shape over READ_ROWS; each row keeps its own
    // checked wrapper (immutable- vs mutable-contents paths refuse each
    // other's carrier). Physical slots: (carrier, index) -> addr.
    for (String[] row : READ_ROWS) {
      String name = row[0];
      String entry = row[1];
      out.put(name, checked(name, 2, 1, readEmitter(entry)));
    }
    // B3: one shared store shape over WRITE_ROWS. Physical slots:
    // (carrier, index, addr), no result slot (State# is zero-width).
    for (String[] row : WRITE_ROWS) {
      String name = row[0];
      String entry = row[1];
      out.put(name, checked(name, 3, 0, writeEmitter(entry)));
    }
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
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
