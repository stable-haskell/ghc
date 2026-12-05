// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_void;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_byte;

/**
 * W13-3 2-lane {@code (Object owner, long offset)} {@code Addr#} ABI lowering
 * helpers (ADR 0012 §3 companion, integration-owned wiring).
 *
 * <p>Codegen keeps owning all emission decisions; this class only packages the
 * reusable fragments so the 10-line {@code Codegen.java} hook (deferred to
 * integration to keep W13-2/W13-3 disjoint) can:
 *
 * <ul>
 *   <li>emit {@code b<N>$addr2} unboxed workers for {@code Rep.ADDR}-bearing
 *       functions (owner in a ref local, offset in a word local, extra words
 *       after), and
 *   <li>emit unboxed call sites via {@code Code#runDirectAddr*}/{@code
 *       Info#invokeDirectAddr*} plus unboxed returns via
 *       {@code Fiber#produceUnboxedAddrReturn}.
 * </ul>
 *
 * <p>Standard boxed {@code b<N>} / {@code Info} entrypoints keep working for
 * Pap and boot-archive callers (zero boot-archive breakage): the unboxed
 * worker is additive, and reboxing goes through {@link ghcjvm.rts.Addr#box}.
 */
public final class AddrAbiLowering {
  private AddrAbiLowering() {}

  /**
   * B3 hoisted worker-name suffix: one shared constant instead of a fresh
   * literal reference at every unboxed-worker naming site. Every
   * {@code emit*} method below stays a straight-line single-block fragment
   * (loads plus one call) under the C2 325 B inline budget; the only
   * allocation-bearing step (worker-name construction) is outlined in
   * {@link #addr2WorkerName}.
   */
  private static final String ADDR2_SUFFIX = "$addr2";

  static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");

  /** (Object owner, long offset) -> Addr reboxing. */
  static final MethodTypeDesc MT_BOX =
      MethodTypeDesc.of(CD_ADDR, CD_OBJECT, CD_long);
  /** Unboxed plus: (Object, long, long) -> long. */
  static final MethodTypeDesc MT_PLUS2 =
      MethodTypeDesc.of(CD_long, CD_OBJECT, CD_long, CD_long);
  /** Unboxed minus/eq/lt/le/gt/ge: (Object, long, Object, long) -> long/boolean. */
  static final MethodTypeDesc MT_MINUS2 =
      MethodTypeDesc.of(CD_long, CD_OBJECT, CD_long, CD_OBJECT, CD_long);
  static final MethodTypeDesc MT_EQ2 =
      MethodTypeDesc.of(CD_boolean, CD_OBJECT, CD_long, CD_OBJECT, CD_long);
  /** Unboxed rem: (Object, long, long) -> long. */
  static final MethodTypeDesc MT_REM2 =
      MethodTypeDesc.of(CD_long, CD_OBJECT, CD_long, CD_long);
  /** Unboxed byte read: (Object, long, long) -> byte. */
  static final MethodTypeDesc MT_READ8_2 =
      MethodTypeDesc.of(CD_byte, CD_OBJECT, CD_long, CD_long);
  /** Unboxed byte write: (Object, long, long, byte) -> void. */
  static final MethodTypeDesc MT_WRITE8_2 =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_long, CD_long, CD_byte);
  /** Unboxed 32-bit read: (Object, long, long) -> long. */
  static final MethodTypeDesc MT_READ32_2 =
      MethodTypeDesc.of(CD_long, CD_OBJECT, CD_long, CD_long);
  /** Unboxed 32-bit write: (Object, long, long, long) -> void. */
  static final MethodTypeDesc MT_WRITE32_2 =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_long, CD_long, CD_long);
  /** Unboxed 64-bit read: (Object, long, long) -> long. */
  static final MethodTypeDesc MT_READ64_2 =
      MethodTypeDesc.of(CD_long, CD_OBJECT, CD_long, CD_long);
  /** Unboxed 64-bit write: (Object, long, long, long) -> void. */
  static final MethodTypeDesc MT_WRITE64_2 =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_long, CD_long, CD_long);
  /** Fiber unboxed return produce: (Object, long) -> void. */
  static final MethodTypeDesc MT_PRODUCE_ADDR =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_long);
  /** Code 2-lane direct entries. */
  static final MethodTypeDesc MT_RUN_ADDR_W1 = MethodTypeDesc.of(
      CD_int, CD_int, CD_FIBER, CD_OBJECT, CD_long, CD_long);
  static final MethodTypeDesc MT_RUN_ADDR2_W1 = MethodTypeDesc.of(
      CD_int,
      CD_int,
      CD_FIBER,
      CD_OBJECT,
      CD_long,
      CD_OBJECT,
      CD_long,
      CD_long);

  /**
   * Whether a rep list is exactly one {@code Rep.ADDR} (an unboxable
   * {@code Addr#} value position). The caller supplies the already-resolved
   * rep; no JSTG decoding happens here.
   */
  public static boolean isSingleAddr(boolean isAddrRep) {
    return isAddrRep;
  }

  /**
   * Unboxed worker suffix for block {@code N}: {@code "b<N>$addr2"}.
   * The worker takes {@code (Fiber f, Object owner, long offset, ...words)}
   * and returns the dispatcher status int.
   */
  public static String addr2WorkerName(int label) {
    return "b" + label + ADDR2_SUFFIX;
  }

  /**
   * Unbox a boxed {@code Addr} local into {@code (owner, offset)} lanes.
   * Stack: [...] -> [owner: Object, offset: long]. The boxed local stays
   * live for the caller to drop; no allocation, one local read plus two
   * field reads (the reference is duplicated on the stack instead of being
   * reloaded from the local).
   *
   * @param addrSlot ref local holding the boxed {@code Addr}
   */
  public static void emitUnboxAddr(CodeBuilder cb, int addrSlot) {
    cb.aload(addrSlot);
    cb.dup();
    cb.getfield(CD_ADDR, "owner", CD_OBJECT);
    cb.swap();
    cb.getfield(CD_ADDR, "token", CD_long);
  }

  /**
   * Rebox {@code (owner: Object, offset: long)} on the stack into a boxed
   * {@code Addr} via {@code Addr.box} (singleton fast path for null/pure).
   * Stack: [owner, offset] -> [Addr].
   */
  public static void emitBoxAddr(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "box", MT_BOX);
  }

  /**
   * Emit an unboxed {@code plusAddr#} over lanes already on the stack as
   * {@code [owner: Object, base: long, delta: long]}.
   * Stack: [owner, base, delta] -> [newOffset: long] (owner unchanged).
   */
  public static void emitPlusAddr2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "plusAddr", MT_PLUS2);
  }

  /**
   * Emit an unboxed {@code minusAddr#} over lanes on the stack as
   * {@code [o1, t1, o2, t2]}. Stack: [...] -> [diff: long].
   */
  public static void emitMinusAddr2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "minusAddr", MT_MINUS2);
  }

  /**
   * Emit an unboxed {@code eqAddr#} over lanes on the stack as
   * {@code [o1, t1, o2, t2]}. Stack: [...] -> [boolean int].
   */
  public static void emitEqAddr2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "eqAddr", MT_EQ2);
  }

  /**
   * Emit an unboxed {@code readInt8OffAddr#} over lanes on the stack as
   * {@code [owner, base, idx]}. Stack: [...] -> [byte].
   */
  public static void emitReadInt8Off2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "readInt8Off", MT_READ8_2);
  }

  /**
   * Emit an unboxed {@code writeInt8OffAddr#} over lanes on the stack as
   * {@code [owner, base, idx, value: byte]}. Stack: [...] -> [].
   */
  public static void emitWriteInt8Off2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "writeInt8Off", MT_WRITE8_2);
  }

  /**
   * Emit an unboxed 32-bit {@code readInt32OffAddr#} over lanes on the stack
   * as {@code [owner, base, offset]}. Stack: [...] -> [long].
   */
  public static void emitReadInt32Off2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "readInt32Off", MT_READ32_2);
  }

  /**
   * Emit an unboxed 32-bit store over lanes on the stack as
   * {@code [owner, base, offset, value: long]}. Stack: [...] -> [].
   */
  public static void emitWriteInt32Off2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "writeInt32Off", MT_WRITE32_2);
  }

  /**
   * Emit an unboxed 64-bit load over lanes on the stack as
   * {@code [owner, base, offset]}. Stack: [...] -> [long].
   */
  public static void emitReadInt64Off2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "readInt64OffAt", MT_READ64_2);
  }

  /**
   * Emit an unboxed 64-bit store over lanes on the stack as
   * {@code [owner, base, offset, value: long]}. Stack: [...] -> [].
   */
  public static void emitWriteInt64Off2(CodeBuilder cb) {
    cb.invokestatic(CD_ADDR, "writeInt64OffAt", MT_WRITE64_2);
  }

  /**
   * Emit an unboxed {@code Addr#} return: fiber on stack plus
   * {@code (owner, offset)} lanes. Stack: [fiber, owner, offset] -> [].
   * Stages into {@code f.r[0]}/{@code f.w[0]} plus the scratch triple.
   */
  public static void emitProduceUnboxedAddrReturn(CodeBuilder cb) {
    cb.invokevirtual(CD_FIBER, "produceUnboxedAddrReturn", MT_PRODUCE_ADDR);
  }

  /**
   * Descriptor helper for the {@code (Addr#, Int#)} direct entry:
   * {@code (int, Fiber, Object, long, long) -> int}.
   */
  public static MethodTypeDesc directAddrW1Type() {
    return MT_RUN_ADDR_W1;
  }

  /**
   * Descriptor helper for the {@code (Addr#, Addr#, Int#)} direct entry:
   * {@code (int, Fiber, Object, long, Object, long, long) -> int}.
   */
  public static MethodTypeDesc directAddr2W1Type() {
    return MT_RUN_ADDR2_W1;
  }
}
