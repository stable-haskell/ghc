// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_Object;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;

/**
 * W18-1 owner-relative heap {@code memchr} compiler intrinsic (W29AH: plus a
 * cross-space {@code memcmp} intrinsic for NoFib {@code shootout/k-nucleotide}
 * {@code entryMatches}).
 *
 * <p>Lowers {@code foreign import ccall unsafe "memchr"} (the shape
 * {@code Data.ByteString} uses for {@code elemIndex} / {@code breakByte} /
 * {@code spanByte} / {@code count}: one {@code Addr#} base, one
 * {@code Int32}/{@code Int}/{@code Word} needle, one {@code Word64} length, a
 * {@code State#} token, returning {@code Addr#}) directly to an inline
 * {@link ghcjvm.rts.MallocOps#memchrOffset} call. The lowering is 100%
 * owner-preserving and never pins, copies, or issues a C FFI downcall:
 *
 * <ul>
 *   <li>found at relative index {@code rel >= 0}: the result is simply
 *       {@code base.plus(rel)} — same owner, token advanced;</li>
 *   <li>not found ({@code rel < 0}, including the {@code len == 0} edge which
 *       answers {@code -1} without dereferencing): the result is
 *       {@code Addr.nullAddr()} (POSIX {@code memchr(p, c, 0) == NULL}).</li>
 * </ul>
 *
 * <p>The needle is masked with {@code & 0xFF} inside {@code memchrOffset},
 * exactly like C's {@code (unsigned char) c}. Every {@code Addr} space the
 * helper understands ({@code ByteArray}, {@code byte[]} static literals,
 * open {@code NativeSegment}s, boxed {@code Addr}s, raw PURE addresses)
 * flows through the one call with the base object as owner and a zero base
 * offset; MANAGED addresses refuse loudly inside the helper (no machine
 * bytes), exactly as the legacy downcall path would.
 *
 * <p>Fail-closed: {@link #emitIfApplicable} returns {@code false} on any
 * shape surprise (wrong label/conv/safety/target/arity/reps, non-reference
 * base, word-lane needle/length missing, non-void token) and the caller keeps
 * the legacy foreign path. POSIX {@code memchr} never sets {@code errno},
 * so no errno discipline is emitted.
 */
final class MemchrIntrinsic {
  private MemchrIntrinsic() {}

  static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  static final ClassDesc CD_MALLOCOPS = ClassDesc.of("ghcjvm.rts.MallocOps");
  static final MethodTypeDesc MT_MEMCHR_OFFSET =
      MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_int, CD_long);
  static final MethodTypeDesc MT_ADDR_PLUS = MethodTypeDesc.of(CD_ADDR, CD_long);
  static final MethodTypeDesc MT_NULL_ADDR = MethodTypeDesc.of(CD_ADDR);
  /**
   * W29AH cross-space {@code memcmp}: {@code (Object, Object, long) -> long}
   * (both bases ride the reference lane, length and the C {@code int} result
   * ride the word lane; the result is the sign-extended C {@code int}).
   */
  static final MethodTypeDesc MT_MEMCMP_CROSS_SPACE =
      MethodTypeDesc.of(CD_long, CD_Object, CD_Object, CD_long);

  /*
   * Note [W283-s4c Scan Length Classes + SWAR Contract]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Statically-known scan lengths classify fail-closed: negative lengths
   * keep the legacy C path (read as size_t there), and lengths above the
   * int range refuse the intrinsic too, so no helper ever narrows a span
   * silently. A statically-known zero length emits the POSIX answer
   * directly (memchr -> nullAddr, memcmp -> 0) with no helper call and no
   * dereference, matching memchrOffset/memcmpCrossSpace's own len==0
   * prologues. Remaining scans ride the RTS helpers: the Addr carrier is
   * opaque at this site (ByteArray / byte[] / NativeSegment / boxed /
   * PURE profiles), so the word-at-a-time SWAR scan itself lives in the
   * helper; firstByteInWord pins that scan's exact contract here (eight
   * bytes per word, needle masked & 0xFF like C, first hit wins).
   */
  static final long MAX_SCAN_LEN = Integer.MAX_VALUE;
  private static final long SWAR_ONES = 0x0101010101010101L;
  private static final long SWAR_HIGHS = 0x8080808080808080L;

  /** -1 refused (negative/oversize), 0 empty, 1 scan. See Note above. */
  static int scanLenClass(long len) {
    if (len < 0L || len > MAX_SCAN_LEN) {
      return -1;
    }
    return len == 0L ? 0 : 1;
  }

  /** C {@code (unsigned char) c} needle mask. */
  static int needleByte(long needle) {
    return (int) (needle & 0xFFL);
  }

  /**
   * SWAR first-hit index of {@code needle} inside one 64-bit word
   * (little-endian byte order), or -1 when absent. Classic zero-byte
   * detection on {@code word ^ broadcast(needle)}.
   */
  static int firstByteInWord(long word, int needle) {
    return firstByteInWordMasked(word, broadcastByte(needle));
  }

  /*
   * Note [W288-e13 ASCII Scan SWAR Windows]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The single-word kernel above is the contract; byte-window scans now
   * ride it word-at-a-time instead of per-byte loops: the needle is
   * broadcast once (broadcastByte) and reused across every packed word
   * (firstByteInWordMasked), full 8-byte blocks pack little-endian
   * (packLE8), and the sub-word tail stays a masked scalar compare.
   * Results: relative index, {@code -1} absent, {@code -2} refused
   * (null carrier or a window escaping the array), so a refusal can
   * never alias an absent answer. Counts popcount the same hit mask
   * (one high bit per matching byte). firstZeroByteInWord is the
   * needle-0 special case the cstring-length scans share. The emitted
   * intrinsic still delegates to the RTS helpers (opaque Addr
   * carriers); these pins fix the exact window semantics here.
   */
  /** {@code (unsigned char) needle} broadcast into all eight bytes. */
  static long broadcastByte(int needle) {
    return needleByte(needle) * SWAR_ONES;
  }

  /** SWAR first-hit index against a pre-broadcast needle, or -1. */
  static int firstByteInWordMasked(long word, long broadcast) {
    long x = word ^ broadcast;
    long hit = (x - SWAR_ONES) & ~x & SWAR_HIGHS;
    return hit == 0L ? -1 : Long.numberOfTrailingZeros(hit) >> 3;
  }

  /** SWAR count of {@code needle} bytes in one word (popcount of hits). */
  static int countByteInWord(long word, int needle) {
    long x = word ^ broadcastByte(needle);
    long hit = (x - SWAR_ONES) & ~x & SWAR_HIGHS;
    return Long.bitCount(hit);
  }

  /** SWAR first zero-byte index in one word (LE), or -1 when absent. */
  static int firstZeroByteInWord(long word) {
    long hit = (word - SWAR_ONES) & ~word & SWAR_HIGHS;
    return hit == 0L ? -1 : Long.numberOfTrailingZeros(hit) >> 3;
  }

  /** Pack 8 bytes at {@code off} little-endian; caller proved the window. */
  private static long packLE8(byte[] data, int off) {
    return (data[off] & 0xFFL)
        | ((data[off + 1] & 0xFFL) << 8)
        | ((data[off + 2] & 0xFFL) << 16)
        | ((data[off + 3] & 0xFFL) << 24)
        | ((data[off + 4] & 0xFFL) << 32)
        | ((data[off + 5] & 0xFFL) << 40)
        | ((data[off + 6] & 0xFFL) << 48)
        | ((data[off + 7] & 0xFFL) << 56);
  }

  /** True when the window escapes the carrier (overflow-safe). */
  private static boolean windowRefused(byte[] data, int off, int len) {
    return data == null || off < 0 || len < 0 || off > data.length - len;
  }

  /**
   * Relative index of the first {@code needle} (masked {@code & 0xFF})
   * in {@code data[off, off+len)}: SWAR over full words, scalar tail.
   * -1 absent, -2 refused window. See Note [W288-e13 ASCII Scan SWAR
   * Windows].
   */
  static int firstByteInBytes(byte[] data, int off, int len, int needle) {
    if (windowRefused(data, off, len)) {
      return -2;
    }
    int want = needleByte(needle);
    long broadcast = broadcastByte(needle);
    int i = 0;
    while (len - i >= 8) {
      int hit = firstByteInWordMasked(packLE8(data, off + i), broadcast);
      if (hit >= 0) {
        return i + hit;
      }
      i += 8;
    }
    while (i < len) {
      if ((data[off + i] & 0xFF) == want) {
        return i;
      }
      i++;
    }
    return -1;
  }

  /**
   * Count of {@code needle} (masked {@code & 0xFF}) in the window:
   * SWAR popcount over full words, scalar tail. -2 refused window.
   * See Note [W288-e13 ASCII Scan SWAR Windows].
   */
  static int countByteInBytes(byte[] data, int off, int len, int needle) {
    if (windowRefused(data, off, len)) {
      return -2;
    }
    int want = needleByte(needle);
    long broadcast = broadcastByte(needle);
    int count = 0;
    int i = 0;
    while (len - i >= 8) {
      long x = packLE8(data, off + i) ^ broadcast;
      count += Long.bitCount((x - SWAR_ONES) & ~x & SWAR_HIGHS);
      i += 8;
    }
    while (i < len) {
      if ((data[off + i] & 0xFF) == want) {
        count++;
      }
      i++;
    }
    return count;
  }

  /*
   * Note [W194-02 Memchr Call-Site Null Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The gates below index op fields directly (op kind/label/conv/safety/
   * target/function flag, args positions, result reps, lane locals), so
   * a null op/hook input, a null op descriptor or argument list, or a
   * null lane value used to surface as the JVM's own
   * NullPointerException with no intrinsic attribution. Every gate
   * therefore refuses fail-closed (returns false: the caller keeps the
   * legacy foreign path) on any null op/hook input, null descriptor or
   * argument list, or null lane value; the arity, lane, token, and
   * negative-length gates behind keep their exact legacy-path routing.
   * Search edge bounds stay explicit: {@code len == 0} stays eligible
   * (the helper answers {@code -1} without dereferencing, matching
   * POSIX {@code memchr(p, c, 0) == NULL}), a statically-known negative
   * length keeps the legacy path (the reference C call reads it as
   * {@code size_t}), and a NUL needle stays eligible (masked with
   * {@code & 0xFF} exactly like C). Valid shapes emit byte-identical
   * bodies.
   */

  /**
   * B3: hoisted expected result shapes. Each {@code matches*} gate compared
   * {@code op.resultReps()} against a freshly allocated singleton list on
   * every foreign op; the shapes are constants, so interning them once
   * removes that allocation from every miss. Comparisons stay
   * value-based ({@link List#equals}), so semantics are unchanged.
   */
  private static final List<Rep> RES_INT32 = List.of(Rep.INT32);
  private static final List<Rep> RES_ADDR = List.of(Rep.ADDR);

  /**
   * B3-2: label switch dispatch. The previous immutable-{@code Set} probes
   * hashed every foreign label on every attempt (hash, bucket walk, and
   * string-equals chain); the switch keeps the identical covered set with
   * a single hash dispatch and zero allocation.
   *
   * <p>Covered spellings: the pinned JSTG label {@code "memchr"} (verified
   * against {@code .build/frontend} output for {@code foreign import ccall
   * unsafe "memchr"}), the common {@code c_memchr} wrapper alias, and the
   * {@code bytestring}-shimmed {@code hs_bytestring_memchr} spelling. The
   * arity/rep/lane gates below do the real work; no unit is constrained.
   */
  static boolean isMemchrLabel(String name) {
    if (name == null) {
      return false;
    }
    return switch (name) {
      case "memchr", "c_memchr", "hs_bytestring_memchr" -> true;
      default -> false;
    };
  }

  /**
   * W29AH: covered cross-space {@code memcmp} spelling. Only the C-standard
   * {@code "memcmp"} label lowers here (deliberately not {@code "bcmp"}:
   * {@code bcmp} is not standard C, so a program may legitimately define its
   * own {@code bcmp} and the legacy downcall must keep calling it; likewise
   * a user-defined {@code memcmp} is undefined behavior in C, matching the
   * {@code memchr} precedent above which likewise trusts the label).
   *
   * <p>B3-2: single-equals gate — the previous one-element set probe hashed
   * on every attempt.
   */
  static boolean isMemcmpLabel(String name) {
    return "memcmp".equals(name);
  }

  /**
   * W29AH pure shape gate for the cross-space {@code memcmp} intrinsic: a
   * {@code foreign} op naming {@code "memcmp"} with {@code ccall} /
   * {@code unsafe} / {@code static} / function shape, exactly four
   * value/token arguments (two {@code Addr#} bases, one {@code Word64}
   * length, one {@code State#} token), and a single {@code INT32} result
   * (the C {@code int}). Lanes and the token are checked at emission time
   * from the live method; any other result rep (including {@code WORD32},
   * whose legacy zero-extension would differ on negative results) refuses
   * and keeps the legacy foreign path.
   *
   * <p>See Note [W194-02 Memchr Call-Site Null Guards]: a null op, a
   * null op descriptor, or a null argument list refuses.
   */
  static boolean matchesMemcmp(OpE op) {
    if (op == null || op.op() == null || op.args() == null) {
      return false;
    }
    if (!"foreign".equals(op.op().k()) || !isMemcmpLabel(op.op().name())) {
      return false;
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    return op.args().size() == 4 && RES_INT32.equals(op.resultReps());
  }

  /**
   * Pure shape gate: a {@code foreign} op naming a covered label with
   * {@code ccall} / {@code unsafe} / {@code static} / function shape, exactly
   * four value/token arguments, and a single {@code ADDR} result. Lanes and
   * the token are checked at emission time from the live method.
   *
   * <p>See Note [W194-02 Memchr Call-Site Null Guards]: a null op, a
   * null op descriptor, or a null argument list refuses.
   */
  static boolean matches(OpE op) {
    if (op == null || op.op() == null || op.args() == null) {
      return false;
    }
    if (!"foreign".equals(op.op().k()) || !isMemchrLabel(op.op().name())) {
      return false;
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    return op.args().size() == 4 && RES_ADDR.equals(op.resultReps());
  }

  /**
   * True for a value on the word lane (a word local, or a word literal).
   *
   * <p>See Note [W194-02 Memchr Call-Site Null Guards]: a null lane
   * value is on no lane.
   */
  private static boolean isWordVal(Codegen.Val v) {
    if (v == null) {
      return false;
    }
    if (v.local() != null) {
      return !v.local().ref();
    }
    return v.word() != null;
  }

  /**
   * True for the call's zero-width {@code State#} token: a local with no
   * lane (recorded in {@code Method.zeroWidth} at intake, exactly what
   * {@code Codegen.zeroWidthArg} accepts for locals), or one of the two
   * unslotted globals the pinned frontend threads at saturated foreign
   * call sites: the unboxed {@code void#} or the {@code realWorld#} state
   * token (both from {@code GHC.Internal.Prim}; the pinned bytestring
   * closure threads {@code realWorld#} at most {@code memcmp} sites, e.g.
   * {@code $wcompareBytes}, while {@code memchr1} uses {@code void#}).
   * Either carries no runtime value by construction, so the intrinsic
   * ignores it, exactly like {@code AllocationCounterFamily} does.
   * Every other spelling refuses.
   */
  private static boolean isVoidToken(Arg token, Codegen.Method m) {
    // See Note [W194-02 Memchr Call-Site Null Guards]: a null method,
    // token id, or zero-width set is never the void token.
    if (!(token instanceof VarArg va) || va.id() == null || m == null
        || m.zeroWidth == null) {
      return false;
    }
    if (va.id().isLocal()) {
      return m.zeroWidth.contains(va.id().key());
    }
    return ("void#".equals(va.id().name()) || "realWorld#".equals(va.id().name()))
        && "GHC.Internal.Prim".equals(va.id().module());
  }

  /**
   * W29AH: emit the cross-space {@code memcmp} intrinsic when the op is a
   * covered {@code memcmp} shape with usable lanes: {@code
   * MallocOps.memcmpCrossSpace(base0, base1, len)} answers the C {@code int}
   * on the word lane with zero pinning and zero FFI downcall. Fail-closed:
   * any shape surprise keeps the legacy foreign path (the helper itself
   * bounds-checks and refuses loudly at run time, exactly like {@code
   * memchrOffset}).
   *
   * @return {@code true} when the result was delivered to {@code k} (the
   *     caller must return immediately); {@code false} when the shape,
   *     lanes, or token say no
   */
  static boolean emitMemcmpIfApplicable(CodegenCtx ctx, OpE op, Codegen.Cont k, Codegen.Method m)
      throws Codegen.Failure {
    // See Note [W194-02 Memchr Call-Site Null Guards]: any null
    // hook input keeps the legacy foreign path.
    if (ctx == null || op == null || k == null || m == null) {
      return false;
    }
    if (!matchesMemcmp(op)) {
      return false;
    }
    // w188-06: fail closed on arity surprise before indexing. `matches`
    // already gates the 4-argument shape, but this emitter reads args
    // 0..3 positionally, so it re-checks instead of surfacing an
    // unattributed `IndexOutOfBoundsException` on any malformed op.
    if (op.args().size() != 4) {
      return false;
    }
    // See Note [W194-02 Memchr Call-Site Null Guards]: a null argument
    // keeps the legacy foreign path instead of tripping the lane read.
    for (int i = 0; i < 4; i++) {
      if (op.args().get(i) == null) {
        return false;
      }
    }
    // Lane reads never emit: a refusal here still falls through cleanly.
    Codegen.Val base0;
    Codegen.Val base1;
    Codegen.Val len;
    try {
      base0 = ctx.argVal(op.args().get(0), m);
      base1 = ctx.argVal(op.args().get(1), m);
      len = ctx.argVal(op.args().get(2), m);
    } catch (Codegen.Failure e) {
      return false;
    }
    if (!base0.ref() || !base1.ref() || !isWordVal(len)) {
      return false;
    }
    // w188-06 + W283-s4c (Note [Scan Length Classes]): a statically-known
    // negative or oversize length keeps the legacy foreign path (C reads
    // it as size_t); a statically-known zero length answers 0 directly.
    int scanClass = len.word() == null ? 1 : scanLenClass(len.word());
    if (scanClass < 0) {
      return false;
    }
    if (!isVoidToken(op.args().get(3), m)) {
      return false;
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty("memcmp"), 96);
    CodeBuilder cb = m.cb;
    if (scanClass == 0) {
      cb.lconst_0();
      Codegen.Local zero = m.alloc(false);
      cb.lstore(zero.slot());
      ctx.deliver(List.of(new Codegen.Val(zero, null)), k, m);
      return true;
    }
    // Both bases ride the reference lane straight into the helper (the
    // helper resolves Addr profiles and ByteArray carriers itself), the
    // length rides the word lane; the C int result stays on the word lane.
    ctx.load(base0, cb);
    ctx.load(base1, cb);
    ctx.load(len, cb);
    cb.invokestatic(CD_MALLOCOPS, "memcmpCrossSpace", MT_MEMCMP_CROSS_SPACE);
    Codegen.Local out = m.alloc(false);
    cb.lstore(out.slot());
    ctx.deliver(List.of(new Codegen.Val(out, null)), k, m);
    return true;
  }

  /**
   * Emit the intrinsic when the op is a covered {@code memchr} shape with
   * usable lanes.
   *
   * @return {@code true} when the result was delivered to {@code k} (the
   *     caller must return immediately); {@code false} when the shape,
   *     lanes, or token say no (the caller keeps the legacy
   *     foreign path, untouched)
   */
  static boolean emitIfApplicable(CodegenCtx ctx, OpE op, Codegen.Cont k, Codegen.Method m)
      throws Codegen.Failure {
    // W29AH: the cross-space memcmp shape is disjoint (INT32 result vs ADDR),
    // so trying it first can never steal a memchr op; either intrinsic
    // delivering means the caller returns immediately.
    // See Note [W194-02 Memchr Call-Site Null Guards]: any null
    // hook input keeps the legacy foreign path.
    if (ctx == null || op == null || k == null || m == null) {
      return false;
    }
    if (emitMemcmpIfApplicable(ctx, op, k, m)) {
      return true;
    }
    if (!matches(op)) {
      return false;
    }
    // w188-06: fail closed on arity surprise before indexing. `matches`
    // already gates the 4-argument shape, but this emitter reads args
    // 0..3 positionally, so it re-checks instead of surfacing an
    // unattributed `IndexOutOfBoundsException` on any malformed op.
    if (op.args().size() != 4) {
      return false;
    }
    // See Note [W194-02 Memchr Call-Site Null Guards]: a null argument
    // keeps the legacy foreign path instead of tripping the lane read.
    for (int i = 0; i < 4; i++) {
      if (op.args().get(i) == null) {
        return false;
      }
    }
    String label = op.op().name();
    // Lane reads never emit: a refusal here still falls through cleanly.
    Codegen.Val base;
    Codegen.Val needle;
    Codegen.Val len;
    try {
      base = ctx.argVal(op.args().get(0), m);
      needle = ctx.argVal(op.args().get(1), m);
      len = ctx.argVal(op.args().get(2), m);
    } catch (Codegen.Failure e) {
      return false;
    }
    if (!base.ref() || !isWordVal(needle) || !isWordVal(len)) {
      return false;
    }
    // w188-06 + W283-s4c (Note [Scan Length Classes]): a statically-known
    // negative or oversize length keeps the legacy foreign path (C reads
    // it as size_t); a statically-known zero length answers nullAddr
    // directly (POSIX memchr(p, c, 0) == NULL, no dereference). A NUL
    // needle stays eligible: the helper scans NUL bytes exactly like C.
    int scanClass = len.word() == null ? 1 : scanLenClass(len.word());
    if (scanClass < 0) {
      return false;
    }
    if (!isVoidToken(op.args().get(3), m)) {
      return false;
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty(label), 96);
    CodeBuilder cb = m.cb;
    if (scanClass == 0) {
      cb.invokestatic(CD_ADDR, "nullAddr", MT_NULL_ADDR);
      Codegen.Local none = m.alloc(true);
      cb.astore(none.slot());
      ctx.deliver(List.of(new Codegen.Val(none, null)), k, m);
      return true;
    }
    // Keep the base Addr: the helper reads through it, then plus/null rebox.
    Codegen.Local baseKept = m.alloc(true);
    ctx.load(base, cb);
    cb.checkcast(CD_ADDR);
    cb.astore(baseKept.slot());
    // rel = memchrOffset(base, 0L, (int) needle, len): the Addr object itself
    // is the owner (memchrAddr covers NATIVE/STATIC/PURE profiles), so no
    // unboxing, pinning, or segment plumbing happens here.
    cb.aload(baseKept.slot());
    cb.lconst_0();
    ctx.load(needle, cb);
    cb.l2i();
    ctx.load(len, cb);
    cb.invokestatic(CD_MALLOCOPS, "memchrOffset", MT_MEMCHR_OFFSET);
    Codegen.Local rel = m.alloc(false);
    cb.lstore(rel.slot());
    // rel < 0 -> nullAddr#; else base.plus(rel). len == 0 answers -1 without
    // dereferencing, matching POSIX memchr(p, c, 0) == NULL.
    Label found = cb.newLabel();
    Label done = cb.newLabel();
    cb.lload(rel.slot());
    cb.lconst_0();
    cb.lcmp();
    cb.ifge(found);
    cb.invokestatic(CD_ADDR, "nullAddr", MT_NULL_ADDR);
    cb.goto_(done);
    cb.labelBinding(found);
    cb.aload(baseKept.slot());
    cb.lload(rel.slot());
    cb.invokevirtual(CD_ADDR, "plus", MT_ADDR_PLUS);
    cb.labelBinding(done);
    Codegen.Local out = m.alloc(true);
    cb.astore(out.slot());
    ctx.deliver(List.of(new Codegen.Val(out, null)), k, m);
    return true;
  }
}
