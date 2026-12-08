// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;

import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code word} family (SPEC-GEN S2b, R2): {@code Word#} arithmetic, shifts
 * and comparisons, bit counts/reversal, plus {@code word2Int#}. Emitters moved from
 * {@code Primops}; {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/word.json}.
 */
public final class WordFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "word";
  }

  /*
   * Note [B3 Arithmetic Families Inline & Alloc]
   *
   * <p>Arithmetic/word/float/array/tag lowering stays allocation-free on
   * the hot path and small enough to inline under C2 {@code FreqInlineSize}
   * (325 B): every constant descriptor ({@code ClassDesc},
   * {@code MethodTypeDesc}), lookup table, and empty registry set is a
   * {@code static final} built once at class-load, never rebuilt per
   * emitted instruction; duplicated emit/branch/refusal shapes live in
   * exactly one shared helper ({@link EmitterSupport},
   * {@link CompareFamily}, or the owning family below); and every
   * refusal's string formatting plus exception construction sits in an
   * outlined cold builder off the hot path, so hot entries carry only
   * the length tests plus the throw. Valid arities emit byte-identical
   * code to the pre-slice shapes; no flag, no benchmark, symbol, or
   * constant recognition participates.
   */

  // B3 allocation hoist (see Note [B3 Arithmetic Families Inline &
  // Alloc]): the dispatch fill and S3 gates query these on every family
  // instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /**
   * B3 cold arity-refusal builder (see Note [B3 Arithmetic Families Inline &
   * Alloc] above): the message concat and the {@code IllegalArgumentException}
   * construction live here so the hot entries carry only the length tests
   * plus the throw. Previously a short slot array surfaced as the JVM's own
   * bounds refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "word " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Cold null-slot refusal: fail closed before any emission, with the op named. */
  private static IllegalArgumentException refuseNull(String op) {
    return new IllegalArgumentException(
        "word " + op + " emitter null slot: refusing null builder or slot array");
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. Outlined so hot entries carry no
   * error-string materialization.
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "word " + op + " emitter slot index out of bounds: "
            + lane + " " + position + " saw " + slot + ", want [0, 65535]");
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Null/arity/slot-index guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "word emitter op must not be null");
    Objects.requireNonNull(body,
        "word " + op + " emitter body must not be null");
    return (cb, a, r) -> {
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (cb == null || sawArgs < 0 || sawResults < 0) {
        throw refuseNull(op);
      }
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  /** Register one lane with its physical slot arity behind the shared guard. */
  private static void put(Map<String, Primops.Emitter> out, String name,
      int wantArgs, int wantResults, Primops.Emitter body) {
    out.put(name, checked(name, wantArgs, wantResults, body));
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();
  // B3 shared Long descriptors: the private J_I/J_J duplicates now live in
  // EmitterSupport (see Note [B3 Arith Descriptor and Constant Sharing]).
  // Every use below names EmitterSupport.J_I/J_J; emission is unchanged.

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Word#
    put(out, "plusWord#", 2, 1, EmitterSupport.binary(CodeBuilder::ladd));
    put(out, "minusWord#", 2, 1, EmitterSupport.binary(CodeBuilder::lsub));
    put(out, "timesWord#", 2, 1, EmitterSupport.binary(CodeBuilder::lmul));
    put(out, "quotWord#", 2, 1, EmitterSupport.binary(
        cb -> cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J)));
    put(out, "remWord#", 2, 1, EmitterSupport.binary(
        cb -> cb.invokestatic(CD_Long, "remainderUnsigned", EmitterSupport.JJ_J)));
    put(out, "and#", 2, 1, EmitterSupport.binary(CodeBuilder::land));
    put(out, "or#", 2, 1, EmitterSupport.binary(CodeBuilder::lor));
    put(out, "xor#", 2, 1, EmitterSupport.binary(CodeBuilder::lxor));
    // B3 pool-free bitwise-not shared with IntFamily.notI# (byte-identical;
    // see Note [B3 Arith Descriptor and Constant Sharing] in EmitterSupport).
    put(out, "not#", 1, 1, EmitterSupport.unary(EmitterSupport::bitwiseNot));
    put(out, "uncheckedShiftL#", 2, 1, EmitterSupport.shift(CodeBuilder::lshl));
    put(out, "uncheckedShiftRL#", 2, 1, EmitterSupport.shift(CodeBuilder::lushr));
    put(out, "eqWord#", 2, 1, EmitterSupport.signedCompare(CodeBuilder::ifeq));
    put(out, "neWord#", 2, 1, EmitterSupport.signedCompare(CodeBuilder::ifne));
    put(out, "ltWord#", 2, 1, EmitterSupport.unsignedCompare(CodeBuilder::iflt));
    put(out, "leWord#", 2, 1, EmitterSupport.unsignedCompare(CodeBuilder::ifle));
    put(out, "gtWord#", 2, 1, EmitterSupport.unsignedCompare(CodeBuilder::ifgt));
    put(out, "geWord#", 2, 1, EmitterSupport.unsignedCompare(CodeBuilder::ifge));
    // Simultaneous unsigned divmod in one division: q = divideUnsigned(n, d)
    // first (a zero divisor raises here, before any result store, exactly
    // like the two-division shape), then r = n - q*d via lmul/lsub. Java
    // longs wrap mod 2^64 and q*d + r == n holds over the integers with
    // 0 <= r < d, so the multiply-subtract remainder is exact for every
    // dividend/divisor pair. Same discipline as
    // EmitterSupport.emitQuotRemIntConst and BigNatOps.quotRemMagSmall:
    // callers needing both halves halve the division work, while the
    // single-need quotWord#/remWord# legs keep their lone call.
    put(out, "quotRemWord#", 2, 2, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J);
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(r[0]);
      cb.lload(a[1]);
      cb.lmul();
      cb.lsub();
      cb.lstore(r[1]);
    });
    // The pinned machine model gives Word# exactly 64 bits. GHC's narrow
    // population counts ignore higher input bits but still return Word#.
    put(out, "popCnt8#", 1, 1, bitCount("bitCount", 8));
    put(out, "popCnt16#", 1, 1, bitCount("bitCount", 16));
    put(out, "popCnt32#", 1, 1, bitCount("bitCount", 32));
    put(out, "popCnt#", 1, 1, bitCount("bitCount", 64));
    put(out, "clz#", 1, 1, bitCount("numberOfLeadingZeros", 64));
    put(out, "ctz#", 1, 1, bitCount("numberOfTrailingZeros", 64));
    put(out, "byteSwap16#", 1, 1, byteSwap(16));
    put(out, "byteSwap32#", 1, 1, byteSwap(32));
    put(out, "byteSwap#", 1, 1, byteSwap(64));
    put(out, "bitReverse#", 1, 1, EmitterSupport.unary(
        cb -> cb.invokestatic(CD_Long, "reverse", EmitterSupport.J_J)));
    put(out, "bitReverse8#", 1, 1, bitReverse(8));
    put(out, "bitReverse16#", 1, 1, bitReverse(16));
    put(out, "bitReverse32#", 1, 1, bitReverse(32));
    put(out, "clz8#", 1, 1, narrowZeroCount(true, 8));
    put(out, "clz16#", 1, 1, narrowZeroCount(true, 16));
    put(out, "clz32#", 1, 1, narrowZeroCount(true, 32));
    put(out, "ctz8#", 1, 1, narrowZeroCount(false, 8));
    put(out, "ctz16#", 1, 1, narrowZeroCount(false, 16));
    put(out, "ctz32#", 1, 1, narrowZeroCount(false, 32));
    // Conversions claimed by this family (old conversions section).
    put(out, "word2Int#", 1, 1, EmitterSupport.unary(cb -> {}));
    // Parallel deposit/extract (Goal 0024): JDK 25 java.lang.Long.expand and
    // Long.compress exist (both @IntrinsicCandidate). B3: the 64-bit forms
    // are the width-64 instances of the narrow loops below (identical
    // stack discipline: operand stack plus the result slot, no scratch
    // locals, so production Codegen slot allocation is unaffected).
    // Unifying them removes two ~60-line duplicate methods with
    // byte-identical emission.
    put(out, "pdep#", 2, 1, narrowPdep(64));
    put(out, "pext#", 2, 1, narrowPext(64));
    // Narrow parallel deposit/extract (Goal 0024): the pinned GHC contract
    // deposits to (or extracts from) the low 8/16/32 bits only. These are
    // exact unrolled width-step bit-loops with the same stack discipline
    // as the 64-bit forms: operand stack plus the result slot, no scratch
    // locals, so production Codegen slot allocation is unaffected. Mask and
    // source bits at or above the width are never visited, and the upper
    // result bits stay zero.
    put(out, "pdep8#", 2, 1, narrowPdep(8));
    put(out, "pdep16#", 2, 1, narrowPdep(16));
    put(out, "pdep32#", 2, 1, narrowPdep(32));
    put(out, "pext8#", 2, 1, narrowPext(8));
    put(out, "pext16#", 2, 1, narrowPext(16));
    put(out, "pext32#", 2, 1, narrowPext(32));
    // Goal 0024 Word64 lanes: merge the Word64Ops emitter shard (7 rows).
    // Each shard row is re-registered behind this family's arity guard so
    // the whole word lane refuses malformed slots with the op-attributed
    // message; the bodies are the shard instances unchanged.
    Map<String, Primops.Emitter> shard = new Word64Ops().emitters();
    put(out, "popCnt64#", 1, 1, shard.get("popCnt64#"));
    put(out, "clz64#", 1, 1, shard.get("clz64#"));
    put(out, "ctz64#", 1, 1, shard.get("ctz64#"));
    put(out, "byteSwap64#", 1, 1, shard.get("byteSwap64#"));
    put(out, "bitReverse64#", 1, 1, shard.get("bitReverse64#"));
    put(out, "pdep64#", 2, 1, shard.get("pdep64#"));
    put(out, "pext64#", 2, 1, shard.get("pext64#"));
    return Map.copyOf(out);
  }

  private static Primops.Emitter narrowPdep(int width) {
    return (cb, a, r) -> emitPdepNarrow(cb, a, r, width);
  }

  private static Primops.Emitter narrowPext(int width) {
    return (cb, a, r) -> emitPextNarrow(cb, a, r, width);
  }

  /**
   * Narrow {@code pdep8#/16#/32# src mask}: LSB-first deposit over the low
   * {@code width} bits (the 64-bit {@code pdep#} row is the width-64 instance).
   * Same stack discipline as the 64-bit loop used to carry inline: the loop
   * state {@code (s, m)} stays on the stack, the accumulator in {@code r[0]},
   * both args read once before the first store. Only steps below the width
   * run, so high mask bits never deposit and high result bits stay zero.
   *
   * <p>B3 shared helper (see Note [B3 Arithmetic Families Inline &
   * Alloc]): package-visible so the {@code Word64Ops} shard reuses the
   * width-64 instance instead of carrying a duplicate 64-step loop;
   * emission is byte-identical either way.
   */
  static void emitPdepNarrow(CodeBuilder cb, int[] a, int[] r, int width) {
    cb.lload(a[0]);
    cb.lload(a[1]);
    cb.lconst_0();
    cb.lstore(r[0]);
    for (int i = 0; i < width; i++) {
      var skip = cb.newLabel();
      var noOr = cb.newLabel();
      var cont = cb.newLabel();
      var shift = cb.newLabel();
      // m0 = m & 1 over [s, m].
      cb.dup2();
      cb.lconst_1();
      cb.land();
      cb.dup2();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(skip);
      // Deposit over [s, m, m0]: drop m0, swap s to the top.
      cb.pop2();
      EmitterSupport.swapTopLongs(cb);
      // s0 = s & 1 over [m, s].
      cb.dup2();
      cb.lconst_1();
      cb.land();
      cb.dup2();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(noOr);
      cb.pop2();
      cb.lload(r[0]);
      EmitterSupport.pushBitLong(cb, i);
      cb.lor();
      cb.lstore(r[0]);
      cb.goto_(cont);
      cb.labelBinding(noOr);
      cb.pop2();
      cb.labelBinding(cont);
      // s >>= 1, then swap back: [m, s'] -> [s', m].
      cb.iconst_1();
      cb.lushr();
      EmitterSupport.swapTopLongs(cb);
      cb.goto_(shift);
      cb.labelBinding(skip);
      cb.pop2();
      cb.labelBinding(shift);
      // m >>= 1.
      cb.iconst_1();
      cb.lushr();
    }
    cb.pop2();
    cb.pop2();
  }

  /**
   * Narrow {@code pext8#/16#/32# src mask}: result bits accumulate MSB-first
   * over the low {@code width} bits as {@code res = (res << 1) | s[i]}, with
   * the same arg-slot aliasing discipline as the former 64-bit {@code pext#}
   * loop (now the width-64 instance below). Bits at or
   * above the width are never visited, so high mask/src bits are ignored
   * and high result bits stay zero.
   *
   * <p>B3 shared helper (see Note [B3 Arithmetic Families Inline &
   * Alloc]): package-visible so the {@code Word64Ops} shard reuses the
   * width-64 instance instead of carrying a duplicate 64-step loop;
   * emission is byte-identical either way.
   */
  static void emitPextNarrow(CodeBuilder cb, int[] a, int[] r, int width) {
    boolean carryS = a[0] == r[0] || a[0] == a[1];
    boolean carryM = !carryS && a[1] == r[0];
    boolean dupS = carryS;
    boolean dupM = carryM || (carryS && a[0] == a[1]);
    if (carryS) {
      cb.lload(a[0]);
    }
    if (carryM) {
      cb.lload(a[1]);
    }
    cb.lconst_0();
    cb.lstore(r[0]);
    for (int i = width - 1; i >= 0; i--) {
      var skip = cb.newLabel();
      // m0 = (m >> i) & 1.
      if (dupM) {
        cb.dup2();
      } else {
        cb.lload(a[1]);
      }
      cb.bipush(i);
      cb.lushr();
      cb.lconst_1();
      cb.land();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(skip);
      // s0 = (s >> i) & 1; res = (res << 1) | s0.
      if (dupS) {
        cb.dup2();
      } else {
        cb.lload(a[0]);
      }
      cb.bipush(i);
      cb.lushr();
      cb.lconst_1();
      cb.land();
      cb.lload(r[0]);
      cb.iconst_1();
      cb.lshl();
      cb.lor();
      cb.lstore(r[0]);
      cb.labelBinding(skip);
    }
    if (carryS || carryM) {
      cb.pop2();
    }
  }

  private static Primops.Emitter bitCount(String method, int bits) {
    return EmitterSupport.unary(cb -> {
      EmitterSupport.narrow(cb, bits, false);
      cb.invokestatic(CD_Long, method, EmitterSupport.J_I);
      cb.i2l();
    });
  }

  private static Primops.Emitter byteSwap(int bits) {
    return EmitterSupport.unary(cb -> {
      cb.invokestatic(CD_Long, "reverseBytes", EmitterSupport.J_J);
      if (bits < 64) {
        // GHC defines only the low result bits. Logical shifting discards
        // reversed high input bytes and chooses zero for undefined upper bits.
        cb.bipush(64 - bits);
        cb.lushr();
      }
    });
  }

  private static Primops.Emitter bitReverse(int bits) {
    return EmitterSupport.unary(cb -> {
      cb.invokestatic(CD_Long, "reverse", EmitterSupport.J_J);
      // GHC defines only the low result bits. The logical shift discards the
      // reversed high input bits and chooses zero for undefined upper bits.
      cb.bipush(64 - bits);
      cb.lushr();
    });
  }

  private static Primops.Emitter narrowZeroCount(boolean leading, int bits) {
    return EmitterSupport.unary(cb -> {
      EmitterSupport.narrow(cb, bits, false);
      if (!leading) {
        // The sentinel makes a zero low-width input count exactly its width.
        cb.ldc(1L << bits);
        cb.lor();
      }
      cb.invokestatic(CD_Long,
          leading ? "numberOfLeadingZeros" : "numberOfTrailingZeros", EmitterSupport.J_I);
      if (leading) {
        // Discard the leading zeros introduced above the input width by masking.
        cb.bipush(64 - bits);
        cb.isub();
      }
      cb.i2l();
    });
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
