// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;

import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code sized} family (SPEC-GEN S2b, R2): {@code Int8#} to
 * {@code Int64#}, {@code Word8#} to {@code Word64#}, named as GHC 9.14 names
 * them. Emitters moved from {@code Primops.sized}; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/sized.json}.
 *
 * <p>B3 prim-misc slice: the width table is a {@code static final} array
 * (no per-build allocation); the registries are static instances (no
 * per-call {@code Map.of}/{@code Set.of}); and the physical-slot arity
 * refusal is a shared cold builder so every hot entry stays well under
 * the C2 {@code FreqInlineSize} (325 B) budget.
 */
public final class SizedFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "sized";
  }

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /** B3 hoisted width table: the eight signed/unsigned lanes share one array. */
  private static final int[] WIDTHS = {8, 16, 32, 64};

  /**
   * B3 cold arity-refusal builder shared by every sized lane (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "sized " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal builder (NarrowByteArrayCasFamily parity):
   * a null {@code CodeBuilder} refuses with an attributed {@code
   * IllegalArgumentException} naming the op instead of escaping as a raw
   * {@code NullPointerException} inside the classfile API. Outlined so hot
   * entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "sized " + op + " emitter null CodeBuilder");
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "sized " + op + " emitter slot index out of bounds: "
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

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The audit probe ({@code null}, {@code []}, {@code
   * []}) refuses closed here via the builder arm (fail-closed parity with
   * the ArrayFamily precedent: no emission, an attributed diagnostic).
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        () -> "sized " + op + " emitter body must not be null");
    return (cb, a, r) -> {
      if (cb == null) {
        throw refuseBuilder(op);
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  /** B3: register one lane with its physical slot arity behind the shared guard. */
  private static void put(Map<String, Primops.Emitter> out, String name,
      int wantArgs, int wantResults, Primops.Emitter body) {
    if (name == null) {
      throw new IllegalArgumentException("sized emitter name must not be null");
    }
    out.put(name, checked(name, wantArgs, wantResults, body));
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (int bits : WIDTHS) {
      sized(bits, true, out);
      sized(bits, false, out);
    }
    return Map.copyOf(out);
  }

  /**
   * One width of the sized integer primops, named as GHC 9.14 names them:
   * {@code IntN#} when {@code signed}, otherwise {@code WordN#}.
   */
  private static void sized(int bits, boolean signed, Map<String, Primops.Emitter> out) {
    String base = signed ? "Int" : "Word";
    String type = base + bits;
    String lower = signed ? "int" : "word";
    put(out, "plus" + type + "#", 2, 1,
        EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::ladd, bits, signed)));
    put(out, "sub" + type + "#", 2, 1,
        EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::lsub, bits, signed)));
    put(out, "times" + type + "#", 2, 1,
        EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::lmul, bits, signed)));
    if (signed) {
      put(out, "quot" + type + "#", 2, 1,
          EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::ldiv, bits, true)));
      put(out, "rem" + type + "#", 2, 1,
          EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::lrem, bits, true)));
      put(out, "negate" + type + "#", 1, 1,
          EmitterSupport.unary(EmitterSupport.narrowed(CodeBuilder::lneg, bits, true)));
    } else if (bits == 64) {
      put(out, "quotWord64#", 2, 1, EmitterSupport.binary(
          cb -> cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J)));
      put(out, "remWord64#", 2, 1, EmitterSupport.binary(
          cb -> cb.invokestatic(CD_Long, "remainderUnsigned", EmitterSupport.JJ_J)));
    } else {
      // Zero-extended operands are non-negative, so signed division is exact.
      put(out, "quot" + type + "#", 2, 1, EmitterSupport.binary(CodeBuilder::ldiv));
      put(out, "rem" + type + "#", 2, 1, EmitterSupport.binary(CodeBuilder::lrem));
    }
    if (bits < 64) {
      put(out, "quotRem" + type + "#", 2, 2, (cb, a, r) -> {
        // Operands already have the ABI's canonical sign/zero extension.
        // Single-division quotRem: q = (a/b) narrowed (including signed
        // MIN / -1, which wraps the quotient lane exactly like the old
        // separate ldiv), then r = a - q*b narrowed. The multiply-subtract
        // remainder is exact: q*b + r == a holds over the integers whenever
        // q is the truncated quotient, and narrowing only wraps the
        // already-exact N-bit results (a MIN / -1 quotient overflows its
        // lane by exactly one wrap, which the same narrowing absorbs; the
        // remainder always fits, so its narrowing is the identity on the
        // exact value). Same single-division discipline as
        // WordFamily.quotRemWord#: one division instead of two, with the
        // zero divisor still raising in the leading ldiv before any store.
        cb.lload(a[0]);
        cb.lload(a[1]);
        cb.ldiv();
        EmitterSupport.narrow(cb, bits, signed);
        cb.lstore(r[0]);
        cb.lload(a[0]);
        cb.lload(r[0]);
        cb.lload(a[1]);
        cb.lmul();
        cb.lsub();
        EmitterSupport.narrow(cb, bits, signed);
        cb.lstore(r[1]);
      });
    }
    if (bits == 64) {
      String prefix = signed ? "uncheckedIShift" : "uncheckedShift";
      put(out, prefix + "L64#", 2, 1, EmitterSupport.shift(CodeBuilder::lshl));
      put(out, prefix + "RL64#", 2, 1, EmitterSupport.shift(CodeBuilder::lushr));
      if (signed) {
        put(out, prefix + "RA64#", 2, 1, EmitterSupport.shift(CodeBuilder::lshr));
      } else {
        put(out, "and64#", 2, 1, EmitterSupport.binary(CodeBuilder::land));
        put(out, "or64#", 2, 1, EmitterSupport.binary(CodeBuilder::lor));
        put(out, "xor64#", 2, 1, EmitterSupport.binary(CodeBuilder::lxor));
        put(out, "not64#", 1, 1, EmitterSupport.unary(cb -> {
          // ~x == x ^ -1 with a constant-pool-free -1 (iconst_m1/i2l):
          // 3 bytes and no ldc2_w entry, exact over all 64 bits.
          cb.iconst_m1();
          cb.i2l();
          cb.lxor();
        }));
      }
    } else if (signed) {
      put(out, "uncheckedShiftL" + type + "#", 2, 1,
          EmitterSupport.shift(EmitterSupport.narrowed(CodeBuilder::lshl, bits, true)));
      put(out, "uncheckedShiftRA" + type + "#", 2, 1, EmitterSupport.shift(CodeBuilder::lshr));
      // A logical shift sees the N-bit pattern: zero-extend, shift, sign-extend.
      put(out, "uncheckedShiftRL" + type + "#", 2, 1, (cb, a, r) -> {
        cb.lload(a[0]);
        EmitterSupport.narrow(cb, bits, false);
        cb.lload(a[1]);
        cb.l2i();
        cb.lushr();
        EmitterSupport.narrow(cb, bits, true);
        cb.lstore(r[0]);
      });
    } else {
      put(out, "uncheckedShiftL" + type + "#", 2, 1,
          EmitterSupport.shift(EmitterSupport.narrowed(CodeBuilder::lshl, bits, false)));
      put(out, "uncheckedShiftRL" + type + "#", 2, 1, EmitterSupport.shift(CodeBuilder::lushr));
      put(out, "and" + type + "#", 2, 1, EmitterSupport.binary(CodeBuilder::land));
      put(out, "or" + type + "#", 2, 1, EmitterSupport.binary(CodeBuilder::lor));
      put(out, "xor" + type + "#", 2, 1, EmitterSupport.binary(CodeBuilder::lxor));
      put(out, "not" + type + "#", 1, 1, EmitterSupport.unary(EmitterSupport.narrowed(cb -> {
        // ~x == x ^ -1 with a constant-pool-free -1 (iconst_m1/i2l):
        // 3 bytes and no ldc2_w entry; the narrowing then masks to width.
        cb.iconst_m1();
        cb.i2l();
        cb.lxor();
      }, bits, false)));
    }
    /*
     * Note [W191-02 Sized order selection and narrowing]
     *
     * <p>Equality is order-free, so {@code eq}/{@code ne} always use the
     * signed {@code lcmp} shape even for {@code Word64#} (bit-identical to
     * an unsigned compare on equal/unequal words). The ordered relations
     * go through {@code EmitterSupport.order(branch, unsigned)} with {@code
     * unsigned} true only for 64-bit words ({@code Long.compareUnsigned});
     * every narrower word lane is canonically zero-extended
     * (non-negative longs), where signed {@code lcmp} order coincides with
     * unsigned order, and every {@code IntN#} lane is canonically
     * sign-extended. Narrowing re-establishes the canonical form ({@code
     * EmitterSupport.narrow}: signed lanes shift left then arithmetic
     * right by {@code 64 - bits}, unsigned lanes mask with the indexed
     * {@code NARROW_MASKS} entry); the {@code intToIntN#}/{@code
     * wordToWordN#} conversions narrow while the widening {@code
     * int8ToInt#}-style conversions stay the identity on canonical input.
     */
    // Canonical IntN# order as signed longs, and so do zero-extended WordN# below 64 bits.
    boolean unsigned = !signed && bits == 64;
    put(out, "eq" + type + "#", 2, 1, EmitterSupport.signedCompare(CodeBuilder::ifeq));
    put(out, "ne" + type + "#", 2, 1, EmitterSupport.signedCompare(CodeBuilder::ifne));
    put(out, "lt" + type + "#", 2, 1, EmitterSupport.order(CodeBuilder::iflt, unsigned));
    put(out, "le" + type + "#", 2, 1, EmitterSupport.order(CodeBuilder::ifle, unsigned));
    put(out, "gt" + type + "#", 2, 1, EmitterSupport.order(CodeBuilder::ifgt, unsigned));
    put(out, "ge" + type + "#", 2, 1, EmitterSupport.order(CodeBuilder::ifge, unsigned));
    put(out, lower + "To" + type + "#", 1, 1,
        EmitterSupport.unary(EmitterSupport.narrowed(cb -> {}, bits, signed)));
    put(out, lower + bits + "To" + base + "#", 1, 1, EmitterSupport.unary(cb -> {}));
    put(out, lower + bits + "To" + (signed ? "Word" : "Int") + bits + "#", 1, 1,
        EmitterSupport.unary(EmitterSupport.narrowed(cb -> {}, bits, !signed)));
    if (bits < 64) {
      // GHC / W0.5: narrowNInt# :: Int# -> Int# (and Word# -> Word#); result stays wide.
      put(out, "narrow" + bits + base + "#", 1, 1,
          EmitterSupport.unary(EmitterSupport.narrowed(cb -> {}, bits, signed)));
    }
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
