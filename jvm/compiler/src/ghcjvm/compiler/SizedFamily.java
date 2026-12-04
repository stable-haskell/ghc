// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;

import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code sized} family (SPEC-GEN S2b, R2): {@code Int8#} to
 * {@code Int64#}, {@code Word8#} to {@code Word64#}, named as GHC 9.14 names
 * them. Emitters moved from {@code Primops.sized}; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/sized.json}.
 */
public final class SizedFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "sized";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (int bits : new int[] {8, 16, 32, 64}) {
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
    out.put("plus" + type + "#",
        EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::ladd, bits, signed)));
    out.put("sub" + type + "#",
        EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::lsub, bits, signed)));
    out.put("times" + type + "#",
        EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::lmul, bits, signed)));
    if (signed) {
      out.put("quot" + type + "#",
          EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::ldiv, bits, true)));
      out.put("rem" + type + "#",
          EmitterSupport.binary(EmitterSupport.narrowed(CodeBuilder::lrem, bits, true)));
      out.put("negate" + type + "#",
          EmitterSupport.unary(EmitterSupport.narrowed(CodeBuilder::lneg, bits, true)));
    } else if (bits == 64) {
      out.put("quotWord64#", EmitterSupport.binary(
          cb -> cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J)));
      out.put("remWord64#", EmitterSupport.binary(
          cb -> cb.invokestatic(CD_Long, "remainderUnsigned", EmitterSupport.JJ_J)));
    } else {
      // Zero-extended operands are non-negative, so signed division is exact.
      out.put("quot" + type + "#", EmitterSupport.binary(CodeBuilder::ldiv));
      out.put("rem" + type + "#", EmitterSupport.binary(CodeBuilder::lrem));
    }
    if (bits < 64) {
      out.put("quotRem" + type + "#", (cb, a, r) -> {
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
      out.put(prefix + "L64#", EmitterSupport.shift(CodeBuilder::lshl));
      out.put(prefix + "RL64#", EmitterSupport.shift(CodeBuilder::lushr));
      if (signed) {
        out.put(prefix + "RA64#", EmitterSupport.shift(CodeBuilder::lshr));
      } else {
        out.put("and64#", EmitterSupport.binary(CodeBuilder::land));
        out.put("or64#", EmitterSupport.binary(CodeBuilder::lor));
        out.put("xor64#", EmitterSupport.binary(CodeBuilder::lxor));
        out.put("not64#", EmitterSupport.unary(cb -> {
          // ~x == x ^ -1 with a constant-pool-free -1 (iconst_m1/i2l):
          // 3 bytes and no ldc2_w entry, exact over all 64 bits.
          cb.iconst_m1();
          cb.i2l();
          cb.lxor();
        }));
      }
    } else if (signed) {
      out.put("uncheckedShiftL" + type + "#",
          EmitterSupport.shift(EmitterSupport.narrowed(CodeBuilder::lshl, bits, true)));
      out.put("uncheckedShiftRA" + type + "#", EmitterSupport.shift(CodeBuilder::lshr));
      // A logical shift sees the N-bit pattern: zero-extend, shift, sign-extend.
      out.put("uncheckedShiftRL" + type + "#", (cb, a, r) -> {
        cb.lload(a[0]);
        EmitterSupport.narrow(cb, bits, false);
        cb.lload(a[1]);
        cb.l2i();
        cb.lushr();
        EmitterSupport.narrow(cb, bits, true);
        cb.lstore(r[0]);
      });
    } else {
      out.put("uncheckedShiftL" + type + "#",
          EmitterSupport.shift(EmitterSupport.narrowed(CodeBuilder::lshl, bits, false)));
      out.put("uncheckedShiftRL" + type + "#", EmitterSupport.shift(CodeBuilder::lushr));
      out.put("and" + type + "#", EmitterSupport.binary(CodeBuilder::land));
      out.put("or" + type + "#", EmitterSupport.binary(CodeBuilder::lor));
      out.put("xor" + type + "#", EmitterSupport.binary(CodeBuilder::lxor));
      out.put("not" + type + "#", EmitterSupport.unary(EmitterSupport.narrowed(cb -> {
        // ~x == x ^ -1 with a constant-pool-free -1 (iconst_m1/i2l):
        // 3 bytes and no ldc2_w entry; the narrowing then masks to width.
        cb.iconst_m1();
        cb.i2l();
        cb.lxor();
      }, bits, false)));
    }
    // Canonical IntN# order as signed longs, and so do zero-extended WordN# below 64 bits.
    boolean unsigned = !signed && bits == 64;
    out.put("eq" + type + "#", EmitterSupport.signedCompare(CodeBuilder::ifeq));
    out.put("ne" + type + "#", EmitterSupport.signedCompare(CodeBuilder::ifne));
    out.put("lt" + type + "#", EmitterSupport.order(CodeBuilder::iflt, unsigned));
    out.put("le" + type + "#", EmitterSupport.order(CodeBuilder::ifle, unsigned));
    out.put("gt" + type + "#", EmitterSupport.order(CodeBuilder::ifgt, unsigned));
    out.put("ge" + type + "#", EmitterSupport.order(CodeBuilder::ifge, unsigned));
    out.put(lower + "To" + type + "#",
        EmitterSupport.unary(EmitterSupport.narrowed(cb -> {}, bits, signed)));
    out.put(lower + bits + "To" + base + "#", EmitterSupport.unary(cb -> {}));
    out.put(lower + bits + "To" + (signed ? "Word" : "Int") + bits + "#",
        EmitterSupport.unary(EmitterSupport.narrowed(cb -> {}, bits, !signed)));
    if (bits < 64) {
      // GHC / W0.5: narrowNInt# :: Int# -> Int# (and Word# -> Word#); result stays wide.
      out.put("narrow" + bits + base + "#",
          EmitterSupport.unary(EmitterSupport.narrowed(cb -> {}, bits, signed)));
    }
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
