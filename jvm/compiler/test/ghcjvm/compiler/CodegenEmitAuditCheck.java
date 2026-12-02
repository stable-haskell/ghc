// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.function.Consumer;

/**
 * Fail-closed audit for the shared codegen emitters ({@link EmitterSupport}):
 * out-of-contract widths and constant divisors must refuse instead of
 * emitting silently wrong bytecode, and every valid contract input must
 * still emit verifier-clean code that computes the exact reference value.
 *
 * <p>See Note [Constant-Divisor and Width Preconditions] in {@link
 * EmitterSupport} for the enforced contracts. Invalid widths used to flow
 * through {@code narrow} into a masking shift (a zero width zeroes the
 * value, a wide width keeps only the sign bit); {@code magicFor} on
 * {@code Long.MIN_VALUE} negated into itself and returned a bogus magic;
 * the word power-of-two emitters shifted or masked by garbage counts; and
 * a zero constant divisor escaped as a bare {@link ArithmeticException}.
 * Each entry point now refuses up front, before touching the {@link
 * CodeBuilder}, so a refusal never leaves half-emitted bytecode.
 */
public final class CodegenEmitAuditCheck {
  private CodegenEmitAuditCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  /**
   * Refuses with the attributed guard message (see Note [Constant-Divisor
   * and Width Preconditions] in {@link EmitterSupport}): a bare builder
   * error or a silent accept both fail the leg, so only the guard itself
   * passes.
   */
  private static void expectRefusal(String name, Consumer<CodeBuilder> use) {
    try {
      ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.EmitAuditNeg"),
          clb -> clb.withMethodBody("run",
              MethodTypeDesc.of(ConstantDescs.CD_void),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                use.accept(cb);
                cb.return_();
              }));
    } catch (IllegalArgumentException expected) {
      check(name, expected.getMessage() != null
          && expected.getMessage().contains("Constant-Divisor and Width Preconditions"));
      return;
    } catch (RuntimeException | Error other) {
      check(name + " threw " + other.getClass().getSimpleName()
          + " instead of refusing", false);
      return;
    }
    check(name + " was silently accepted", false);
  }

  private static byte[] methodBytes(String op, EmitterUse use) {
    return ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.EmitAuditExec"),
        clb -> clb.withMethodBody("run",
            MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              use.emit(cb);
              cb.lreturn();
            }));
  }

  private interface EmitterUse {
    void emit(CodeBuilder cb);
  }

  private static long exec(String op, EmitterUse use, long arg) throws Throwable {
    byte[] bytes = methodBytes(op, use);
    Class<?> hidden =
        MethodHandles.lookup().defineHiddenClass(bytes, true).lookupClass();
    MethodHandle mh = MethodHandles.lookup().findStatic(hidden, "run",
        MethodType.methodType(long.class, long.class));
    return (long) mh.invoke(arg);
  }

  private static final long[] DIVIDENDS = {
      0L, 1L, -1L, 2L, -2L, 5L, -5L, 123456789L, -123456789L,
      Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, Long.MAX_VALUE - 1};

  private static final long[] SIGNED_DIVISORS = {
      3L, 7L, -7L, 9L, 10L, 100L, 1000003L, -1000003L,
      (1L << 31) + 1, Long.MAX_VALUE, Long.MIN_VALUE + 1,
      1L, -1L, 8L, Long.MIN_VALUE};

  private static void signedQuotRemDivMod() {
    for (long d : SIGNED_DIVISORS) {
      for (long n : DIVIDENDS) {
        try {
          long q = exec("quot",
              cb -> {
                EmitterSupport.emitQuotIntConst(cb, 0, d, 4);
                cb.lload(4);
              }, n);
          check("quot(" + n + "," + d + ")==" + (n / d), q == n / d);
        } catch (Throwable t) {
          check("quot(" + n + "," + d + ") runs: " + t, false);
        }
        try {
          long r = exec("rem",
              cb -> {
                EmitterSupport.emitRemIntConst(cb, 0, d, 4, 6);
                cb.lload(4);
              }, n);
          check("rem(" + n + "," + d + ")==" + (n % d), r == n % d);
        } catch (Throwable t) {
          check("rem(" + n + "," + d + ") runs: " + t, false);
        }
        try {
          long q = exec("div",
              cb -> {
                EmitterSupport.emitDivIntConst(cb, 0, d, 4, 6, 8, 10);
                cb.lload(4);
              }, n);
          check("div(" + n + "," + d + ")==" + Math.floorDiv(n, d),
              q == Math.floorDiv(n, d));
        } catch (Throwable t) {
          check("div(" + n + "," + d + ") runs: " + t, false);
        }
        try {
          long r = exec("mod",
              cb -> {
                EmitterSupport.emitModIntConst(cb, 0, d, 4, 6, 8, 10);
                cb.lload(4);
              }, n);
          check("mod(" + n + "," + d + ")==" + Math.floorMod(n, d),
              r == Math.floorMod(n, d));
        } catch (Throwable t) {
          check("mod(" + n + "," + d + ") runs: " + t, false);
        }
      }
    }
  }

  private static final long[] WORD_DIVISORS = {1L, 2L, 4L, 256L, 1L << 62, Long.MIN_VALUE};

  private static void wordPow2QuotRem() {
    for (long d : WORD_DIVISORS) {
      for (long n : DIVIDENDS) {
        int k = Long.numberOfTrailingZeros(d);
        try {
          long q = exec("quotWord",
              cb -> {
                EmitterSupport.emitQuotWordPow2(cb, 0, d, 4);
                cb.lload(4);
              }, n);
          check("quotWord(" + n + "," + d + ")==" + (n >>> k), q == (n >>> k));
        } catch (Throwable t) {
          check("quotWord(" + n + "," + d + ") runs: " + t, false);
        }
        try {
          long r = exec("remWord",
              cb -> {
                EmitterSupport.emitRemWordPow2(cb, 0, d, 4);
                cb.lload(4);
              }, n);
          check("remWord(" + n + "," + d + ")==" + (n & (d - 1)), r == (n & (d - 1)));
        } catch (Throwable t) {
          check("remWord(" + n + "," + d + ") runs: " + t, false);
        }
      }
    }
  }

  private static long narrowRef(int bits, boolean signed, long v) {
    if (signed) {
      int s = 64 - bits;
      return (v << s) >> s;
    }
    if (bits == 64) {
      return v;
    }
    return v & ((1L << bits) - 1);
  }

  private static final int[] WIDTHS = {1, 8, 16, 31, 32, 63, 64};

  private static final long[] NARROW_VALUES = {
      0L, 1L, -1L, 0xFFL, 0x100L, -256L,
      Long.MAX_VALUE, Long.MIN_VALUE, 0x123456789ABCDEF0L};

  private static void narrowExact() {
    for (int bits : WIDTHS) {
      for (boolean signed : new boolean[] {false, true}) {
        for (long v : NARROW_VALUES) {
          long want = narrowRef(bits, signed, v);
          try {
            long got = exec("narrow",
                cb -> {
                  cb.lload(0);
                  EmitterSupport.narrow(cb, bits, signed);
                }, v);
            check("narrow(" + bits + "," + signed + "," + v + ")==" + want, got == want);
          } catch (Throwable t) {
            check("narrow(" + bits + "," + signed + "," + v + ") runs: " + t, false);
          }
        }
      }
    }
  }

  private static void invalidWidthsRefused() {
    int[] bad = {0, -1, 65, 100, Integer.MIN_VALUE, Integer.MAX_VALUE};
    for (int bits : bad) {
      for (boolean signed : new boolean[] {false, true}) {
        final int b = bits;
        final boolean s = signed;
        expectRefusal("narrow(" + b + "," + s + ") refuses",
            cb -> EmitterSupport.narrow(cb, b, s));
      }
    }
  }

  private static void invalidDivisorsRefused() {
    expectRefusal("magicFor(0) refuses", cb -> EmitterSupport.magicFor(0));
    expectRefusal("magicFor(MIN_VALUE) refuses",
        cb -> EmitterSupport.magicFor(Long.MIN_VALUE));
    expectRefusal("emitQuotConstStack(0) refuses",
        cb -> EmitterSupport.emitQuotConstStack(cb, 0, 0L));
    expectRefusal("emitQuotIntConst(0) refuses",
        cb -> EmitterSupport.emitQuotIntConst(cb, 0, 0L, 2));
    expectRefusal("emitRemIntConst(0) refuses",
        cb -> EmitterSupport.emitRemIntConst(cb, 0, 0L, 2, 4));
    expectRefusal("emitQuotRemIntConst(0) refuses",
        cb -> EmitterSupport.emitQuotRemIntConst(cb, 0, 0L, 2, 4));
    expectRefusal("emitDivIntConst(0) refuses",
        cb -> EmitterSupport.emitDivIntConst(cb, 0, 0L, 2, 4, 6, 8));
    expectRefusal("emitModIntConst(0) refuses",
        cb -> EmitterSupport.emitModIntConst(cb, 0, 0L, 2, 4, 6, 8));
    long[] bad = {0L, 3L, 6L, -1L, Long.MAX_VALUE, Long.MIN_VALUE + 1};
    for (long d : bad) {
      final long div = d;
      expectRefusal("emitQuotWordPow2(" + div + ") refuses",
          cb -> EmitterSupport.emitQuotWordPow2(cb, 0, div, 2));
      expectRefusal("emitRemWordPow2(" + div + ") refuses",
          cb -> EmitterSupport.emitRemWordPow2(cb, 0, div, 2));
    }
  }

  private static void refusalIsAtomic() {
    try {
      byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.EmitAuditAtomic"),
          clb -> clb.withMethodBody("run",
              MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                try {
                  EmitterSupport.narrow(cb, 0, false);
                } catch (IllegalArgumentException expected) {
                  cb.lload(0);
                  cb.lreturn();
                  return;
                }
                throw new AssertionError("narrow(0) was silently accepted");
              }));
      Class<?> hidden =
          MethodHandles.lookup().defineHiddenClass(bytes, true).lookupClass();
      MethodHandle mh = MethodHandles.lookup().findStatic(hidden, "run",
          MethodType.methodType(long.class, long.class));
      long got = (long) mh.invoke(42L);
      check("refused narrow leaves a usable builder", got == 42L);
    } catch (Throwable t) {
      check("refused narrow leaves a usable builder: " + t, false);
    }
  }

  /** Runs every section. Returns the failure count. */
  public static int run() {
    checks = 0;
    failures = 0;
    try {
      invalidWidthsRefused();
    } catch (Exception e) {
      check("width section runs: " + e, false);
    }
    try {
      invalidDivisorsRefused();
    } catch (Exception e) {
      check("divisor section runs: " + e, false);
    }
    try {
      refusalIsAtomic();
    } catch (Exception e) {
      check("atomicity section runs: " + e, false);
    }
    try {
      signedQuotRemDivMod();
    } catch (Exception e) {
      check("signed section runs: " + e, false);
    }
    try {
      wordPow2QuotRem();
    } catch (Exception e) {
      check("word section runs: " + e, false);
    }
    try {
      narrowExact();
    } catch (Exception e) {
      check("narrow section runs: " + e, false);
    }
    System.out.println("checks=" + checks + " failures=" + failures);
    return failures;
  }

  public static void main(String[] args) {
    if (run() != 0) {
      System.exit(1);
    }
  }
}
