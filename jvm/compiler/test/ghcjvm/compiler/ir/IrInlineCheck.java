// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.List;
import java.util.function.IntSupplier;

/**
 * Checks for {@link IrBodyEmitter#emitInline}: the canonical
 * {@code plusOne} worker inlined into a caller-owned method computes
 * {@code x + 1} with Java-long wraparound, and the fail-closed vectors
 * refuse.
 *
 * <p>The composed method stages its argument in caller local 10 (poisoning
 * slot 0 afterwards, so a hardcoded slot-0 read would fail), allocates
 * inline temporaries from a counter starting at 12, inlines the worker,
 * and returns the reported result slot. Boundary samples cover both long
 * wraps ({@code MAX_VALUE -> MIN_VALUE} and {@code MIN_VALUE}).
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/ir/IrV0.java
 * jvm/compiler/src/ghcjvm/compiler/ir/IrBodyEmitter.java
 * jvm/compiler/src/ghcjvm/compiler/Primops.java
 * jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java
 * jvm/compiler/src/ghcjvm/compiler/IntFamily.java
 * jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java
 * jvm/compiler/test/ghcjvm/compiler/ir/IrInlineCheck.java
 * && java -cp <classes> ghcjvm.compiler.ir.IrInlineCheck}.
 */
public final class IrInlineCheck {
  private IrInlineCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static void expectRefused(String name, Runnable body) {
    boolean refused = false;
    try {
      body.run();
    } catch (IrV0.Refused expected) {
      refused = true;
    }
    check(name, refused);
  }

  /**
   * Runs {@code emitInline} inside a throwaway caller method body so
   * refusal vectors that need a non-null builder still fail-closed as
   * {@link IrV0.Refused}.
   */
  private static void expectInlineRefused(String name, IrV0.IrFunc func,
      int argumentWordSlot, IntSupplier allocator) {
    expectRefused(name, () -> {
      ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ir.IrInlineRefuseStub");
      MethodTypeDesc mt =
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("m", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            IrBodyEmitter.emitInline(cb, func, argumentWordSlot, allocator);
          }));
    });
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      System.err.println("usage: IrInlineCheck");
      System.exit(2);
    }
    inlineComputesXPlusOne();
    refusals();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("IrInlineCheck: " + checks + " checks passed");
  }

  /**
   * Composes a real caller-owned method around {@code emitInline}: the
   * argument is staged in caller local 10, slot 0 is poisoned, inline
   * temporaries come from a counter, and the returned result slot is
   * loaded and returned. The stub must compute {@code x + 1} over the
   * boundary values including both long wraps.
   */
  private static void inlineComputesXPlusOne() throws Throwable {
    IrV0.IrFunc f = IrV0.plusOne();
    int[] resultSlot = new int[1];
    int[] allocCalls = new int[1];
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ir.IrInlineStub");
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody("op", mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.lload(0);
          cb.lstore(10);
          // Poison slot 0: the inline body must read the staged
          // argumentWordSlot 10, never a hardcoded slot 0.
          cb.ldc(0x5169_6E6C_696E_653FL);
          cb.lstore(0);
          int[] next = {12};
          IntSupplier allocator = () -> {
            allocCalls[0]++;
            int s = next[0];
            next[0] += 2;
            return s;
          };
          int result = IrBodyEmitter.emitInline(cb, f, 10, allocator);
          resultSlot[0] = result;
          cb.lload(result);
          cb.lreturn();
        }));
    check("allocator called once per node", allocCalls[0] == f.nodes().size());
    check("result slot is the last caller-allocated slot", resultSlot[0] == 16);
    check("inlined composition verifies", ClassFile.of().verify(bytes).isEmpty());
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle op = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
    long[] samples = {0L, 1L, -1L, 41L, Long.MAX_VALUE, Long.MIN_VALUE,
        Long.MAX_VALUE - 1};
    boolean ok = true;
    for (long x : samples) {
      long got = (long) op.invokeExact(x);
      if (got != x + 1) {
        ok = false;
        System.err.println("FAIL sample x=" + x + " got=" + got);
      }
    }
    check("inlined plusOne computes x+1 over " + samples.length
        + " samples incl both long wraps", ok);
  }

  /** Refusal vectors: two params, unknown opcode, and null inputs. */
  private static void refusals() {
    IrV0.Builder two = new IrV0.Builder();
    int p0 = two.param(0);
    int p1 = two.param(1);
    IrV0.IrFunc twoParams = two.finish("two", two.primAddInt(p0, p1));
    expectInlineRefused("two params refused",
        twoParams, 10, () -> 100);
    IrV0.IrFunc unknown = new IrV0.IrFunc("bad",
        List.of(new IrV0.Node(999, IrV0.Ty.I64, 0, new int[] {})), 0);
    expectInlineRefused("unknown opcode refused",
        unknown, 10, () -> 100);
    expectRefused("null builder refused",
        () -> IrBodyEmitter.emitInline(null, IrV0.plusOne(), 10, () -> 100));
    expectInlineRefused("null function refused", null, 10, () -> 100);
    expectInlineRefused("null allocator refused", IrV0.plusOne(), 10, null);
  }
}
