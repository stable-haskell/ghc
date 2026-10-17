// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;

/**
 * Checks for the T1 text transport plus the retained API-writer path.
 *
 * <p>Vectors: the frozen example parses, builds (and equals the canonical
 * {@link IrV0#plusOne()} worker), emits through {@link IrBodyEmitter},
 * and computes {@code x + 1} with Java-long wraparound over
 * {@code 0, 1, -1, maxBound, minBound} via a hidden-class stub. One case
 * per T1 refusal class, plus builder refusals reached through transport,
 * plus a no-transport-bypass guard (the execution path under test goes
 * only through {@link IrTransport#parse}; {@link IrV0} itself offers no
 * text/byte codec and {@link IrTransport} exposes no bytecode).
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/ir/IrV0.java
 * jvm/compiler/src/ghcjvm/compiler/ir/IrTransport.java
 * jvm/compiler/src/ghcjvm/compiler/ir/IrBodyEmitter.java
 * jvm/compiler/src/ghcjvm/compiler/Primops.java
 * jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java
 * jvm/compiler/src/ghcjvm/compiler/IntFamily.java
 * jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java
 * jvm/compiler/test/ghcjvm/compiler/ir/IrTransportCheck.java
 * && java -cp <classes> ghcjvm.compiler.ir.IrTransportCheck}.
 */
public final class IrTransportCheck {
  private IrTransportCheck() {}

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

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      System.err.println("usage: IrTransportCheck");
      System.exit(2);
    }
    frozenExampleEndToEnd();
    t1Refusals();
    builderRefusalsViaTransport();
    noTransportBypass();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("IrTransportCheck: " + checks + " checks passed");
  }

  /**
   * The frozen example decodes to the canonical worker and the emitted
   * stub computes {@code x + 1} over the five boundary values.
   */
  private static void frozenExampleEndToEnd() throws Throwable {
    IrV0.IrFunc f = IrTransport.parse(IrTransport.EXAMPLE);
    check("example parses", f != null);
    check("example builds canonical plusOne worker", IrV0.plusOne().equals(f));
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ir.IrTransportStub");
    byte[] bytes = IrBodyEmitter.emitClass(f, cd, "op");
    check("emitted class verifies", ClassFile.of().verify(bytes).isEmpty());
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle op = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
    long[] samples = {0L, 1L, -1L, Long.MAX_VALUE, Long.MIN_VALUE};
    boolean ok = true;
    for (long x : samples) {
      long got = (long) op.invokeExact(x);
      if (got != x + 1) {
        ok = false;
        System.err.println("FAIL sample x=" + x + " got=" + got);
      }
    }
    check("stub computes x+1 over 0,1,-1,maxBound,minBound", ok);
  }

  /** One case per T1 refusal class; all fail-closed as Refused. */
  private static void t1Refusals() {
    expectRefused("T1 null transport", () -> IrTransport.parse(null));
    StringBuilder big = new StringBuilder("(irv0 0 f ");
    while (big.length() <= 4096) {
      big.append("(const 1) ");
    }
    String over = big.toString().stripTrailing() + ")";
    expectRefused("T1 over-4096 bytes", () -> IrTransport.parse(over));
    expectRefused("T1 non-ASCII bytes",
        () -> IrTransport.parse("(irv0 0 plusOn\u00e9 (param 0))"));
    expectRefused("T1 tab rejected",
        () -> IrTransport.parse("(irv0 0 f\t(param 0))"));
    expectRefused("T1 wrong head",
        () -> IrTransport.parse("(irv1 0 f (param 0))"));
    expectRefused("T1 wrong version",
        () -> IrTransport.parse("(irv0 1 f (param 0))"));
    expectRefused("T1 bad name (leading digit)",
        () -> IrTransport.parse("(irv0 0 1bad (param 0))"));
    expectRefused("T1 bad name (too long)",
        () -> IrTransport.parse("(irv0 0 " + "a".repeat(65) + " (param 0))"));
    expectRefused("T1 unknown node head",
        () -> IrTransport.parse("(irv0 0 f (param 0) (mul 0 0))"));
    expectRefused("T1 bad uint syntax (leading zero)",
        () -> IrTransport.parse("(irv0 0 f (param 01))"));
    expectRefused("T1 bad uint syntax (sign)",
        () -> IrTransport.parse("(irv0 0 f (param -1))"));
    expectRefused("T1 uint out of range (64)",
        () -> IrTransport.parse("(irv0 0 f (param 64))"));
    expectRefused("T1 bad int64 syntax (plus)",
        () -> IrTransport.parse("(irv0 0 f (const +1))"));
    expectRefused("T1 bad int64 syntax (empty)",
        () -> IrTransport.parse("(irv0 0 f (const ))"));
    expectRefused("T1 int64 out of range (2^63)",
        () -> IrTransport.parse("(irv0 0 f (const 9223372036854775808))"));
    expectRefused("T1 int64 out of range (-2^63-1)",
        () -> IrTransport.parse("(irv0 0 f (const -9223372036854775809))"));
    expectRefused("T1 wrong spacing (double space)",
        () -> IrTransport.parse("(irv0 0 f  (param 0))"));
    expectRefused("T1 wrong spacing (leading space)",
        () -> IrTransport.parse(" (irv0 0 f (param 0))"));
    expectRefused("T1 wrong spacing (missing space)",
        () -> IrTransport.parse("(irv0 0 f(param 0))"));
    expectRefused("T1 wrong spacing (space before paren)",
        () -> IrTransport.parse("(irv0 0 f (param 0 )(add 0 0))"));
    expectRefused("T1 empty node list",
        () -> IrTransport.parse("(irv0 0 f)"));
    expectRefused("T1 trailing bytes (space)",
        () -> IrTransport.parse(IrTransport.EXAMPLE + " "));
    expectRefused("T1 trailing bytes (node)",
        () -> IrTransport.parse(IrTransport.EXAMPLE + "(param 0)"));
    StringBuilder many = new StringBuilder("(irv0 0 f");
    for (int i = 0; i < 65; i++) {
      many.append(" (const ").append(i).append(')');
    }
    String over65 = many + ")";
    expectRefused("T1 more than 64 nodes", () -> IrTransport.parse(over65));
    check("65-node vector is within 4096 bytes", over65.length() <= 4096);
  }

  /** Builder refusals still bind on the decode path (fail-closed). */
  private static void builderRefusalsViaTransport() {
    expectRefused("R5 forward reference via transport",
        () -> IrTransport.parse("(irv0 0 f (add 0 1))"));
    expectRefused("R5 operand out of range via transport",
        () -> IrTransport.parse("(irv0 0 f (param 0) (add 0 9))"));
    expectRefused("R7 non-dense param via transport",
        () -> IrTransport.parse("(irv0 0 f (param 1))"));
    expectRefused("R7 duplicate param via transport",
        () -> IrTransport.parse("(irv0 0 f (param 0) (param 0))"));
    expectRefused("emitter refuses two-param worker", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p0 = b.param(0);
      int p1 = b.param(1);
      int r = b.primAddInt(p0, p1);
      IrV0.IrFunc f = b.finish("two", r);
      IrBodyEmitter.emitClass(f, ClassDesc.of("ghcjvm.compiler.ir.TwoStub"), "op");
    });
  }

  /**
   * No-transport-bypass guard: the product path under test goes only
   * through {@link IrTransport#parse} into {@link IrBodyEmitter}; the
   * builder itself exposes no text/byte codec and the transport exposes
   * no bytecode.
   */
  private static void noTransportBypass() {
    boolean noCodec = java.util.Arrays.stream(IrV0.class.getMethods())
        .map(java.lang.reflect.Method::getName)
        .noneMatch(n ->
            n.equalsIgnoreCase("parse") || n.equalsIgnoreCase("encode")
                || n.equalsIgnoreCase("decode") || n.equalsIgnoreCase("toBytes")
                || n.equalsIgnoreCase("fromBytes") || n.equalsIgnoreCase("serialize")
                || n.equalsIgnoreCase("deserialize"));
    check("no text/byte codec on IrV0", noCodec);
    boolean transportClean = java.util.Arrays.stream(IrTransport.class.getMethods())
        .filter(m -> m.getDeclaringClass() == IrTransport.class)
        .noneMatch(m ->
            m.getReturnType() == byte[].class
                || m.getReturnType().getName().startsWith("java.lang.classfile"));
    check("no bytecode out of IrTransport", transportClean);
    boolean emitterTakesFunc = java.util.Arrays.stream(IrBodyEmitter.class.getMethods())
        .filter(m -> m.getDeclaringClass() == IrBodyEmitter.class)
        .anyMatch(m -> java.util.Arrays.asList(m.getParameterTypes())
            .contains(IrV0.IrFunc.class));
    check("IrBodyEmitter consumes finished IrFunc", emitterTakesFunc);
  }
}
