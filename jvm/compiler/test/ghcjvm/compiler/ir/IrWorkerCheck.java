// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import ghcjvm.compiler.IntFamily;
import ghcjvm.compiler.Primops;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.List;

/**
 * Java-API consumer of raw-I64 IR v0 (test-only).
 *
 * <p>Builds the canonical {@code plusOne} worker through the committed
 * {@link IrV0} builder API, asserts its 3-node structure
 * ({@code Param}/{@code ConstI64(1)}/{@code PrimAddInt}), and drives the
 * reference {@link IntFamily} {@code +#} emitter path read-only to confirm
 * the worker's {@code PrimAddInt} maps to the {@code ladd} sequence (a
 * hidden-class stub emitting through the family emitter must compute
 * {@code x + 1} with Java-long wraparound).
 *
 * <p>Byte transport is explicitly NOT frozen by v0: this check asserts
 * {@link IrV0} offers no {@code encode}/{@code decode} entry point and
 * invents none.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/ir/IrV0.java
 * jvm/compiler/src/ghcjvm/compiler/Primops.java
 * jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java
 * jvm/compiler/src/ghcjvm/compiler/IntFamily.java
 * jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java [...]
 * jvm/compiler/test/ghcjvm/compiler/ir/IrWorkerCheck.java
 * && java -cp <classes> ghcjvm.compiler.ir.IrWorkerCheck}.
 */
public final class IrWorkerCheck {
  private IrWorkerCheck() {}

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
      System.err.println("usage: IrWorkerCheck");
      System.exit(2);
    }
    workerStructure();
    emitterMapping();
    refusalSpots();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("IrWorkerCheck: " + checks + " checks passed");
  }

  /** Canonical worker via builders; assert the 3-node structure. */
  private static void workerStructure() {
    IrV0.IrFunc f = IrV0.plusOne();
    check("name plusOne", "plusOne".equals(f.name()));
    check("3 nodes", f.nodes().size() == 3);
    check("root 2", f.root() == 2);
    List<IrV0.Node> ns = f.nodes();
    check("n0 Param I64 imm 0",
        ns.get(0).opcode() == IrV0.OP_PARAM
            && ns.get(0).ty() == IrV0.Ty.I64
            && ns.get(0).imm() == 0
            && ns.get(0).operands().length == 0);
    check("n1 ConstI64 1",
        ns.get(1).opcode() == IrV0.OP_CONST_I64
            && ns.get(1).ty() == IrV0.Ty.I64
            && ns.get(1).imm() == 1L
            && ns.get(1).operands().length == 0);
    check("n2 PrimAddInt(0,1)",
        ns.get(2).opcode() == IrV0.OP_PRIM_ADD_INT
            && ns.get(2).ty() == IrV0.Ty.I64
            && java.util.Arrays.equals(ns.get(2).operands(), new int[] {0, 1}));
    // The same worker built step-by-step through the public builder API.
    IrV0.Builder b = new IrV0.Builder();
    int p0 = b.param(0);
    int c1 = b.constI64(1L);
    int r = b.primAddInt(p0, c1);
    IrV0.IrFunc manual = b.finish("plusOne", r);
    check("manual builder reproduces canonical worker", manual.equals(f));
    check("kinds frozen",
        IrV0.nodeKinds().equals(List.of("Param", "ConstI64", "PrimAddInt")));
  }

  /**
   * Drive the reference {@code +#} emitter read-only: a stub whose body is
   * the family emitter must compute {@code x + 1} for the worker's constant.
   */
  private static void emitterMapping() throws Throwable {
    Primops.Emitter add = new IntFamily().emitters().get("+#");
    check("+# emitter present", add != null);
    if (add == null) {
      return;
    }
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ir.IrWorkerStub");
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody("op", mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // Worker input in slot 0; constant 1 staged in slot 2 so the
          // two-operand emitter shape matches the two IR operands.
          cb.lconst_1();
          cb.lstore(2);
          add.emit(cb, new int[] {0, 2}, new int[] {4});
          cb.lload(4);
          cb.lreturn();
        }));
    check("emitted stub verifies", ClassFile.of().verify(bytes).isEmpty());
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle op = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
    long[] samples = {0L, 1L, -1L, 41L, Long.MAX_VALUE, Long.MIN_VALUE,
        0x4a53544700240001L};
    boolean ok = true;
    for (long x : samples) {
      long got = (long) op.invokeExact(x);
      if (got != x + 1) {
        ok = false;
        System.err.println("FAIL sample x=" + x + " got=" + got);
      }
    }
    check("+# stub computes x+1 over " + samples.length + " samples", ok);
  }

  /** Refusal spot-checks plus the no-byte-transport guard. */
  private static void refusalSpots() {
    expectRefused("R5 forward reference", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      b.primAddInt(p, p + 7);
    });
    expectRefused("R7 duplicate param", () -> {
      IrV0.Builder b = new IrV0.Builder();
      b.param(0);
      b.param(0);
    });
    expectRefused("R8 empty finish", () -> new IrV0.Builder().finish("e", 0));
    expectRefused("R11 use after finish", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      int c = b.constI64(1L);
      b.finish("e", b.primAddInt(p, c));
      b.constI64(2L);
    });
    expectRefused("R13 blank name", () -> {
      IrV0.Builder b = new IrV0.Builder();
      int p = b.param(0);
      int c = b.constI64(1L);
      b.finish(" ", b.primAddInt(p, c));
    });
    boolean noCodec = java.util.Arrays.stream(IrV0.class.getMethods())
        .map(java.lang.reflect.Method::getName)
        .noneMatch(n ->
            n.equalsIgnoreCase("encode") || n.equalsIgnoreCase("decode")
                || n.equalsIgnoreCase("toBytes") || n.equalsIgnoreCase("fromBytes")
                || n.equalsIgnoreCase("serialize") || n.equalsIgnoreCase("deserialize"));
    check("no byte-transport API on IrV0", noCodec);
  }
}
