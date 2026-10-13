// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Addr;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.List;
import java.util.Map;

/**
 * W2-R1 ADDR-ORD checks: {@code ltAddr#}, {@code leAddr#}, {@code gtAddr#},
 * {@code geAddr#} and {@code neAddr#} ({@code Addr# -> Addr# -> Int#},
 * saturated shape (2, 1)) against an independent unsigned {@link
 * Long#compareUnsigned} reference.
 *
 * <p>Main always runs two phases: direct emitter emit/verify/run over
 * pure-token pairs (passes pre-wiring), then the Spec/admission gate (fails
 * pre-wiring with {@code unsupported primop}, proving failing-first). The
 * whole main stays red until the coordinator wires {@code compareSpec(e,
 * name, Rep.ADDR)} for the five names in {@code registerEqAddrFamily} plus
 * AR-6/counts; only then is it green end to end.
 */
public final class AddrCmpCheck {
  private AddrCmpCheck() {}

  private static final List<String> NAMES =
      List.of("ltAddr#", "leAddr#", "gtAddr#", "geAddr#", "neAddr#");

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /** Emit one result slot, verify the class, then invoke it through the JVM. */
  private static MethodHandle emit(String name, Primops.Emitter emitter) throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.AddrCmpStub"),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR, CD_ADDR),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[] {0, 1}, new int[] {2});
              cb.lload(2);
              cb.lreturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, Addr.class, Addr.class));
  }

  /** Independent oracle: unsigned order for the row, token inequality for ne. */
  private static long expect(String name, long a, long b) {
    int c = Long.compareUnsigned(a, b);
    return switch (name) {
      case "ltAddr#" -> c < 0 ? 1 : 0;
      case "leAddr#" -> c <= 0 ? 1 : 0;
      case "gtAddr#" -> c > 0 ? 1 : 0;
      case "geAddr#" -> c >= 0 ? 1 : 0;
      case "neAddr#" -> a != b ? 1 : 0;
      default -> throw new IllegalArgumentException(name);
    };
  }

  private static void pair(MethodHandle op, String name, long a, long b) throws Throwable {
    long got = (long) op.invokeExact(Addr.pure(a), Addr.pure(b));
    long want = expect(name, a, b);
    require(got == want,
        name + " pure(" + a + "," + b + ") expected " + want + " got " + got);
  }

  private static void refuses(MethodHandle op, Addr a, Addr b, String label) throws Throwable {
    try {
      long got = (long) op.invokeExact(a, b);
      throw new AssertionError(label + " admitted, got " + got);
    } catch (IllegalStateException e) {
      require(e.getMessage() != null && e.getMessage().contains("REFUSED"),
          label + " non-REFUSED: " + e.getMessage());
    }
  }

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static int direct(String name, MethodHandle op) throws Throwable {
    // Equal (diagonal), adjacent (+-1), 0, and maxBound (all-bits-set, -1L)
    // plus 32-bit and sign-boundary edges; the unsigned oracle pins the
    // high-bit order (e.g. MIN_VALUE above 1).
    long[] edges = {0, 1, 2, 3, 7, 0xFFFFFFFFL, 0x100000000L, 0x100000001L,
        Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, -3L, -2L, -1L,
        0x0123456789ABCDEFL, 0xFEDCBA9876543210L};
    int count = 0;
    for (long a : edges) {
      for (long b : edges) {
        pair(op, name, a, b);
        count++;
      }
    }
    long seed = 0x414452434D50314CL;
    for (int i = 0; i < 256; i++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      pair(op, name, a, seed);
      count++;
    }
    negatives(op, name);
    return count;
  }

  private static void negatives(MethodHandle op, String name) throws Throwable {
    Addr pure = Addr.pure(1L);
    Addr stat = Addr.staticBytes(new byte[] {1, 2, 3});
    Addr sameOwner = stat.plus(0L);
    Addr sameOwnerOff = stat.plus(1L);
    Addr otherOwner = Addr.staticBytes(new byte[] {1, 2, 3});
    if (name.equals("neAddr#")) {
      // Inverted eq: cross-profile is unequal (1); static compares owner
      // identity plus token offset, like eqAddr#.
      require((long) op.invokeExact(pure, stat) == 1, "neAddr# pure/static");
      require((long) op.invokeExact(stat, pure) == 1, "neAddr# static/pure");
      require((long) op.invokeExact(stat, sameOwner) == 0, "neAddr# static self");
      require((long) op.invokeExact(stat, sameOwnerOff) == 1, "neAddr# static offset");
      require((long) op.invokeExact(stat, otherOwner) == 1, "neAddr# static owners");
      return;
    }
    // The order row refuses static and cross-profile operands (pre-existing
    // Addr.lt/le/gt/ge contract); same-owner static pairs refuse too.
    refuses(op, pure, stat, name + " pure/static");
    refuses(op, stat, pure, name + " static/pure");
    refuses(op, stat, sameOwner, name + " static/static same owner");
    refuses(op, stat, sameOwnerOff, name + " static/static same owner offset");
    refuses(op, stat, otherOwner, name + " static/static owners");
  }

  private static Admission.Verdict admit(
      String name, List<Rep> operands, List<Rep> results, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    List<Binder> params = List.of(new Binder(a, List.of(operands.get(0)), false),
        new Binder(b, List.of(operands.get(1)), false));
    List<Arg> args = List.<Arg>of(new VarArg(a), new VarArg(b)).subList(0, argumentCount);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registered(String name) {
    Primops.Spec spec = Primops.spec(name);
    require(spec.arity() == 2 && spec.results() == 1
        && spec.argReps().equals(List.of(Rep.ADDR, Rep.ADDR))
        && spec.resultReps().equals(List.of(Rep.INT)),
        "wrong registered shape: " + name);
    List<Rep> args = List.of(Rep.ADDR, Rep.ADDR);
    List<Rep> res = List.of(Rep.INT);
    require(admit(name, args, res, 2).refusal() == null,
        "positive admission: " + name);
    require(admit(name, args, res, 1).refusal() != null,
        "wrong arity admitted: " + name);
    require(admit(name, args, List.of(), 2).refusal() != null,
        "wrong result count admitted: " + name);
    require(admit(name, List.of(Rep.INT, Rep.ADDR),
        res, 2).refusal() != null, "wrong operand rep admitted: " + name);
    require(admit(name, args,
        List.of(Rep.WORD), 2).refusal() != null,
        "wrong result rep admitted: " + name);
  }

  public static void main(String[] args) throws Throwable {
    for (String name : NAMES) {
      int count = direct(name, emit(name, new EqAddrFamily().emitters().get(name)));
      System.out.println("ok " + name + " verified emit/run (" + count + " pairs + negatives)");
    }
    // Coordinator wiring gate: red until Spec+registration+AR-6 land.
    for (String name : NAMES) {
      registered(name);
      System.out.println("ok " + name + " spec shape and admission");
    }
  }
}
