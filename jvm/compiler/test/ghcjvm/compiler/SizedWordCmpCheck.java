// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.*;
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
 * General narrow-integer comparison check (Goal 0005 pixel CmpWord8 slice):
 * every ordered/equality relation over every sub-64-bit lane emits
 * verifiable bytecode and evaluates exactly like the independent
 * signed/unsigned long oracle on canonical carriers.
 *
 * <p>Covered rows: {@code eq/ne/lt/le/gt/ge} over
 * {@code Int8#/Word8#/Int16#/Word16#/Int32#/Word32#}. Each row is emitted
 * twice -- once through the {@code sized} family map and once through the
 * registered {@link Primops} spec (the production path) -- and every
 * emitted class must pass {@link ClassFile#verify} with zero errors before
 * it is defined or executed. A verification failure here is the
 * fail-closed shape of the d4 {@code CmpWord8} emission defect (an
 * unbound branch target refusing class construction with exit 3), never
 * a silent miscompile.
 *
 * <p>Oracles are independent long math: signed lanes compare the
 * sign-extended carrier ({@code (byte)/(short)/(int)} cast order) and
 * unsigned lanes compare the zero-extended carrier
 * ({@link Long#compareUnsigned}), matching the frozen SizedFamily ABI
 * (canonical carriers in range; ordinary signed {@code lcmp} implements
 * unsigned order directly because bit 7/15/31 is not the long sign bit).
 * Contaminated upper bits are out of contract: producers mask to width,
 * so every input here is canonical.
 */
public final class SizedWordCmpCheck {
  private SizedWordCmpCheck() {}

  private record Lane(String name, Rep rep, int bits, boolean signed) {}

  private static final Map<String, Lane> LANES = Map.ofEntries(
      Map.entry("Int8", new Lane("Int8", Rep.INT8, 8, true)),
      Map.entry("Word8", new Lane("Word8", Rep.WORD8, 8, false)),
      Map.entry("Int16", new Lane("Int16", Rep.INT16, 16, true)),
      Map.entry("Word16", new Lane("Word16", Rep.WORD16, 16, false)),
      Map.entry("Int32", new Lane("Int32", Rep.INT32, 32, true)),
      Map.entry("Word32", new Lane("Word32", Rep.WORD32, 32, false)));

  private record Rel(String prefix) {}

  private static final List<Rel> RELS = List.of(
      new Rel("eq"), new Rel("ne"), new Rel("lt"),
      new Rel("le"), new Rel("gt"), new Rel("ge"));

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  private static Primops.Emitter emitterOf(String name, boolean integrated) {
    if (integrated) {
      return Primops.spec(name).emitter();
    }
    Primops.Emitter emitter = new SizedFamily().emitters().get(name);
    require(emitter != null, "missing family emitter: " + name);
    return emitter;
  }

  private static long canonical(long value, int bits, boolean signed) {
    if (signed) {
      return bits == 8 ? (byte) value : bits == 16 ? (short) value : (int) value;
    }
    return value & ((1L << bits) - 1);
  }

  /** Emit one comparison, verify the class, then invoke it through the JVM. */
  private static MethodHandle emit(String name, Primops.Emitter emitter) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.SizedWordCmpStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_long,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          emitter.emit(cb, new int[] {0, 2}, new int[] {4});
          cb.lload(4);
          cb.lreturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(),
        "classfile verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, long.class));
  }

  private static int checkOne(MethodHandle op, String tag, long a, long b,
      java.util.function.BiPredicate<Long, Long> holds) throws Throwable {
    long want = holds.test(a, b) ? 1 : 0;
    long got;
    try {
      got = (long) op.invokeExact(a, b);
    } catch (Throwable t) {
      throw new AssertionError(tag + " threw on " + a + "," + b + ": " + t, t);
    }
    require(got == want, tag + " " + a + "," + b + " want " + want + " got " + got);
    return 1;
  }

  private static int lane(String laneName, boolean integrated) throws Throwable {
    Lane lane = LANES.get(laneName);
    long min = lane.signed() ? -(1L << (lane.bits() - 1)) : 0;
    long max = lane.signed() ? (1L << (lane.bits() - 1)) - 1 : (1L << lane.bits()) - 1;
    long[] edges = lane.signed()
        ? new long[] {min, min + 1, -7, -3, -1, 0, 1, 3, 7, max - 1, max}
        : new long[] {0, 1, 3, 7, (1L << (lane.bits() - 1)) - 1,
            1L << (lane.bits() - 1), max - 1, max};
    int count = 0;
    for (Rel rel : RELS) {
      String primop = rel.prefix() + lane.name() + "#";
      MethodHandle op = emit(primop, emitterOf(primop, integrated));
      final boolean unsigned = !lane.signed();
      java.util.function.BiPredicate<Long, Long> holds = (a, b) -> {
        int c = unsigned ? Long.compareUnsigned(a, b) : Long.compare(a, b);
        return switch (rel.prefix()) {
          case "eq" -> c == 0;
          case "ne" -> c != 0;
          case "lt" -> c < 0;
          case "le" -> c <= 0;
          case "gt" -> c > 0;
          case "ge" -> c >= 0;
          default -> throw new AssertionError("bad relation " + rel.prefix());
        };
      };
      String tag = primop + (integrated ? "[spec]" : "[family]");
      for (long a : edges) {
        for (long b : edges) {
          count += checkOne(op, tag, a, b, holds);
        }
      }
      if (lane.bits() == 8) {
        // The 8-bit space is small enough to sweep: every one of the
        // 65,536 pairs pins the bit7 order boundary (bit 7 set is
        // magnitude, never a sign bit, on the long carrier) plus the
        // full eq/ne/lt/le/gt/ge table the CmpWord8 pixel case checks.
        for (long a = min; a <= max; a++) {
          for (long b = min; b <= max; b++) {
            count += checkOne(op, tag, a, b, holds);
          }
        }
      } else {
        // 16/32-bit spaces are too large to sweep; a fixed-seed sample
        // plus the edge cross product covers the sign/magnitude
        // boundaries and misaligned bit patterns.
        long seed = 0x514752454d313600L ^ (lane.bits() * 0x9e3779b97f4a7c15L)
            ^ (lane.signed() ? 0xbf58476d1ce4e5b9L : 0x94d049bb133111ebL);
        int sampled = 0;
        while (sampled < 2048) {
          seed ^= seed << 13;
          seed ^= seed >>> 7;
          seed ^= seed << 17;
          long a = canonical(seed, lane.bits(), lane.signed());
          seed ^= seed << 13;
          seed ^= seed >>> 7;
          seed ^= seed << 17;
          long b = canonical(seed, lane.bits(), lane.signed());
          count += checkOne(op, tag, a, b, holds);
          sampled++;
        }
      }
    }
    System.out.println("ok " + lane.name() + " comparisons verified emit/run"
        + (integrated ? " (registered spec)" : " (family)") + " (" + count + " cases)");
    return count;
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

  private static void registeredShape(String primop, Rep rep) {
    Primops.Spec spec = Primops.spec(primop);
    require(spec.arity() == 2 && spec.results() == 1
        && spec.argReps().equals(List.of(rep, rep))
        && spec.resultReps().equals(List.of(Rep.INT)),
        "wrong registered shape: " + primop);
    List<Rep> pair = List.of(rep, rep);
    List<Rep> one = List.of(Rep.INT);
    require(admit(primop, pair, one, 2).refusal() == null,
        "positive admission refused: " + primop);
    require(admit(primop, pair, one, 1).refusal() != null,
        "wrong arity admitted: " + primop);
    require(admit(primop, pair, pair, 2).refusal() != null,
        "wrong result rep admitted: " + primop);
    require(admit(primop, List.of(Rep.DOUBLE, rep), one, 2).refusal() != null,
        "wrong operand rep admitted: " + primop);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: SizedWordCmpCheck (no arguments)");
    }
    int count = 0;
    // Every relation row must resolve in both emitter maps: a missing
    // row refuses the program at compile time (the exit-3 emission
    // shape), never silently.
    for (String laneName : List.of("Int8", "Word8", "Int16", "Word16", "Int32", "Word32")) {
      Lane lane = LANES.get(laneName);
      for (Rel rel : RELS) {
        String primop = rel.prefix() + lane.name() + "#";
        require(new SizedFamily().emitters().get(primop) != null,
            "missing family emitter: " + primop);
        registeredShape(primop, lane.rep());
      }
    }
    // No phantom narrow width: a 9-bit (or any unlisted) comparison
    // name resolves nowhere and can never emit.
    require(new SizedFamily().emitters().get("eqWord9#") == null,
        "phantom narrow emitter present: eqWord9#");
    for (String laneName : LANES.keySet()) {
      count += lane(laneName, false);
      count += lane(laneName, true);
    }
    System.out.println("SizedWordCmpCheck: PASS (" + count + " comparison cases, "
        + "every class verified)");
  }
}
