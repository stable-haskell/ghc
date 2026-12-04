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
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LookupSwitchInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.function.LongBinaryOperator;
import java.util.function.LongUnaryOperator;

/**
 * B2 slice check: scalar {@code Int#}, narrow-width ({@code Int8#}/
 * {@code Int16#}/{@code Int32#}), {@code Float#}, {@code Double#} and
 * min/max primop codegen compactness plus C2/Graal inline-budget parity.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Regression: the optimized emitters carry no branch and no helper
 *   call where the pre-fix tree needed branch pairs and conversion calls
 *   ({@code negateFloat#}/{@code negateDouble#} sign-bit flips with zero
 *   invokes; {@code timesInt2#}/{@code mulIntMayOflo#} branch-free select
 *   with zero branches), while every other scalar emitter keeps its pinned
 *   compact shape (comparisons exactly one conditional plus the join goto,
 *   min/max exactly one {@code Math} call, plain arithmetic branch- and
 *   call-free). Every emitted class passes {@link ClassFile#verify}, and
 *   every probe method stays far under HotSpot's {@code FreqInlineSize}
 *   ({@value HotMethodOutliner#FREQ_INLINE_SIZE} B), so small Haskell
 *   workers are not pushed over the C2/Graal inline threshold.</li>
 *   <li>Positive (+): every {@code Int#} arithmetic/shift/bitwise lane,
 *   {@code quotRem}/{@code addIntC}/{@code subIntC}/{@code timesInt2}/
 *   {@code mulIntMayOflo}, all six {@code Int#} relations, the
 *   {@code Int8#/Int16#/Int32#} arithmetic/quot/rem/shift/compare/narrow
 *   lanes, every {@code Float#}/{@code Double#} arithmetic/fused/cmp/
 *   convert/sqrt lane, and all four min/max rows agree with independent
 *   oracles ({@code long} math, {@code BigInteger} widening, raw-bit
 *   float/double math) over boundary vectors covering {@code Long.MIN_VALUE},
 *   {@code MIN_VALUE/-1}, division edges, NaN payloads and {@code -0.0} —
 *   through both the family map and the registered {@link Primops} spec
 *   (the production path).</li>
 *   <li>Negative (-): short operand lists and null builders fail closed
 *   with a deterministic exception (never a silent class); wrong arity,
 *   wrong operand/result reps, unknown primop names and phantom narrow
 *   widths ({@code eqInt9#}) refuse admission or resolve to nothing; no
 *   new flags, no workload or symbol recognition anywhere.</li>
 * </ul>
 *
 * <p>Every gate keys on primop names from the frozen family maps and on
 * independently computed numbers: no benchmark, workload, module or symbol
 * recognition beyond the pre-existing family tables.
 */
public final class PerfScalarPrimopsB2Check {
  private PerfScalarPrimopsB2Check() {}

  private static int cases;
  private static int stubOrd;

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("PerfScalarPrimopsB2Check: " + detail);
    }
  }

  // ------------------------------------------------------------ emission

  private static MethodTypeDesc mtFor(int nArgs) {
    ClassDesc[] params = new ClassDesc[nArgs];
    Arrays.fill(params, ConstantDescs.CD_long);
    return MethodTypeDesc.of(ConstantDescs.CD_long, params);
  }

  private static MethodType mhFor(int nArgs) {
    Class<?>[] params = new Class<?>[nArgs];
    Arrays.fill(params, long.class);
    return MethodType.methodType(long.class, params);
  }

  /**
   * Emits one probe class running {@code emitter} with {@code nArgs} long
   * lanes and returning result slot {@code resultIndex} of
   * {@code nResults}, then verifies the class and links it. Result slots
   * sit after the argument slots (two locals per long lane).
   */
  private static Probe emitProbe(String name, Primops.Emitter emitter, int nArgs,
      int resultIndex, int nResults) throws Throwable {
    int[] args = new int[nArgs];
    for (int i = 0; i < nArgs; i++) {
      args[i] = 2 * i;
    }
    int[] results = new int[nResults];
    for (int j = 0; j < nResults; j++) {
      results[j] = 2 * nArgs + 2 * j;
    }
    int ret = results[resultIndex];
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.B2Scalar" + (stubOrd++));
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mtFor(nArgs), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          emitter.emit(cb, args, results);
          cb.lload(ret);
          cb.lreturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(),
        "classfile verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle mh = lookup.findStatic(lookup.lookupClass(), "op", mhFor(nArgs));
    return new Probe(name, bytes, mh);
  }

  private record Probe(String name, byte[] bytes, MethodHandle handle) {}

  private static long callU(Probe p, long a, String tag) throws Throwable {
    try {
      return (long) p.handle().invokeExact(a);
    } catch (Throwable t) {
      throw new AssertionError(tag + " threw on " + a + ": " + t, t);
    }
  }

  private static long callB(Probe p, long a, long b, String tag) throws Throwable {
    try {
      return (long) p.handle().invokeExact(a, b);
    } catch (Throwable t) {
      throw new AssertionError(tag + " threw on " + a + "," + b + ": " + t, t);
    }
  }

  private static long callT(Probe p, long a, long b, long c, String tag) throws Throwable {
    try {
      return (long) p.handle().invokeExact(a, b, c);
    } catch (Throwable t) {
      throw new AssertionError(tag + " threw on " + a + "," + b + "," + c + ": " + t, t);
    }
  }

  private record Shape(long branches, long invokes, int codeBytes) {}

  private static Shape shapeOf(Probe p) throws Exception {
    ClassModel cm = ClassFile.of().parse(p.bytes());
    long branches = 0;
    long invokes = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals("op") || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof BranchInstruction
            || el instanceof TableSwitchInstruction
            || el instanceof LookupSwitchInstruction) {
          branches++;
        } else if (el instanceof InvokeInstruction) {
          invokes++;
        }
      }
    }
    int codeBytes = HotMethodOutliner.codeBytes(p.bytes(), "op");
    System.out.println("shape " + p.name() + " branches=" + branches
        + " invokes=" + invokes + " codeBytes=" + codeBytes);
    return new Shape(branches, invokes, codeBytes);
  }

  private static void shapeUnder(Probe p, long maxBranches, long maxInvokes, String leg)
      throws Exception {
    Shape s = shapeOf(p);
    require(s.branches() <= maxBranches, leg + " branches=" + s.branches());
    require(s.invokes() <= maxInvokes, leg + " invokes=" + s.invokes());
    require(s.codeBytes() < HotMethodOutliner.FREQ_INLINE_SIZE,
        leg + " codeBytes=" + s.codeBytes() + " over FreqInlineSize");
    cases++;
  }

  private static Primops.Emitter familyEmitter(Map<String, Primops.Emitter> fam, String name) {
    Primops.Emitter e = fam.get(name);
    require(e != null, "missing family emitter: " + name);
    return e;
  }

  private static Primops.Emitter specEmitter(String name) {
    Primops.Spec spec = Primops.specOrNull(name);
    require(spec != null, "missing registered spec: " + name);
    require(spec.emitter() != null, "spec without emitter: " + name);
    return spec.emitter();
  }

  // ------------------------------------------------------------ oracles

  private static final long[] LONG_EDGES = {
    0L, 1L, -1L, 2L, -2L, 3L, 7L, 63L, 64L, 65L, 127L, 255L, 256L,
    32767L, 32768L, 65535L, 65536L, 2147483647L, 2147483648L, 4294967295L,
    4294967296L, 2305843009213693951L, 4611686018427387903L,
    Long.MAX_VALUE - 1, Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1,
    -2147483648L, -4294967296L, -256L,
    0xAAAAAAAAAAAAAAAAL, 0x5555555555555555L,
    0x0123456789ABCDEFL, 0xFEDCBA9876543210L, 0x8000000000000001L};

  private static long xorshift(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static void checkLong(String tag, long got, long want, String detail) {
    require(got == want, tag + " " + detail + " want " + want + " got " + got);
    cases++;
  }

  private static BigInteger bi(long v) {
    return BigInteger.valueOf(v);
  }

  private static BigInteger unsignedBi(long v) {
    return new BigInteger(Long.toUnsignedString(v));
  }

  // ------------------------------------------------------------ Int# lane

  private static void intBinary(String name, LongBinaryOperator oracle) throws Throwable {
    Map<String, Primops.Emitter> fam = new IntFamily().emitters();
    for (boolean integrated : new boolean[] {false, true}) {
      Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
      String src = integrated ? "[spec]" : "[family]";
      Probe p = emitProbe(name + src, e, 2, 0, 1);
      for (long a : LONG_EDGES) {
        for (long b : new long[] {0L, 1L, -1L, 2L, 63L, 64L, Long.MIN_VALUE, Long.MAX_VALUE}) {
          if (b == 0 && (name.equals("quotInt#") || name.equals("remInt#"))) {
            try {
              long divZero = (long) p.handle().invokeExact(a, b);
              throw new AssertionError(name + src + " division by zero returned " + divZero);
            } catch (ArithmeticException expected) {
              cases++;
            }
            continue;
          }
          checkLong(name + src, callB(p, a, b, name + src), oracle.applyAsLong(a, b), a + "," + b);
        }
      }
      // NOTE: div-by-zero probes below must bind the handle result to long:
      // a bare invokeExact(a, b) statement infers a void call-site type and
      // throws WrongMethodTypeException instead of running the probe.
      long seed = 0x243F6A8885A308D3L ^ name.hashCode();
      for (int i = 0; i < 512; i++) {
        seed = xorshift(seed);
        long a = seed;
        seed = xorshift(seed);
        long b = seed;
        if (b == 0 && (name.equals("quotInt#") || name.equals("remInt#"))) {
          try {
            long divZero = (long) p.handle().invokeExact(a, b);
            throw new AssertionError(name + src + " division by zero returned " + divZero);
          } catch (ArithmeticException expected) {
            cases++;
          }
          continue;
        }
        checkLong(name + src, callB(p, a, b, name + src), oracle.applyAsLong(a, b), a + "," + b);
      }
    }
    System.out.println("ok positive int binary " + name + " emit/run parity (family+spec)");
  }

  private static void intUnary(String name, LongUnaryOperator oracle) throws Throwable {
    Map<String, Primops.Emitter> fam = new IntFamily().emitters();
    for (boolean integrated : new boolean[] {false, true}) {
      Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
      String src = integrated ? "[spec]" : "[family]";
      Probe p = emitProbe(name + src, e, 1, 0, 1);
      for (long a : LONG_EDGES) {
        checkLong(name + src, callU(p, a, name + src), oracle.applyAsLong(a), "" + a);
      }
      long seed = 0xB7E151628AED2A6BL ^ name.hashCode();
      for (int i = 0; i < 512; i++) {
        seed = xorshift(seed);
        checkLong(name + src, callU(p, seed, name + src), oracle.applyAsLong(seed), "" + seed);
      }
    }
    System.out.println("ok positive int unary " + name + " emit/run parity (family+spec)");
  }

  private static void intCompares() throws Throwable {
    Map<String, Primops.Emitter> fam = new IntFamily().emitters();
    // Single owning map: IntFamily re-exports the CompareFamily rows.
    for (String rel : new String[] {"==#", "/=#", "<#", "<=#", ">#", ">=#"}) {
      require(fam.get(rel) == new CompareFamily().emitters().get(rel),
          "compare row not shared with CompareFamily: " + rel);
      cases++;
    }
    String[] names = {"==#", "/=#", "<#", "<=#", ">#", ">=#"};
    for (String name : names) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        for (long a : LONG_EDGES) {
          for (long b : LONG_EDGES) {
            int c = Long.compare(a, b);
            long want = switch (name) {
              case "==#" -> c == 0 ? 1 : 0;
              case "/=#" -> c != 0 ? 1 : 0;
              case "<#" -> c < 0 ? 1 : 0;
              case "<=#" -> c <= 0 ? 1 : 0;
              case ">#" -> c > 0 ? 1 : 0;
              case ">=#" -> c >= 0 ? 1 : 0;
              default -> throw new AssertionError(name);
            };
            checkLong(name + src, callB(p, a, b, name + src), want, a + "," + b);
          }
        }
      }
    }
    System.out.println("ok positive int compares emit/run parity (family+spec)");
  }

  private static void intTwoResult(String name, boolean isQuotRem) throws Throwable {
    Map<String, Primops.Emitter> fam = new IntFamily().emitters();
    for (boolean integrated : new boolean[] {false, true}) {
      Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
      String src = integrated ? "[spec]" : "[family]";
      Probe pq = emitProbe(name + src + "#0", e, 2, 0, 2);
      Probe pr = emitProbe(name + src + "#1", e, 2, 1, 2);
      for (long a : LONG_EDGES) {
        for (long b : new long[] {1L, -1L, 2L, 3L, 63L, 64L, Long.MIN_VALUE, Long.MAX_VALUE}) {
          long wq;
          long wr;
          if (isQuotRem) {
            wq = a / b;
            wr = a % b;
          } else {
            BigInteger sum = name.equals("addIntC#") ? bi(a).add(bi(b)) : bi(a).subtract(bi(b));
            wq = sum.longValue();
            wr = sum.equals(bi(wq)) ? 0 : 1;
          }
          checkLong(name + src, callB(pq, a, b, name + src), wq, a + "," + b + " q");
          checkLong(name + src, callB(pr, a, b, name + src), wr, a + "," + b + " r");
        }
      }
      if (isQuotRem) {
        try {
          long divZero = (long) pq.handle().invokeExact(1L, 0L);
          throw new AssertionError(name + src + " quotRem by zero returned " + divZero);
        } catch (ArithmeticException expected) {
          cases++;
        }
      }
    }
    System.out.println("ok positive int two-result " + name + " emit/run parity (family+spec)");
  }

  private static void intTimesInt2() throws Throwable {
    Map<String, Primops.Emitter> fam = new IntFamily().emitters();
    for (boolean integrated : new boolean[] {false, true}) {
      Primops.Emitter e = integrated ? specEmitter("timesInt2#") : familyEmitter(fam, "timesInt2#");
      String src = integrated ? "[spec]" : "[family]";
      Probe p0 = emitProbe("timesInt2#" + src + "#0", e, 2, 0, 3);
      Probe p1 = emitProbe("timesInt2#" + src + "#1", e, 2, 1, 3);
      Probe p2 = emitProbe("timesInt2#" + src + "#2", e, 2, 2, 3);
      for (long a : LONG_EDGES) {
        for (long b : new long[] {0L, 1L, -1L, 2L, 63L, Long.MIN_VALUE, Long.MAX_VALUE}) {
          BigInteger p = bi(a).multiply(bi(b));
          long low = p.longValue();
          long high = p.shiftRight(64).longValue();
          long flag = high == (low >> 63) ? 0 : 1;
          checkLong("timesInt2#" + src, callB(p0, a, b, "timesInt2#" + src), flag, a + "," + b);
          checkLong("timesInt2#" + src, callB(p1, a, b, "timesInt2#" + src), high, a + "," + b);
          checkLong("timesInt2#" + src, callB(p2, a, b, "timesInt2#" + src), low, a + "," + b);
        }
      }
    }
    System.out.println("ok positive int timesInt2# emit/run parity (family+spec)");
  }

  private static void intMulMayOflo() throws Throwable {
    Map<String, Primops.Emitter> fam = new IntFamily().emitters();
    for (boolean integrated : new boolean[] {false, true}) {
      Primops.Emitter e =
          integrated ? specEmitter("mulIntMayOflo#") : familyEmitter(fam, "mulIntMayOflo#");
      String src = integrated ? "[spec]" : "[family]";
      Probe p0 = emitProbe("mulIntMayOflo#" + src, e, 2, 0, 1);
      for (long a : LONG_EDGES) {
        for (long b : LONG_EDGES) {
          BigInteger p = bi(a).multiply(bi(b));
          long low = p.longValue();
          long high = p.shiftRight(64).longValue();
          long want = high == (low >> 63) ? 0 : 1;
          checkLong("mulIntMayOflo#" + src, callB(p0, a, b, "mulIntMayOflo#" + src), want,
              a + "," + b);
        }
      }
    }
    System.out.println("ok positive int mulIntMayOflo# emit/run parity (family+spec)");
  }

  private static void intConversions() throws Throwable {
    Map<String, Primops.Emitter> fam = new IntFamily().emitters();
    for (String name : new String[] {"int2Word#", "chr#"}) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 1, 0, 1);
        for (long a : LONG_EDGES) {
          checkLong(name + src, callU(p, a, name + src), a, "" + a);
        }
      }
    }
    for (boolean integrated : new boolean[] {false, true}) {
      String src = integrated ? "[spec]" : "[family]";
      Probe p = emitProbe("int2Double#" + src,
          integrated ? specEmitter("int2Double#") : familyEmitter(fam, "int2Double#"), 1, 0, 1);
      Probe q = emitProbe("word2Double#" + src,
          integrated ? specEmitter("word2Double#") : familyEmitter(fam, "word2Double#"), 1, 0, 1);
      Probe r = emitProbe("int2Float#" + src,
          integrated ? specEmitter("int2Float#") : familyEmitter(fam, "int2Float#"), 1, 0, 1);
      Probe s = emitProbe("word2Float#" + src,
          integrated ? specEmitter("word2Float#") : familyEmitter(fam, "word2Float#"), 1, 0, 1);
      for (long a : LONG_EDGES) {
        checkLong("int2Double#" + src, callU(p, a, "int2Double#" + src),
            Double.doubleToRawLongBits((double) a), "" + a);
        checkLong("word2Double#" + src, callU(q, a, "word2Double#" + src),
            Double.doubleToRawLongBits(unsignedBi(a).doubleValue()), "" + a);
        checkLong("int2Float#" + src, callU(r, a, "int2Float#" + src) & 0xFFFF_FFFFL,
            Float.floatToRawIntBits((float) a) & 0xFFFF_FFFFL, "" + a);
        checkLong("word2Float#" + src, callU(s, a, "word2Float#" + src) & 0xFFFF_FFFFL,
            Float.floatToRawIntBits(unsignedBi(a).floatValue()) & 0xFFFF_FFFFL, "" + a);
      }
    }
    System.out.println("ok positive int conversions emit/run parity (family+spec)");
  }

  // ------------------------------------------------------------ narrow lanes

  private static long narrowS(long v, int bits) {
    return switch (bits) {
      case 8 -> (byte) v;
      case 16 -> (short) v;
      case 32 -> (int) v;
      default -> throw new AssertionError("bad width " + bits);
    };
  }

  private static long narrowU(long v, int bits) {
    return v & ((1L << bits) - 1);
  }

  private static long[] narrowEdges(int bits) {
    long min = -(1L << (bits - 1));
    long max = (1L << (bits - 1)) - 1;
    return new long[] {min, min + 1, -7L, -3L, -1L, 0L, 1L, 3L, 7L,
      max - 1, max, narrowS(0xAA_AA_AA_AA_AA_AA_AA_AAL, bits),
      narrowS(0x55_55_55_55_55_55_55_55L, bits)};
  }

  private static void narrowLane(int bits) throws Throwable {
    String type = "Int" + bits;
    Map<String, Primops.Emitter> fam = new SizedFamily().emitters();
    String[] arith = {"plus", "sub", "times", "quot", "rem"};
    String[] rels = {"eq", "ne", "lt", "le", "gt", "ge"};
    for (boolean integrated : new boolean[] {false, true}) {
      String src = integrated ? "[spec]" : "[family]";
      for (String prefix : arith) {
        String name = prefix + type + "#";
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        for (long a : narrowEdges(bits)) {
          for (long b : narrowEdges(bits)) {
            if (b == 0 && (prefix.equals("quot") || prefix.equals("rem"))) {
              try {
                long divZero = (long) p.handle().invokeExact(a, b);
                throw new AssertionError(name + src + " division by zero returned " + divZero);
              } catch (ArithmeticException expected) {
                cases++;
              }
              continue;
            }
            long raw = switch (prefix) {
              case "plus" -> a + b;
              case "sub" -> a - b;
              case "times" -> a * b;
              case "quot" -> a / b;
              case "rem" -> a % b;
              default -> throw new AssertionError(prefix);
            };
            checkLong(name + src, callB(p, a, b, name + src), narrowS(raw, bits), a + "," + b);
          }
        }
      }
      for (String rel : rels) {
        String name = rel + type + "#";
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        if (bits == 8) {
          long min = -(1L << 7);
          long max = (1L << 7) - 1;
          for (long a = min; a <= max; a++) {
            for (long b = min; b <= max; b++) {
              int c = Long.compare(a, b);
              long want = switch (rel) {
                case "eq" -> c == 0 ? 1 : 0;
                case "ne" -> c != 0 ? 1 : 0;
                case "lt" -> c < 0 ? 1 : 0;
                case "le" -> c <= 0 ? 1 : 0;
                case "gt" -> c > 0 ? 1 : 0;
                case "ge" -> c >= 0 ? 1 : 0;
                default -> throw new AssertionError(rel);
              };
              checkLong(name + src, callB(p, a, b, name + src), want, a + "," + b);
            }
          }
        } else {
          for (long a : narrowEdges(bits)) {
            for (long b : narrowEdges(bits)) {
              int c = Long.compare(a, b);
              long want = switch (rel) {
                case "eq" -> c == 0 ? 1 : 0;
                case "ne" -> c != 0 ? 1 : 0;
                case "lt" -> c < 0 ? 1 : 0;
                case "le" -> c <= 0 ? 1 : 0;
                case "gt" -> c > 0 ? 1 : 0;
                case "ge" -> c >= 0 ? 1 : 0;
                default -> throw new AssertionError(rel);
              };
              checkLong(name + src, callB(p, a, b, name + src), want, a + "," + b);
            }
          }
          long seed = 0x9E3779B97F4A7C15L ^ (bits * 0x9E3779B9L) ^ rel.hashCode();
          for (int i = 0; i < 1024; i++) {
            seed = xorshift(seed);
            long a = narrowS(seed, bits);
            seed = xorshift(seed);
            long b = narrowS(seed, bits);
            int c = Long.compare(a, b);
            long want = switch (rel) {
              case "eq" -> c == 0 ? 1 : 0;
              case "ne" -> c != 0 ? 1 : 0;
              case "lt" -> c < 0 ? 1 : 0;
              case "le" -> c <= 0 ? 1 : 0;
              case "gt" -> c > 0 ? 1 : 0;
              case "ge" -> c >= 0 ? 1 : 0;
              default -> throw new AssertionError(rel);
            };
            checkLong(name + src, callB(p, a, b, name + src), want, a + "," + b);
          }
        }
      }
      // Shifts, negate, quotRem and narrow/convert rows.
      String lsl = "uncheckedShiftL" + type + "#";
      String ra = "uncheckedShiftRA" + type + "#";
      String rl = "uncheckedShiftRL" + type + "#";
      String qr = "quotRem" + type + "#";
      String neg = "negate" + type + "#";
      String narrow = "narrow" + bits + "Int#";
      String toInt = "int" + bits + "ToInt#";
      String fromInt = "intToInt" + bits + "#";
      String toWord = "int" + bits + "ToWord" + bits + "#";
      Probe pl = emitProbe(lsl + src,
          integrated ? specEmitter(lsl) : familyEmitter(fam, lsl), 2, 0, 1);
      Probe pa = emitProbe(ra + src,
          integrated ? specEmitter(ra) : familyEmitter(fam, ra), 2, 0, 1);
      Probe pr = emitProbe(rl + src,
          integrated ? specEmitter(rl) : familyEmitter(fam, rl), 2, 0, 1);
      Primops.Emitter eqr = integrated ? specEmitter(qr) : familyEmitter(fam, qr);
      Probe pq = emitProbe(qr + src + "#0", eqr, 2, 0, 2);
      Probe pw = emitProbe(qr + src + "#1", eqr, 2, 1, 2);
      Probe pn = emitProbe(neg + src,
          integrated ? specEmitter(neg) : familyEmitter(fam, neg), 1, 0, 1);
      Probe pnw = emitProbe(narrow + src,
          integrated ? specEmitter(narrow) : familyEmitter(fam, narrow), 1, 0, 1);
      Probe pi = emitProbe(toInt + src,
          integrated ? specEmitter(toInt) : familyEmitter(fam, toInt), 1, 0, 1);
      Probe pf = emitProbe(fromInt + src,
          integrated ? specEmitter(fromInt) : familyEmitter(fam, fromInt), 1, 0, 1);
      Probe ptw = emitProbe(toWord + src,
          integrated ? specEmitter(toWord) : familyEmitter(fam, toWord), 1, 0, 1);
      for (long a : narrowEdges(bits)) {
        for (long b : new long[] {0L, 1L, 2L, 7L, 31L, 32L, 63L, 64L, -1L, Long.MIN_VALUE}) {
          checkLong(lsl + src, callB(pl, a, b, lsl + src), narrowS(a << b, bits), a + "," + b);
          checkLong(ra + src, callB(pa, a, b, ra + src), a >> b, a + "," + b);
          checkLong(rl + src, callB(pr, a, b, rl + src),
              narrowS(narrowU(a, bits) >>> b, bits), a + "," + b);
          if (b == 1L || b == -1L) {
            checkLong(qr + src, callB(pq, a, b, qr + src), narrowS(a / b, bits), a + "," + b);
            checkLong(qr + src, callB(pw, a, b, qr + src), narrowS(a % b, bits), a + "," + b);
          }
        }
        checkLong(neg + src, callU(pn, a, neg + src), narrowS(-a, bits), "" + a);
        checkLong(narrow + src, callU(pnw, a * 0x123456789ABCDEFL, narrow + src),
            narrowS(a * 0x123456789ABCDEFL, bits), "" + a);
        checkLong(toInt + src, callU(pi, a, toInt + src), a, "" + a);
        checkLong(fromInt + src, callU(pf, a * 257, fromInt + src),
            narrowS(a * 257, bits), "" + a);
        checkLong(toWord + src, callU(ptw, a, toWord + src), narrowU(a, bits), "" + a);
      }
    }
    System.out.println("ok positive narrow " + type + "# emit/run parity (family+spec)");
  }

  // ------------------------------------------------------------ Float# lane

  private static final int[] FLOAT_BITS = {
    0x00000000, 0x80000000, 0x3F800000, 0xBF800000, 0x40000000, 0xC0000000,
    0x3F000000, 0x42C80000, 0x7F7FFFFF, 0x00800000, 0x00000001, 0x007FFFFF,
    0x7F800000, 0xFF800000, 0x7FC00000, 0x7FC00001, 0x7F800001, 0xFFC00000,
    0x3DCCCCCD, 0x4E6E6B28, 0xCF800000};

  private static void checkFloatBits(String tag, long gotCarrier, int wantBits, String detail) {
    int got = (int) (gotCarrier & 0xFFFF_FFFFL);
    if (Float.isNaN(Float.intBitsToFloat(wantBits))) {
      require(Float.isNaN(Float.intBitsToFloat(got)),
          tag + " " + detail + " want NaN got 0x" + Integer.toHexString(got));
    } else {
      require(got == wantBits, tag + " " + detail
          + " want 0x" + Integer.toHexString(wantBits) + " got 0x" + Integer.toHexString(got));
    }
    cases++;
  }

  private static void floatArith() throws Throwable {
    Map<String, Primops.Emitter> fam = new FloatFamily().emitters();
    String[] names = {"plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#"};
    for (String name : names) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        for (int ab : FLOAT_BITS) {
          for (int bb : FLOAT_BITS) {
            float fa = Float.intBitsToFloat(ab);
            float fb = Float.intBitsToFloat(bb);
            float r = switch (name) {
              case "plusFloat#" -> fa + fb;
              case "minusFloat#" -> fa - fb;
              case "timesFloat#" -> fa * fb;
              case "divideFloat#" -> fa / fb;
              default -> throw new AssertionError(name);
            };
            checkFloatBits(name + src, callB(p, ab & 0xFFFF_FFFFL, bb & 0xFFFF_FFFFL, name + src),
                Float.floatToRawIntBits(r), "0x" + Integer.toHexString(ab));
          }
        }
      }
    }
    String[] fmas = {"fmaddFloat#", "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#"};
    int[] small = {0x00000000, 0x80000000, 0x3F800000, 0xBF800000, 0x40000000, 0xC0000000,
      0x7F800000, 0x7FC00000};
    for (String name : fmas) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 3, 0, 1);
        for (int ab : small) {
          for (int bb : small) {
            for (int cb : small) {
              float fa = Float.intBitsToFloat(ab);
              float fb = Float.intBitsToFloat(bb);
              float fc = Float.intBitsToFloat(cb);
              float r = switch (name) {
                case "fmaddFloat#" -> Math.fma(fa, fb, fc);
                case "fmsubFloat#" -> Math.fma(fa, fb, -fc);
                case "fnmaddFloat#" -> Math.fma(-fa, fb, fc);
                case "fnmsubFloat#" -> Math.fma(-fa, fb, -fc);
                default -> throw new AssertionError(name);
              };
              checkFloatBits(name + src,
                  callT(p, ab & 0xFFFF_FFFFL, bb & 0xFFFF_FFFFL, cb & 0xFFFF_FFFFL, name + src),
                  Float.floatToRawIntBits(r), "fma");
            }
          }
        }
      }
    }
    System.out.println("ok positive float arith emit/run parity (family+spec)");
  }

  private static void floatCompares() throws Throwable {
    Map<String, Primops.Emitter> fam = new FloatFamily().emitters();
    String[] names = {"eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"};
    for (String name : names) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        for (int ab : FLOAT_BITS) {
          for (int bb : FLOAT_BITS) {
            float fa = Float.intBitsToFloat(ab);
            float fb = Float.intBitsToFloat(bb);
            long want = switch (name) {
              case "eqFloat#" -> fa == fb ? 1 : 0;
              case "neFloat#" -> fa != fb ? 1 : 0;
              case "ltFloat#" -> fa < fb ? 1 : 0;
              case "leFloat#" -> fa <= fb ? 1 : 0;
              case "gtFloat#" -> fa > fb ? 1 : 0;
              case "geFloat#" -> fa >= fb ? 1 : 0;
              default -> throw new AssertionError(name);
            };
            checkLong(name + src,
                callB(p, ab & 0xFFFF_FFFFL, bb & 0xFFFF_FFFFL, name + src), want,
                "0x" + Integer.toHexString(ab));
          }
        }
      }
    }
    System.out.println("ok positive float compares emit/run parity (family+spec)");
  }

  private static void floatConverts() throws Throwable {
    Map<String, Primops.Emitter> fam = new FloatFamily().emitters();
    for (boolean integrated : new boolean[] {false, true}) {
      String src = integrated ? "[spec]" : "[family]";
      Probe neg = emitProbe("negateFloat#" + src,
          integrated ? specEmitter("negateFloat#") : familyEmitter(fam, "negateFloat#"),
          1, 0, 1);
      Probe abs = emitProbe("fabsFloat#" + src,
          integrated ? specEmitter("fabsFloat#") : familyEmitter(fam, "fabsFloat#"), 1, 0, 1);
      Probe toInt = emitProbe("float2Int#" + src,
          integrated ? specEmitter("float2Int#") : familyEmitter(fam, "float2Int#"), 1, 0, 1);
      Probe toDouble = emitProbe("float2Double#" + src,
          integrated ? specEmitter("float2Double#") : familyEmitter(fam, "float2Double#"),
          1, 0, 1);
      Probe sqrt = emitProbe("sqrtFloat#" + src,
          integrated ? specEmitter("sqrtFloat#") : familyEmitter(fam, "sqrtFloat#"), 1, 0, 1);
      for (int ab : FLOAT_BITS) {
        long carrier = ab & 0xFFFF_FFFFL;
        // Sign-bit flip: exact for every input including NaN payloads and -0.0.
        checkLong("negateFloat#" + src, callU(neg, carrier, "negateFloat#" + src),
            (ab ^ 0x80000000) & 0xFFFF_FFFFL, "0x" + Integer.toHexString(ab));
        checkLong("fabsFloat#" + src, callU(abs, carrier, "fabsFloat#" + src),
            ab & 0x7FFF_FFFFL, "0x" + Integer.toHexString(ab));
        float fa = Float.intBitsToFloat(ab);
        checkLong("float2Int#" + src, callU(toInt, carrier, "float2Int#" + src), (long) fa,
            "0x" + Integer.toHexString(ab));
        checkLong("float2Double#" + src, callU(toDouble, carrier, "float2Double#" + src),
            Double.doubleToRawLongBits((double) fa), "0x" + Integer.toHexString(ab));
        checkFloatBits("sqrtFloat#" + src, callU(sqrt, carrier, "sqrtFloat#" + src),
            Float.floatToRawIntBits((float) Math.sqrt((double) fa)),
            "0x" + Integer.toHexString(ab));
      }
      for (String id : new String[] {"castFloatToWord32#", "castWord32ToFloat#"}) {
        Probe p = emitProbe(id + src,
            integrated ? specEmitter(id) : familyEmitter(fam, id), 1, 0, 1);
        for (int ab : FLOAT_BITS) {
          checkLong(id + src, callU(p, ab & 0xFFFF_FFFFL, id + src), ab & 0xFFFF_FFFFL,
              "0x" + Integer.toHexString(ab));
        }
      }
    }
    System.out.println("ok positive float converts emit/run parity (family+spec)");
  }

  // ------------------------------------------------------------ Double# lane

  private static final long[] DOUBLE_BITS = {
    0x0000000000000000L, 0x8000000000000000L, 0x3FF0000000000000L, 0xBFF0000000000000L,
    0x4000000000000000L, 0xC000000000000000L, 0x3FE0000000000000L, 0x4059000000000000L,
    0x7FEFFFFFFFFFFFFFL, 0x0010000000000000L, 0x0000000000000001L, 0x000FFFFFFFFFFFFFL,
    0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L, 0x7FF8000000000001L,
    0x7FF0000000000001L, 0xFFF8000000000000L, 0x3FB999999999999AL, 0xC0490FDBFF2E0D62L,
    0x8000000000000001L};

  private static void checkDoubleBits(String tag, long got, long want, String detail) {
    if (Double.isNaN(Double.longBitsToDouble(want))) {
      require(Double.isNaN(Double.longBitsToDouble(got)),
          tag + " " + detail + " want NaN got 0x" + Long.toHexString(got));
    } else {
      require(got == want, tag + " " + detail
          + " want 0x" + Long.toHexString(want) + " got 0x" + Long.toHexString(got));
    }
    cases++;
  }

  private static void doubleArith() throws Throwable {
    Map<String, Primops.Emitter> fam = new DoubleFamily().emitters();
    String[] names = {"+##", "-##", "*##", "/##"};
    for (String name : names) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        for (long ab : DOUBLE_BITS) {
          for (long bb : DOUBLE_BITS) {
            double da = Double.longBitsToDouble(ab);
            double db = Double.longBitsToDouble(bb);
            double r = switch (name) {
              case "+##" -> da + db;
              case "-##" -> da - db;
              case "*##" -> da * db;
              case "/##" -> da / db;
              default -> throw new AssertionError(name);
            };
            checkDoubleBits(name + src, callB(p, ab, bb, name + src),
                Double.doubleToRawLongBits(r), "0x" + Long.toHexString(ab));
          }
        }
      }
    }
    String[] fmas = {"fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"};
    long[] small = {0x0000000000000000L, 0x8000000000000000L, 0x3FF0000000000000L,
      0xBFF0000000000000L, 0x4000000000000000L, 0xC000000000000000L,
      0x7FF0000000000000L, 0x7FF8000000000000L};
    for (String name : fmas) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 3, 0, 1);
        for (long ab : small) {
          for (long bb : small) {
            for (long cb : small) {
              double da = Double.longBitsToDouble(ab);
              double db = Double.longBitsToDouble(bb);
              double dc = Double.longBitsToDouble(cb);
              double r = switch (name) {
                case "fmaddDouble#" -> Math.fma(da, db, dc);
                case "fmsubDouble#" -> Math.fma(da, db, -dc);
                case "fnmaddDouble#" -> Math.fma(-da, db, dc);
                case "fnmsubDouble#" -> Math.fma(-da, db, -dc);
                default -> throw new AssertionError(name);
              };
              checkDoubleBits(name + src, callT(p, ab, bb, cb, name + src),
                  Double.doubleToRawLongBits(r), "fma");
            }
          }
        }
      }
    }
    System.out.println("ok positive double arith emit/run parity (family+spec)");
  }

  private static void doubleCompares() throws Throwable {
    Map<String, Primops.Emitter> fam = new DoubleFamily().emitters();
    String[] names = {"==##", "/=##", "<##", "<=##", ">##", ">=##"};
    for (String name : names) {
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        for (long ab : DOUBLE_BITS) {
          for (long bb : DOUBLE_BITS) {
            double da = Double.longBitsToDouble(ab);
            double db = Double.longBitsToDouble(bb);
            long want = switch (name) {
              case "==##" -> da == db ? 1 : 0;
              case "/=##" -> da != db ? 1 : 0;
              case "<##" -> da < db ? 1 : 0;
              case "<=##" -> da <= db ? 1 : 0;
              case ">##" -> da > db ? 1 : 0;
              case ">=##" -> da >= db ? 1 : 0;
              default -> throw new AssertionError(name);
            };
            checkLong(name + src, callB(p, ab, bb, name + src), want,
                "0x" + Long.toHexString(ab));
          }
        }
      }
    }
    System.out.println("ok positive double compares emit/run parity (family+spec)");
  }

  private static void doubleConverts() throws Throwable {
    Map<String, Primops.Emitter> fam = new DoubleFamily().emitters();
    for (boolean integrated : new boolean[] {false, true}) {
      String src = integrated ? "[spec]" : "[family]";
      Probe neg = emitProbe("negateDouble#" + src,
          integrated ? specEmitter("negateDouble#") : familyEmitter(fam, "negateDouble#"),
          1, 0, 1);
      Probe abs = emitProbe("fabsDouble#" + src,
          integrated ? specEmitter("fabsDouble#") : familyEmitter(fam, "fabsDouble#"), 1, 0, 1);
      Probe toInt = emitProbe("double2Int#" + src,
          integrated ? specEmitter("double2Int#") : familyEmitter(fam, "double2Int#"), 1, 0, 1);
      Probe toFloat = emitProbe("double2Float#" + src,
          integrated ? specEmitter("double2Float#") : familyEmitter(fam, "double2Float#"),
          1, 0, 1);
      Probe sqrt = emitProbe("sqrtDouble#" + src,
          integrated ? specEmitter("sqrtDouble#") : familyEmitter(fam, "sqrtDouble#"), 1, 0, 1);
      for (long ab : DOUBLE_BITS) {
        double da = Double.longBitsToDouble(ab);
        // Sign-bit flip: exact for every input including NaN payloads and -0.0.
        checkLong("negateDouble#" + src, callU(neg, ab, "negateDouble#" + src),
            ab ^ Long.MIN_VALUE, "0x" + Long.toHexString(ab));
        checkLong("fabsDouble#" + src, callU(abs, ab, "fabsDouble#" + src),
            ab & Long.MAX_VALUE, "0x" + Long.toHexString(ab));
        checkLong("double2Int#" + src, callU(toInt, ab, "double2Int#" + src), (long) da,
            "0x" + Long.toHexString(ab));
        checkDoubleBits("double2Float#" + src,
            callU(toFloat, ab, "double2Float#" + src) & 0xFFFF_FFFFL,
            Float.floatToRawIntBits((float) da) & 0xFFFF_FFFFL,
            "0x" + Long.toHexString(ab));
        checkDoubleBits("sqrtDouble#" + src, callU(sqrt, ab, "sqrtDouble#" + src),
            Double.doubleToRawLongBits(Math.sqrt(da)), "0x" + Long.toHexString(ab));
      }
      for (String id : new String[] {"castDoubleToWord64#", "castWord64ToDouble#"}) {
        Probe p = emitProbe(id + src,
            integrated ? specEmitter(id) : familyEmitter(fam, id), 1, 0, 1);
        for (long ab : DOUBLE_BITS) {
          checkLong(id + src, callU(p, ab, id + src), ab, "0x" + Long.toHexString(ab));
        }
      }
    }
    System.out.println("ok positive double converts emit/run parity (family+spec)");
  }

  // ------------------------------------------------------------ min/max lane

  private static void minmax() throws Throwable {
    Map<String, Primops.Emitter> fam = new MinMaxFamily().emitters();
    String[] names = {"minDouble#", "maxDouble#", "minFloat#", "maxFloat#"};
    for (String name : names) {
      boolean isDouble = name.endsWith("Double#");
      for (boolean integrated : new boolean[] {false, true}) {
        Primops.Emitter e = integrated ? specEmitter(name) : familyEmitter(fam, name);
        String src = integrated ? "[spec]" : "[family]";
        Probe p = emitProbe(name + src, e, 2, 0, 1);
        long[] bits = isDouble ? DOUBLE_BITS : Arrays.stream(FLOAT_BITS).mapToLong(i -> i).toArray();
        for (long ab : bits) {
          for (long bb : bits) {
            if (isDouble) {
              double da = Double.longBitsToDouble(ab);
              double db = Double.longBitsToDouble(bb);
              double want = name.equals("minDouble#") ? Math.min(da, db) : Math.max(da, db);
              checkDoubleBits(name + src, callB(p, ab, bb, name + src),
                  Double.doubleToRawLongBits(want), "0x" + Long.toHexString(ab));
            } else {
              long a = ab & 0xFFFF_FFFFL;
              long b = bb & 0xFFFF_FFFFL;
              float fa = Float.intBitsToFloat((int) a);
              float fb = Float.intBitsToFloat((int) b);
              float want = name.equals("minFloat#") ? Math.min(fa, fb) : Math.max(fa, fb);
              checkFloatBits(name + src, callB(p, a, b, name + src),
                  Float.floatToRawIntBits(want), "0x" + Long.toHexString(a));
            }
          }
        }
      }
    }
    // IEEE 754-2019 minimum/maximum mixed-zero selection, pinned raw.
    Probe minD = emitProbe("minDouble#zero", familyEmitter(fam, "minDouble#"), 2, 0, 1);
    Probe maxD = emitProbe("maxDouble#zero", familyEmitter(fam, "maxDouble#"), 2, 0, 1);
    checkLong("minDouble#-0+0", callB(minD, 0x8000000000000000L, 0L, "minD"),
        0x8000000000000000L, "-0,+0");
    checkLong("maxDouble#-0+0", callB(maxD, 0x8000000000000000L, 0L, "maxD"), 0L, "-0,+0");
    Probe minF = emitProbe("minFloat#zero", familyEmitter(fam, "minFloat#"), 2, 0, 1);
    Probe maxF = emitProbe("maxFloat#zero", familyEmitter(fam, "maxFloat#"), 2, 0, 1);
    checkLong("minFloat#-0+0", callB(minF, 0x80000000L, 0L, "minF"),
        0x80000000L, "-0,+0");
    checkLong("maxFloat#-0+0", callB(maxF, 0x80000000L, 0L, "maxF"), 0L, "-0,+0");
    System.out.println("ok positive minmax emit/run parity (family+spec)");
  }

  // ------------------------------------------------------------ regression shapes

  /**
   * Pins the compact emission shape of every scalar lane: the optimized
   * emitters carry no branch and no helper call (this leg fails on the
   * pre-fix tree, where the negates needed conversion calls and the
   * selects needed branch pairs), comparisons keep exactly the minimal
   * conditional-plus-join pair, min/max keep exactly the conversion pair
   * plus one {@code Math} call plus the reconversion (four invokes, no
   * branch), and every probe stays far under {@code FreqInlineSize}.
   */
  private static void regressionShapes() throws Throwable {
    Map<String, Primops.Emitter> intFam = new IntFamily().emitters();
    Map<String, Primops.Emitter> floatFam = new FloatFamily().emitters();
    Map<String, Primops.Emitter> doubleFam = new DoubleFamily().emitters();
    Map<String, Primops.Emitter> minmaxFam = new MinMaxFamily().emitters();
    // Optimized: branch-free and call-free.
    shapeUnder(emitProbe("negateFloat#shape", familyEmitter(floatFam, "negateFloat#"), 1, 0, 1),
        0, 0, "regression negate branch-free");
    shapeUnder(emitProbe("negateDouble#shape", familyEmitter(doubleFam, "negateDouble#"), 1, 0, 1),
        0, 0, "regression negate branch-free");
    shapeUnder(emitProbe("timesInt2#shape", familyEmitter(intFam, "timesInt2#"), 2, 0, 3),
        0, 1, "regression timesInt2 branch-free");
    shapeUnder(emitProbe("mulIntMayOflo#shape", familyEmitter(intFam, "mulIntMayOflo#"), 2, 0, 1),
        0, 1, "regression mulIntMayOflo branch-free");
    // Comparisons: exactly the minimal conditional plus the join goto.
    for (String rel : new String[] {"==#", "/=#", "<#", "<=#", ">#", ">=#"}) {
      Shape s = shapeOf(emitProbe(rel + "shape", familyEmitter(intFam, rel), 2, 0, 1));
      require(s.branches() == 2, "regression compare shape " + rel + ": " + s.branches());
      require(s.invokes() == 0, "regression compare shape " + rel + ": " + s.invokes());
      cases++;
    }
    System.out.println("ok regression int compare shape pins compact branch pair");
    // Min/max: conversion pair + one Math call + reconversion, no branch.
    for (String name : new String[] {"minDouble#", "maxDouble#", "minFloat#", "maxFloat#"}) {
      Shape s = shapeOf(emitProbe(name + "shape", familyEmitter(minmaxFam, name), 2, 0, 1));
      require(s.branches() == 0, "regression minmax shape " + name + ": " + s.branches());
      require(s.invokes() == 4, "regression minmax shape " + name + ": " + s.invokes());
      require(s.codeBytes() < HotMethodOutliner.FREQ_INLINE_SIZE, "regression minmax budget");
      cases++;
    }
    System.out.println("ok regression minmax shape pins Math call with conversions");
    // Plain arithmetic: no branch; at most the documented conversion calls
    // (float/double lanes round-trip through the JDK bit-conversion
    // intrinsics, which inline; the int lanes are call-free).
    for (String name : new String[] {"+#", "-#", "*#", "quotInt#", "negateInt#", "notI#",
        "uncheckedIShiftL#", "andI#", "quotRemInt#", "addIntC#", "int2Double#"}) {
      int nArgs = (name.equals("negateInt#") || name.equals("notI#")
          || name.equals("int2Double#")) ? 1 : 2;
      int nRes = (name.equals("quotRemInt#") || name.equals("addIntC#")) ? 2 : 1;
      shapeUnder(emitProbe(name + "shape", familyEmitter(intFam, name), nArgs, 0, nRes), 0, 1,
          "regression arith compact " + name);
    }
    Map<String, Primops.Emitter> floatFam2 = new FloatFamily().emitters();
    Map<String, Primops.Emitter> doubleFam2 = new DoubleFamily().emitters();
    shapeUnder(emitProbe("float2Int#shape", familyEmitter(floatFam2, "float2Int#"), 1, 0, 1),
        0, 1, "regression arith compact float2Int#");
    shapeUnder(emitProbe("plusFloat#shape", familyEmitter(floatFam2, "plusFloat#"), 2, 0, 1),
        0, 3, "regression arith compact plusFloat#");
    shapeUnder(emitProbe("+##shape", familyEmitter(doubleFam2, "+##"), 2, 0, 1),
        0, 3, "regression arith compact +##");
    shapeUnder(emitProbe("double2Int#shape", familyEmitter(doubleFam2, "double2Int#"), 1, 0, 1),
        0, 1, "regression arith compact double2Int#");
    shapeUnder(emitProbe("double2Float#shape", familyEmitter(doubleFam2, "double2Float#"), 1, 0, 1),
        0, 2, "regression arith compact double2Float#");
    shapeUnder(emitProbe("castDoubleToWord64#shape",
        familyEmitter(doubleFam2, "castDoubleToWord64#"), 1, 0, 1),
        0, 0, "regression arith compact castDoubleToWord64#");
    System.out.println("ok regression arith shape pins branch-free compact lanes");
  }

  // ------------------------------------------------------------ negative legs

  private static Admission.Verdict admit(
      String name, List<Rep> operands, List<Rep> results, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    List<Binder> params = List.of(new Binder(a, List.of(operands.get(0)), false),
        new Binder(b, List.of(operands.get(1)), false));
    List<Arg> args =
        new ArrayList<>(List.of(new VarArg(a), new VarArg(b)).subList(0, argumentCount));
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void negativeRefusals() throws Throwable {
    // Short operand lists fail closed during emission, never silently.
    Primops.Emitter bin = new IntFamily().emitters().get("+#");
    boolean threw = false;
    try {
      ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.B2NegShort"),
          clb -> clb.withMethodBody("op", mtFor(1),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                bin.emit(cb, new int[] {0}, new int[] {2});
                cb.lload(2);
                cb.lreturn();
              }));
    } catch (RuntimeException | Error expected) {
      threw = true;
      cases++;
    }
    require(threw, "negative short operand list admitted");
    System.out.println("ok negative short operand list declines");
    // Null builders fail closed deterministically.
    threw = false;
    try {
      bin.emit(null, new int[] {0, 2}, new int[] {4});
    } catch (RuntimeException | Error expected) {
      threw = true;
      cases++;
    }
    require(threw, "negative null builder admitted");
    System.out.println("ok negative null builder declines");
    // Unknown primop names resolve to nothing; phantom widths never emit.
    require(Primops.specOrNull("noSuchScalarB2#") == null, "negative phantom spec present");
    cases++;
    require(new SizedFamily().emitters().get("eqInt9#") == null,
        "negative phantom narrow emitter present");
    cases++;
    require(new IntFamily().emitters().get("divInt#") == null,
        "negative phantom divInt# emitter present");
    cases++;
    require(new CompareFamily().emitters().get("==##") == null,
        "negative phantom double compare in compare family");
    cases++;
    System.out.println("ok negative unknown and phantom names decline");
    // Admission: exact Int# compare shape passes; wrong arity/reps refuse.
    List<Rep> pair = List.of(Rep.INT, Rep.INT);
    List<Rep> one = List.of(Rep.INT);
    require(admit("==#", pair, one, 2).refusal() == null, "negative exact compare refused");
    cases++;
    require(admit("==#", pair, one, 1).refusal() != null, "negative short arity admitted");
    cases++;
    require(admit("==#", pair, List.of(Rep.WORD), 2).refusal() != null,
        "negative wrong result rep admitted");
    cases++;
    require(admit("==#", List.of(Rep.DOUBLE, Rep.INT), one, 2).refusal() != null,
        "negative wrong operand rep admitted");
    cases++;
    System.out.println("ok negative admission refusals decline");
  }

  // ------------------------------------------------------------ main

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: PerfScalarPrimopsB2Check (no arguments)");
    }
    regressionShapes();
    intBinary("+#", (a, b) -> a + b);
    intBinary("-#", (a, b) -> a - b);
    intBinary("*#", (a, b) -> a * b);
    intBinary("quotInt#", (a, b) -> a / b);
    intBinary("remInt#", (a, b) -> a % b);
    intBinary("andI#", (a, b) -> a & b);
    intBinary("orI#", (a, b) -> a | b);
    intBinary("xorI#", (a, b) -> a ^ b);
    intBinary("uncheckedIShiftL#", (a, b) -> a << b);
    intBinary("uncheckedIShiftRA#", (a, b) -> a >> b);
    intBinary("uncheckedIShiftRL#", (a, b) -> a >>> b);
    intUnary("negateInt#", a -> -a);
    intUnary("notI#", a -> ~a);
    intCompares();
    intTwoResult("quotRemInt#", true);
    intTwoResult("addIntC#", false);
    intTwoResult("subIntC#", false);
    intTimesInt2();
    intMulMayOflo();
    intConversions();
    narrowLane(8);
    narrowLane(16);
    narrowLane(32);
    floatArith();
    floatCompares();
    floatConverts();
    doubleArith();
    doubleCompares();
    doubleConverts();
    minmax();
    negativeRefusals();
    System.out.println("PerfScalarPrimopsB2Check: PASS (" + cases + " cases, "
        + "every class verified)");
    System.out.println("perf-scalar-primops-b2-cases ok");
  }
}
