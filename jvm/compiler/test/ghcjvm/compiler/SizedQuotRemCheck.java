// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Focused Goal 0024 8/16-bit sized quotient/remainder checks: the eight
 * singles ({@code quot/rem} over {@code Int8#/Word8#/Int16#/Word16#}) plus
 * the four simultaneous {@code quotRem} pairs, each single cross-checked
 * against its pair slot and an independent {@link BigInteger} oracle.
 *
 * <p>Division by zero throws {@link ArithmeticException}: the same fail-fast
 * JVM path as the established scalar quot/rem emitters (never a returned
 * value, never {@code StackOverflowError}).
 */
public final class SizedQuotRemCheck {
  private SizedQuotRemCheck() {}

  private record Single(String name, Rep rep) {}
  private record Pair(String name, Rep rep) {}
  private record Suite(Single quot, Single rem, Pair pair, int bits, boolean signed) {}

  private static final SizedFamily FAMILY = new SizedFamily();

  private static final List<Suite> SUITES = List.of(
      new Suite(new Single("quotInt8#", Rep.INT8), new Single("remInt8#", Rep.INT8),
          new Pair("quotRemInt8#", Rep.INT8), 8, true),
      new Suite(new Single("quotWord8#", Rep.WORD8), new Single("remWord8#", Rep.WORD8),
          new Pair("quotRemWord8#", Rep.WORD8), 8, false),
      new Suite(new Single("quotInt16#", Rep.INT16), new Single("remInt16#", Rep.INT16),
          new Pair("quotRemInt16#", Rep.INT16), 16, true),
      new Suite(new Single("quotWord16#", Rep.WORD16), new Single("remWord16#", Rep.WORD16),
          new Pair("quotRemWord16#", Rep.WORD16), 16, false));

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  private static Primops.Emitter emitterOf(String name, boolean integrated) {
    if (integrated) {
      return Primops.spec(name).emitter();
    }
    Primops.Emitter emitter = FAMILY.emitters().get(name);
    require(emitter != null, "missing family emitter: " + name);
    return emitter;
  }

  /** Emit one result slot, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitSingle(String name, Primops.Emitter emitter) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.SizedQuotRemSingleStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_long,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          emitter.emit(cb, new int[] {0, 2}, new int[] {4});
          cb.lload(4);
          cb.lreturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, long.class));
  }

  /** Emit both result slots, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitPair(String name, Primops.Emitter emitter) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.SizedQuotRemPairStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          emitter.emit(cb, new int[] {0, 2}, new int[] {4, 6});
          cb.iconst_2();
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(4);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(6);
          cb.lastore();
          cb.areturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class));
  }

  private static long sizedResult(BigInteger value, int bits, boolean signed) {
    if (!signed) {
      return value.longValueExact();
    }
    return bits == 8 ? value.byteValue() : value.shortValue();
  }

  private static long canonical(long value, int bits, boolean signed) {
    if (signed) {
      return bits == 8 ? (byte) value : (short) value;
    }
    return value & ((1L << bits) - 1);
  }

  private static int checkOne(MethodHandle quot, MethodHandle rem, MethodHandle pair,
      String tag, long a, long b, int bits, boolean signed) throws Throwable {
    BigInteger[] exact = BigInteger.valueOf(a).divideAndRemainder(BigInteger.valueOf(b));
    long wantQ = sizedResult(exact[0], bits, signed);
    long wantR = sizedResult(exact[1], bits, signed);
    long gotQ = (long) quot.invokeExact(a, b);
    long gotR = (long) rem.invokeExact(a, b);
    long[] gotPair = (long[]) pair.invokeExact(a, b);
    require(gotQ == wantQ, tag + " quot " + a + "," + b + " want " + wantQ + " got " + gotQ);
    require(gotR == wantR, tag + " rem " + a + "," + b + " want " + wantR + " got " + gotR);
    require(Arrays.equals(gotPair, new long[] {wantQ, wantR}),
        tag + " pair " + a + "," + b + " want " + wantQ + "," + wantR
            + " got " + Arrays.toString(gotPair));
    return 1;
  }

  private static void mustThrow(MethodHandle op, String tag, long a, long b) {
    try {
      Object ignored = op.invoke(a, b);
      throw new AssertionError(tag + " division by zero returned " + ignored);
    } catch (ArithmeticException expected) {
      // Same fail-fast JVM path as the established scalar quot/rem emitters.
    } catch (Throwable t) {
      throw new AssertionError(tag + " division by zero threw " + t);
    }
  }

  private static int suite(Suite suite, boolean integrated) throws Throwable {
    MethodHandle quot = emitSingle(suite.quot().name(), emitterOf(suite.quot().name(), integrated));
    MethodHandle rem = emitSingle(suite.rem().name(), emitterOf(suite.rem().name(), integrated));
    MethodHandle pair = emitPair(suite.pair().name(), emitterOf(suite.pair().name(), integrated));
    int bits = suite.bits();
    boolean signed = suite.signed();
    String tag = suite.pair().name();
    long min = signed ? -(1L << (bits - 1)) : 0;
    long max = signed ? (1L << (bits - 1)) - 1 : (1L << bits) - 1;
    long[] edges = signed
        ? new long[] {min, min + 1, -7, -3, -1, 0, 1, 3, 7, max - 1, max}
        : new long[] {0, 1, 3, 7, 1L << (bits - 1), max - 1, max};
    int count = 0;
    for (long a : edges) {
      for (long b : edges) {
        if (b != 0) {
          count += checkOne(quot, rem, pair, tag, a, b, bits, signed);
        }
      }
    }
    if (bits == 8) {
      for (long a = min; a <= max; a++) {
        for (long b = min; b <= max; b++) {
          if (b != 0) {
            count += checkOne(quot, rem, pair, tag, a, b, bits, signed);
          }
        }
      }
    } else {
      // 16-bit space is too large to sweep; a fixed-seed sample plus the
      // edge cross product covers negatives, minBound/-1, and wrap cases.
      long seed = 0x514752454d313600L ^ (signed ? 0x9e3779b97f4a7c15L : 0xbf58476d1ce4e5b9L);
      int sampled = 0;
      while (sampled < 2048) {
        seed ^= seed << 13;
        seed ^= seed >>> 7;
        seed ^= seed << 17;
        long a = canonical(seed, bits, signed);
        seed ^= seed << 13;
        seed ^= seed >>> 7;
        seed ^= seed << 17;
        long b = canonical(seed, bits, signed);
        if (b == 0) {
          continue;
        }
        count += checkOne(quot, rem, pair, tag, a, b, bits, signed);
        sampled++;
      }
    }
    for (long a : new long[] {1, min}) {
      mustThrow(quot, tag + "/quot", a, 0);
      mustThrow(rem, tag + "/rem", a, 0);
      mustThrow(pair, tag + "/pair", a, 0);
    }
    System.out.println("ok " + suite.quot().name() + " + " + suite.rem().name() + " + "
        + suite.pair().name() + " verified emit/run (" + count + " cases x3 emitters"
        + (integrated ? ", registered" : "") + ")");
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

  private static void registeredSingle(Single single) {
    Primops.Spec spec = Primops.spec(single.name());
    require(spec.arity() == 2 && spec.results() == 1
        && spec.argReps().equals(List.of(single.rep(), single.rep()))
        && spec.resultReps().equals(List.of(single.rep())),
        "wrong registered shape: " + single.name());
    List<Rep> pair = List.of(single.rep(), single.rep());
    List<Rep> one = List.of(single.rep());
    require(admit(single.name(), pair, one, 2).refusal() == null,
        "positive admission: " + single.name());
    require(admit(single.name(), pair, one, 1).refusal() != null,
        "wrong arity admitted: " + single.name());
    require(admit(single.name(), pair, pair, 2).refusal() != null,
        "wrong result count admitted: " + single.name());
    require(admit(single.name(), List.of(Rep.DOUBLE, single.rep()), one, 2).refusal() != null,
        "wrong operand rep admitted: " + single.name());
    require(admit(single.name(), pair, List.of(Rep.DOUBLE), 2).refusal() != null,
        "wrong result rep admitted: " + single.name());
  }

  private static void registeredPair(Pair pair) {
    Primops.Spec spec = Primops.spec(pair.name());
    List<Rep> both = List.of(pair.rep(), pair.rep());
    require(spec.arity() == 2 && spec.results() == 2
        && spec.argReps().equals(both) && spec.resultReps().equals(both),
        "wrong registered shape: " + pair.name());
    require(admit(pair.name(), both, both, 2).refusal() == null,
        "positive admission: " + pair.name());
    require(admit(pair.name(), both, both, 1).refusal() != null,
        "wrong arity admitted: " + pair.name());
    require(admit(pair.name(), both, List.of(pair.rep()), 2).refusal() != null,
        "wrong result count admitted: " + pair.name());
    require(admit(pair.name(), List.of(Rep.DOUBLE, pair.rep()), both, 2).refusal() != null,
        "wrong operand rep admitted: " + pair.name());
    require(admit(pair.name(), both, List.of(pair.rep(), Rep.DOUBLE), 2).refusal() != null,
        "wrong result rep admitted: " + pair.name());
  }

  private static final Set<String> WORD_ENTRIES =
      Set.of("wq8", "wr8", "wq16", "wr16", "pw8", "pw16");
  private static final Set<String> PAIR_ENTRIES = Set.of("pq8", "pw8", "pq16", "pw16");

  /** Run actual frontend/compiler output against independently captured native cases. */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var input = jar.getInputStream(entry)) {
            files.put(entry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Pattern pair = Pattern.compile(
        "\\(\"([a-z0-9]+)\",(-?\\d+),(-?\\d+),\\((-?\\d+),(-?\\d+)\\)\\)");
    Pattern single = Pattern.compile("\\(\"([a-z0-9]+)\",(-?\\d+),(-?\\d+),(-?\\d+)\\)");
    Set<String> seen = new HashSet<>();
    Map<String, Info> infos = new HashMap<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      Matcher isPair = pair.matcher(line);
      Matcher isSingle = single.matcher(line);
      boolean wide = isPair.matches();
      require(wide || isSingle.matches(), "invalid native case: " + line);
      Matcher parsed = wide ? isPair : isSingle;
      String name = parsed.group(1);
      require((wide && PAIR_ENTRIES.contains(name))
          || (!wide && !PAIR_ENTRIES.contains(name)
              && (WORD_ENTRIES.contains(name) || name.matches("[qr](8|16)"))),
          "unknown native entry: " + name);
      Info entry = infos.get(name);
      if (entry == null) {
        String rep = WORD_ENTRIES.contains(name) ? "word" : "int";
        List<String> results = wide ? List.of(rep, rep) : List.of(rep);
        entry = linker.link("SizedQuotRemSlice", name, 2, List.of(rep, rep), results);
        infos.put(name, entry);
      }
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(wide ? 2 : 1, 0));
      fiber.w[0] = Long.parseLong(parsed.group(2));
      fiber.w[1] = Long.parseLong(parsed.group(3));
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      if (wide) {
        require(fiber.w[0] == Long.parseLong(parsed.group(4))
            && fiber.w[1] == Long.parseLong(parsed.group(5)),
            "native/JVM mismatch: " + line + " JVM=(" + fiber.w[0] + "," + fiber.w[1] + ")");
      } else {
        require(fiber.w[0] == Long.parseLong(parsed.group(4)),
            "native/JVM mismatch: " + line + " JVM=(" + fiber.w[0] + ")");
      }
      seen.add(name);
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    require(count == 120 && seen.size() == 12, "incomplete native corpus: " + count + " " + seen);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    boolean integrated;
    if (args.length == 0) {
      integrated = false;
    } else if (args.length == 1 && args[0].equals("--registered")) {
      integrated = true;
    } else {
      System.err.println(
          "usage: SizedQuotRemCheck [--registered] | --haskell PROGRAM.jar NATIVE.txt");
      System.exit(2);
      return;
    }
    if (integrated) {
      for (Suite suite : SUITES) {
        registeredSingle(suite.quot());
        registeredSingle(suite.rem());
        registeredPair(suite.pair());
      }
      System.out.println("ok 12 registered Spec shapes + admission");
    }
    int total = 0;
    for (Suite suite : SUITES) {
      total += suite(suite, integrated);
    }
    // Adjacent established rows retain their arithmetic and result order.
    MethodHandle widePair = emitPair("quotRemInt#", new IntFamily().emitters().get("quotRemInt#"));
    long[] wide = (long[]) widePair.invokeExact(-7L, 3L);
    require(Arrays.equals(wide, new long[] {-2, -1}), "adjacent quotRemInt#: " + Arrays.toString(wide));
    MethodHandle wideQuot = emitSingle("quotInt#", new IntFamily().emitters().get("quotInt#"));
    MethodHandle wideRem = emitSingle("remInt#", new IntFamily().emitters().get("remInt#"));
    require((long) wideQuot.invokeExact(-7L, 3L) == -2, "adjacent quotInt#");
    require((long) wideRem.invokeExact(-7L, 3L) == -1, "adjacent remInt#");
    System.out.println("ok adjacent quotInt#/remInt#/quotRemInt#");
    System.out.println("PASS cases=" + total);
  }
}
