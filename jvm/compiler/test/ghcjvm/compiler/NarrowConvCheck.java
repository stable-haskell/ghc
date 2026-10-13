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
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused Goal 0024 explicit-narrowing checks: {@code narrow8/16/32Int#} and
 * {@code narrow8/16/32Word#}, each emitted, classfile-verified, and executed
 * against an independent Java model plus actual frontend/compiler output
 * driven by pinned native captures.
 *
 * <p>Pinned semantics ({@code primops/vendor/primops.txt.pp} section
 * "Narrowings", byte-identical to the oracle GHC {@code primops.txt.pp}):
 * explicit narrowing of native-sized ints or words. {@code Int#} results
 * keep the low N bits sign-extended; {@code Word#} results keep the low N
 * bits zero-extended (masked). All six rows are {@code NoEffect}, total
 * ({@code can_fail=false}), and not target-defined, so there are no
 * UNDEF or native-divergent edges to quarantine: any JVM/native mismatch
 * fails loud with the raw native line quoted, the raw oracle bytes stay
 * preserved in the NATIVE capture, and nothing is normalized or relabeled.
 *
 * <p>Modes (exact; anything else prints usage to stderr and exits 2):
 * direct emitter emit/verify/run (default); {@code --registered} proves
 * the six registered Spec shapes and admission (positive plus wrong
 * arity, wrong result count, and wrong representation refusals) and runs
 * the suites through the registered emitters; {@code --haskell
 * PROGRAM.jar NATIVE.txt} runs actual frontend/compiler output through
 * the launcher's fiber protocol, re-verifies the native input order
 * against {@link #INPUTS}, and prints each native line only after its
 * JVM result slot matches.
 */
public final class NarrowConvCheck {
  private NarrowConvCheck() {}

  private record Narrow(String name, String entry, int bits, boolean signed, Rep rep) {}

  private static final SizedFamily FAMILY = new SizedFamily();

  private static final List<Narrow> OPS = List.of(
      new Narrow("narrow8Int#", "narrow8i", 8, true, Rep.INT),
      new Narrow("narrow16Int#", "narrow16i", 16, true, Rep.INT),
      new Narrow("narrow32Int#", "narrow32i", 32, true, Rep.INT),
      new Narrow("narrow8Word#", "narrow8w", 8, false, Rep.WORD),
      new Narrow("narrow16Word#", "narrow16w", 16, false, Rep.WORD),
      new Narrow("narrow32Word#", "narrow32w", 32, false, Rep.WORD));

  /**
   * Bit-identical to the input lists in {@code NarrowConvSliceNativeMain}
   * (same order, same 64-bit patterns; the harness re-verifies the order
   * per entry on every {@code --haskell} run). Per-width boundary values
   * around 2^(w-1) and 2^w, above-range and high-bit truncation cases,
   * and alternating/nibble bit patterns.
   */
  private static final long[] INPUTS = {
    0L, 1L, 2L, 3L, 126L, 127L, 128L, 129L, 254L, 255L, 256L, 257L, 511L, 512L,
    32766L, 32767L, 32768L, 32769L, 65534L, 65535L, 65536L, 65537L, 131071L, 131072L,
    2147483646L, 2147483647L, 2147483648L, 2147483649L,
    4294967294L, 4294967295L, 4294967296L, 4294967297L,
    9223372036854775806L, 9223372036854775807L,
    -1L, -2L, -3L, -127L, -128L, -129L, -255L, -256L,
    -32767L, -32768L, -32769L,
    -2147483647L, -2147483648L, -2147483649L,
    -4294967295L, -4294967296L,
    Long.MIN_VALUE, Long.MIN_VALUE + 1,
    81985529216486895L, -81985529216486896L,
    71777214294589695L, -71777214294589696L,
    6148914691236517205L, -6148914691236517206L,
    -2401053089206453570L
  };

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
  private static MethodHandle emitUnary(String name, Primops.Emitter emitter, int resultSlot)
      throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.NarrowConvUnaryStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          emitter.emit(cb, new int[] {0}, new int[] {resultSlot});
          cb.lload(resultSlot);
          cb.lreturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
  }

  /** Independent model: sign-extend (Int) or mask (Word) the low bits. */
  private static long expected(int bits, boolean signed, long input) {
    if (signed) {
      return (input << (64 - bits)) >> (64 - bits);
    }
    return input & ((1L << bits) - 1);
  }

  /**
   * Independent shape rule, stated via Java casts rather than the model:
   * sign-extension must round-trip through the narrow Java type and
   * zero-extension must leave no bit above the width.
   */
  private static boolean wellFormed(int bits, boolean signed, long value) {
    if (signed) {
      return switch (bits) {
        case 8 -> (long) (byte) value == value;
        case 16 -> (long) (short) value == value;
        case 32 -> (long) (int) value == value;
        default -> throw new AssertionError("width " + bits);
      };
    }
    return (value >>> bits) == 0;
  }

  private static int checkOne(MethodHandle separate, MethodHandle aliased,
      String tag, long input, int bits, boolean signed) throws Throwable {
    long want = expected(bits, signed, input);
    long got = (long) separate.invokeExact(input);
    require(got == want, tag + " input " + input + " want " + want + " got " + got);
    long again = (long) aliased.invokeExact(input);
    require(again == want, tag + " aliased input " + input + " want " + want + " got " + again);
    require(wellFormed(bits, signed, got), tag + " ill-formed result " + got);
    // High-bit truncation: only the low bits contribute.
    long masked = input & ((1L << bits) - 1);
    require(masked == input || (long) separate.invokeExact(masked) == want,
        tag + " truncation depends on high bits: " + input);
    return 1;
  }

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static int suite(Narrow op, boolean integrated) throws Throwable {
    require(INPUTS.length == 59, "INPUTS drift: " + INPUTS.length);
    MethodHandle separate = emitUnary(op.name(), emitterOf(op.name(), integrated), 4);
    MethodHandle aliased = emitUnary(op.name(), emitterOf(op.name(), integrated), 0);
    int bits = op.bits();
    boolean signed = op.signed();
    String tag = op.name();
    int count = 0;
    for (long input : INPUTS) {
      count += checkOne(separate, aliased, tag, input, bits, signed);
    }
    // Exhaust the low byte with both clean and contaminated higher bits.
    long high = ~((1L << 8) - 1);
    for (long low = 0; low < 256; low++) {
      count += checkOne(separate, aliased, tag, low, bits, signed);
      count += checkOne(separate, aliased, tag, low | high, bits, signed);
    }
    // Every bit position alone and everything-but-one.
    for (int bit = 0; bit < 64; bit++) {
      count += checkOne(separate, aliased, tag, 1L << bit, bits, signed);
      count += checkOne(separate, aliased, tag, ~(1L << bit), bits, signed);
    }
    // Fixed-seed sample over the full 64-bit input space.
    long seed = 0x4E4152524F57434L ^ ((long) bits << 32) ^ (signed ? 0x1L : 0x2L);
    for (int n = 0; n < 2048; n++) {
      seed = nextSeed(seed);
      count += checkOne(separate, aliased, tag, seed, bits, signed);
    }
    System.out.println("ok " + tag + " verified emit/run (" + count + " cases x2 layouts"
        + (integrated ? ", registered" : "") + ")");
    return count;
  }

  private static Admission.Verdict admit(
      String name, Rep operand, Rep result, int argumentCount) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argumentCount; i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      params.add(new Binder(v, List.of(operand), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    List<Rep> results = List.of(result);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static Admission.Verdict admitResults(String name, Rep operand, List<Rep> results) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    List<Binder> params = List.of(new Binder(a, List.of(operand), false));
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        List.of(new VarArg(a)), results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registered(Narrow op) {
    Primops.Spec spec = Primops.spec(op.name());
    require(spec.arity() == 1 && spec.results() == 1
        && spec.argReps().equals(List.of(op.rep()))
        && spec.resultReps().equals(List.of(op.rep())),
        "wrong registered shape: " + op.name());
    require(admit(op.name(), op.rep(), op.rep(), 1).refusal() == null,
        "positive admission: " + op.name());
    require(admit(op.name(), op.rep(), op.rep(), 0).refusal() != null,
        "missing arity admitted: " + op.name());
    require(admit(op.name(), op.rep(), op.rep(), 2).refusal() != null,
        "wrong arity admitted: " + op.name());
    require(admitResults(op.name(), op.rep(), List.of()).refusal() != null,
        "missing result admitted: " + op.name());
    require(admitResults(op.name(), op.rep(), List.of(op.rep(), op.rep())).refusal() != null,
        "wrong result count admitted: " + op.name());
    require(admit(op.name(), Rep.DOUBLE, op.rep(), 1).refusal() != null,
        "wrong operand rep admitted: " + op.name());
    require(admit(op.name(), op.rep(), Rep.DOUBLE, 1).refusal() != null,
        "wrong result rep admitted: " + op.name());
  }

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
    Map<String, Narrow> byEntry = new HashMap<>();
    for (Narrow op : OPS) {
      byEntry.put(op.entry(), op);
    }
    Linker linker = new Linker(files);
    Map<String, Info> infos = new HashMap<>();
    Map<String, Integer> positions = new HashMap<>();
    Set<String> seen = new HashSet<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] fields = line.split(" ");
      require(fields.length == 3, "invalid native case: " + line);
      Narrow op = byEntry.get(fields[0]);
      require(op != null, "unknown native entry: " + fields[0]);
      long input;
      long want;
      try {
        if (op.signed()) {
          input = Long.parseLong(fields[1]);
          want = Long.parseLong(fields[2]);
        } else {
          input = Long.parseUnsignedLong(fields[1]);
          want = Long.parseUnsignedLong(fields[2]);
        }
      } catch (NumberFormatException e) {
        throw new AssertionError("invalid native case: " + line);
      }
      // The native corpus order is part of the contract: each entry's
      // inputs must replay INPUTS exactly, so a swapped corpus fails here.
      int position = positions.getOrDefault(op.entry(), 0);
      require(position < INPUTS.length && INPUTS[position] == input,
          "native input order drift at " + op.entry() + "[" + position + "]: " + line);
      positions.put(op.entry(), position + 1);
      require(want == expected(op.bits(), op.signed(), input),
          "native/model mismatch (raw oracle line preserved): " + line);
      Info entry = infos.get(op.entry());
      if (entry == null) {
        String rep = op.signed() ? "int" : "word";
        entry = linker.link("NarrowConvSlice", op.entry(), 1, List.of(rep), List.of(rep));
        infos.put(op.entry(), entry);
      }
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = input;
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      require(fiber.w[0] == want,
          "native/JVM mismatch (raw oracle line preserved): " + line
              + " JVM=(" + (op.signed() ? fiber.w[0] : Long.toUnsignedString(fiber.w[0])) + ")");
      seen.add(op.entry());
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    require(count == OPS.size() * INPUTS.length && seen.size() == OPS.size(),
        "incomplete native corpus: " + count + " " + seen);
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
          "usage: NarrowConvCheck [--registered] | --haskell PROGRAM.jar NATIVE.txt");
      System.exit(2);
      return;
    }
    if (integrated) {
      for (Narrow op : OPS) {
        registered(op);
      }
      System.out.println("ok 6 registered Spec shapes + admission");
    }
    int total = 0;
    for (Narrow op : OPS) {
      total += suite(op, integrated);
    }
    // Adjacent established rows retain their narrowing direction: the
    // 8-bit converters agree with the 8-bit narrowings on truncation.
    MethodHandle toInt8 = emitUnary("intToInt8#", FAMILY.emitters().get("intToInt8#"), 4);
    MethodHandle toWord8 = emitUnary("wordToWord8#", FAMILY.emitters().get("wordToWord8#"), 4);
    require((long) toInt8.invokeExact(0x1FFL) == -1, "adjacent intToInt8#");
    require((long) toWord8.invokeExact(0x1FFL) == 255, "adjacent wordToWord8#");
    System.out.println("ok adjacent intToInt8#/wordToWord8#");
    System.out.println("PASS cases=" + total);
  }
}
