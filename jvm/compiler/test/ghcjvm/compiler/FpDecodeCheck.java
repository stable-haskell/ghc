// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Goal 0024 FP-decode slice: real family emitters, verifier, relocated
 * physical slots and fixed bit-exact edges for {@code decodeDouble_2Int#},
 * {@code decodeDouble_Int64#} and {@code decodeFloat_Int#}.
 *
 * <p>Expectations are verbatim pinned {@code StgPrimFloat.c} bit paths plus
 * the FPEXACT-001 zero-sign pin ({@code _2Int}: {@code +0 -> (1,0,0,0)},
 * {@code -0 -> (-1,0,0,0)}; {@code _Int64}/{@code _Int}: {@code (0,0)} for
 * both zeros). NaN payloads and signs compare exactly (P6/P8); nothing is
 * normalized. Probe table generated from
 * {@code tests/primops/fixtures/fpdecode/edges.json} (sha256
 * {@code 9164871b149f8a834076b56c7229c4da89ede11e860fc69f743afcf28d13b31b}).
 *
 * <p>Layouts per op (ExpFamily separate/aliased/degenerate precedent):
 * {@code sep} (relocated nonadjacent slots), {@code aliasK} (arg slot shared
 * with result {@code K}), {@code degenerate} (all results one slot, pinning
 * the coordinator forward-store ruling: the last table-order value wins).
 * Emitted code must contain no {@code Math} call, no FP opcode and no
 * float/double constant. Run: {@code timeout 120 java -Xmx1g ...}.
 * {@code registered} mode additionally checks the shared Spec owner wiring
 * once the coordinator wires the three Spec rows.
 */
public final class FpDecodeCheck {
  private FpDecodeCheck() {}

  private record Probe(String name, long bits, long[] expected) {}

  private static Probe probe(String name, long bits, long[] expected) {
    return new Probe(name, bits, expected);
  }

  private static final List<Probe> PROBES_2INT = List.of(
      probe("plus-zero", 0x0000000000000000L, new long[]{1L, 0L, 0L, 0L}),
      probe("minus-zero", 0x8000000000000000L, new long[]{-1L, 0L, 0L, 0L}),
      probe("min-subnormal", 0x0000000000000001L, new long[]{1L, 1048576L, 0L, -1126L}),
      probe("max-subnormal", 0x000FFFFFFFFFFFFFL, new long[]{1L, 2097151L, 4294967294L, -1075L}),
      probe("subnormal-many-iters", 0x0000000000000100L, new long[]{1L, 1048576L, 0L, -1118L}),
      probe("neg-min-subnormal", 0x8000000000000001L, new long[]{-1L, 1048576L, 0L, -1126L}),
      probe("min-normal", 0x0010000000000000L, new long[]{1L, 1048576L, 0L, -1074L}),
      probe("min-normal-plus-1ulp", 0x0010000000000001L, new long[]{1L, 1048576L, 1L, -1074L}),
      probe("max-subnormal-hidden-boundary", 0x000FFFFFFFFFFFFFL,
          new long[]{1L, 2097151L, 4294967294L, -1075L}),
      probe("one", 0x3FF0000000000000L, new long[]{1L, 1048576L, 0L, -52L}),
      probe("minus-one", 0xBFF0000000000000L, new long[]{-1L, 1048576L, 0L, -52L}),
      probe("two-and-half", 0x4004000000000000L, new long[]{1L, 1310720L, 0L, -51L}),
      probe("minus-two", 0xC000000000000000L, new long[]{-1L, 1048576L, 0L, -51L}),
      probe("max-finite", 0x7FEFFFFFFFFFFFFFL, new long[]{1L, 2097151L, 4294967295L, 971L}),
      probe("plus-infinity", 0x7FF0000000000000L, new long[]{1L, 1048576L, 0L, 972L}),
      probe("minus-infinity", 0xFFF0000000000000L, new long[]{-1L, 1048576L, 0L, 972L}),
      probe("nan-canonical", 0x7FF8000000000000L, new long[]{1L, 1572864L, 0L, 972L}),
      probe("nan-payload-plus", 0x7FF923456789ABCDL, new long[]{1L, 1647429L, 1737075661L, 972L}),
      probe("nan-payload-minus", 0xFFF923456789ABCDL, new long[]{-1L, 1647429L, 1737075661L, 972L}),
      probe("nan-max-payload-plus", 0x7FFFFFFFFFFFFFFFL,
          new long[]{1L, 2097151L, 4294967295L, 972L}),
      probe("nan-max-payload-minus", 0xFFFFFFFFFFFFFFFFL,
          new long[]{-1L, 2097151L, 4294967295L, 972L}));

  private static final List<Probe> PROBES_INT64 = List.of(
      probe("plus-zero", 0x0000000000000000L, new long[]{0L, 0L}),
      probe("minus-zero", 0x8000000000000000L, new long[]{0L, 0L}),
      probe("min-subnormal", 0x0000000000000001L, new long[]{4503599627370496L, -1126L}),
      probe("max-subnormal", 0x000FFFFFFFFFFFFFL, new long[]{9007199254740990L, -1075L}),
      probe("subnormal-many-iters", 0x0000000000000100L, new long[]{4503599627370496L, -1118L}),
      probe("neg-min-subnormal", 0x8000000000000001L, new long[]{-4503599627370496L, -1126L}),
      probe("min-normal", 0x0010000000000000L, new long[]{4503599627370496L, -1074L}),
      probe("min-normal-plus-1ulp", 0x0010000000000001L, new long[]{4503599627370497L, -1074L}),
      probe("one", 0x3FF0000000000000L, new long[]{4503599627370496L, -52L}),
      probe("minus-one", 0xBFF0000000000000L, new long[]{-4503599627370496L, -52L}),
      probe("two-and-half", 0x4004000000000000L, new long[]{5629499534213120L, -51L}),
      probe("minus-two", 0xC000000000000000L, new long[]{-4503599627370496L, -51L}),
      probe("max-finite", 0x7FEFFFFFFFFFFFFFL, new long[]{9007199254740991L, 971L}),
      probe("plus-infinity", 0x7FF0000000000000L, new long[]{4503599627370496L, 972L}),
      probe("minus-infinity", 0xFFF0000000000000L, new long[]{-4503599627370496L, 972L}),
      probe("nan-canonical", 0x7FF8000000000000L, new long[]{6755399441055744L, 972L}),
      probe("nan-payload-plus", 0x7FF923456789ABCDL, new long[]{7075655414557645L, 972L}),
      probe("nan-payload-minus", 0xFFF923456789ABCDL, new long[]{-7075655414557645L, 972L}),
      probe("nan-max-payload-plus", 0x7FFFFFFFFFFFFFFFL, new long[]{9007199254740991L, 972L}),
      probe("nan-max-payload-minus", 0xFFFFFFFFFFFFFFFFL, new long[]{-9007199254740991L, 972L}));

  private static final List<Probe> PROBES_FLOAT = List.of(
      probe("plus-zero", 0x00000000L, new long[]{0L, 0L}),
      probe("minus-zero", 0x80000000L, new long[]{0L, 0L}),
      probe("min-subnormal", 0x00000001L, new long[]{8388608L, -172L}),
      probe("max-subnormal", 0x007FFFFFL, new long[]{16777214L, -150L}),
      probe("subnormal-many-iters", 0x00000100L, new long[]{8388608L, -164L}),
      probe("neg-min-subnormal", 0x80000001L, new long[]{-8388608L, -172L}),
      probe("min-normal", 0x00800000L, new long[]{8388608L, -149L}),
      probe("min-normal-plus-1ulp", 0x00800001L, new long[]{8388609L, -149L}),
      probe("one", 0x3F800000L, new long[]{8388608L, -23L}),
      probe("minus-one-and-half", 0xBFC00000L, new long[]{-12582912L, -23L}),
      probe("max-finite", 0x7F7FFFFFL, new long[]{16777215L, 104L}),
      probe("plus-infinity", 0x7F800000L, new long[]{8388608L, 105L}),
      probe("minus-infinity", 0xFF800000L, new long[]{-8388608L, 105L}),
      probe("nan-canonical", 0x7FC00000L, new long[]{12582912L, 105L}),
      probe("nan-payload-plus", 0x7FD23456L, new long[]{13775958L, 105L}),
      probe("nan-payload-minus", 0xFFD23456L, new long[]{-13775958L, 105L}),
      probe("nan-max-payload-plus", 0x7FFFFFFFL, new long[]{16777215L, 105L}),
      probe("nan-max-payload-minus", 0xFFFFFFFFL, new long[]{-16777215L, 105L}));

  private static final Map<String, List<Probe>> PROBES = Map.of(
      "decodeDouble_2Int#", PROBES_2INT,
      "decodeDouble_Int64#", PROBES_INT64,
      "decodeFloat_Int#", PROBES_FLOAT);

  private record Layout(String name, int arg, int[] results) {}

  private static final int[] SLOT_POOL = {21, 27, 33, 39};
  private static final int CANARY_A = 5;
  private static final int CANARY_B = 7;
  private static final long CANARY_A_VALUE = 0x123456789abcdef0L;
  private static final long CANARY_B_VALUE = 0x0fedcba987654321L;

  private static List<Layout> layouts(int nresults) {
    List<Layout> out = new ArrayList<>();
    int[] sep = new int[nresults];
    System.arraycopy(SLOT_POOL, 0, sep, 0, nresults);
    out.add(new Layout("sep", 9, sep));
    for (int k = 0; k < nresults; k++) {
      int[] r = sep.clone();
      out.add(new Layout("alias" + k, r[k], r));
    }
    int[] deg = new int[nresults];
    java.util.Arrays.fill(deg, SLOT_POOL[0]);
    out.add(new Layout("degenerate", 9, deg));
    return out;
  }

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static Map<String, Primops.Emitter> emitters() {
    FloatFamily floats = new FloatFamily();
    DoubleFamily doubles = new DoubleFamily();
    check("family identities", floats.id().equals("float") && doubles.id().equals("double"));
    check("pure emitters", floats.handlers().isEmpty() && doubles.handlers().isEmpty()
        && floats.codegenOwned().isEmpty() && doubles.codegenOwned().isEmpty()
        && floats.controlEffects().isEmpty() && doubles.controlEffects().isEmpty());
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (String op : List.of("decodeDouble_2Int#", "decodeDouble_Int64#", "decodeFloat_Int#")) {
      Primops.Emitter emitter =
          (op.equals("decodeFloat_Int#") ? floats : doubles).emitters().get(op);
      check("missing emitter " + op, emitter != null);
      out.put(op, emitter);
    }
    return out;
  }

  private static MethodHandle emitted(String op, Primops.Emitter emitter, Layout layout)
      throws Exception {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.FpDecodeExactStub");
    ClassDesc word = ConstantDescs.CD_long;
    MethodTypeDesc type = MethodTypeDesc.of(word.arrayType(), word);
    int n = layout.results().length;
    java.util.Set<Integer> distinct = new java.util.LinkedHashSet<>();
    for (int s : layout.results()) {
      distinct.add(s);
    }
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // Poison distinct result slots (except the arg slot), set canaries,
          // then install the argument after poisoning (alias-safe order).
          for (int slot : distinct) {
            if (slot != layout.arg()) {
              cb.ldc(0xDEAD_BEEF_0000_0000L + slot);
              cb.lstore(slot);
            }
          }
          cb.ldc(CANARY_A_VALUE);
          cb.lstore(CANARY_A);
          cb.ldc(CANARY_B_VALUE);
          cb.lstore(CANARY_B);
          cb.lload(0);
          cb.lstore(layout.arg());
          emitter.emit(cb, new int[] {layout.arg()}, layout.results().clone());
          cb.bipush(n + 2);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          for (int i = 0; i < n; i++) {
            cb.dup();
            cb.bipush(i);
            cb.lload(layout.results()[i]);
            cb.lastore();
          }
          cb.dup();
          cb.bipush(n);
          cb.lload(CANARY_A);
          cb.lastore();
          cb.dup();
          cb.bipush(n + 1);
          cb.lload(CANARY_B);
          cb.lastore();
          cb.areturn();
        }));
    check(op + " " + layout.name() + " classfile verifier",
        ClassFile.of().verify(bytes).isEmpty());
    long mathCalls = 0;
    for (var element : ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .toList()) {
      if (element instanceof InvokeInstruction invoke
          && invoke.method().owner().asInternalName().equals("java/lang/Math")) {
        mathCalls++;
      }
      if (element instanceof Instruction ins) {
        String mnemonic = ins.opcode().name();
        boolean floatOp = mnemonic.startsWith("F")
            || (mnemonic.startsWith("D") && !mnemonic.startsWith("DUP"));
        check(op + " " + layout.name() + " no FP opcode (found " + mnemonic + ")", !floatOp);
      }
      if (element instanceof ConstantInstruction.LoadConstantInstruction ldc
          && (ldc.constantValue() instanceof Double || ldc.constantValue() instanceof Float)) {
        throw new AssertionError(op + " " + layout.name() + " no float/double constant");
      }
    }
    check(op + " " + layout.name() + " pure bytecode without Math calls", mathCalls == 0);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, long.class));
  }

  private static long[] observe(String op, Probe p, Layout layout, MethodHandle code)
      throws Throwable {
    long[] values = (long[]) code.invokeExact(p.bits());
    int n = p.expected().length;
    check(op + " " + layout.name() + " canaries",
        values[n] == CANARY_A_VALUE && values[n + 1] == CANARY_B_VALUE);
    long[] lanes = java.util.Arrays.copyOf(values, n);
    if (op.equals("decodeDouble_2Int#") && !layout.name().equals("degenerate")) {
      check(op + " Word# lanes zero-extended",
          (lanes[1] & 0xFFFFFFFF00000000L) == 0 && (lanes[2] & 0xFFFFFFFF00000000L) == 0);
    }
    return lanes;
  }

  /** FPEXACT-001 zero-sign pin, independent of the probe table. */
  private static void zeroPin(Map<String, Map<String, long[]>> sep) {
    long[] z2pos = sep.get("decodeDouble_2Int#").get("plus-zero");
    long[] z2neg = sep.get("decodeDouble_2Int#").get("minus-zero");
    check("zero pin _2Int +0", java.util.Arrays.equals(z2pos, new long[] {1L, 0L, 0L, 0L}));
    check("zero pin _2Int -0", java.util.Arrays.equals(z2neg, new long[] {-1L, 0L, 0L, 0L}));
    long[] z64pos = sep.get("decodeDouble_Int64#").get("plus-zero");
    long[] z64neg = sep.get("decodeDouble_Int64#").get("minus-zero");
    check("zero pin _Int64 +0", java.util.Arrays.equals(z64pos, new long[] {0L, 0L}));
    check("zero pin _Int64 -0", java.util.Arrays.equals(z64neg, new long[] {0L, 0L}));
    long[] zfpos = sep.get("decodeFloat_Int#").get("plus-zero");
    long[] zfneg = sep.get("decodeFloat_Int#").get("minus-zero");
    check("zero pin _Int +0", java.util.Arrays.equals(zfpos, new long[] {0L, 0L}));
    check("zero pin _Int -0", java.util.Arrays.equals(zfneg, new long[] {0L, 0L}));
  }

  private static void registered(Map<String, Primops.Emitter> emitters) {
    Map<String, List<Rep>> lanes = Map.of(
        "decodeDouble_2Int#", List.of(Rep.DOUBLE, Rep.INT, Rep.WORD, Rep.WORD, Rep.INT),
        "decodeDouble_Int64#", List.of(Rep.DOUBLE, Rep.INT64, Rep.INT),
        "decodeFloat_Int#", List.of(Rep.FLOAT, Rep.INT, Rep.INT));
    for (String op : emitters.keySet()) {
      List<Rep> lane = lanes.get(op);
      Rep arg = lane.get(0);
      List<Rep> results = lane.subList(1, lane.size());
      check(op + " registered", Primops.supported(op));
      Primops.Spec spec = Primops.spec(op);
      check(op + " formal and physical shapes", spec.arity() == 1 && spec.results() == results.size()
          && spec.argSlots() == 1 && spec.resultSlots() == results.size()
          && spec.argReps().equals(List.of(arg))
          && spec.resultReps().equals(results));
    }
    System.out.println("fp-decode registered checks passed");
  }

  /**
   * FPEXACT-001 native-ORACLE-DEFECT indices (NOT language-UNDEF): the
   * language requires the sign -1 or 1 for zero inputs
   * (primops.txt.pp:1273-1279), but pinned native never writes
   * {@code man_sign} on the zero path (StgPrimFloat.c:154-158) and loads
   * stale storage (PrimOps.cmm:971-1000) — observed O0-vs-O1 garbage
   * disagreement. Native bytes are retained as the violation evidence and
   * never qualify the JVM. The JVM side is pinned to the raw sign
   * (+0 -&gt; 1, -0 -&gt; -1, corroborated by the pinned JS backend) and
   * asserted below. If native ever satisfies +-1 here, the defect premise
   * is stale: repin and remove this classification.
   */
  private static final Set<Integer> DEFECT_INDICES = Set.of(0, 4);

  /** Execute the actual frontend/compiler fixture without deriving an oracle from Java. */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.getName().endsWith(".class") || entry.getName().endsWith(".link.json")) {
          try (var input = jar.getInputStream(entry)) {
            check("duplicate program entry " + entry.getName(),
                files.putIfAbsent(entry.getName(), input.readAllBytes()) == null);
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("FpDecodeSlice", "entry", 1, List.of("int"), List.of("int"));
    List<String> expected = Files.readAllLines(nativeOutput);
    check("native corpus contains all 160 fixed observations", expected.size() == 160);
    for (int index = 0; index < 160; index++) {
      String line = expected.get(index);
      check("native observation index " + index, line.startsWith(index + " "));
      Fiber fiber = new Fiber(100_000, 1000, true);
      check("reserve STOP frame", fiber.reserve(0, 1));
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = index;
      fiber.next = entry;
      check("compiled Haskell execution " + index, Dispatcher.run(fiber) == Abi.DONE);
      check("compiled Haskell fault clear " + index, fiber.faultMessage() == null);
      String actual = index + " " + fiber.w[0];
      if (DEFECT_INDICES.contains(index)) {
        // FPEXACT-001 oracle defect: native bytes retained as the violation
        // evidence; JVM pin asserted as the separate target contract.
        long pin = index == 0 ? 1L : -1L;
        check("FPEXACT-001 JVM pin at " + index, fiber.w[0] == pin);
        String nativeValue = line.substring((index + " ").length());
        long nativeSign;
        try {
          nativeSign = Long.parseLong(nativeValue);
        } catch (NumberFormatException unparsable) {
          throw new AssertionError("FPEXACT-001 native unparsable at " + index + ": " + line);
        }
        check("FPEXACT-001 defect premise holds at " + index
            + " (native violates +-1; stale if native is fixed)",
            nativeSign != 1L && nativeSign != -1L);
        System.out.println("DEFECT " + index + " native=" + nativeValue + " jvm=" + fiber.w[0]);
        continue;
      }
      check("native/JVM mismatch: expected=" + line + " actual=" + actual, line.equals(actual));
      System.out.println(actual);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args[0];
    Map<String, Primops.Emitter> emitters = emitters();
    if (mode.equals("registered")) {
      registered(emitters);
      return;
    }
    check("known mode", mode.equals("family") || mode.equals("observations"));
    Map<String, Map<String, long[]>> sep = new LinkedHashMap<>();
    int index = 0;
    int runs = 0;
    for (var entry : emitters.entrySet()) {
      String op = entry.getKey();
      Map<String, long[]> sepOp = new LinkedHashMap<>();
      sep.put(op, sepOp);
      for (Layout layout : layouts(PROBES.get(op).get(0).expected().length)) {
        MethodHandle code = emitted(op, entry.getValue(), layout);
        for (Probe p : PROBES.get(op)) {
          long[] actual = observe(op, p, layout, code);
          long[] expected = p.expected();
          if (layout.name().equals("degenerate")) {
            // Forward-store ruling: every read sees the last table-order value.
            long last = expected[expected.length - 1];
            for (long lane : actual) {
              check(op + " " + layout.name() + " " + p.name() + ": expected last=" + last
                  + " actual=" + lane, lane == last);
            }
          } else {
            check(op + " " + layout.name() + " " + p.name() + ": expected="
                + java.util.Arrays.toString(expected) + " actual="
                + java.util.Arrays.toString(actual),
                java.util.Arrays.equals(actual, expected));
          }
          runs++;
          if (layout.name().equals("sep")) {
            sepOp.put(p.name(), actual);
            if (mode.equals("observations")) {
              StringBuilder line = new StringBuilder().append(index);
              for (long lane : actual) {
                line.append(' ').append(lane);
              }
              System.out.println(line);
              index++;
            }
          }
        }
      }
    }
    zeroPin(sep);
    if (mode.equals("family")) {
      System.out.println("fp-decode checks passed: 3 verified emitters, "
          + runs + " probe runs (59 edges x sep/alias/degenerate)");
    }
  }
}
