// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.VecArithOps;
import ghcjvm.rts.VecByteArrayOps;
import ghcjvm.rts.VecCarrier;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.List;
import java.util.Map;

/**
 * Goal 0028 W1PROBE standalone 128-bit integer-arithmetic probe: the 3
 * SELECTED rows {@code plus/minus/timesInt32X4#} (one 128-bit shape: 4
 * lanes x 32 bits) end-to-end through the REGISTERED VecByteArray
 * transport, with an independent {@link BigInteger} scalar-model oracle.
 * This is the narrow runnable path that bypasses the genuine full-slice
 * wide-unpack transport dependency (no pack#/unpack#, no wide tuples).
 *
 * <p>Per (op, seed) with n = op * 16 + seed over 0..47: scalar fills
 * into two 16-byte arrays, vector loads via {@link
 * VecByteArrayOps#readArray}, the row's operation via the EMITTED stub
 * (local frozen Spec + {@link VecArithFamily} emitter, exactly as the
 * full-slice family leg does), vector store via {@link
 * VecByteArrayOps#writeArray}, scalar reads, and the four-lane weighted
 * fold (1/3/5/7, wrapping 64-bit) to one long. The oracle derives the
 * same fold from the {@code VecArithProbe128Model.hs} operand formulas
 * through {@link BigInteger} (never a cast, never {@link
 * VecCarrier#canonical}); any drift fails loudly. Seeds 14/15 pin wrap
 * edges (plus: max+2; minus: min-1; times: max*2); hand-computed fold
 * literals pin all three ops.
 *
 * <p>Modes: {@code probe} (default) is runnable NOW with no shared
 * vecarith wiring; {@code registered} is the shared-registration
 * consumer and REFUSES (throws, never skips) while the coordinator has
 * not registered the 3 selected Specs. Qualifying scope: the 3 selected
 * rows ONLY; the other 111 concrete primops are untouched by this probe
 * and stay owned by the family/refusals/registered legs.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts>:<compiler>:<classes>
 * ghcjvm.compiler.VecArithProbe128Check [probe|registered]}.
 */
public final class VecArithProbe128Check {
  private VecArithProbe128Check() {}

  /** Selected row: concrete primop name + VecArithOps helper. */
  private record Row(String name, String method, int op) {}

  private static final List<Row> SELECTED = List.of(
      new Row("plusInt32X4#", "add", 0),
      new Row("minusInt32X4#", "sub", 1),
      new Row("timesInt32X4#", "mul", 2));

  private static final VecCarrier.Kind KIND = VecCarrier.Kind.I32x4;

  private static final Rep VEC = Rep.vec(4, "int32");

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  // ---- Operand mirror of VecArithProbe128Model.hs (rawA#/rawB#). ----

  static long rawA(int seed, int lane) {
    if (seed == 14) {
      return 2147483647L;
    }
    if (seed == 15) {
      return -2147483648L;
    }
    return (long) seed * 2654435761L + (long) lane * 40503L + 1L;
  }

  static long rawB(int seed, int lane) {
    if (seed == 14) {
      return 2L;
    }
    if (seed == 15) {
      return 1L;
    }
    return (long) seed * 40503L + (long) lane * 2654435761L + 2L;
  }

  // ---- Independent oracle (BigInteger, never a cast). ----

  private static final BigInteger MOD32 = BigInteger.ONE.shiftLeft(32);

  /** Wrap {@code v} modulo 2^32 into canonical Int32 form. */
  static long wrapExpect(BigInteger v) {
    BigInteger t = v.mod(MOD32);
    if (t.testBit(31)) {
      t = t.subtract(MOD32);
    }
    return t.longValue();
  }

  static long oracleFold(int op, int seed) {
    long[] weights = {1L, 3L, 5L, 7L};
    long fold = 0L;
    for (int lane = 0; lane < 4; lane++) {
      BigInteger va = BigInteger.valueOf(wrapExpect(BigInteger.valueOf(rawA(seed, lane))));
      BigInteger vb = BigInteger.valueOf(wrapExpect(BigInteger.valueOf(rawB(seed, lane))));
      BigInteger r = switch (op) {
        case 0 -> va.add(vb);
        case 1 -> va.subtract(vb);
        default -> va.multiply(vb);
      };
      fold += weights[lane] * wrapExpect(r);
    }
    return fold;
  }

  // ---- Local frozen Specs (pre-registration runnable path). ----

  private static Primops.Spec localSpec(String name) {
    Map<String, Primops.Emitter> emitters = new VecArithFamily().emitters();
    Primops.Emitter emitter = emitters.get(name);
    if (emitter == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return new Primops.Spec(2, 1, List.of(VEC, VEC), List.of(VEC), emitter);
  }

  private static void checkShape(String tag, Primops.Spec spec) {
    check(tag, spec.arity() == 2 && spec.results() == 1
        && spec.argReps().equals(List.of(VEC, VEC))
        && spec.resultReps().equals(List.of(VEC)));
  }

  // ---- Emitter stubs (minimal single-block shape, no decoys). ----

  private static long rtsInvokes(byte[] bytes, String owner, String method) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals(owner)
            && invoke.method().name().stringValue().equals(method))
        .count();
  }

  private static long kindGetstatics(byte[] bytes, String kindEnum) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof FieldInstruction field
            && field.opcode() == Opcode.GETSTATIC
            && field.field().owner().asInternalName().equals("ghcjvm/rts/VecCarrier$Kind")
            && (kindEnum == null || field.field().name().stringValue().equals(kindEnum)))
        .count();
  }

  /** Emits a static {@code Object run(Object, Object)} stub for one row. */
  private static MethodHandle emitRow(Row row, Primops.Spec spec) throws Exception {
    String tag = "Probe128" + row.method() + row.op();
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler." + tag);
    ClassDesc obj = ConstantDescs.CD_Object;
    MethodTypeDesc type = MethodTypeDesc.of(obj, obj, obj);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("run", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          spec.emitter().emit(cb, new int[] {0, 1}, new int[] {2});
          cb.aload(2);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    check(tag + "-single-rts-call " + row.method(),
        rtsInvokes(bytes, "ghcjvm/rts/VecArithOps", row.method()) == 1);
    check(tag + "-kind-getstatic I32x4",
        kindGetstatics(bytes, null) == 1 && kindGetstatics(bytes, "I32x4") == 1);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(Object.class, Object.class, Object.class));
  }

  // ---- Transport end-to-end (mirrors VecArithProbe128.hs arms). ----

  private static VecCarrier directCall(Row row, VecCarrier x, VecCarrier y) {
    return switch (row.method()) {
      case "add" -> VecArithOps.add(KIND, x, y);
      case "sub" -> VecArithOps.sub(KIND, x, y);
      default -> VecArithOps.mul(KIND, x, y);
    };
  }

  /**
   * Runs one (row, seed) through scalar fills, vector loads, the emitted
   * stub, vector store, scalar reads, and the weighted fold. Returns the
   * fold; also asserts the emitted result equals the direct call.
   */
  private static long runTransport(Row row, MethodHandle stub, int seed) throws Throwable {
    ByteArray a = new ByteArray(16);
    ByteArray b = new ByteArray(16);
    ByteArray w = new ByteArray(16);
    for (int lane = 0; lane < 4; lane++) {
      // Implementation-path narrowing (mirrors writeInt32Array# with
      // intToInt32#); the ORACLE narrows via BigInteger instead.
      a.writeInt32(lane * 4, (int) rawA(seed, lane));
      b.writeInt32(lane * 4, (int) rawB(seed, lane));
    }
    VecCarrier x = VecByteArrayOps.readArray(a, 0, KIND);
    VecCarrier y = VecByteArrayOps.readArray(b, 0, KIND);
    // Assign to Object first: invokeExact is signature-polymorphic and
    // the stub returns Object, so a direct (VecCarrier) cast at the
    // call site would mistype it as (Object,Object)VecCarrier.
    Object out = stub.invokeExact((Object) x, (Object) y);
    VecCarrier got = (VecCarrier) out;
    VecCarrier want = directCall(row, x, y);
    if (!got.equals(want) || got.kind() != KIND) {
      throw new AssertionError(
          "emitter/direct skew " + row.name() + " seed " + seed);
    }
    VecByteArrayOps.writeArray(w, 0, got, KIND);
    long[] weights = {1L, 3L, 5L, 7L};
    long fold = 0L;
    for (int lane = 0; lane < 4; lane++) {
      fold += weights[lane] * (long) w.readInt32(lane * 4);
    }
    return fold;
  }

  private static void probeMode() throws Throwable {
    check("probe-selected-3", SELECTED.size() == 3);
    Map<String, Primops.Emitter> emitters = new VecArithFamily().emitters();
    for (Row row : SELECTED) {
      check("probe-emitter-present-" + row.name(), emitters.containsKey(row.name()));
    }
    // Hand-computed wrap pins (independent literals, not oracle output):
    // plus seed14: max+2 -> min+1 on all 4 lanes, fold (min+1)*16.
    // minus seed15: min-1 -> max on all 4 lanes, fold max*16.
    // times seed14: max*2 -> -2 on all 4 lanes, fold -2*16.
    check("probe-hand-plus-wrap", oracleFold(0, 14) == -34359738352L);
    check("probe-hand-minus-wrap", oracleFold(1, 15) == 34359738352L);
    check("probe-hand-times-wrap", oracleFold(2, 14) == -32L);
    for (Row row : SELECTED) {
      Primops.Spec spec = localSpec(row.name());
      checkShape("probe-shape-" + row.name(), spec);
      MethodHandle stub = emitRow(row, spec);
      for (int seed = 0; seed < 16; seed++) {
        long fold = runTransport(row, stub, seed);
        check("probe-fold-" + row.name() + "-seed" + seed, fold == oracleFold(row.op(), seed));
      }
    }
    System.out.println("vecarith-probe128-checks " + checks);
  }

  /**
   * Shared-registration consumer: requires the 3 LIVE specs with frozen
   * shapes and runs one live-emitter transport per row. There is
   * deliberately NO supported()-guard, NO try/catch, and NO skip path:
   * while the coordinator has not registered the rows this throws
   * {@code IllegalArgumentException("unsupported primop ...")} (REFUSAL,
   * the failing-first signal), and that refusal is the correct
   * pre-wiring outcome.
   */
  private static void registeredMode() throws Throwable {
    for (Row row : SELECTED) {
      Primops.Spec live = Primops.spec(row.name());
      checkShape("probe128-registered-shape-" + row.name(), live);
      MethodHandle stub = emitRow(row, live);
      long fold = runTransport(row, stub, 7);
      check("probe128-registered-fold-" + row.name(), fold == oracleFold(row.op(), 7));
    }
    System.out.println("vecarith-probe128-registered 3");
  }

  public static void main(String[] args) throws Throwable {
    String mode = args.length == 0 ? "probe" : args[0];
    if (mode.equals("probe")) {
      probeMode();
      return;
    }
    if (mode.equals("registered")) {
      registeredMode();
      return;
    }
    System.err.println("usage: VecArithProbe128Check [probe|registered]");
    System.exit(2);
  }
}
