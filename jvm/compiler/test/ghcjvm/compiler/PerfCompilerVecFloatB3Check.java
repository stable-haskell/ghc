// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import ghcjvm.rts.VecCarrier;
import ghcjvm.rts.VecStructOps;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * B3 compiler-side check for the {@code perf-compiler-vec-float-b3} lane:
 * scalar {@code Float#}/{@code Double#}/native-math lowering plus the six
 * SIMD vec primop families ({@code vecarith}, {@code vecintegral},
 * {@code vecbytearray}, {@code vecoffaddr}, {@code vecfmaminmax},
 * {@code vecstruct}; 835 concrete names together with float/double/native).
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Regression: every probe class passes both HotSpot verification
 *   ({@link ClassFile#verify}, also under {@code -Xverify:all}) and the
 *   RTS {@link Loader#check} gate (Code superclass, no {@code <clinit>},
 *   allowlisted references only); single-call probes stay under the 325 B
 *   C2 {@code FreqInlineSize} ceiling; the B3 shapes are present (outlined
 *   {@code refuseArity} builders, the {@code ALL_KINDS} table, static lane
 *   descriptors, canonical short-int pushes with zero pool-int loads in
 *   struct pack/unpack/shuffle); lane-descriptor identity proves the
 *   per-call {@code ClassDesc.of} churn is gone.</li>
 *   <li>Positive (+): every float/double bit-lane executes through an
 *   emitted stub and agrees bitwise with an independent JDK oracle over a
 *   general edge lattice (signed zeros, subnormals, infinities, NaN
 *   payloads, overflow saturation, ties-to-even); struct pack/unpack/
 *   insert/shuffle round-trip through the real RTS ops; the div-by-pow2
 *   peephole folds the admitted powers (either sign) and agrees bitwise
 *   with direct multiplication.</li>
 *   <li>Negative (-): every guarded emitter (float, double, native-math,
 *   five vec families) refuses malformed slot counts synchronously at
 *   build time with {@code IllegalArgumentException}; the bare-slot
 *   {@code vecarith} family keeps the JVM's own bounds refusal (pinned by
 *   the retained SIMD check, unchanged here); wrong-kind/non-carrier
 *   lanes, out-of-range indices, CLI misuse (exit {@code 2}), and
 *   unadmitted divisors stay refused.</li>
 * </ul>
 *
 * <p>No timing assertions: this check pins the compiler mechanism
 * (descriptor tables, cold builders, emitted shape, linked outputs, size
 * budgets), not wall-clock ratios. No workload, module, or benchmark
 * recognition participates: every oracle is a pure function of the lanes
 * and their inputs. Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <classes> ghcjvm.compiler.PerfCompilerVecFloatB3Check} from the
 * repository root, default and {@code -Xint}.
 */
public final class PerfCompilerVecFloatB3Check {
  private PerfCompilerVecFloatB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  // ---------------------------------------------------------- probe builders

  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_OBJ = ConstantDescs.CD_Object;

  /** Build one probe with a Code superclass, then gate it twice. */
  private static byte[] buildProbe(String tag, MethodTypeDesc type, EmitterBody body) {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.VfB3" + tag);
    String internal = "ghcjvm/compiler/VfB3" + tag;
    byte[] bytes = ClassFile.of().build(cls, clb -> {
      clb.withSuperclass(CD_CODE);
      clb.withMethodBody("run", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, body::emit);
    });
    List<String> errors = ClassFile.of().verify(bytes).stream().map(Object::toString).toList();
    require(errors.isEmpty(), "HotSpot verification failed for " + tag + ": " + errors);
    try {
      Loader.check(internal, internal, bytes);
    } catch (Loader.Rejected rej) {
      throw new AssertionError("Loader.check rejected " + tag + ": " + rej.getMessage(), rej);
    }
    return bytes;
  }

  @FunctionalInterface
  private interface EmitterBody {
    void emit(java.lang.classfile.CodeBuilder cb);
  }

  private static MethodHandle link(byte[] bytes, MethodType type) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "run", type);
  }

  private static List<CodeElement> elements(byte[] bytes) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString("run") && m.code().isPresent()) {
        CodeModel code = m.code().get();
        return code.elementList();
      }
    }
    throw new AssertionError("no run method");
  }

  private static long countInvokes(byte[] bytes, String owner, String method) {
    return elements(bytes).stream()
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals(owner)
            && invoke.method().name().stringValue().equals(method))
        .count();
  }

  private static long countAllInvokes(byte[] bytes) {
    return elements(bytes).stream().filter(e -> e instanceof InvokeInstruction).count();
  }

  private static long countKindGetstatics(byte[] bytes) {
    return elements(bytes).stream()
        .filter(e -> e instanceof FieldInstruction field
            && field.opcode() == Opcode.GETSTATIC
            && field.field().owner().asInternalName().equals("ghcjvm/rts/VecCarrier$Kind"))
        .count();
  }

  private static long countCheckcasts(byte[] bytes) {
    return elements(bytes).stream()
        .filter(e -> e instanceof TypeCheckInstruction cast
            && cast.opcode() == Opcode.CHECKCAST)
        .count();
  }

  private static long countBranches(byte[] bytes) {
    return elements(bytes).stream().filter(e -> e instanceof BranchInstruction).count();
  }

  /** Pool-int loads ({@code ldc} of an {@code int}): the B3 shape carries none. */
  private static long countPoolIntLoads(byte[] bytes) {
    return elements(bytes).stream()
        .filter(e -> e instanceof ConstantInstruction c
            && (c.opcode() == Opcode.LDC || c.opcode() == Opcode.LDC_W
                || c.opcode() == Opcode.LDC2_W)
            && c.constantValue() instanceof Integer)
        .count();
  }

  private static int probeCodeBytes(byte[] bytes) {
    return HotMethodOutliner.codeBytes(bytes, "run");
  }

  private static MethodTypeDesc longsMt(int n) {
    ClassDesc[] params = new ClassDesc[n];
    Arrays.fill(params, ConstantDescs.CD_long);
    return MethodTypeDesc.of(ConstantDescs.CD_long, params);
  }

  private static MethodType longsMh(int n) {
    Class<?>[] params = new Class<?>[n];
    Arrays.fill(params, long.class);
    return MethodType.methodType(long.class, params);
  }

  // ---------------------------------------------------------- 1. identity

  private static void familyIdentity() {
    Map<String, Primops.Emitter> arith = new VecArithFamily().emitters();
    Map<String, Primops.Emitter> byteArray = new VecByteArrayFamily().emitters();
    Map<String, Primops.Emitter> fmaMinMax = new VecFmaMinMaxFamily().emitters();
    Map<String, Primops.Emitter> integral = new VecIntegralFamily().emitters();
    Map<String, Primops.Emitter> offAddr = new VecOffAddrFamily().emitters();
    Map<String, Primops.Emitter> struct = new VecStructFamily().emitters();
    Map<String, Primops.Emitter> doubles = new DoubleFamily().emitters();
    Map<String, Primops.Emitter> floats = new FloatFamily().emitters();
    Map<String, Primops.Emitter> nativeMath = new NativeMathFamily().emitters();
    check("identity-ids", new VecArithFamily().id().equals("vecarith")
        && new VecByteArrayFamily().id().equals("vecbytearray")
        && new VecFmaMinMaxFamily().id().equals("vecfmaminmax")
        && new VecIntegralFamily().id().equals("vecintegral")
        && new VecOffAddrFamily().id().equals("vecoffaddr")
        && new VecStructFamily().id().equals("vecstruct")
        && new DoubleFamily().id().equals("double")
        && new FloatFamily().id().equals("float")
        && new NativeMathFamily().id().equals("nativemath"), "family id drift");
    check("identity-114-arith", arith.size() == 114, "saw " + arith.size());
    check("identity-180-bytearray", byteArray.size() == 180, "saw " + byteArray.size());
    check("identity-84-fmaminmax", fmaMinMax.size() == 84, "saw " + fmaMinMax.size());
    check("identity-48-integral", integral.size() == 48, "saw " + integral.size());
    check("identity-180-offaddr", offAddr.size() == 180, "saw " + offAddr.size());
    check("identity-150-struct", struct.size() == 150, "saw " + struct.size());
    check("identity-23-double", doubles.size() == 23, "saw " + doubles.size());
    check("identity-22-float", floats.size() == 22, "saw " + floats.size());
    check("identity-34-nativemath", nativeMath.size() == 34, "saw " + nativeMath.size());
    int total = arith.size() + byteArray.size() + fmaMinMax.size() + integral.size()
        + offAddr.size() + struct.size() + doubles.size() + floats.size() + nativeMath.size();
    check("identity-835-total", total == 835, "saw " + total);
    for (PrimopFamilySpi family : List.of(new VecArithFamily(), new VecByteArrayFamily(),
        new VecFmaMinMaxFamily(), new VecIntegralFamily(), new VecOffAddrFamily(),
        new VecStructFamily(), new DoubleFamily(), new FloatFamily(), new NativeMathFamily())) {
      check("identity-no-dispatch-" + family.id(),
          family.handlers().isEmpty() && family.codegenOwned().isEmpty()
              && family.controlEffects().isEmpty(),
          "family must stay side-effect free");
    }
    // Nativemath keeps the exact 34 frozen libm symbols (order-free pin).
    for (String name : new String[] {"expDouble#", "logDouble#", "sinDouble#", "atanDouble#",
        "sinhDouble#", "asinhDouble#", "acoshDouble#", "atanhDouble#", "**##",
        "expFloat#", "logFloat#", "sinFloat#", "atanFloat#", "sinhFloat#",
        "asinhFloat#", "acoshFloat#", "atanhFloat#", "powerFloat#"}) {
      check("identity-nativemath-has-" + name, nativeMath.containsKey(name), "missing " + name);
    }
  }

  // ---------------------------------------------------------- 2. arity refusals

  private static final int[] NO_SLOTS = new int[0];

  private static void refuseGuarded(String tag, Primops.Emitter emitter) {
    try {
      emitter.emit(null, NO_SLOTS, NO_SLOTS);
      check("arity-" + tag, false, "no refusal");
    } catch (IllegalArgumentException expected) {
      check("arity-" + tag, expected.getMessage() != null
          && expected.getMessage().contains("physical slot arity"),
          "unattributed refusal: " + expected.getMessage());
    }
  }

  private static void arityRefusals() {
    Map<String, Map<String, Primops.Emitter>> guarded = new LinkedHashMap<>();
    guarded.put("float", new FloatFamily().emitters());
    guarded.put("double", new DoubleFamily().emitters());
    guarded.put("nativemath", new NativeMathFamily().emitters());
    guarded.put("vecbytearray", new VecByteArrayFamily().emitters());
    guarded.put("vecintegral", new VecIntegralFamily().emitters());
    guarded.put("vecoffaddr", new VecOffAddrFamily().emitters());
    guarded.put("vecfmaminmax", new VecFmaMinMaxFamily().emitters());
    guarded.put("vecstruct", new VecStructFamily().emitters());
    for (Map.Entry<String, Map<String, Primops.Emitter>> entry : guarded.entrySet()) {
      for (Map.Entry<String, Primops.Emitter> e : entry.getValue().entrySet()) {
        refuseGuarded(entry.getKey() + "-" + e.getKey(), e.getValue());
      }
    }
    // Near-miss shapes refuse too (one representative per family).
    record NearMiss(String tag, Primops.Emitter emitter, int[] args, int[] results) {}
    List<NearMiss> misses = List.of(
        new NearMiss("float-binary-short", new FloatFamily().emitters().get("plusFloat#"),
            new int[] {0}, new int[] {2}),
        new NearMiss("float-extra-result", new FloatFamily().emitters().get("negateFloat#"),
            new int[] {0}, new int[] {2, 4}),
        new NearMiss("double-fma-short", new DoubleFamily().emitters().get("fmaddDouble#"),
            new int[] {0, 2}, new int[] {4}),
        new NearMiss("double-decode-results", new DoubleFamily().emitters().get("decodeDouble_2Int#"),
            new int[] {0}, new int[] {2}),
        new NearMiss("nativemath-unary-extra", new NativeMathFamily().emitters().get("sinDouble#"),
            new int[] {0, 2}, new int[] {4}),
        new NearMiss("nativemath-power-short", new NativeMathFamily().emitters().get("**##"),
            new int[] {0}, new int[] {2}));
    for (NearMiss miss : misses) {
      try {
        miss.emitter().emit(null, miss.args(), miss.results());
        check("arity-nearmiss-" + miss.tag(), false, "no refusal");
      } catch (IllegalArgumentException expected) {
        check("arity-nearmiss-" + miss.tag(), true, "");
      }
    }
    // The bare-slot vecarith family keeps the JVM's own bounds refusal on
    // short slot arrays (pinned by the retained SIMD check): every concrete
    // name refuses synchronously at build time, and the valid shape builds.
    Map<String, Primops.Emitter> arith = new VecArithFamily().emitters();
    byte[] ok = buildProbe("ArithControl",
        MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
          arith.get("plusInt32X4#").emit(cb, new int[] {0, 1}, new int[] {2});
          cb.aload(2);
          cb.areturn();
        });
    check("arity-arith-control-builds", probeCodeBytes(ok) < 325,
        "saw " + probeCodeBytes(ok) + " B");
    for (Map.Entry<String, Primops.Emitter> e : arith.entrySet()) {
      boolean binary = !e.getKey().startsWith("negate");
      int[] args = binary ? new int[] {0} : NO_SLOTS;
      try {
        buildProbe("ArithShort" + e.getKey().replace("#", "").replace("X", "x"),
            MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
              e.getValue().emit(cb, args, new int[] {2});
              cb.aload(2);
              cb.areturn();
            });
        check("arity-arith-" + e.getKey(), false, "no refusal");
      } catch (ArrayIndexOutOfBoundsException expected) {
        check("arity-arith-" + e.getKey(), true, "");
      }
    }
  }

  // ---------------------------------------------------------- 3. scalar shapes

  /** One long-lane probe: verified, Loader-gated, branch-free, under budget. */
  private static void pinScalar(String tag, Primops.Emitter emitter, int nargs) {
    int[] args = new int[nargs];
    for (int i = 0; i < nargs; i++) {
      args[i] = 2 * i;
    }
    int ret = 2 * nargs;
    byte[] bytes = buildProbe("Scalar" + tag, longsMt(nargs), cb -> {
      emitter.emit(cb, args, new int[] {ret});
      cb.lload(ret);
      cb.lreturn();
    });
    check("scalar-" + tag + "-shape",
        countBranches(bytes) == 0 && countPoolIntLoads(bytes) == 0
            && probeCodeBytes(bytes) < 325,
        "branches=" + countBranches(bytes) + " poolInts=" + countPoolIntLoads(bytes)
            + " bytes=" + probeCodeBytes(bytes));
  }

  private static void scalarShapes() {
    Map<String, Primops.Emitter> floats = new FloatFamily().emitters();
    Map<String, Primops.Emitter> doubles = new DoubleFamily().emitters();
    Map<String, Primops.Emitter> math = new NativeMathFamily().emitters();
    pinScalar("plusFloat", floats.get("plusFloat#"), 2);
    pinScalar("divideFloat", floats.get("divideFloat#"), 2);
    pinScalar("fmaddFloat", floats.get("fmaddFloat#"), 3);
    pinScalar("sqrtFloat", floats.get("sqrtFloat#"), 1);
    pinScalar("negateFloat", floats.get("negateFloat#"), 1);
    pinScalar("float2Int", floats.get("float2Int#"), 1);
    pinScalar("plusDouble", doubles.get("+##"), 2);
    pinScalar("divDouble", doubles.get("/##"), 2);
    pinScalar("fmaddDouble", doubles.get("fmaddDouble#"), 3);
    pinScalar("sqrtDouble", doubles.get("sqrtDouble#"), 1);
    pinScalar("negateDouble", doubles.get("negateDouble#"), 1);
    pinScalar("double2Float", doubles.get("double2Float#"), 1);
    // Native-math lanes: exactly one helper call, nothing else.
    for (String name : new String[] {"sinDouble#", "expDouble#", "atanDouble#",
        "sinFloat#", "powerFloat#"}) {
      Primops.Emitter emitter = math.get(name);
      require(emitter != null, "missing nativemath emitter " + name);
      int nargs = name.equals("powerFloat#") ? 2 : 1;
      String helper = name.equals("powerFloat#") ? "powerFloat" : name.substring(0, name.length() - 1);
      int[] args = new int[nargs];
      for (int i = 0; i < nargs; i++) {
        args[i] = 2 * i;
      }
      int ret = 2 * nargs;
      String tag = "Native" + name.replace("#", "");
      byte[] bytes = buildProbe(tag, longsMt(nargs), cb -> {
        emitter.emit(cb, args, new int[] {ret});
        cb.lload(ret);
        cb.lreturn();
      });
      check("scalar-" + tag + "-single-call",
          countInvokes(bytes, "ghcjvm/rts/NativeMath", helper) == 1
              && countAllInvokes(bytes) == 1,
          "helper call shape moved for " + name);
      check("scalar-" + tag + "-shape",
          countBranches(bytes) == 0 && probeCodeBytes(bytes) < 325,
          "branches=" + countBranches(bytes) + " bytes=" + probeCodeBytes(bytes));
    }
  }

  // ---------------------------------------------------------- 4. vec sample shapes

  /** Minimal object-lane probes mirroring the retained SIMD shape pins. */
  private static byte[] vecBinaryProbe(String tag, Primops.Emitter emitter) {
    return buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
      emitter.emit(cb, new int[] {0, 1}, new int[] {2});
      cb.aload(2);
      cb.areturn();
    });
  }

  private static byte[] vecUnaryProbe(String tag, Primops.Emitter emitter) {
    return buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_OBJ), cb -> {
      emitter.emit(cb, new int[] {0}, new int[] {1});
      cb.aload(1);
      cb.areturn();
    });
  }

  private static void pinVec(String name, byte[] bytes, String helperOwner, String helperMethod,
      long helperCalls, long kindLoads, long checkcasts, boolean sizeBudget) {
    check(name + "-single-helper-shape",
        countInvokes(bytes, helperOwner, helperMethod) == helperCalls
            && countAllInvokes(bytes) == helperCalls,
        "helper call shape");
    check(name + "-kind-loads", countKindGetstatics(bytes) == kindLoads,
        "saw " + countKindGetstatics(bytes));
    check(name + "-checkcasts", countCheckcasts(bytes) == checkcasts,
        "saw " + countCheckcasts(bytes));
    check(name + "-branch-free", countBranches(bytes) == 0, "branches emit");
    if (sizeBudget) {
      int codeBytes = probeCodeBytes(bytes);
      check(name + "-under-325B", codeBytes < 325, "saw " + codeBytes + " B");
    }
  }

  private static void vecSampleShapes() {
    Map<String, Primops.Emitter> arith = new VecArithFamily().emitters();
    Map<String, Primops.Emitter> integral = new VecIntegralFamily().emitters();
    Map<String, Primops.Emitter> byteArray = new VecByteArrayFamily().emitters();
    Map<String, Primops.Emitter> offAddr = new VecOffAddrFamily().emitters();
    Map<String, Primops.Emitter> fmaMinMax = new VecFmaMinMaxFamily().emitters();
    Map<String, Primops.Emitter> struct = new VecStructFamily().emitters();
    pinVec("vec-arith-plus",
        vecBinaryProbe("VecArithPlus", arith.get("plusInt32X4#")),
        "ghcjvm/rts/VecArithOps", "add", 1, 1, 0, true);
    pinVec("vec-arith-neg",
        vecUnaryProbe("VecArithNeg", arith.get("negateInt32X4#")),
        "ghcjvm/rts/VecArithOps", "neg", 1, 1, 0, true);
    pinVec("vec-integral-quot",
        vecBinaryProbe("VecIntegralQuot", integral.get("quotInt32X4#")),
        "ghcjvm/rts/VecIntegralOps", "quot", 1, 1, 0, true);
    pinVec("vec-bytearray-read",
        buildProbe("VecByteArrayRead",
            MethodTypeDesc.of(CD_OBJ, CD_OBJ, ConstantDescs.CD_long), cb -> {
              byteArray.get("readInt32X4Array#").emit(cb, new int[] {0, 1}, new int[] {3});
              cb.aload(3);
              cb.areturn();
            }),
        "ghcjvm/rts/VecByteArrayOps", "readArray", 1, 1, 0, true);
    pinVec("vec-bytearray-write",
        buildProbe("VecByteArrayWrite",
            MethodTypeDesc.of(ConstantDescs.CD_void, CD_OBJ, ConstantDescs.CD_long, CD_OBJ),
            cb -> {
              byteArray.get("writeInt32X4Array#").emit(cb, new int[] {0, 1, 3}, new int[] {});
              cb.return_();
            }),
        "ghcjvm/rts/VecByteArrayOps", "writeArray", 1, 1, 1, true);
    pinVec("vec-offaddr-read",
        buildProbe("VecOffAddrRead",
            MethodTypeDesc.of(CD_OBJ, ClassDesc.of("ghcjvm.rts.Addr"), ConstantDescs.CD_long),
            cb -> {
              offAddr.get("readInt32X4OffAddr#").emit(cb, new int[] {0, 1}, new int[] {3});
              cb.aload(3);
              cb.areturn();
            }),
        "ghcjvm/rts/VecOffAddrOps", "readOffAddr", 1, 1, 1, true);
    // Fused carries (Kind, FmaOp, Object, Object, Object): three narrowings.
    pinVec("vec-fma-fused",
        buildProbe("VecFmaFused",
            MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
              fmaMinMax.get("fmaddFloatX4#").emit(cb, new int[] {0, 1, 2}, new int[] {3});
              cb.aload(3);
              cb.areturn();
            }),
        "ghcjvm/rts/VecFmaOps", "fma", 1, 1, 3, true);
    pinVec("vec-minmax-min",
        vecBinaryProbe("VecMinMaxMin", fmaMinMax.get("minInt32X4#")),
        "ghcjvm/rts/VecMinMaxOps", "minMax", 1, 1, 2, true);
    pinVec("vec-struct-broadcast",
        buildProbe("VecStructBroadcast", MethodTypeDesc.of(CD_OBJ, ConstantDescs.CD_long), cb -> {
          struct.get("broadcastInt32X4#").emit(cb, new int[] {0}, new int[] {2});
          cb.aload(2);
          cb.areturn();
        }),
        "ghcjvm/rts/VecStructOps", "broadcast", 1, 1, 0, true);
    // Insert carries one extra Math.toIntExact narrowing (exact-int index).
    byte[] insertBytes = buildProbe("VecStructInsert",
        MethodTypeDesc.of(CD_OBJ, CD_OBJ, ConstantDescs.CD_long, ConstantDescs.CD_long),
        cb -> {
          struct.get("insertInt32X4#").emit(cb, new int[] {0, 1, 3}, new int[] {5});
          cb.aload(5);
          cb.areturn();
        });
    check("vec-struct-insert-single-helper-shape",
        countInvokes(insertBytes, "ghcjvm/rts/VecStructOps", "insert") == 1
            && countInvokes(insertBytes, "java/lang/Math", "toIntExact") == 1
            && countAllInvokes(insertBytes) == 2,
        "helper call shape");
    check("vec-struct-insert-kind-loads", countKindGetstatics(insertBytes) == 1,
        "saw " + countKindGetstatics(insertBytes));
    check("vec-struct-insert-checkcasts", countCheckcasts(insertBytes) == 1,
        "saw " + countCheckcasts(insertBytes));
    check("vec-struct-insert-branch-free", countBranches(insertBytes) == 0, "branches emit");
    int insertCodeBytes = probeCodeBytes(insertBytes);
    check("vec-struct-insert-under-325B", insertCodeBytes < 325, "saw " + insertCodeBytes + " B");
  }

  // ---------------------------------------------------------- 5. struct pushInt

  private static int[] evenSlots(int base, int n) {
    int[] out = new int[n];
    for (int i = 0; i < n; i++) {
      out[i] = base + 2 * i;
    }
    return out;
  }

  private static void structPushInt() {
    Map<String, Primops.Emitter> struct = new VecStructFamily().emitters();
    // Narrow (Int32X4), mid (FloatX8), wide (Int8X64): every N-scaled index
    // and size push is canonical short-int, never a pool load.
    record Width(String vector, int lanes) {}
    for (Width width : new Width[] {new Width("Int32X4", 4), new Width("FloatX8", 8),
        new Width("Int8X64", 64)}) {
      int lanes = width.lanes();
      ClassDesc[] packParams = new ClassDesc[lanes];
      Arrays.fill(packParams, ConstantDescs.CD_long);
      byte[] pack = buildProbe("StructPack" + width.vector(),
          MethodTypeDesc.of(CD_OBJ, packParams), cb -> {
            struct.get("pack" + width.vector() + "#")
                .emit(cb, evenSlots(0, lanes), new int[] {2 * lanes});
            cb.aload(2 * lanes);
            cb.areturn();
          });
      check("struct-" + width.vector() + "-pack-no-pool-int",
          countPoolIntLoads(pack) == 0, "pool int loads emit");
      check("struct-" + width.vector() + "-pack-branch-free", countBranches(pack) == 0,
          "branches emit");
      check("struct-" + width.vector() + "-pack-single-call",
          countInvokes(pack, "ghcjvm/rts/VecStructOps", "pack") == 1
              && countAllInvokes(pack) == 1,
          "helper call shape");
      byte[] unpack = buildProbe("StructUnpack" + width.vector(),
          MethodTypeDesc.of(ConstantDescs.CD_void, CD_OBJ), cb -> {
            struct.get("unpack" + width.vector() + "#")
                .emit(cb, new int[] {0}, evenSlots(1, lanes));
            cb.return_();
          });
      check("struct-" + width.vector() + "-unpack-no-pool-int",
          countPoolIntLoads(unpack) == 0, "pool int loads emit");
      ClassDesc[] shuffleParams = new ClassDesc[2 + lanes];
      shuffleParams[0] = CD_OBJ;
      shuffleParams[1] = CD_OBJ;
      Arrays.fill(shuffleParams, 2, shuffleParams.length, ConstantDescs.CD_long);
      byte[] shuffle = buildProbe("StructShuffle" + width.vector(),
          MethodTypeDesc.of(CD_OBJ, shuffleParams), cb -> {
            int[] args = new int[2 + lanes];
            args[0] = 0;
            args[1] = 1;
            for (int i = 0; i < lanes; i++) {
              args[2 + i] = 2 + 2 * i;
            }
            struct.get("shuffle" + width.vector() + "#")
                .emit(cb, args, new int[] {2 + 2 * lanes});
            cb.aload(2 + 2 * lanes);
            cb.areturn();
          });
      check("struct-" + width.vector() + "-shuffle-no-pool-int",
          countPoolIntLoads(shuffle) == 0, "pool int loads emit");
    }
    // Value flow through the real RTS ops (emission above proves the shape;
    // this proves the values survive it): pack/unpack/insert/shuffle on
    // canonical int32 lanes.
    VecCarrier.Kind kind = VecCarrier.Kind.I32x4;
    // Canonical int32 lanes (high-bit edge included: MIN_VALUE is stable
    // under sign-extension; a bare 0x80000000L would canonicalize away).
    long[] lanes = new long[] {1L, -1L, 0x7FFFFFFFL, (long) Integer.MIN_VALUE};
    VecCarrier carrier = VecStructOps.pack(kind, lanes);
    for (int i = 0; i < lanes.length; i++) {
      long got = VecStructOps.lane(kind, carrier, i);
      check("struct-pack-unpack-lane" + i, got == lanes[i],
          "want " + lanes[i] + " got " + got);
    }
    VecCarrier inserted = VecStructOps.insert(kind, carrier, 42L, 2);
    check("struct-insert-lane", VecStructOps.lane(kind, inserted, 2) == 42L, "insert lost");
    check("struct-insert-others", VecStructOps.lane(kind, inserted, 0) == 1L
        && VecStructOps.lane(kind, inserted, 3) == (long) Integer.MIN_VALUE, "neighbors moved");
    VecCarrier other = VecStructOps.broadcast(kind, 7L);
    VecCarrier shuffled = VecStructOps.shuffle(kind, carrier, other, new int[] {4, 0, 5, 1});
    long[] want = new long[] {7L, 1L, 7L, -1L};
    for (int i = 0; i < want.length; i++) {
      long got = VecStructOps.lane(kind, shuffled, i);
      check("struct-shuffle-lane" + i, got == want[i], "want " + want[i] + " got " + got);
    }
    // Wrong-kind and out-of-range lanes refuse deterministically.
    try {
      VecStructOps.lane(VecCarrier.Kind.F32x4, carrier, 0);
      check("struct-wrong-kind", false, "no refusal");
    } catch (IllegalArgumentException expected) {
      check("struct-wrong-kind", true, "");
    }
    try {
      VecStructOps.lane(kind, carrier, 4);
      check("struct-index-range", false, "no refusal");
    } catch (IndexOutOfBoundsException expected) {
      check("struct-index-range", true, "");
    }
  }

  // ---------------------------------------------------------- 6. float/double parity

  private static MethodHandle execLong(String tag, Primops.Emitter emitter, int nargs)
      throws Throwable {
    int[] args = new int[nargs];
    for (int i = 0; i < nargs; i++) {
      args[i] = 2 * i;
    }
    int ret = 2 * nargs;
    byte[] bytes = buildProbe("Exec" + tag, longsMt(nargs), cb -> {
      emitter.emit(cb, args, new int[] {ret});
      cb.lload(ret);
      cb.lreturn();
    });
    return link(bytes, longsMh(nargs));
  }

  private static long callLong(MethodHandle mh, long... argv) throws Throwable {
    Object[] boxed = new Object[argv.length];
    for (int i = 0; i < argv.length; i++) {
      boxed[i] = argv[i];
    }
    return (long) mh.invokeWithArguments(boxed);
  }

  private static final long[] DOUBLE_BITS = {
      0x0000000000000000L, 0x8000000000000000L, 0x3FF0000000000000L, 0xBFF0000000000000L,
      0x4004000000000000L, 0x3FB999999999999AL, 0x7FEFFFFFFFFFFFFFL, 0x0010000000000000L,
      0x0000000000000001L, 0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L,
      0x7FF4000000000001L, 0xFFF8000000000001L, 0xC000000000000000L, 0x4000000000000000L,
  };

  private static final long[] FLOAT_BITS = {
      0x00000000L, 0x80000000L, 0x3F800000L, 0xBF800000L, 0x40200000L, 0x3DCCCCCDL,
      0x7F7FFFFFL, 0x00800000L, 0x00000001L, 0x7F800000L, 0xFF800000L, 0x7FC00000L,
      0x7F900001L, 0xFF900001L, 0xC0000000L, 0x40000000L,
  };

  private static void doubleBinaryParity(String name, String tag) throws Throwable {
    Primops.Emitter emitter = new DoubleFamily().emitters().get(name);
    require(emitter != null, "missing double emitter " + name);
    MethodHandle mh = execLong("D" + tag, emitter, 2);
    for (long ab : DOUBLE_BITS) {
      for (long bb : new long[] {0x3FF0000000000000L, 0x4000000000000000L, 0x8000000000000000L,
          0x7FF8000000000000L, 0x0000000000000001L, 0xBFF0000000000000L}) {
        double da = Double.longBitsToDouble(ab);
        double db = Double.longBitsToDouble(bb);
        double want = switch (name) {
          case "+##" -> da + db;
          case "-##" -> da - db;
          case "*##" -> da * db;
          case "/##" -> da / db;
          default -> throw new AssertionError(name);
        };
        long got = callLong(mh, ab, bb);
        check("parity-" + tag + "-" + Long.toHexString(ab) + "-" + Long.toHexString(bb),
            got == Double.doubleToRawLongBits(want),
            "want " + Double.doubleToRawLongBits(want) + " got " + got);
      }
    }
  }

  private static void floatBinaryParity(String name, String tag) throws Throwable {
    Primops.Emitter emitter = new FloatFamily().emitters().get(name);
    require(emitter != null, "missing float emitter " + name);
    MethodHandle mh = execLong("F" + tag, emitter, 2);
    for (long aw : FLOAT_BITS) {
      for (long bw : new long[] {0x3F800000L, 0x40000000L, 0x80000000L, 0x7FC00000L,
          0x00000001L, 0xBF800000L}) {
        float fa = Float.intBitsToFloat((int) aw);
        float fb = Float.intBitsToFloat((int) bw);
        float want = switch (name) {
          case "plusFloat#" -> fa + fb;
          case "minusFloat#" -> fa - fb;
          case "timesFloat#" -> fa * fb;
          case "divideFloat#" -> fa / fb;
          default -> throw new AssertionError(name);
        };
        long got = callLong(mh, aw & 0xFFFF_FFFFL, bw & 0xFFFF_FFFFL) & 0xFFFF_FFFFL;
        check("parity-" + tag + "-" + Long.toHexString(aw) + "-" + Long.toHexString(bw),
            got == (Float.floatToRawIntBits(want) & 0xFFFF_FFFFL),
            "want " + Integer.toHexString(Float.floatToRawIntBits(want)) + " got "
                + Long.toHexString(got));
      }
    }
  }

  private static void fmaParity() throws Throwable {
    long[][] rows = {
        {0x3FF0000000000000L, 0x4000000000000000L, 0x4008000000000000L},
        {0x8000000000000000L, 0x7FF0000000000000L, 0x3FF0000000000000L},
        {0x7FF8000000000000L, 0x3FF0000000000000L, 0x4000000000000000L},
        {0x0000000000000001L, 0x4000000000000000L, 0xBFF0000000000000L},
        {0xBFF0000000000000L, 0xBFF0000000000000L, 0xBFF0000000000000L},
    };
    String[] names = {"fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"};
    for (String name : names) {
      MethodHandle mh = execLong("D" + name.replace("#", "").replace("Double", "D"),
          new DoubleFamily().emitters().get(name), 3);
      for (long[] row : rows) {
        double da = Double.longBitsToDouble(row[0]);
        double db = Double.longBitsToDouble(row[1]);
        double dc = Double.longBitsToDouble(row[2]);
        double want = switch (name) {
          case "fmaddDouble#" -> Math.fma(da, db, dc);
          case "fmsubDouble#" -> Math.fma(da, db, -dc);
          case "fnmaddDouble#" -> Math.fma(-da, db, dc);
          case "fnmsubDouble#" -> Math.fma(-da, db, -dc);
          default -> throw new AssertionError(name);
        };
        long got = callLong(mh, row[0], row[1], row[2]);
        check("parity-" + name + "-" + Long.toHexString(row[0]),
            got == Double.doubleToRawLongBits(want), "fma diverged");
      }
    }
    long[][] frows = {
        {0x3F800000L, 0x40000000L, 0x40400000L},
        {0x80000000L, 0x7F800000L, 0x3F800000L},
        {0x7FC00000L, 0x3F800000L, 0x40000000L},
        {0xBF800000L, 0xBF800000L, 0xBF800000L},
    };
    String[] fnames = {"fmaddFloat#", "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#"};
    for (String name : fnames) {
      MethodHandle mh = execLong("F" + name.replace("#", "").replace("Float", "F"),
          new FloatFamily().emitters().get(name), 3);
      for (long[] row : frows) {
        float fa = Float.intBitsToFloat((int) row[0]);
        float fb = Float.intBitsToFloat((int) row[1]);
        float fc = Float.intBitsToFloat((int) row[2]);
        float want = switch (name) {
          case "fmaddFloat#" -> Math.fma(fa, fb, fc);
          case "fmsubFloat#" -> Math.fma(fa, fb, -fc);
          case "fnmaddFloat#" -> Math.fma(-fa, fb, fc);
          case "fnmsubFloat#" -> Math.fma(-fa, fb, -fc);
          default -> throw new AssertionError(name);
        };
        long got = callLong(mh, row[0], row[1], row[2]) & 0xFFFF_FFFFL;
        check("parity-" + name + "-" + Long.toHexString(row[0]),
            got == (Float.floatToRawIntBits(want) & 0xFFFF_FFFFL), "fma diverged");
      }
    }
  }

  private static void bitOpParity() throws Throwable {
    // negate/fabs are long-domain bit ops: the oracle is pure long math,
    // independent of any FP opcode (NaN payloads and signed zeros exact).
    MethodHandle negD =
        execLong("Dneg", new DoubleFamily().emitters().get("negateDouble#"), 1);
    MethodHandle absD = execLong("Dabs", new DoubleFamily().emitters().get("fabsDouble#"), 1);
    MethodHandle negF = execLong("Fneg", new FloatFamily().emitters().get("negateFloat#"), 1);
    MethodHandle absF = execLong("Fabs", new FloatFamily().emitters().get("fabsFloat#"), 1);
    for (long bits : DOUBLE_BITS) {
      check("parity-negateDouble-" + Long.toHexString(bits),
          callLong(negD, bits) == (bits ^ Long.MIN_VALUE), "sign flip moved");
      check("parity-fabsDouble-" + Long.toHexString(bits),
          callLong(absD, bits) == (bits & Long.MAX_VALUE), "sign clear moved");
    }
    for (long bits : FLOAT_BITS) {
      long w = bits & 0xFFFF_FFFFL;
      check("parity-negateFloat-" + Long.toHexString(bits),
          (callLong(negF, w) & 0xFFFF_FFFFL) == (w ^ 0x80000000L), "sign flip moved");
      check("parity-fabsFloat-" + Long.toHexString(bits),
          (callLong(absF, w) & 0xFFFF_FFFFL) == (w & 0x7FFFFFFFL), "sign clear moved");
    }
    // sqrt agrees with the correctly-rounded Math.sqrt, bitwise.
    MethodHandle sqrtD = execLong("Dsqrt", new DoubleFamily().emitters().get("sqrtDouble#"), 1);
    MethodHandle sqrtF = execLong("Fsqrt", new FloatFamily().emitters().get("sqrtFloat#"), 1);
    for (long bits : DOUBLE_BITS) {
      double da = Double.longBitsToDouble(bits);
      check("parity-sqrtDouble-" + Long.toHexString(bits),
          callLong(sqrtD, bits) == Double.doubleToRawLongBits(Math.sqrt(da)), "sqrt moved");
    }
    for (long bits : FLOAT_BITS) {
      float fa = Float.intBitsToFloat((int) bits);
      float want = (float) Math.sqrt((double) fa);
      check("parity-sqrtFloat-" + Long.toHexString(bits),
          (callLong(sqrtF, bits & 0xFFFF_FFFFL) & 0xFFFF_FFFFL)
              == (Float.floatToRawIntBits(want) & 0xFFFF_FFFFL),
          "sqrt moved");
    }
  }

  private static void compareParity() throws Throwable {
    // NaN polarity mirrors the bit-lane families exactly: unordered fails
    // every ordered test and passes /= (independently of dcmpl/dcmpg).
    record Cmp(String name, String tag) {}
    List<Cmp> doubleCmps = List.of(new Cmp("==##", "Deq"), new Cmp("/=##", "Dne"),
        new Cmp("<##", "Dlt"), new Cmp("<=##", "Dle"), new Cmp(">##", "Dgt"),
        new Cmp(">=##", "Dge"));
    Map<String, MethodHandle> dhandles = new LinkedHashMap<>();
    for (Cmp cmp : doubleCmps) {
      dhandles.put(cmp.name(), execLong("Dcmp" + cmp.tag(),
          new DoubleFamily().emitters().get(cmp.name()), 2));
    }
    List<Cmp> floatCmps = List.of(new Cmp("eqFloat#", "Feq"), new Cmp("neFloat#", "Fne"),
        new Cmp("ltFloat#", "Flt"), new Cmp("leFloat#", "Fle"), new Cmp("gtFloat#", "Fgt"),
        new Cmp("geFloat#", "Fge"));
    Map<String, MethodHandle> fhandles = new LinkedHashMap<>();
    for (Cmp cmp : floatCmps) {
      fhandles.put(cmp.name(), execLong("Fcmp" + cmp.tag(),
          new FloatFamily().emitters().get(cmp.name()), 2));
    }
    for (long ab : DOUBLE_BITS) {
      for (long bb : DOUBLE_BITS) {
        double da = Double.longBitsToDouble(ab);
        double db = Double.longBitsToDouble(bb);
        boolean nan = Double.isNaN(da) || Double.isNaN(db);
        for (Cmp cmp : doubleCmps) {
          long want = switch (cmp.name()) {
            case "==##" -> !nan && da == db ? 1 : 0;
            case "/=##" -> nan || da != db ? 1 : 0;
            case "<##" -> !nan && da < db ? 1 : 0;
            case "<=##" -> !nan && da <= db ? 1 : 0;
            case ">##" -> !nan && da > db ? 1 : 0;
            case ">=##" -> !nan && da >= db ? 1 : 0;
            default -> throw new AssertionError(cmp.name());
          };
          long got = callLong(dhandles.get(cmp.name()), ab, bb);
          check("parity-" + cmp.name() + "-" + Long.toHexString(ab) + Long.toHexString(bb),
              got == want, "compare moved");
        }
      }
    }
    for (long aw : FLOAT_BITS) {
      for (long bw : FLOAT_BITS) {
        float fa = Float.intBitsToFloat((int) aw);
        float fb = Float.intBitsToFloat((int) bw);
        boolean nan = Float.isNaN(fa) || Float.isNaN(fb);
        for (Cmp cmp : floatCmps) {
          long want = switch (cmp.name()) {
            case "eqFloat#" -> !nan && fa == fb ? 1 : 0;
            case "neFloat#" -> nan || fa != fb ? 1 : 0;
            case "ltFloat#" -> !nan && fa < fb ? 1 : 0;
            case "leFloat#" -> !nan && fa <= fb ? 1 : 0;
            case "gtFloat#" -> !nan && fa > fb ? 1 : 0;
            case "geFloat#" -> !nan && fa >= fb ? 1 : 0;
            default -> throw new AssertionError(cmp.name());
          };
          long got = callLong(fhandles.get(cmp.name()), aw & 0xFFFF_FFFFL, bw & 0xFFFF_FFFFL);
          check("parity-" + cmp.name() + "-" + Long.toHexString(aw) + Long.toHexString(bw),
              got == want, "compare moved");
        }
      }
    }
  }

  private static void conversionParity() throws Throwable {
    MethodHandle f2i = execLong("Ff2i", new FloatFamily().emitters().get("float2Int#"), 1);
    MethodHandle d2i = execLong("Dd2i", new DoubleFamily().emitters().get("double2Int#"), 1);
    MethodHandle d2f = execLong("Dd2f", new DoubleFamily().emitters().get("double2Float#"), 1);
    MethodHandle f2d = execLong("Ff2d", new FloatFamily().emitters().get("float2Double#"), 1);
    long[] convDoubles = {0x0000000000000000L, 0x8000000000000000L, 0x3FF0000000000000L,
        0xBFF0000000000000L, 0x4330000000000000L, 0xC330000000000000L, 0x43E0000000000000L,
        0xC3E0000000000000L, 0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L,
        0x7FEFFFFFFFFFFFFFL, 0x0010000000000000L, 0x0000000000000001L, 0x3FB999999999999AL};
    for (long bits : convDoubles) {
      double da = Double.longBitsToDouble(bits);
      check("parity-double2Int-" + Long.toHexString(bits),
          callLong(d2i, bits) == (long) da, "conversion moved");
      // The lane yields the binary32 pattern zero-extended (the B2/FP
      // convention), not the widened binary64 pattern.
      long fbits = Float.floatToRawIntBits((float) da) & 0xFFFF_FFFFL;
      check("parity-double2Float-" + Long.toHexString(bits),
          callLong(d2f, bits) == fbits, "narrowing moved");
    }
    long[] convFloats = {0x00000000L, 0x80000000L, 0x3F800000L, 0xBF800000L, 0x4B000000L,
        0xCB000000L, 0x5F000000L, 0xDF000000L, 0x7F800000L, 0xFF800000L, 0x7FC00000L,
        0x7F7FFFFFL, 0x00800000L, 0x00000001L, 0x3DCCCCCDL};
    for (long bits : convFloats) {
      float fa = Float.intBitsToFloat((int) bits);
      check("parity-float2Int-" + Long.toHexString(bits),
          callLong(f2i, bits & 0xFFFF_FFFFL) == (long) fa, "conversion moved");
      check("parity-float2Double-" + Long.toHexString(bits),
          callLong(f2d, bits & 0xFFFF_FFFFL) == Double.doubleToRawLongBits((double) fa),
          "widening moved");
    }
  }

  // ---------------------------------------------------------- 7. lane hygiene

  private static Lit doubleLit(double value) {
    return new Lit("double", null, null,
        String.format("%016x", Double.doubleToRawLongBits(value)), null, null, null, null);
  }

  private static Lit floatLit(float value) {
    return new Lit("float", null, null,
        String.format("%08x", Float.floatToRawIntBits(value) & 0xFFFF_FFFFL), null, null, null,
        null);
  }

  private static ghcjvm.compiler.Jstg.Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new ghcjvm.compiler.Jstg.Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static OpE divOp(String name, Lit divisor, Rep lane) {
    List<Rep> reps = lane.equals(Rep.FLOAT) ? List.of(Rep.FLOAT) : List.of(Rep.DOUBLE);
    return new OpE(primop(name), List.of(new VarArg(lid("b3dx")), new LitArg(divisor)), reps, null);
  }

  private static void laneHygiene() throws Throwable {
    // Slot widths and carriers are unchanged values...
    check("lanes-slotsize", FloatLaneLowering.slotSize(Rep.FLOAT) == 1
        && FloatLaneLowering.slotSize(Rep.DOUBLE) == 2
        && FloatLaneLowering.slotSize(Rep.INT) == 2
        && FloatLaneLowering.slotSize(Rep.LIFTED) == 1
        && FloatLaneLowering.slotSize(Rep.vec(4, "int32")) == 1, "slot size moved");
    check("lanes-desc", FloatLaneLowering.laneDesc(Rep.DOUBLE).equals(ConstantDescs.CD_double)
        && FloatLaneLowering.laneDesc(Rep.FLOAT).equals(ConstantDescs.CD_float)
        && FloatLaneLowering.laneDesc(Rep.INT).equals(ConstantDescs.CD_long)
        && FloatLaneLowering.laneDesc(Rep.LIFTED).equals(ConstantDescs.CD_Object), "carrier moved");
    // ...but the reference descriptors are built once: identity (not just
    // equality) proves the per-call ClassDesc.of churn is gone. The
    // pre-slice shape returned a fresh parse per call and fails this leg.
    check("lanes-static-ref", FloatLaneLowering.laneDesc(Rep.LIFTED)
        == FloatLaneLowering.laneDesc(Rep.LIFTED), "ref descriptor rebuilt per call");
    check("lanes-static-vec", FloatLaneLowering.laneDesc(Rep.vec(4, "int32"))
        == FloatLaneLowering.laneDesc(Rep.vec(2, "double")), "vec descriptor rebuilt per call");
    MethodTypeDesc first = FloatLaneLowering.workerMt(List.of(Rep.DOUBLE, Rep.LIFTED), Rep.FLOAT);
    MethodTypeDesc second = FloatLaneLowering.workerMt(List.of(Rep.DOUBLE, Rep.LIFTED), Rep.FLOAT);
    check("lanes-worker-value", first.equals(MethodTypeDesc.of(ConstantDescs.CD_float,
        ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_double, ConstantDescs.CD_Object)),
        "worker descriptor moved: " + first);
    check("lanes-worker-static-fiber", first.parameterList().get(0) == second.parameterList().get(0),
        "fiber descriptor rebuilt per call");
    // Div-by-pow2 sample: admitted powers (either sign) fold with exact
    // reciprocals and agree bitwise with direct multiplication; the rest
    // stay refused. (The full lattice lives in PerfLoweringsB3Check.)
    Optional<OpE> posD = FloatLaneLowering.tryDivPow2(divOp("/##", doubleLit(2.0), Rep.DOUBLE));
    check("lanes-divpow2-pos", posD.isPresent() && posD.get().op().name().equals("*##"), "refused");
    Optional<OpE> negD = FloatLaneLowering.tryDivPow2(divOp("/##", doubleLit(-2.0), Rep.DOUBLE));
    check("lanes-divpow2-neg", negD.isPresent() && negD.get().op().name().equals("*##")
        && Long.parseUnsignedLong(((LitArg) negD.get().args().get(1)).lit().bits(), 16)
            == Double.doubleToRawLongBits(-0.5),
        "negative power refused or wrong reciprocal");
    Optional<OpE> posF = FloatLaneLowering.tryDivPow2(
        divOp("divideFloat#", floatLit(0.5f), Rep.FLOAT));
    check("lanes-divpow2-float", posF.isPresent()
        && posF.get().op().name().equals("timesFloat#"), "refused");
    for (double refused : new double[] {3.0, 0.0, -0.0, Double.NaN, Double.POSITIVE_INFINITY}) {
      check("lanes-divpow2-refuses-" + refused,
          FloatLaneLowering.tryDivPow2(divOp("/##", doubleLit(refused), Rep.DOUBLE)).isEmpty()
              && !FloatLaneLowering.isDivPow2Candidate(divOp("/##", doubleLit(refused), Rep.DOUBLE)),
          "admitted " + refused);
    }
    // Execution: /## x 2.0 and *## x 0.5 agree bitwise over the edge
    // lattice (single correctly-rounded op on each side, same NaN rule).
    MethodHandle div = execLong("Ddiv", new DoubleFamily().emitters().get("/##"), 2);
    MethodHandle mul = execLong("Dmul", new DoubleFamily().emitters().get("*##"), 2);
    long two = Double.doubleToRawLongBits(2.0);
    long half = Double.doubleToRawLongBits(0.5);
    for (long bits : DOUBLE_BITS) {
      check("parity-divpow2-" + Long.toHexString(bits),
          callLong(div, bits, two) == callLong(mul, bits, half), "div/mul diverged");
    }
  }

  // ---------------------------------------------------------- main

  /** Runs every leg in declaration order. */
  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      System.err.println("usage: PerfCompilerVecFloatB3Check (no arguments; CLI misuse exits 2)");
      System.exit(2);
      return;
    }
    familyIdentity();
    arityRefusals();
    scalarShapes();
    vecSampleShapes();
    structPushInt();
    doubleBinaryParity("+##", "AddD");
    doubleBinaryParity("-##", "SubD");
    doubleBinaryParity("*##", "MulD");
    doubleBinaryParity("/##", "DivD");
    floatBinaryParity("plusFloat#", "AddF");
    floatBinaryParity("minusFloat#", "SubF");
    floatBinaryParity("timesFloat#", "MulF");
    floatBinaryParity("divideFloat#", "DivF");
    fmaParity();
    bitOpParity();
    compareParity();
    conversionParity();
    laneHygiene();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES " + FAILURES.size() + ": " + FAILURES);
      System.exit(1);
      return;
    }
    System.out.println("perf-compiler-vec-float-b3-cases ok (" + cases + " checks)");
  }
}
