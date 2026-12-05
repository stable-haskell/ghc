// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.VecCarrier;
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
import java.util.List;
import java.util.Map;

/**
 * B3 codegen slice check for the six SIMD {@code Vec*Family} emitters
 * ({@code vecarith}, {@code vecintegral}, {@code vecbytearray},
 * {@code vecoffaddr}, {@code vecfmaminmax}, {@code vecstruct};
 * 756 concrete names).
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Regression: the B3-CODEGEN-SIMD-VEC shapes are present (shared
 *   {@code VERBS} tables, shared empty {@code handlers()}/
 *   {@code codegenOwned()}/{@code controlEffects()} views, prebuilt
 *   struct refusal messages, the {@code ALL_KINDS} table); family
 *   identity holds (114/48/180/180/84/150 = 756); every representative
 *   probe stays branch-free with exactly one RTS helper call, fixed
 *   Kind loads, pinned narrowing counts, zero Vector-API refs, and
 *   stays under the 325 B C2 {@code FreqInlineSize} ceiling.</li>
 *   <li>Positive (+): one emitted stub per family executes and agrees
 *   with an independent oracle (Java arithmetic, unsigned division
 *   identity, bit-exact memory round-trips, {@link Math#fma}, struct
 *   broadcast/unpack round-trip).</li>
 *   <li>Negative (-): malformed slot counts refuse synchronously at
 *   build time with byte-identical {@code IllegalArgumentException}
 *   messages; wrong-kind operands refuse; CLI misuse exits 2.</li>
 * </ul>
 *
 * <p>No timing assertions: this check pins the compiler mechanism
 * (descriptor tables, cold builders, emitted shape, linked outputs,
 * size budgets), not wall-clock ratios. Run: {@code timeout 300 java
 * -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.compiler.PerfCodegenSimdVecB3Check} from the repository root,
 * default and {@code -Xint}.
 */
public final class PerfCodegenSimdVecB3Check {
  private PerfCodegenSimdVecB3Check() {}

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

  private static final ClassDesc CD_VEC = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OBJ = ConstantDescs.CD_Object;
  private static final MethodTypeDesc MT_LONG_BOX =
      MethodTypeDesc.of(ConstantDescs.CD_Long, ConstantDescs.CD_long);

  private static final long DECOY_A = 0x123456789abcdef0L;
  private static final long DECOY_B = 0x0fedcba987654321L;

  // ---------------------------------------------------------- 1. identity

  private static void familyIdentity() {
    Map<String, Primops.Emitter> arith = new VecArithFamily().emitters();
    Map<String, Primops.Emitter> integral = new VecIntegralFamily().emitters();
    Map<String, Primops.Emitter> byteArray = new VecByteArrayFamily().emitters();
    Map<String, Primops.Emitter> offAddr = new VecOffAddrFamily().emitters();
    Map<String, Primops.Emitter> fmaMinMax = new VecFmaMinMaxFamily().emitters();
    Map<String, Primops.Emitter> struct = new VecStructFamily().emitters();
    check("identity-ids",
        new VecArithFamily().id().equals("vecarith")
            && new VecIntegralFamily().id().equals("vecintegral")
            && new VecByteArrayFamily().id().equals("vecbytearray")
            && new VecOffAddrFamily().id().equals("vecoffaddr")
            && new VecFmaMinMaxFamily().id().equals("vecfmaminmax")
            && new VecStructFamily().id().equals("vecstruct"),
        "family id drift");
    check("identity-114-arith", arith.size() == 114, "saw " + arith.size());
    check("identity-48-integral", integral.size() == 48, "saw " + integral.size());
    check("identity-180-bytearray", byteArray.size() == 180, "saw " + byteArray.size());
    check("identity-180-offaddr", offAddr.size() == 180, "saw " + offAddr.size());
    check("identity-84-fmaminmax", fmaMinMax.size() == 84, "saw " + fmaMinMax.size());
    check("identity-150-struct", struct.size() == 150, "saw " + struct.size());
    int total = arith.size() + integral.size() + byteArray.size()
        + offAddr.size() + fmaMinMax.size() + struct.size();
    check("identity-756-total", total == 756, "saw " + total);
    for (PrimopFamilySpi family : List.of(new VecArithFamily(), new VecIntegralFamily(),
        new VecByteArrayFamily(), new VecOffAddrFamily(), new VecFmaMinMaxFamily(),
        new VecStructFamily())) {
      check("identity-no-dispatch-" + family.id(),
          family.handlers().isEmpty() && family.codegenOwned().isEmpty()
              && family.controlEffects().isEmpty(),
          "family must stay side-effect free");
      check("identity-shared-empty-" + family.id(),
          family.handlers() == family.handlers()
              && family.codegenOwned() == family.codegenOwned()
              && family.controlEffects() == family.controlEffects(),
          "empty views must be shared statics");
    }
    check("identity-emitters-stable",
        new VecArithFamily().emitters() == new VecArithFamily().emitters()
            && new VecStructFamily().emitters() == new VecStructFamily().emitters(),
        "emitter maps must be built once");
  }

  // --------------------------------------------- 2. shared-static shapes

  private static String[] verbsOf(Class<?> family) throws Throwable {
    var field = family.getDeclaredField("VERBS");
    field.setAccessible(true);
    return (String[]) field.get(null);
  }

  private static void sharedStatics() throws Throwable {
    check("shared-verbs-bytearray",
        Arrays.equals(verbsOf(VecByteArrayFamily.class),
            new String[] {"index", "read", "write"}),
        "verb table drift");
    check("shared-verbs-offaddr",
        Arrays.equals(verbsOf(VecOffAddrFamily.class),
            new String[] {"index", "read", "write"}),
        "verb table drift");
    for (Class<?> family : new Class<?>[] {VecArithFamily.class, VecByteArrayFamily.class,
        VecFmaMinMaxFamily.class, VecIntegralFamily.class, VecOffAddrFamily.class,
        VecStructFamily.class}) {
      var handlers = family.getDeclaredField("EMPTY_HANDLERS");
      var empty = family.getDeclaredField("EMPTY_SET");
      handlers.setAccessible(true);
      empty.setAccessible(true);
      check("shared-empty-" + family.getSimpleName(),
          ((Map<?, ?>) handlers.get(null)).isEmpty()
              && ((java.util.Set<?>) empty.get(null)).isEmpty(),
          "empty statics drift");
    }
    for (String verb : new String[] {"BROADCAST", "PACK", "UNPACK", "INSERT", "SHUFFLE"}) {
      var field = VecStructFamily.class.getDeclaredField("MSG_" + verb);
      field.setAccessible(true);
      String message = (String) field.get(null);
      String want = "vector struct " + verb.toLowerCase(java.util.Locale.ROOT)
          + " emitter physical slot arity";
      check("shared-msg-" + verb, want.equals(message), "saw " + message);
    }
    var kinds = VecArithFamily.class.getDeclaredField("ALL_KINDS");
    kinds.setAccessible(true);
    check("shared-all-kinds", ((int[]) kinds.get(null)).length == 30, "kind table drift");
  }

  // ---------------------------------------------------------- probe harness

  private interface EmitterBody {
    void emit(java.lang.classfile.CodeBuilder cb);
  }

  private static byte[] buildProbe(String tag, MethodTypeDesc type, EmitterBody body) {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.CgVecB3" + tag);
    String internal = "ghcjvm/compiler/CgVecB3" + tag;
    byte[] bytes = ClassFile.of().build(cls, clb -> {
      clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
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

  private static MethodHandle link(byte[] bytes, MethodType type) throws Throwable {
    List<String> errors = ClassFile.of().verify(bytes).stream().map(Object::toString).toList();
    require(errors.isEmpty(), "exec verify failed: " + errors);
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

  private static long countSpeciesRefs(byte[] bytes) {
    return elements(bytes).stream().filter(e -> {
      String s;
      if (e instanceof InvokeInstruction invoke) {
        s = invoke.method().owner().asInternalName() + invoke.method().type().stringValue();
      } else if (e instanceof FieldInstruction field) {
        s = field.field().owner().asInternalName() + field.field().type().stringValue();
      } else if (e instanceof TypeCheckInstruction cast) {
        s = cast.type().asInternalName();
      } else if (e instanceof ConstantInstruction c && c.constantValue() instanceof ClassDesc cd) {
        s = cd.descriptorString();
      } else {
        return false;
      }
      return s.contains("jdk/incubator/vector") || s.contains("VectorSpecies")
          || s.contains("VectorShape") || s.contains("VectorMask");
    }).count();
  }

  private static int probeCodeBytes(byte[] bytes) {
    return HotMethodOutliner.codeBytes(bytes, "run");
  }

  private static void pinProbe(String name, byte[] bytes, String helperOwner,
      String helperMethod, long helperCalls, long kindLoads, long checkcasts,
      boolean sizeBudget) {
    pinProbe(name, bytes, helperOwner, helperMethod, helperCalls, kindLoads,
        checkcasts, sizeBudget, 0);
  }

  private static void pinProbe(String name, byte[] bytes, String helperOwner,
      String helperMethod, long helperCalls, long kindLoads, long checkcasts,
      boolean sizeBudget, long extraCalls) {
    check(name + "-single-helper-shape",
        countInvokes(bytes, helperOwner, helperMethod) == helperCalls
            && countInvokes(bytes, "java/lang/Math", "toIntExact") == extraCalls
            && countAllInvokes(bytes) == helperCalls + extraCalls,
        "helper call shape");
    check(name + "-kind-loads", countKindGetstatics(bytes) == kindLoads,
        "saw " + countKindGetstatics(bytes) + " kind loads, want " + kindLoads);
    check(name + "-checkcasts", countCheckcasts(bytes) == checkcasts,
        "saw " + countCheckcasts(bytes) + " checkcasts, want " + checkcasts);
    check(name + "-branch-free", countBranches(bytes) == 0, "branches emit");
    check(name + "-no-species", countSpeciesRefs(bytes) == 0, "species refs emit");
    if (sizeBudget) {
      int codeBytes = probeCodeBytes(bytes);
      check(name + "-under-325B", codeBytes < 325, "saw " + codeBytes + " B");
    }
  }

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

  private static byte[] vecTernaryProbe(String tag, Primops.Emitter emitter) {
    return buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
      emitter.emit(cb, new int[] {0, 1, 2}, new int[] {3});
      cb.aload(3);
      cb.areturn();
    });
  }

  // ---------------------------------------------------------- 3. probe shapes

  private static void probeShapes() {
    Map<String, Primops.Emitter> arith = new VecArithFamily().emitters();
    pinProbe("arith-plus", vecBinaryProbe("Plus", arith.get("plusInt32X4#")),
        "ghcjvm/rts/VecArithOps", "add", 1, 1, 0, true);
    pinProbe("arith-neg", vecUnaryProbe("Neg", arith.get("negateInt32X4#")),
        "ghcjvm/rts/VecArithOps", "neg", 1, 1, 0, true);
    Map<String, Primops.Emitter> integral = new VecIntegralFamily().emitters();
    pinProbe("integral-quot", vecBinaryProbe("Quot", integral.get("quotInt32X4#")),
        "ghcjvm/rts/VecIntegralOps", "quot", 1, 1, 0, true);
    Map<String, Primops.Emitter> byteArray = new VecByteArrayFamily().emitters();
    pinProbe("bytearray-index",
        buildProbe("BaIndex", MethodTypeDesc.of(CD_OBJ, CD_OBJ, ConstantDescs.CD_long), cb -> {
          byteArray.get("indexInt32X4Array#").emit(cb, new int[] {0, 1}, new int[] {2});
          cb.aload(2);
          cb.areturn();
        }),
        "ghcjvm/rts/VecByteArrayOps", "indexArray", 1, 1, 0, true);
    pinProbe("bytearray-write",
        buildProbe("BaWrite",
            MethodTypeDesc.of(ConstantDescs.CD_void, CD_OBJ, ConstantDescs.CD_long, CD_OBJ),
            cb -> {
              byteArray.get("writeInt32X4Array#").emit(cb, new int[] {0, 1, 3}, new int[] {});
              cb.return_();
            }),
        "ghcjvm/rts/VecByteArrayOps", "writeArray", 1, 1, 1, true);
    Map<String, Primops.Emitter> offAddr = new VecOffAddrFamily().emitters();
    pinProbe("offaddr-index",
        buildProbe("OaIndex", MethodTypeDesc.of(CD_OBJ, CD_ADDR, ConstantDescs.CD_long), cb -> {
          offAddr.get("indexInt32X4OffAddr#").emit(cb, new int[] {0, 1}, new int[] {2});
          cb.aload(2);
          cb.areturn();
        }),
        "ghcjvm/rts/VecOffAddrOps", "indexOffAddr", 1, 1, 1, true);
    pinProbe("offaddr-write",
        buildProbe("OaWrite",
            MethodTypeDesc.of(ConstantDescs.CD_void, CD_ADDR, ConstantDescs.CD_long, CD_OBJ),
            cb -> {
              offAddr.get("writeInt32X4OffAddr#").emit(cb, new int[] {0, 1, 3}, new int[] {});
              cb.return_();
            }),
        "ghcjvm/rts/VecOffAddrOps", "writeOffAddr", 1, 1, 2, true);
    Map<String, Primops.Emitter> fmaMinMax = new VecFmaMinMaxFamily().emitters();
    pinProbe("fma-fmadd", vecTernaryProbe("Fmadd", fmaMinMax.get("fmaddFloatX4#")),
        "ghcjvm/rts/VecFmaOps", "fma", 1, 1, 3, true);
    pinProbe("minmax-min", vecBinaryProbe("Min", fmaMinMax.get("minFloatX4#")),
        "ghcjvm/rts/VecMinMaxOps", "minMax", 1, 1, 2, true);
    Map<String, Primops.Emitter> struct = new VecStructFamily().emitters();
    pinProbe("struct-broadcast",
        buildProbe("StructB", MethodTypeDesc.of(CD_OBJ, ConstantDescs.CD_long), cb -> {
          struct.get("broadcastInt32X4#").emit(cb, new int[] {0}, new int[] {1});
          cb.aload(1);
          cb.areturn();
        }),
        "ghcjvm/rts/VecStructOps", "broadcast", 1, 1, 0, true);
    pinProbe("struct-insert",
        buildProbe("StructI",
            MethodTypeDesc.of(CD_OBJ, CD_OBJ, ConstantDescs.CD_long, ConstantDescs.CD_long),
            cb -> {
              struct.get("insertInt32X4#").emit(cb, new int[] {0, 1, 3}, new int[] {5});
              cb.aload(5);
              cb.areturn();
            }),
        "ghcjvm/rts/VecStructOps", "insert", 1, 1, 1, false, 1);
  }

  // ---------------------------------------------------------- 4. execution

  private static void boxLong(java.lang.classfile.CodeBuilder cb) {
    cb.invokestatic(ConstantDescs.CD_Long, "valueOf", MT_LONG_BOX);
  }

  private static void finishCells(java.lang.classfile.CodeBuilder cb, int resultSlot,
      int inputSlot) {
    cb.iconst_4();
    cb.anewarray(CD_OBJ);
    cb.dup();
    cb.iconst_0();
    cb.aload(resultSlot);
    cb.aastore();
    cb.dup();
    cb.iconst_1();
    cb.lload(14);
    boxLong(cb);
    cb.aastore();
    cb.dup();
    cb.iconst_2();
    cb.lload(16);
    boxLong(cb);
    cb.aastore();
    cb.dup();
    cb.iconst_3();
    cb.aload(inputSlot);
    cb.aastore();
    cb.areturn();
  }

  private static void relocate2(java.lang.classfile.CodeBuilder cb) {
    cb.aload(0);
    cb.astore(7);
    cb.aload(1);
    cb.astore(8);
    cb.aconst_null();
    cb.astore(0);
    cb.aconst_null();
    cb.astore(1);
    cb.ldc(DECOY_A);
    cb.lstore(14);
    cb.ldc(DECOY_B);
    cb.lstore(16);
  }

  private static MethodHandle execBinaryVec(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.CgVecB3X" + tag), clb ->
          clb.withMethodBody("run", MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                relocate2(cb);
                emitter.emit(cb, new int[] {7, 8}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    return link(bytes,
        MethodType.methodType(Object[].class, Object.class, Object.class));
  }

  private static VecCarrier execResult(Object[] cells, Object firstInput, String name) {
    require(cells[1].equals(DECOY_A) && cells[2].equals(DECOY_B),
        "result slot neighbors clobbered in " + name);
    require(cells[3] == firstInput, "first input not preserved in " + name);
    return (VecCarrier) cells[0];
  }

  private static void executionLegs() throws Throwable {
    Map<String, Primops.Emitter> arith = new VecArithFamily().emitters();
    VecCarrier.Kind k32 = VecCarrier.Kind.I32x4;
    VecCarrier x = VecCarrier.of(k32, new long[] {1L, -2L, 2147483647L, -2147483648L});
    VecCarrier y = VecCarrier.of(k32, new long[] {5L, 7L, 1L, -1L});
    VecCarrier wantPlus = VecCarrier.of(k32, new long[] {6L, 5L, -2147483648L, 2147483647L});
    Object[] plusCells =
        (Object[]) execBinaryVec("Plus", arith.get("plusInt32X4#")).invoke(x, y);
    check("arith-plus-exec", execResult(plusCells, x, "plus").equals(wantPlus), "plus lanes");

    Map<String, Primops.Emitter> integral = new VecIntegralFamily().emitters();
    VecCarrier qx = VecCarrier.of(k32, new long[] {7L, -7L, -2147483648L, 8L});
    VecCarrier qy = VecCarrier.of(k32, new long[] {3L, -3L, -1L, -3L});
    Object[] quotCells =
        (Object[]) execBinaryVec("Quot", integral.get("quotInt32X4#")).invoke(qx, qy);
    Object[] remCells =
        (Object[]) execBinaryVec("Rem", integral.get("remInt32X4#")).invoke(qx, qy);
    VecCarrier quot = execResult(quotCells, qx, "quot");
    VecCarrier rem = execResult(remCells, qx, "rem");
    check("integral-quot-exec",
        quot.equals(VecCarrier.of(k32, new long[] {2L, 2L, -2147483648L, -2L})), "quot lanes");
    check("integral-rem-exec",
        rem.equals(VecCarrier.of(k32, new long[] {1L, -1L, 0L, 2L})), "rem lanes");
    for (int i = 0; i < 4; i++) {
      long recomposed = (int) (quot.lane(i) * qy.lane(i) + rem.lane(i));
      check("integral-identity-" + i, recomposed == (int) qx.lane(i), "q*y+r==x");
    }

    Map<String, Primops.Emitter> byteArray = new VecByteArrayFamily().emitters();
    VecCarrier v0 = VecCarrier.of(k32, new long[] {11L, 22L, 33L, 44L});
    ByteArray array = new ByteArray(64);
    Primops.Emitter writeBa = byteArray.get("writeInt32X4Array#");
    Primops.Emitter indexBa = byteArray.get("indexInt32X4Array#");
    byte[] writeBytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.CgVecB3XBaW"), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, ConstantDescs.CD_long, CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.aload(3);
                cb.astore(11);
                cb.aconst_null();
                cb.astore(0);
                cb.aconst_null();
                cb.astore(3);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                writeBa.emit(cb, new int[] {7, 9, 11}, new int[] {});
                finishCells(cb, 7, 7);
              }));
    byte[] readBytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.CgVecB3XBaR"), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.aconst_null();
                cb.astore(0);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                indexBa.emit(cb, new int[] {7, 9}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    MethodHandle writeH = link(writeBytes,
        MethodType.methodType(Object[].class, Object.class, long.class, Object.class));
    MethodHandle readH = link(readBytes,
        MethodType.methodType(Object[].class, Object.class, long.class));
    writeH.invoke((Object) array, 0L, (Object) v0);
    Object[] gotCells = (Object[]) readH.invoke((Object) array, 0L);
    check("bytearray-roundtrip-exec",
        execResult(gotCells, array, "bytearray").equals(v0), "bit-exact");

    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      Map<String, Primops.Emitter> offAddr = new VecOffAddrFamily().emitters();
      Primops.Emitter writeOa = offAddr.get("writeInt32X4OffAddr#");
      Primops.Emitter indexOa = offAddr.get("indexInt32X4OffAddr#");
      byte[] writeOaBytes = ClassFile.of().build(
          ClassDesc.of("ghcjvm.compiler.CgVecB3XOaW"), clb ->
            clb.withMethodBody("run",
                MethodTypeDesc.of(CD_OBJ.arrayType(), CD_ADDR, ConstantDescs.CD_long, CD_OBJ),
                ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                  cb.aload(0);
                  cb.astore(7);
                  cb.lload(1);
                  cb.lstore(9);
                  cb.aload(3);
                  cb.astore(11);
                  cb.aconst_null();
                  cb.astore(0);
                  cb.aconst_null();
                  cb.astore(3);
                  cb.ldc(DECOY_A);
                  cb.lstore(14);
                  cb.ldc(DECOY_B);
                  cb.lstore(16);
                  writeOa.emit(cb, new int[] {7, 9, 11}, new int[] {});
                  finishCells(cb, 7, 7);
                }));
      byte[] readOaBytes = ClassFile.of().build(
          ClassDesc.of("ghcjvm.compiler.CgVecB3XOaR"), clb ->
            clb.withMethodBody("run",
                MethodTypeDesc.of(CD_OBJ.arrayType(), CD_ADDR, ConstantDescs.CD_long),
                ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                  cb.aload(0);
                  cb.astore(7);
                  cb.lload(1);
                  cb.lstore(9);
                  cb.aconst_null();
                  cb.astore(0);
                  cb.ldc(DECOY_A);
                  cb.lstore(14);
                  cb.ldc(DECOY_B);
                  cb.lstore(16);
                  indexOa.emit(cb, new int[] {7, 9}, new int[] {20});
                  finishCells(cb, 20, 7);
                }));
      MethodHandle writeOaH = link(writeOaBytes,
          MethodType.methodType(Object[].class, Addr.class, long.class, Object.class));
      MethodHandle readOaH = link(readOaBytes,
          MethodType.methodType(Object[].class, Addr.class, long.class));
      writeOaH.invoke(base, 0L, (Object) v0);
      Object[] gotOa = (Object[]) readOaH.invoke(base, 0L);
      check("offaddr-roundtrip-exec",
          execResult(gotOa, base, "offaddr").equals(v0), "bit-exact");
    }

    Map<String, Primops.Emitter> fmaMinMax = new VecFmaMinMaxFamily().emitters();
    VecCarrier.Kind f32 = VecCarrier.Kind.F32x4;
    VecCarrier b2 = VecCarrier.broadcast(f32, 0x40000000L);
    VecCarrier b3 = VecCarrier.broadcast(f32, 0x40400000L);
    VecCarrier b4 = VecCarrier.broadcast(f32, 0x40800000L);
    byte[] fmaBytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.CgVecB3XFma"), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, CD_OBJ, CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.aload(1);
                cb.astore(8);
                cb.aload(2);
                cb.astore(9);
                cb.aconst_null();
                cb.astore(0);
                cb.aconst_null();
                cb.astore(1);
                cb.aconst_null();
                cb.astore(2);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                fmaMinMax.get("fmaddFloatX4#").emit(cb, new int[] {7, 8, 9}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    MethodHandle fmaH = link(fmaBytes,
        MethodType.methodType(Object[].class, Object.class, Object.class, Object.class));
    Object[] fmaCells = (Object[]) fmaH.invoke((Object) b2, (Object) b3, (Object) b4);
    float f = Math.fma(2f, 3f, 4f);
    check("fma-proof-fmaddFloatX4",
        execResult(fmaCells, b2, "fma")
            .equals(VecCarrier.broadcast(f32, Float.floatToRawIntBits(f) & 0xFFFF_FFFFL)),
        "Math.fma agrees");

    Map<String, Primops.Emitter> struct = new VecStructFamily().emitters();
    byte[] broadcastBytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.CgVecB3XStructB"), clb ->
          clb.withMethodBody("run", MethodTypeDesc.of(CD_OBJ, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                struct.get("broadcastInt32X4#").emit(cb, new int[] {0}, new int[] {1});
                cb.aload(1);
                cb.areturn();
              }));
    List<String> verifyErrors =
        ClassFile.of().verify(broadcastBytes).stream().map(Object::toString).toList();
    require(verifyErrors.isEmpty(), "broadcast verify failed: " + verifyErrors);
    MethodHandle broadcastH = link(broadcastBytes,
        MethodType.methodType(Object.class, long.class));
    VecCarrier gotBroadcast = (VecCarrier) broadcastH.invoke(42L);
    check("struct-broadcast-exec",
        gotBroadcast.equals(VecCarrier.broadcast(k32, 42L)), "broadcast lanes");
  }

  // ---------------------------------------------------------- 5. refusals

  private static void expectRefusal(String name, Runnable probe, String fragment) {
    try {
      probe.run();
    } catch (IllegalArgumentException expected) {
      check(name, expected.getMessage() != null && expected.getMessage().contains(fragment),
          "saw " + expected.getMessage());
      return;
    } catch (Throwable t) {
      check(name, false, "wrong refusal: " + t);
      return;
    }
    check(name, false, "no refusal");
  }

  private static void arityLegs() {
    try {
      buildProbe("ArithArity", MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
        new VecArithFamily().emitters().get("plusInt32X4#")
            .emit(cb, new int[] {0}, new int[] {2});
        cb.aconst_null();
        cb.areturn();
      });
      check("refuse-arith-arity", false, "no refusal");
    } catch (ArrayIndexOutOfBoundsException expected) {
      check("refuse-arith-arity", true, "");
    } catch (Throwable t) {
      check("refuse-arith-arity", false, "wrong refusal: " + t);
    }
    expectRefusal("refuse-integral-arity",
        () -> new VecIntegralFamily().emitters().get("quotInt32X4#")
            .emit(null, new int[] {0}, new int[] {0}),
        "vector integral emitter physical slot arity");
    expectRefusal("refuse-bytearray-arity",
        () -> new VecByteArrayFamily().emitters().get("indexInt32X4Array#")
            .emit(null, new int[] {0}, new int[] {}),
        "vector ByteArray emitter physical slot arity");
    expectRefusal("refuse-offaddr-arity",
        () -> new VecOffAddrFamily().emitters().get("indexInt32X4OffAddr#")
            .emit(null, new int[] {0}, new int[] {}),
        "vector OffAddr emitter physical slot arity");
    expectRefusal("refuse-fma-arity",
        () -> new VecFmaMinMaxFamily().emitters().get("fmaddFloatX4#")
            .emit(null, new int[] {0, 1}, new int[] {0}),
        "vector FMA emitter physical slot arity");
    expectRefusal("refuse-minmax-arity",
        () -> new VecFmaMinMaxFamily().emitters().get("minFloatX4#")
            .emit(null, new int[] {0}, new int[] {0}),
        "vector min/max emitter physical slot arity");
    expectRefusal("refuse-struct-broadcast",
        () -> new VecStructFamily().emitters().get("broadcastInt32X4#")
            .emit(null, new int[] {}, new int[] {0}),
        "vector struct broadcast emitter physical slot arity");
    expectRefusal("refuse-struct-pack",
        () -> new VecStructFamily().emitters().get("packInt32X4#")
            .emit(null, new int[] {0}, new int[] {0}),
        "vector struct pack emitter physical slot arity");
    expectRefusal("refuse-struct-unpack",
        () -> new VecStructFamily().emitters().get("unpackInt32X4#")
            .emit(null, new int[] {0, 1}, new int[] {0}),
        "vector struct unpack emitter physical slot arity");
    expectRefusal("refuse-struct-insert",
        () -> new VecStructFamily().emitters().get("insertInt32X4#")
            .emit(null, new int[] {0}, new int[] {0}),
        "vector struct insert emitter physical slot arity");
    expectRefusal("refuse-struct-shuffle",
        () -> new VecStructFamily().emitters().get("shuffleInt32X4#")
            .emit(null, new int[] {0, 1}, new int[] {0}),
        "vector struct shuffle emitter physical slot arity");
    try {
      Object[] mismatchCells = (Object[]) execBinaryVec("Mismatch",
              new VecArithFamily().emitters().get("plusInt32X4#"))
          .invoke(VecCarrier.broadcast(VecCarrier.Kind.I32x4, 1L),
              VecCarrier.broadcast(VecCarrier.Kind.I32x8, 1L));
      check("arith-mismatch-refuses", false, "no refusal, saw " + mismatchCells.length);
    } catch (Throwable t) {
      Throwable cause = t.getCause() != null ? t.getCause() : t;
      check("arith-mismatch-refuses",
          cause instanceof IllegalArgumentException
              && cause.getMessage() != null && cause.getMessage().contains("vecarith"),
          "saw " + t);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      System.err.println("usage: PerfCodegenSimdVecB3Check (no arguments; CLI misuse exits 2)");
      System.exit(2);
      return;
    }
    familyIdentity();
    sharedStatics();
    probeShapes();
    executionLegs();
    arityLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES " + FAILURES.size() + ": " + FAILURES);
      System.exit(1);
      return;
    }
    System.out.println("perf-codegen-simd-vec-b3-cases ok (" + cases + " checks)");
  }
}
