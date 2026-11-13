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
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 16-3 direct {@code ByteArray} lowering checks (ADR 0022 D2b).
 *
 * <p>{@code ByteArrayFamily} emits {@code checkcast ghcjvm/rts/ByteArray}
 * plus a direct typed {@code ByteArrayOps} call for every {@code bytearray}
 * primop (the {@code (Object, ...)} entrypoints stay for the
 * {@code native-hs} ABI and {@code FinishedModuleReplay}). Legs:
 *
 * <ol>
 *   <li>Emitter shape: every sampled primop emits exactly one
 *       {@code invokestatic ByteArrayOps} with a {@code (LByteArray;...)}
 *       descriptor plus one {@code checkcast ByteArray} per array operand.
 *   <li>Seam: the legacy {@code (Object, ...)} overloads still exist with
 *       their exact descriptors (replay/ABI compat) alongside the typed
 *       overloads.
 *   <li>Loader execution: each stub loads through the confining
 *       {@link Loader} and executes; results match the same call through
 *       the legacy {@code (Object, ...)} overload (differential parity).
 *   <li>JSTG end-to-end: a synthetic module exercising nine {@code
 *       bytearray} primops compiles via {@link Main}, its entry class scans
 *       clean (every {@code ByteArrayOps} call typed on {@code ByteArray},
 *       {@code checkcast}s present), loads via {@link Loader}, links via
 *       {@link Linker}, and runs via {@link Dispatcher} to the exact
 *       expected value for two different inputs.
 * </ol>
 *
 * <p>Region coalescing ({@code enterFastEpoch}/{@code exitFastEpoch}
 * across consecutive primops in one straight-line block) stays out of the
 * per-primop family emitters by design (no cross-emitter region state;
 * {@code Codegen} owns regions and is untouched here): the family lowers
 * each primop directly, and the epoch API is covered by the RTS litmus
 * ({@code BA-L8}).
 */
public final class Wave16ByteArrayDirectLoweringCheck {
  private Wave16ByteArrayDirectLoweringCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave16ByteArrayDirectLoweringCheck: " + name);
    }
    checks++;
    System.out.println("ok w16-direct " + name);
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("Wave16ByteArrayDirectLoweringCheck: " + name + ": " + detail);
    }
    checks++;
    System.out.println("ok w16-direct " + name);
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError(message);
    }
  }

  private record Row(String primop, String method, String result, List<Class<?>> params,
      MethodTypeDesc typedDesc, int arrays) {}

  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final ClassDesc CD_BA_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_LONG = ConstantDescs.CD_long;
  private static final ClassDesc CD_VOID = ConstantDescs.CD_void;
  private static final ClassDesc CD_OBJ = ConstantDescs.CD_Object;

  private static MethodTypeDesc baDesc(ClassDesc ret, ClassDesc... ps) {
    return MethodTypeDesc.of(ret, ps);
  }

  private static final List<Row> ROWS = List.of(
      new Row("sizeofByteArray#", "sizeof", "J", List.of(Object.class),
          baDesc(CD_LONG, CD_BA), 1),
      new Row("unsafeFreezeByteArray#", "freeze", "BA", List.of(Object.class),
          baDesc(CD_BA, CD_BA), 1),
      new Row("shrinkMutableByteArray#", "shrink", "V", List.of(Object.class, long.class),
          baDesc(CD_VOID, CD_BA, CD_LONG), 1),
      new Row("resizeMutableByteArray#", "resize", "BA", List.of(Object.class, long.class),
          baDesc(CD_BA, CD_BA, CD_LONG), 1),
      new Row("indexInt8Array#", "indexInt8", "J", List.of(Object.class, long.class),
          baDesc(CD_LONG, CD_BA, CD_LONG), 1),
      new Row("writeInt8Array#", "writeInt8", "V",
          List.of(Object.class, long.class, long.class),
          baDesc(CD_VOID, CD_BA, CD_LONG, CD_LONG), 1),
      new Row("setByteArray#", "set", "V",
          List.of(Object.class, long.class, long.class, long.class),
          baDesc(CD_VOID, CD_BA, CD_LONG, CD_LONG, CD_LONG), 1),
      new Row("copyByteArray#", "copy", "V",
          List.of(Object.class, long.class, Object.class, long.class, long.class),
          baDesc(CD_VOID, CD_BA, CD_LONG, CD_BA, CD_LONG, CD_LONG), 2),
      new Row("compareByteArrays#", "compare", "J",
          List.of(Object.class, long.class, Object.class, long.class, long.class),
          baDesc(CD_LONG, CD_BA, CD_LONG, CD_BA, CD_LONG, CD_LONG), 2));

  public static void main(String[] args) throws Throwable {
    emitterShapes();
    seamDescriptors();
    loaderExecution();
    jstgEndToEnd();
    System.out.println("wave16-bytearray-direct-lowering " + checks);
  }

  // ---------------------------------------------------------- emitter shape

  private static byte[] emitStub(String name, Row row, String internal) {
    Primops.Emitter emitter = new ByteArrayFamily().emitters().get(row.primop());
    require(emitter != null, "missing emitter " + row.primop());
    List<Class<?>> ps = row.params();
    ClassDesc[] pdescs = new ClassDesc[ps.size()];
    for (int i = 0; i < ps.size(); i++) {
      pdescs[i] = ps.get(i) == long.class ? CD_LONG : CD_OBJ;
    }
    MethodTypeDesc stubType = MethodTypeDesc.of(
        row.result().equals("V") ? CD_VOID : row.result().equals("BA") ? CD_BA : CD_LONG,
        pdescs);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(internal),
        clb -> {
          // Loader admits only Code subclasses; the stub stays abstract (its
          // static op is invoked without instantiation).
          clb.withSuperclass(CD_CODE);
          clb.withFlags(
              ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER | ClassFile.ACC_ABSTRACT);
          clb.withMethodBody("op", stubType,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              int[] slots = new int[ps.size()];
              slots[0] = 0;
              for (int i = 1; i < slots.length; i++) {
                slots[i] = slots[i - 1] + (ps.get(i - 1) == long.class ? 2 : 1);
              }
              int[] results;
              if (row.result().equals("V")) {
                results = new int[0];
              } else if (row.result().equals("BA")) {
                results = new int[] {slots[slots.length - 1]
                    + (ps.get(ps.size() - 1) == long.class ? 2 : 1)};
              } else {
                results = new int[] {slots[slots.length - 1]
                    + (ps.get(ps.size() - 1) == long.class ? 2 : 1)};
              }
              emitter.emit(cb, slots, results);
              if (row.result().equals("V")) {
                cb.return_();
              } else if (row.result().equals("BA")) {
                cb.aload(results[0]);
                cb.areturn();
              } else {
                // Long results ride the lload slot convention.
                cb.lload(results[0]);
                cb.lreturn();
              }
            });
        });
    require(ClassFile.of().verify(bytes).isEmpty(), "verify failed: " + name);
    return bytes;
  }

  private static List<CodeElement> codeOf(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(b -> b.elementStream()).toList();
  }

  /** Binary name for {@link ClassDesc}; the Loader spelling uses slashes. */
  private static String loaderName(String dotted) {
    return dotted.replace('.', '/');
  }

  private static void emitterShapes() {
    int i = 0;
    for (Row row : ROWS) {
      String dotted = "w16test.ByteArrayStub" + (i++);
      byte[] bytes = emitStub(row.primop(), row, dotted);
      List<CodeElement> code = codeOf(bytes);
      List<InvokeInstruction> calls = code.stream()
          .filter(e -> e instanceof InvokeInstruction).map(e -> (InvokeInstruction) e).toList();
      check(row.primop() + " one call", calls.size() == 1,
          String.valueOf(calls.size()));
      InvokeInstruction call = calls.get(0);
      check(row.primop() + " invokestatic",
          call.opcode() == Opcode.INVOKESTATIC
              && call.method().owner().asInternalName().equals("ghcjvm/rts/ByteArrayOps")
              && call.method().name().stringValue().equals(row.method()),
          call.toString());
      check(row.primop() + " typed desc",
          call.typeSymbol().equals(row.typedDesc()),
          call.typeSymbol().toString());
      long casts = code.stream()
          .filter(e -> e instanceof TypeCheckInstruction t
              && t.opcode() == Opcode.CHECKCAST
              && t.type().asSymbol().equals(CD_BA))
          .count();
      check(row.primop() + " checkcasts", casts == row.arrays(),
          "casts=" + casts);
    }
  }

  // ------------------------------------------------------------------ seam

  private static void seamDescriptors() throws Exception {
    for (Row row : ROWS) {
      Class<?> ret = row.result().equals("V") ? void.class
          : row.result().equals("BA") ? ghcjvm.rts.ByteArray.class : long.class;
      // Legacy (Object,...) entrypoint: exact descriptor preserved.
      Method legacy = ghcjvm.rts.ByteArrayOps.class.getMethod(
          row.method(), row.params().toArray(new Class<?>[0]));
      check(row.method() + " legacy seam",
          legacy.getReturnType() == ret && Modifier.isStatic(legacy.getModifiers()),
          legacy.toString());
      // Typed (ByteArray,...) overload: same name, first params ByteArray.
      Class<?>[] typed = row.params().toArray(new Class<?>[0]);
      for (int k = 0; k < row.arrays(); k++) {
        // Array operands sit at even param positions (0, 2, ...).
        typed[2 * k] = ghcjvm.rts.ByteArray.class;
      }
      Method direct = ghcjvm.rts.ByteArrayOps.class.getMethod(row.method(), typed);
      check(row.method() + " typed seam",
          direct.getReturnType() == ret && Modifier.isStatic(direct.getModifiers()),
          direct.toString());
    }
  }

  // ------------------------------------------------------- loader execution

  private static Object[] freshPair() {
    ghcjvm.rts.ByteArray src = ghcjvm.rts.ByteArrayOps.newByteArray(64);
    ghcjvm.rts.ByteArray dst = ghcjvm.rts.ByteArrayOps.newByteArray(64);
    for (int i = 0; i < 64; i++) {
      src.writeInt8(i, (byte) (i * 3 + 1));
    }
    return new Object[] {src, dst};
  }

  private static void loaderExecution() throws Throwable {
    int i = 0;
    for (Row row : ROWS) {
      String dotted = "w16test.ByteArrayStub" + (i++);
      String internal = loaderName(dotted);
      byte[] bytes = emitStub(row.primop(), row, dotted);
      Loader loader = new Loader(Map.of(internal, bytes));
      Class<?> cls;
      try {
        cls = loader.load(internal, internal);
      } catch (Loader.Rejected e) {
        throw new AssertionError("loader rejected " + row.primop(), e);
      }
      check(row.primop() + " loader admits", cls != null);
      Method stub = cls.getMethod("op", row.params().toArray(new Class<?>[0]));
      // Differential parity vs the legacy (Object,...) overload.
      Object[] pair = freshPair();
      ghcjvm.rts.ByteArray src = (ghcjvm.rts.ByteArray) pair[0];
      ghcjvm.rts.ByteArray dst = (ghcjvm.rts.ByteArray) pair[1];
      Object[] s2 = freshPair();
      Object[] args;
      Object[] legacyArgs;
      switch (row.primop()) {
        case "sizeofByteArray#" -> {
          args = new Object[] {src};
          legacyArgs = new Object[] {s2[0]};
        }
        case "unsafeFreezeByteArray#" -> {
          args = new Object[] {src};
          legacyArgs = new Object[] {s2[0]};
        }
        case "shrinkMutableByteArray#" -> {
          args = new Object[] {src, 32L};
          legacyArgs = new Object[] {s2[0], 32L};
        }
        case "resizeMutableByteArray#" -> {
          args = new Object[] {src, 32L};
          legacyArgs = new Object[] {s2[0], 32L};
        }
        case "indexInt8Array#" -> {
          args = new Object[] {src, 7L};
          legacyArgs = new Object[] {s2[0], 7L};
        }
        case "writeInt8Array#" -> {
          args = new Object[] {src, 7L, 42L};
          legacyArgs = new Object[] {s2[0], 7L, 42L};
        }
        case "setByteArray#" -> {
          args = new Object[] {src, 8L, 8L, 9L};
          legacyArgs = new Object[] {s2[0], 8L, 8L, 9L};
        }
        case "copyByteArray#" -> {
          args = new Object[] {src, 0L, dst, 0L, 64L};
          legacyArgs = new Object[] {s2[0], 0L, s2[1], 0L, 64L};
        }
        default -> { // compareByteArrays#
          args = new Object[] {src, 0L, dst, 0L, 64L};
          legacyArgs = new Object[] {s2[0], 0L, s2[1], 0L, 64L};
        }
      }
      Object stubResult = stub.invoke(null, args);
      Method legacy = ghcjvm.rts.ByteArrayOps.class.getMethod(
          row.method(), row.params().toArray(new Class<?>[0]));
      Object legacyResult = legacy.invoke(null, legacyArgs);
      if (row.result().equals("BA")) {
        ghcjvm.rts.ByteArray a = (ghcjvm.rts.ByteArray) stubResult;
        ghcjvm.rts.ByteArray b = (ghcjvm.rts.ByteArray) legacyResult;
        check(row.primop() + " parity",
            a.length() == b.length()
                && ghcjvm.rts.ByteArray.compare(a, 0, b, 0, a.length()) == 0);
      } else if (row.result().equals("V")) {
        if (row.primop().equals("shrinkMutableByteArray#")) {
          check(row.primop() + " parity",
              src.length() == 32
                  && ((ghcjvm.rts.ByteArray) s2[0]).length() == 32);
        } else {
          check(row.primop() + " parity",
              ghcjvm.rts.ByteArray.compare(
                  src, 0, (ghcjvm.rts.ByteArray) s2[0], 0, 64) == 0);
        }
      } else {
        check(row.primop() + " parity",
            ((Long) stubResult).equals((Long) legacyResult),
            "stub=" + stubResult + " legacy=" + legacyResult);
      }
    }
    // The checkcast is real: a non-ByteArray operand refuses loudly.
    String internal = loaderName("w16test.ByteArrayStubNeg");
    byte[] bytes = emitStub("indexInt8Array#", ROWS.get(4), "w16test.ByteArrayStubNeg");
    Class<?> cls = new Loader(Map.of(internal, bytes)).load(internal, internal);
    Method stub = cls.getMethod("op", Object.class, long.class);
    try {
      stub.invoke(null, new Object(), 0L);
      check("non-array checkcast refuses", false);
    } catch (java.lang.reflect.InvocationTargetException e) {
      check("non-array checkcast refuses", e.getCause() instanceof ClassCastException);
    }
  }

  // ---------------------------------------------------------- JSTG end to end

  private static String q(String rep) {
    return "\"" + rep + "\"";
  }

  private static String idLocal(String name) {
    return "{\"entity\":\"binding\",\"name\":\"" + name + "\",\"ns\":\"v\",\"ord\":0}";
  }

  private static String idVoid() {
    return "{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\","
        + "\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
  }

  private static String var(String id) {
    return "{\"var\":" + id + "}";
  }

  private static String num(String type, String value) {
    return "{\"lit\":{\"l\":\"number\",\"type\":\"" + type + "\",\"value\":\"" + value + "\"}}";
  }

  private static String prim(String name, String args, String reps) {
    return "{\"args\":[" + args + "],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\""
        + name + "\"},\"result_reps\":[" + reps + "]}";
  }

  private static String binder(String name, String reps) {
    return "{\"id\":" + idLocal(name) + ",\"reps\":[" + reps + "]}";
  }

  private static String caseOp(String scrut, int arity, String caseBinder, String altBinder,
      String rhs) {
    return "{\"alt_type\":{\"arity\":" + arity + ",\"t\":\"multi\"},\"alts\":[{\"binders\":["
        + altBinder + "],\"con\":{\"c\":\"data\",\"con\":" + mkSolo() + "},\"rhs\":" + rhs
        + "}],\"binder\":" + caseBinder + ",\"e\":\"case\",\"scrut\":" + scrut + "}";
  }

  private static String mkSolo() {
    return "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\","
        + "\"name\":\"MkSolo#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}";
  }

  private static final String R_INT = "\"int\"";
  private static final String R_UNLIFTED = "\"unlifted\"";

  /**
   * Entry {@code entry n}: allocates two 32-byte arrays, writes Int/Word8
   * lanes plus a bulk fill, copies, compares (equal + skewed), freezes,
   * shrinks, and folds every observation into one {@code Int#}:
   * {@code n + 16 + 32 + 0 + 1 + 1 + 1 + 1 + 1}.
   */
  private static String syntheticDoc() {
    String voidRef = var(idVoid());
    // Final fold: r0 +# r3 +# r4 +# c0 +# w1 +# w2 +# w3 +# nz +# z.
    String next = "{\"arg_reps\":[],\"args\":[" + var(idLocal("s_res"))
        + "],\"con\":" + mkSolo() + ",\"e\":\"con\"}";
    String[] acc = {"s_r0", "s_r3", "s_r4", "s_c0", "s_w1", "s_w2", "s_w3", "s_nz", "s_z"};
    String running = "s_res";
    for (int k = acc.length - 1; k >= 1; k--) {
      String lhs = k == 1 ? acc[0] : "s_t" + (k - 1);
      String rhs = acc[k];
      String out = k == acc.length - 1 ? "s_res" : "s_t" + k;
      next = caseOp(prim("+#", var(idLocal(lhs)) + "," + var(idLocal(rhs)), R_INT),
          1, binder("kb" + k, R_INT), binder(out, R_INT), next);
      if (k > 1) {
        running = out;
      }
    }
    // z = c0 /=# 1 (c0 == 0).
    next = caseOp(
        prim("/=#", var(idLocal("s_c0")) + "," + num("int", "1"), R_INT),
        1, binder("kbz", R_INT), binder("s_z", R_INT), next);
    // nz = c1 /=# 0.
    next = caseOp(
        prim("/=#", var(idLocal("s_c1")) + "," + num("int", "0"), R_INT),
        1, binder("kbnz", R_INT), binder("s_nz", R_INT), next);
    // w3 = (fr ==# 238).
    next = caseOp(
        prim("==#", var(idLocal("s_fr")) + "," + num("int", "238"), R_INT),
        1, binder("kbw3", R_INT), binder("s_w3", R_INT), next);
    // w2 = (r5 ==# 0x07070707): asInt reads a full 8-byte word, so bytes
    // 20..23 (bulk fill 7) over zero bytes 24..27 fold to 117901063.
    next = caseOp(
        prim("==#", var(idLocal("s_r5")) + "," + num("int", "117901063"), R_INT),
        1, binder("kbw2", R_INT), binder("s_w2", R_INT), next);
    // w1 = (r1 ==# 238).
    next = caseOp(
        prim("==#", var(idLocal("s_r1")) + "," + num("int", "238"), R_INT),
        1, binder("kbw1", R_INT), binder("s_w1", R_INT), next);
    // r4 = sizeofMutableByteArray# b (expect 32).
    next = caseOp(prim("sizeofMutableByteArray#", var(idLocal("s_b")), R_INT),
        1, binder("kbr4", R_INT), binder("s_r4", R_INT), next);
    // r3 = sizeofMutableByteArray# a (expect 16 after shrink).
    next = caseOp(prim("sizeofMutableByteArray#", var(idLocal("s_a")), R_INT),
        1, binder("kbr3", R_INT), binder("s_r3", R_INT), next);
    // shrinkMutableByteArray# a 16.
    next = caseOp(
        prim("shrinkMutableByteArray#",
            var(idLocal("s_a")) + "," + num("int", "16") + "," + voidRef, ""),
        0, binder("ksh", ""), "", next);
    // c1 = compareByteArrays# a 0 b 0 32 (skewed: expect 65 - 9 = 56).
    // Wrapped after the shrink in code so it executes before it.
    next = caseOp(
        prim("compareByteArrays#",
            var(idLocal("s_a")) + "," + num("int", "0") + "," + var(idLocal("s_b")) + ","
                + num("int", "0") + "," + num("int", "32"),
            R_INT),
        1, binder("kbc1", R_INT), binder("s_c1", R_INT), next);
    // c0 = compareByteArrays# a 0 a 0 32 (self: expect 0).
    next = caseOp(
        prim("compareByteArrays#",
            var(idLocal("s_a")) + "," + num("int", "0") + "," + var(idLocal("s_a")) + ","
                + num("int", "0") + "," + num("int", "32"),
            R_INT),
        1, binder("kbc0", R_INT), binder("s_c0", R_INT), next);
    // fr = indexWord8ArrayAsInt# f 8 (238 through the frozen alias).
    next = caseOp(
        prim("indexWord8ArrayAsInt#", var(idLocal("s_f")) + "," + num("int", "8"), R_INT),
        1, binder("kbfr", R_INT), binder("s_fr", R_INT), next);
    // f <- unsafeFreezeByteArray# a.
    next = caseOp(prim("unsafeFreezeByteArray#", var(idLocal("s_a")) + "," + voidRef, R_UNLIFTED),
        1, binder("kwfr", R_UNLIFTED), binder("s_f", R_UNLIFTED), next);
    // r5 = indexWord8ArrayAsInt# a 20 (word over the bulk fill).
    next = caseOp(
        prim("indexWord8ArrayAsInt#", var(idLocal("s_a")) + "," + num("int", "20"), R_INT),
        1, binder("kbr5", R_INT), binder("s_r5", R_INT), next);
    // r1 = indexWord8ArrayAsInt# a 8 (expect 238: byte 8 set, rest zero).
    next = caseOp(
        prim("indexWord8ArrayAsInt#", var(idLocal("s_a")) + "," + num("int", "8"), R_INT),
        1, binder("kbr1", R_INT), binder("s_r1", R_INT), next);
    // r0 = indexIntArray# a 0 (expect n).
    next = caseOp(
        prim("indexIntArray#", var(idLocal("s_a")) + "," + num("int", "0"), R_INT),
        1, binder("kbr0", R_INT), binder("s_r0", R_INT), next);
    // setByteArray# b 0 1 9 (skew the copy for the nonzero compare).
    next = caseOp(
        prim("setByteArray#",
            var(idLocal("s_b")) + "," + num("int", "0") + "," + num("int", "1") + ","
                + num("int", "9") + "," + voidRef,
            ""),
        0, binder("ksk", ""), "", next);
    // copyByteArray# a 0 b 0 32.
    next = caseOp(
        prim("copyByteArray#",
            var(idLocal("s_a")) + "," + num("int", "0") + "," + var(idLocal("s_b")) + ","
                + num("int", "0") + "," + num("int", "32") + "," + voidRef,
            ""),
        0, binder("kcp", ""), "", next);
    // b <- newByteArray# 32.
    next = caseOp(prim("newByteArray#", num("int", "32") + "," + voidRef, R_UNLIFTED),
        1, binder("kwb", R_UNLIFTED), binder("s_b", R_UNLIFTED), next);
    // setByteArray# a 16 8 7.
    next = caseOp(
        prim("setByteArray#",
            var(idLocal("s_a")) + "," + num("int", "16") + "," + num("int", "8") + ","
                + num("int", "7") + "," + voidRef,
            ""),
        0, binder("kst", ""), "", next);
    // writeWord8Array# a 8 238.
    next = caseOp(
        prim("writeWord8Array#",
            var(idLocal("s_a")) + "," + num("int", "8") + "," + num("word8", "238") + ","
                + voidRef,
            ""),
        0, binder("kww", ""), "", next);
    // writeIntArray# a 0 n.
    next = caseOp(
        prim("writeIntArray#",
            var(idLocal("s_a")) + "," + num("int", "0") + "," + var(idLocal("n")) + ","
                + voidRef,
            ""),
        0, binder("kwi", ""), "", next);
    // a <- newByteArray# 32.
    next = caseOp(prim("newByteArray#", num("int", "32") + "," + voidRef, R_UNLIFTED),
        1, binder("kwa", R_UNLIFTED), binder("s_a", R_UNLIFTED), next);

    String entryRhs = "{\"args\":[" + binder("n", R_INT) + "],\"body\":" + next
        + ",\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\","
        + "\"type_reps\":[\"int\"],\"update\":\"reentrant\"}";
    String entryBind = "{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\","
        + "\"module\":\"W16ByteArrayEntry\",\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"},"
        + "\"reps\":[\"lifted\"]},\"rhs\":" + entryRhs + "}";
    return "{\"bindings\":[{\"binds\":[" + entryBind + "],\"kind\":\"bind\",\"rec\":false}],"
        + "\"constructors\":[{\"id\":" + mkSolo()
        + ",\"rep_arity\":1,\"tag\":1,\"tycon\":{\"entity\":\"tycon\","
        + "\"module\":\"GHC.Internal.Types\",\"name\":\"Solo#\",\"ns\":\"t\","
        + "\"unit\":\"ghc-internal\"},\"unboxed\":\"tuple\"}],"
        + "\"externals\":[{\"arity\":0,\"details\":\"other\",\"id\":" + idVoid()
        + ",\"lf\":\"absent\",\"reps\":[]},{\"arity\":0,\"details\":\"other\","
        + "\"id\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\","
        + "\"name\":\"realWorld#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},"
        + "\"lf\":\"absent\",\"reps\":[]}],"
        + "\"format\":\"jstg\",\"interface\":{\"hash\":\"00000000000000000000000000000000\","
        + "\"imports\":[]},\"module\":{\"name\":\"W16ByteArrayEntry\",\"unit\":\"main\"},"
        + "\"opt\":\"-O0\",\"opt_flags\":[\"Opt_ForceRecomp\"],"
        + "\"producer\":{\"frontend\":\"wave16-bytearray-direct-lowering-check\",\"ghc\":\"9.14\"},"
        + "\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
        + "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\","
        + "\"word_bits\":64},\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}";
  }

  private static void jstgEndToEnd() throws Throwable {
    Path work = Files.createTempDirectory("w16-direct");
    Path jstg = work.resolve("W16ByteArrayEntry.jstg.json");
    Files.writeString(jstg, syntheticDoc(), StandardCharsets.UTF_8);
    Map<String, byte[]> entries;
    try {
      entries = Main.compile(List.of(jstg));
    } catch (Exception e) {
      throw new AssertionError("synthetic module refused at compile", e);
    }
    check("synthetic compiles", true);
    String internal = "hs/main/W16ByteArrayEntry";
    byte[] code = entries.get(internal + ".class");
    check("entry class emitted", code != null && code.length > 0);
    // The compiled entry must lower every bytearray call through the typed
    // (LByteArray;...) seam with guest checkcasts: no (Object,...) call on
    // the bytearray path may remain.
    List<CodeElement> codeEls = ClassFile.of().parse(code).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(b -> b.elementStream()).toList();
    List<InvokeInstruction> baCalls = codeEls.stream()
        .filter(e -> e instanceof InvokeInstruction i
            && i.opcode() == Opcode.INVOKESTATIC
            && i.method().owner().asInternalName().equals("ghcjvm/rts/ByteArrayOps"))
        .map(e -> (InvokeInstruction) e).toList();
    check("bytearray calls present", baCalls.size() >= 9, String.valueOf(baCalls.size()));
    for (InvokeInstruction c : baCalls) {
      String desc = c.typeSymbol().descriptorString();
      check("typed call " + c.method().name(), desc.startsWith("(Lghcjvm/rts/ByteArray;"),
          desc);
    }
    long casts = codeEls.stream()
        .filter(e -> e instanceof TypeCheckInstruction t
            && t.opcode() == Opcode.CHECKCAST
            && t.type().asSymbol().equals(CD_BA))
        .count();
    check("entry checkcasts present", casts >= baCalls.size(), "casts=" + casts);
    // Loader + Linker + Dispatcher end to end, two inputs.
    Map<String, byte[]> byInternal = new HashMap<>();
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        String key = e.getKey();
        byInternal.put(key.substring(0, key.length() - ".class".length()), e.getValue());
      }
    }
    Loader loader = new Loader(byInternal);
    try {
      loader.verify(internal, internal);
      check("loader verifies entry", true);
    } catch (Loader.Rejected e) {
      throw new AssertionError("loader rejected entry", e);
    }
    Info entry;
    try {
      entry = new Linker(entries).link("W16ByteArrayEntry", "entry", 1,
          List.of("int"), List.of("int"));
      check("entry links", entry != null);
    } catch (Exception e) {
      throw new AssertionError("entry refused at link", e);
    }
    for (long n : new long[] {65, 7}) {
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = n;
      fiber.next = entry;
      int status = Dispatcher.run(fiber);
      check("run n=" + n + " done", status == Abi.DONE, "status=" + status);
      check("run n=" + n + " no fault", fiber.faultMessage() == null,
          String.valueOf(fiber.faultMessage()));
      // n + sizeofs(16+32) + flags(5 x 1); compares fold to 0.
      long want = n + 16 + 32 + 1 + 1 + 1 + 1 + 1;
      check("run n=" + n + " value", fiber.w[0] == want,
          "w[0]=" + fiber.w[0] + " want=" + want);
    }
  }
}
