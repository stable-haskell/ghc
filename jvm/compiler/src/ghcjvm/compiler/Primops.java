// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_Long;
import static java.lang.constant.ConstantDescs.CD_Float;
import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_String;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Rep;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HashMap;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.function.Consumer;

/**
 * The primops of the Goal 0022 subset and their bytecode.
 *
 * <p>Every argument and result is a word-lane value in a {@code long} local
 * slot. {@code Double#} values are raw IEEE-754 bits; an emitter converts at
 * its boundary. Comparisons yield {@code Int#} 1 or 0. Division by zero is
 * not defined by GHC for these primops and is not handled here.
 *
 * <p>Canonical forms (Goal 0005 P02, P03): an {@code Int8#}, {@code Int16#} or
 * {@code Int32#} is sign-extended to 64 bits and a {@code Word8#},
 * {@code Word16#} or {@code Word32#} zero-extended, so every narrow result is
 * narrowed again; {@code Int64#} and {@code Word64#} are {@code Int#} and
 * {@code Word#}. A {@code Float#} is its raw IEEE-754 binary32 bits,
 * zero-extended, which makes the bit casts identities.
 *
 * <p>W0.8 / Goal 0024 ABI freeze: {@link Spec} carries operand and result
 * representations. W1.10 added the exception family with reference-lane and
 * zero-width ({@code State#} / {@link Rep#VOID}) positions without a second
 * table. W1.12 adds the Array#/SmallArray# family (reference payloads +
 * {@code State#} void). Emitter slot arrays omit void positions
 * ({@link Spec#argSlots()} / {@link Spec#resultSlots()}).
 */
public final class Primops {
  private Primops() {}

  /**
   * Emits code that reads {@code args} slots and writes {@code results} slots.
   * Arrays contain only non-void (non-empty-rep) positions, left to right.
   * Word-lane slots are {@code long} locals; reference-lane slots are
   * {@code Object} locals ({@link Spec#argIsRef(int)} / {@link Spec#resultIsRef(int)}).
   */
  @FunctionalInterface
  public interface Emitter {
    void emit(CodeBuilder cb, int[] args, int[] results);
  }

  /**
   * Primop calling contract. {@code arity} / {@code results} count document
   * positions including zero-width ({@code State#} / {@link Rep#VOID}) args;
   * {@code argReps} / {@code resultReps} have the same lengths. A position whose
   * representation is not a reference is a word-lane slot ({@link Rep#isRef()}
   * false) unless {@link Rep#isVoid()}. Void positions are omitted from the
   * {@link Emitter} slot arrays but still counted in {@code arity}/{@code results}.
   */
  public record Spec(int arity, int results, List<Rep> argReps, List<Rep> resultReps, Emitter emitter) {
    public Spec {
      Objects.requireNonNull(argReps, "argReps");
      Objects.requireNonNull(resultReps, "resultReps");
      Objects.requireNonNull(emitter, "emitter");
      argReps = List.copyOf(argReps);
      resultReps = List.copyOf(resultReps);
      if (argReps.size() != arity) {
        throw new IllegalArgumentException("argReps length " + argReps.size() + " != arity " + arity);
      }
      if (resultReps.size() != results) {
        throw new IllegalArgumentException("resultReps length " + resultReps.size() + " != results " + results);
      }
    }

    /** True when Spec marks argument {@code i} as a reference-lane value. */
    public boolean argIsRef(int i) {
      return argReps.get(i).isRef();
    }

    /** True when Spec marks result {@code i} as a reference-lane value. */
    public boolean resultIsRef(int i) {
      return resultReps.get(i).isRef();
    }

    /** Non-void argument count (emitter slot array length). */
    public int argSlots() {
      int n = 0;
      for (Rep r : argReps) {
        if (!r.isVoid()) {
          n++;
        }
      }
      return n;
    }

    /** Non-void result count (emitter slot array length). */
    public int resultSlots() {
      int n = 0;
      for (Rep r : resultReps) {
        if (!r.isVoid()) {
          n++;
        }
      }
      return n;
    }
  }

  /**
   * Frozen Spec inventory pin (Abi.RTS_ABI precedent). Changing any production
   * row's name, arity, results, or reps requires a freeze-document revision and
   * a new digest. W1.10 extended the inventory with the exception family
   * (reference lanes + {@code State#} void positions). W1.14 is the
   * governor Spec-union of W1.13 (Array+ByteArray) with W1.11 MutVar
   * / pointer-identity rows. W1.17 adds the MVar family (8 rows);
   * W1.4 adds the STM corpus surface (7 rows) → 382.
   */
  public static final String SPEC_ABI = "ghc-jvm-spec-w1.4";

  /**
   * SHA-256 over sorted {@code name|arity|results|argReps|resultReps} lines for
   * every production Spec row (excludes {@code __test_*} stubs). Re-pin after
   * W1.4 Spec-union with W1.17 (382 = 375 + 7 STM). Digest re-pinned at integrate.
   */
  public static final String SPEC_INVENTORY_DIGEST =
      "9847949b0d2e0594c86124759e26feff19195175a997cabe0198d5d2fade3ecd";

  /** Exception-family primops owned by Goal 0024 / W1.10. */
  private static final java.util.Set<String> EXCEPTION_FAMILY = java.util.Set.of(
      "catch#",
      "raise#",
      "raiseIO#",
      "maskAsyncExceptions#",
      "maskUninterruptible#",
      "unmaskAsyncExceptions#",
      "getMaskingState#");

  /**
   * Array# / SmallArray# primops owned by Goal 0011 / W1.12 slice.
   * Core new/read/write (6) plus AR-2 discriminating shapes (copy / freeze /
   * unsafeFreeze / clone / cas). Remaining family rows stay refused — not
   * W1.12 done (honest slice accounting).
   */
  private static final java.util.Set<String> ARRAY_FAMILY = java.util.Set.of(
      "newArray#",
      "readArray#",
      "writeArray#",
      "newSmallArray#",
      "readSmallArray#",
      "writeSmallArray#",
      "copyMutableArray#",
      "copySmallMutableArray#",
      "unsafeFreezeArray#",
      "unsafeFreezeSmallArray#",
      "freezeArray#",
      "freezeSmallArray#",
      "cloneMutableArray#",
      "cloneSmallMutableArray#",
      "casArray#",
      "casSmallArray#",
      "indexArray#",
      "indexSmallArray#");

  /** MutVar + pointer-identity primops owned by Goal 0024 / W1.11. */
  private static final java.util.Set<String> MUTVAR_FAMILY = java.util.Set.of(
      "newMutVar#",
      "readMutVar#",
      "writeMutVar#",
      "casMutVar#",
      "reallyUnsafePtrEquality#");

  /** MVar primops owned by Goal 0024 / W1.17 (RTS semantics from W1.3). */
  private static final java.util.Set<String> MVAR_FAMILY = java.util.Set.of(
      "newMVar#",
      "takeMVar#",
      "tryTakeMVar#",
      "putMVar#",
      "tryPutMVar#",
      "readMVar#",
      "tryReadMVar#",
      "isEmptyMVar#");

  /**
   * STM primops for the W1.4 corpus surface ({@code StmTVarInc} /
   * {@code StmOrElse}). {@code catchSTM#} / {@code check#} stay refused.
   */
  private static final java.util.Set<String> STM_FAMILY = java.util.Set.of(
      "atomically#",
      "retry#",
      "catchRetry#",
      "newTVar#",
      "readTVar#",
      "writeTVar#",
      "readTVarIO#");


  /** True for the W1.10 exception-family production rows. */
  public static boolean isExceptionFamily(String name) {
    return EXCEPTION_FAMILY.contains(name);
  }

  /** True for the W1.12 Array#/SmallArray# production rows. */
  public static boolean isArrayFamily(String name) {
    return ARRAY_FAMILY.contains(name);
  }

  /** True for the W1.11 MutVar-family production rows. */
  public static boolean isMutVarFamily(String name) {
    return MUTVAR_FAMILY.contains(name);
  }

  /** True for the W1.17 MVar-family production rows. */
  public static boolean isMVarFamily(String name) {
    return MVAR_FAMILY.contains(name);
  }

  /** True for the W1.4 STM-family production rows. */
  public static boolean isStmFamily(String name) {
    return STM_FAMILY.contains(name);
  }

  /**
   * Levity/rep-polymorphic argument position (document lane may be any non-void).
   * Spec still carries a representative {@link Rep#LIFTED} for inventory.
   */
  public static boolean argRepPoly(String name, int i) {
    return switch (name) {
      case "raise#" -> i == 0;
      case "raiseIO#" -> i == 0;
      case "catch#" -> false; // concrete LIFTED / VOID
      case "newArray#", "newSmallArray#" -> i == 1; // a_levpoly init
      case "writeArray#", "writeSmallArray#" -> i == 2; // a_levpoly value
      case "casArray#", "casSmallArray#" -> i == 2 || i == 3; // old/new
      case "newMutVar#" -> i == 0; // a_levpoly
      case "readMutVar#" -> false; // MutVar# is UNLIFTED
      case "writeMutVar#" -> i == 1; // a_levpoly
      case "casMutVar#" -> i == 1 || i == 2; // old/new a_levpoly
      case "reallyUnsafePtrEquality#" -> true; // a_levpoly, b_levpoly
      case "putMVar#", "tryPutMVar#" -> i == 1; // a_levpoly
      case "takeMVar#", "tryTakeMVar#", "readMVar#", "tryReadMVar#", "isEmptyMVar#", "newMVar#" -> false;
      case "atomically#" -> false;
      case "retry#" -> false;
      case "catchRetry#" -> false;
      case "newTVar#" -> i == 0; // a_levpoly
      case "readTVar#", "readTVarIO#" -> false;
      case "writeTVar#" -> i == 1; // a_levpoly
      case "dataToTagSmall#", "dataToTagLarge#" -> i == 0; // a_levpoly
      default -> false;
    };
  }

  /**
   * Rep-polymorphic result position. Void vs non-void still enforced.
   */
  public static boolean resultRepPoly(String name, int i) {
    return switch (name) {
      case "raise#" -> i == 0;
      case "raiseIO#" -> i == 1;
      case "catch#" -> i == 1;
      case "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#" -> i == 1;
      case "readArray#", "readSmallArray#" -> i == 1; // a_levpoly
      case "casArray#", "casSmallArray#" -> i == 2; // a_levpoly witness
      case "indexArray#", "indexSmallArray#" -> i == 0; // a_levpoly
      case "readMutVar#" -> i == 1; // a_levpoly
      case "casMutVar#" -> i == 2; // a_levpoly witness
      case "takeMVar#", "readMVar#" -> i == 1; // a_levpoly
      case "tryTakeMVar#", "tryReadMVar#" -> i == 2; // a_levpoly
      case "atomically#" -> i == 1;
      case "retry#" -> i == 1;
      case "catchRetry#" -> i == 1;
      case "readTVar#", "readTVarIO#" -> i == 1;
      case "tagToEnum#" -> i == 0; // bare table result `a` (representative LIFTED)
      default -> false;
    };
  }

  /**
   * Control-effect primops: emitter / Codegen returns an Abi status and must
   * not fall through to ordinary result delivery.
   */
  public static boolean isControlEffect(String name) {
    return switch (name) {
      case "raise#", "raiseIO#", "catch#",
          "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#",
          "atomically#", "retry#", "catchRetry#" -> true;
      default -> false;
    };
  }

  private static final Map<String, Spec> SPECS = new HashMap<>();

  private static final MethodTypeDesc JJ_J = MethodTypeDesc.of(CD_long, CD_long, CD_long);
  private static final MethodTypeDesc JJ_I = MethodTypeDesc.of(CD_int, CD_long, CD_long);
  private static final MethodTypeDesc J_D = MethodTypeDesc.of(CD_double, CD_long);
  private static final MethodTypeDesc D_J = MethodTypeDesc.of(CD_long, CD_double);
  private static final MethodTypeDesc D_D = MethodTypeDesc.of(CD_double, CD_double);
  private static final MethodTypeDesc I_F = MethodTypeDesc.of(CD_float, CD_int);
  private static final MethodTypeDesc F_I = MethodTypeDesc.of(CD_int, CD_float);
  private static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");

  public static boolean supported(String name) {
    return SPECS.containsKey(name);
  }

  public static Spec spec(String name) {
    Spec s = SPECS.get(name);
    if (s == null) {
      throw new IllegalArgumentException("unsupported primop " + name);
    }
    return s;
  }

  /** Snapshot of registered primop names (deterministic order for freeze checks). */
  public static List<String> names() {
    return SPECS.keySet().stream().sorted().toList();
  }

  /**
   * SHA-256 hex digest of the production Spec inventory. Test stubs named
   * {@code __test_*} are excluded so in-process gates do not move the pin.
   */
  public static String inventoryDigest() {
    try {
      MessageDigest md = MessageDigest.getInstance("SHA-256");
      for (String name : names()) {
        if (name.startsWith("__test_")) {
          continue;
        }
        Spec s = SPECS.get(name);
        String line = name + "|" + s.arity() + "|" + s.results() + "|"
            + joinReps(s.argReps()) + "|" + joinReps(s.resultReps()) + "\n";
        md.update(line.getBytes(StandardCharsets.UTF_8));
      }
      return HexFormat.of().formatHex(md.digest());
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 required", e);
    }
  }

  private static String joinReps(List<Rep> reps) {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < reps.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(reps.get(i).name());
    }
    return sb.toString();
  }

  /**
   * Test-only Spec registration. Name must start with {@code __test_}. Caller
   * must {@link #removeTestSpec(String)} in a finally block.
   */
  public static synchronized void putTestSpec(String name, Spec spec) {
    if (!name.startsWith("__test_")) {
      throw new IllegalArgumentException("test Spec name must start with __test_: " + name);
    }
    Objects.requireNonNull(spec, "spec");
    SPECS.put(name, spec);
  }

  /** Removes a Spec previously installed by {@link #putTestSpec}. */
  public static synchronized void removeTestSpec(String name) {
    if (!name.startsWith("__test_")) {
      throw new IllegalArgumentException("test Spec name must start with __test_: " + name);
    }
    SPECS.remove(name);
  }

  private static void binary(String name, Rep t, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, List.of(t, t), List.of(t), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      op.accept(cb);
      cb.lstore(r[0]);
    }));
  }

  private static void unary(String name, Rep t, Consumer<CodeBuilder> op) {
    unary(name, t, t, op);
  }

  private static void unary(String name, Rep in, Rep out, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(1, 1, List.of(in), List.of(out), (cb, a, r) -> {
      cb.lload(a[0]);
      op.accept(cb);
      cb.lstore(r[0]);
    }));
  }

  /** Shift: the count is {@code Int#}; the JVM takes an int. */
  private static void shift(String name, Rep value, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, List.of(value, Rep.INT), List.of(value), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.l2i();
      op.accept(cb);
      cb.lstore(r[0]);
    }));
  }

  /** Leaves an int on the stack that the comparison's branch tests. */
  @FunctionalInterface
  private interface Loader {
    void load(CodeBuilder cb, int[] args);
  }

  @FunctionalInterface
  private interface BranchOp {
    void jump(CodeBuilder cb, Label target);
  }

  /** A comparison yielding Int# 1 when {@code branch} jumps and 0 otherwise. */
  private static void compare(String name, Rep arg, Loader load, BranchOp branch) {
    SPECS.put(name, new Spec(2, 1, List.of(arg, arg), List.of(Rep.INT), (cb, a, r) -> {
      Label yes = cb.newLabel();
      Label done = cb.newLabel();
      load.load(cb, a);
      branch.jump(cb, yes);
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(yes);
      cb.lconst_1();
      cb.labelBinding(done);
      cb.lstore(r[0]);
    }));
  }

  private static void signedCompare(String name, Rep arg, BranchOp branch) {
    compare(name, arg, (cb, a) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lcmp();
    }, branch);
  }

  private static void unsignedCompare(String name, Rep arg, BranchOp branch) {
    compare(name, arg, (cb, a) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "compareUnsigned", JJ_I);
    }, branch);
  }

  /** {@code nanIsGreater} picks dcmpg, so an unordered result fails a less-than test. */
  private static void doubleCompare(String name, boolean nanIsGreater, BranchOp branch) {
    compare(name, Rep.DOUBLE, (cb, a) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      if (nanIsGreater) {
        cb.dcmpg();
      } else {
        cb.dcmpl();
      }
    }, branch);
  }

  private static void doubleBinary(String name, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, List.of(Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      op.accept(cb);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
  }

  /** Re-establishes the canonical form of a {@code bits}-wide value on the stack. */
  private static void narrow(CodeBuilder cb, int bits, boolean signed) {
    if (bits == 64) {
      return;
    }
    if (signed) {
      cb.bipush(64 - bits);
      cb.lshl();
      cb.bipush(64 - bits);
      cb.lshr();
    } else {
      cb.ldc((1L << bits) - 1);
      cb.land();
    }
  }

  /** {@code op}, then the canonical form of its {@code bits}-wide result. */
  private static Consumer<CodeBuilder> narrowed(Consumer<CodeBuilder> op, int bits, boolean signed) {
    return op.andThen(cb -> narrow(cb, bits, signed));
  }

  private static void order(String name, Rep arg, BranchOp branch, boolean unsigned) {
    if (unsigned) {
      unsignedCompare(name, arg, branch);
    } else {
      signedCompare(name, arg, branch);
    }
  }

  private static void loadFloat(CodeBuilder cb, int slot) {
    cb.lload(slot);
    cb.l2i();
    cb.invokestatic(CD_Float, "intBitsToFloat", I_F);
  }

  private static void storeFloat(CodeBuilder cb, int slot) {
    cb.invokestatic(CD_Float, "floatToRawIntBits", F_I);
    cb.i2l();
    cb.ldc(0xFFFF_FFFFL);
    cb.land();
    cb.lstore(slot);
  }

  private static void floatBinary(String name, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, List.of(Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT), (cb, a, r) -> {
      loadFloat(cb, a[0]);
      loadFloat(cb, a[1]);
      op.accept(cb);
      storeFloat(cb, r[0]);
    }));
  }

  /** As {@link #doubleCompare}, with fcmpg and fcmpl. */
  private static void floatCompare(String name, boolean nanIsGreater, BranchOp branch) {
    compare(name, Rep.FLOAT, (cb, a) -> {
      loadFloat(cb, a[0]);
      loadFloat(cb, a[1]);
      if (nanIsGreater) {
        cb.fcmpg();
      } else {
        cb.fcmpl();
      }
    }, branch);
  }

  /**
   * Converts an unsigned 64-bit word to the nearest float or double. A word
   * with its high bit set is halved with its low bit kept as a sticky bit,
   * converted, and doubled, which rounds as a direct conversion would.
   */
  private static void unsignedToFloating(CodeBuilder cb, int slot, boolean toDouble) {
    Label high = cb.newLabel();
    Label done = cb.newLabel();
    cb.lload(slot);
    cb.lconst_0();
    cb.lcmp();
    cb.iflt(high);
    cb.lload(slot);
    if (toDouble) {
      cb.l2d();
    } else {
      cb.l2f();
    }
    cb.goto_(done);
    cb.labelBinding(high);
    cb.lload(slot);
    cb.iconst_1();
    cb.lushr();
    cb.lload(slot);
    cb.lconst_1();
    cb.land();
    cb.lor();
    if (toDouble) {
      cb.l2d();
      cb.ldc(2.0d);
      cb.dmul();
    } else {
      cb.l2f();
      cb.ldc(2.0f);
      cb.fmul();
    }
    cb.labelBinding(done);
  }

  private static Rep sizedRep(int bits, boolean signed) {
    return switch (bits) {
      case 8 -> signed ? Rep.INT8 : Rep.WORD8;
      case 16 -> signed ? Rep.INT16 : Rep.WORD16;
      case 32 -> signed ? Rep.INT32 : Rep.WORD32;
      case 64 -> signed ? Rep.INT64 : Rep.WORD64;
      default -> throw new IllegalArgumentException("bits " + bits);
    };
  }

  /**
   * One width of the sized integer primops, named as GHC 9.14 names them:
   * {@code IntN#} when {@code signed}, otherwise {@code WordN#}.
   */
  private static void sized(int bits, boolean signed) {
    String base = signed ? "Int" : "Word";
    String type = base + bits;
    String lower = signed ? "int" : "word";
    Rep t = sizedRep(bits, signed);
    Rep other = sizedRep(bits, !signed);
    Rep wide = signed ? Rep.INT : Rep.WORD;
    binary("plus" + type + "#", t, narrowed(CodeBuilder::ladd, bits, signed));
    binary("sub" + type + "#", t, narrowed(CodeBuilder::lsub, bits, signed));
    binary("times" + type + "#", t, narrowed(CodeBuilder::lmul, bits, signed));
    if (signed) {
      binary("quot" + type + "#", t, narrowed(CodeBuilder::ldiv, bits, true));
      binary("rem" + type + "#", t, narrowed(CodeBuilder::lrem, bits, true));
      unary("negate" + type + "#", t, narrowed(CodeBuilder::lneg, bits, true));
    } else if (bits == 64) {
      binary("quotWord64#", t, cb -> cb.invokestatic(CD_Long, "divideUnsigned", JJ_J));
      binary("remWord64#", t, cb -> cb.invokestatic(CD_Long, "remainderUnsigned", JJ_J));
    } else {
      // Zero-extended operands are non-negative, so signed division is exact.
      binary("quot" + type + "#", t, CodeBuilder::ldiv);
      binary("rem" + type + "#", t, CodeBuilder::lrem);
    }
    if (bits == 64) {
      String prefix = signed ? "uncheckedIShift" : "uncheckedShift";
      shift(prefix + "L64#", t, CodeBuilder::lshl);
      shift(prefix + "RL64#", t, CodeBuilder::lushr);
      if (signed) {
        shift(prefix + "RA64#", t, CodeBuilder::lshr);
      } else {
        binary("and64#", t, CodeBuilder::land);
        binary("or64#", t, CodeBuilder::lor);
        binary("xor64#", t, CodeBuilder::lxor);
        unary("not64#", t, cb -> {
          cb.ldc(-1L);
          cb.lxor();
        });
      }
    } else if (signed) {
      shift("uncheckedShiftL" + type + "#", t, narrowed(CodeBuilder::lshl, bits, true));
      shift("uncheckedShiftRA" + type + "#", t, CodeBuilder::lshr);
      // A logical shift sees the N-bit pattern: zero-extend, shift, sign-extend.
      SPECS.put("uncheckedShiftRL" + type + "#", new Spec(2, 1, List.of(t, Rep.INT), List.of(t), (cb, a, r) -> {
        cb.lload(a[0]);
        narrow(cb, bits, false);
        cb.lload(a[1]);
        cb.l2i();
        cb.lushr();
        narrow(cb, bits, true);
        cb.lstore(r[0]);
      }));
    } else {
      shift("uncheckedShiftL" + type + "#", t, narrowed(CodeBuilder::lshl, bits, false));
      shift("uncheckedShiftRL" + type + "#", t, CodeBuilder::lushr);
      binary("and" + type + "#", t, CodeBuilder::land);
      binary("or" + type + "#", t, CodeBuilder::lor);
      binary("xor" + type + "#", t, CodeBuilder::lxor);
      unary("not" + type + "#", t, narrowed(cb -> {
        cb.ldc(-1L);
        cb.lxor();
      }, bits, false));
    }
    // Canonical IntN# order as signed longs, and so do zero-extended WordN# below 64 bits.
    boolean unsigned = !signed && bits == 64;
    signedCompare("eq" + type + "#", t, CodeBuilder::ifeq);
    signedCompare("ne" + type + "#", t, CodeBuilder::ifne);
    order("lt" + type + "#", t, CodeBuilder::iflt, unsigned);
    order("le" + type + "#", t, CodeBuilder::ifle, unsigned);
    order("gt" + type + "#", t, CodeBuilder::ifgt, unsigned);
    order("ge" + type + "#", t, CodeBuilder::ifge, unsigned);
    unary(lower + "To" + type + "#", wide, t, narrowed(cb -> {}, bits, signed));
    unary(lower + bits + "To" + base + "#", t, wide, cb -> {});
    unary(lower + bits + "To" + (signed ? "Word" : "Int") + bits + "#", t, other, narrowed(cb -> {}, bits, !signed));
    if (bits < 64) {
      // GHC / W0.5: narrowNInt# :: Int# -> Int# (and Word# -> Word#); result stays wide.
      unary("narrow" + bits + base + "#", wide, wide, narrowed(cb -> {}, bits, signed));
    }
  }

  static {
    // Int#
    binary("+#", Rep.INT, CodeBuilder::ladd);
    binary("-#", Rep.INT, CodeBuilder::lsub);
    binary("*#", Rep.INT, CodeBuilder::lmul);
    binary("quotInt#", Rep.INT, CodeBuilder::ldiv);
    binary("remInt#", Rep.INT, CodeBuilder::lrem);
    binary("andI#", Rep.INT, CodeBuilder::land);
    binary("orI#", Rep.INT, CodeBuilder::lor);
    binary("xorI#", Rep.INT, CodeBuilder::lxor);
    unary("negateInt#", Rep.INT, CodeBuilder::lneg);
    unary("notI#", Rep.INT, cb -> {
      cb.ldc(-1L);
      cb.lxor();
    });
    shift("uncheckedIShiftL#", Rep.INT, CodeBuilder::lshl);
    shift("uncheckedIShiftRA#", Rep.INT, CodeBuilder::lshr);
    shift("uncheckedIShiftRL#", Rep.INT, CodeBuilder::lushr);
    signedCompare("==#", Rep.INT, CodeBuilder::ifeq);
    signedCompare("/=#", Rep.INT, CodeBuilder::ifne);
    signedCompare("<#", Rep.INT, CodeBuilder::iflt);
    signedCompare("<=#", Rep.INT, CodeBuilder::ifle);
    signedCompare(">#", Rep.INT, CodeBuilder::ifgt);
    signedCompare(">=#", Rep.INT, CodeBuilder::ifge);
    SPECS.put("quotRemInt#", new Spec(2, 2, List.of(Rep.INT, Rep.INT), List.of(Rep.INT, Rep.INT), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.ldiv();
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lrem();
      cb.lstore(r[1]);
    }));

    // Word#
    binary("plusWord#", Rep.WORD, CodeBuilder::ladd);
    binary("minusWord#", Rep.WORD, CodeBuilder::lsub);
    binary("timesWord#", Rep.WORD, CodeBuilder::lmul);
    binary("quotWord#", Rep.WORD, cb -> cb.invokestatic(CD_Long, "divideUnsigned", JJ_J));
    binary("remWord#", Rep.WORD, cb -> cb.invokestatic(CD_Long, "remainderUnsigned", JJ_J));
    binary("and#", Rep.WORD, CodeBuilder::land);
    binary("or#", Rep.WORD, CodeBuilder::lor);
    binary("xor#", Rep.WORD, CodeBuilder::lxor);
    unary("not#", Rep.WORD, cb -> {
      cb.ldc(-1L);
      cb.lxor();
    });
    shift("uncheckedShiftL#", Rep.WORD, CodeBuilder::lshl);
    shift("uncheckedShiftRL#", Rep.WORD, CodeBuilder::lushr);
    signedCompare("eqWord#", Rep.WORD, CodeBuilder::ifeq);
    signedCompare("neWord#", Rep.WORD, CodeBuilder::ifne);
    unsignedCompare("ltWord#", Rep.WORD, CodeBuilder::iflt);
    unsignedCompare("leWord#", Rep.WORD, CodeBuilder::ifle);
    unsignedCompare("gtWord#", Rep.WORD, CodeBuilder::ifgt);
    unsignedCompare("geWord#", Rep.WORD, CodeBuilder::ifge);
    SPECS.put("quotRemWord#", new Spec(2, 2, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.WORD), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "divideUnsigned", JJ_J);
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "remainderUnsigned", JJ_J);
      cb.lstore(r[1]);
    }));

    // Conversions and Char#: a Char# is a word-lane code point. `chr#` does not
    // range-check, and GHC orders Char# unsigned (StgToCmm/Prim.hs: MO_U_Lt,
    // MO_U_Le, MO_U_Gt, MO_U_Ge), so a Char# with its top bit set sorts above
    // every code point. Spec uses WORD for Char# (no separate Char Rep yet).
    unary("int2Word#", Rep.INT, Rep.WORD, cb -> {});
    unary("word2Int#", Rep.WORD, Rep.INT, cb -> {});
    unary("chr#", Rep.INT, Rep.WORD, cb -> {});
    unary("ord#", Rep.WORD, Rep.INT, cb -> {});
    signedCompare("eqChar#", Rep.WORD, CodeBuilder::ifeq);
    signedCompare("neChar#", Rep.WORD, CodeBuilder::ifne);
    unsignedCompare("ltChar#", Rep.WORD, CodeBuilder::iflt);
    unsignedCompare("leChar#", Rep.WORD, CodeBuilder::ifle);
    unsignedCompare("gtChar#", Rep.WORD, CodeBuilder::ifgt);
    unsignedCompare("geChar#", Rep.WORD, CodeBuilder::ifge);

    // Double#. NaN compares false except under /=.
    doubleBinary("+##", CodeBuilder::dadd);
    doubleBinary("-##", CodeBuilder::dsub);
    doubleBinary("*##", CodeBuilder::dmul);
    doubleBinary("/##", CodeBuilder::ddiv);
    doubleCompare("==##", false, CodeBuilder::ifeq);
    doubleCompare("/=##", false, CodeBuilder::ifne);
    doubleCompare("<##", true, CodeBuilder::iflt);
    doubleCompare("<=##", true, CodeBuilder::ifle);
    doubleCompare(">##", false, CodeBuilder::ifgt);
    doubleCompare(">=##", false, CodeBuilder::ifge);
    SPECS.put("negateDouble#", new Spec(1, 1, List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.dneg();
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    SPECS.put("int2Double#", new Spec(1, 1, List.of(Rep.INT), List.of(Rep.DOUBLE), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.l2d();
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    SPECS.put("double2Int#", new Spec(1, 1, List.of(Rep.DOUBLE), List.of(Rep.INT), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.d2l();
      cb.lstore(r[0]);
    }));
    // Math.sqrt is correctly rounded (its specification); fabs clears the sign bit, as C fabs does.
    SPECS.put("sqrtDouble#", new Spec(1, 1, List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.invokestatic(CD_MATH, "sqrt", D_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    unary("fabsDouble#", Rep.DOUBLE, cb -> {
      cb.ldc(Long.MAX_VALUE);
      cb.land();
    });
    SPECS.put("word2Double#", new Spec(1, 1, List.of(Rep.WORD), List.of(Rep.DOUBLE), (cb, a, r) -> {
      unsignedToFloating(cb, a[0], true);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    unary("castDoubleToWord64#", Rep.DOUBLE, Rep.WORD64, cb -> {});
    unary("castWord64ToDouble#", Rep.WORD64, Rep.DOUBLE, cb -> {});

    // Float#. NaN compares false except under /=. sqrtFloat# is not lowered.
    floatBinary("plusFloat#", CodeBuilder::fadd);
    floatBinary("minusFloat#", CodeBuilder::fsub);
    floatBinary("timesFloat#", CodeBuilder::fmul);
    floatBinary("divideFloat#", CodeBuilder::fdiv);
    floatCompare("eqFloat#", false, CodeBuilder::ifeq);
    floatCompare("neFloat#", false, CodeBuilder::ifne);
    floatCompare("ltFloat#", true, CodeBuilder::iflt);
    floatCompare("leFloat#", true, CodeBuilder::ifle);
    floatCompare("gtFloat#", false, CodeBuilder::ifgt);
    floatCompare("geFloat#", false, CodeBuilder::ifge);
    SPECS.put("negateFloat#", new Spec(1, 1, List.of(Rep.FLOAT), List.of(Rep.FLOAT), (cb, a, r) -> {
      loadFloat(cb, a[0]);
      cb.fneg();
      storeFloat(cb, r[0]);
    }));
    unary("fabsFloat#", Rep.FLOAT, cb -> {
      cb.ldc(0x7FFF_FFFFL);
      cb.land();
    });
    SPECS.put("int2Float#", new Spec(1, 1, List.of(Rep.INT), List.of(Rep.FLOAT), (cb, a, r) -> {
      cb.lload(a[0]);
      cb.l2f();
      storeFloat(cb, r[0]);
    }));
    SPECS.put("word2Float#", new Spec(1, 1, List.of(Rep.WORD), List.of(Rep.FLOAT), (cb, a, r) -> {
      unsignedToFloating(cb, a[0], false);
      storeFloat(cb, r[0]);
    }));
    unary("castFloatToWord32#", Rep.FLOAT, Rep.WORD32, cb -> {});
    unary("castWord32ToFloat#", Rep.WORD32, Rep.FLOAT, cb -> {});

    // Sized integers: Int8# to Int64#, Word8# to Word64#.
    for (int bits : new int[] {8, 16, 32, 64}) {
      sized(bits, true);
      sized(bits, false);
    }

    // W1.10 exception family: State# void + reference lanes. Control-effect
    // rows are emitted by Codegen.primop (status return); emitters here are
    // the raise/getMaskingState paths that fit the ordinary slot ABI.
    registerExceptionFamily();
    // W1.12 Array# / SmallArray# corpus ops (Goal 0011).
    registerArrayFamily();
    // W1.13 ByteArray# / MutableByteArray# corpus ops (Goal 0011).
    registerByteArrayFamily();
    // W1.11 MutVar + pointer identity (governor Spec-union into W1.14).
    registerMutVarFamily();
    // W1.17 MVar family (RTS semantics W1.3; tryRead MR-9).
    registerMVarFamily();
    // W1.4 STM corpus surface (atomically/retry/catchRetry/TVar).
    registerStmFamily();
    // HELLO dataToTag family (census-top): tag reads are Codegen-owned
    // (the argument is evaluated via ENTER, H3); Spec emitters throw.
    registerDataToTagFamily();
    // HELLO noDuplicate# (census rank 4): State# -> State# is void -> void,
    // so the ordinary emitter path applies with an empty body (the native
    // n_caps == 1 fast path is exactly this no-op). Lives under the current
    // hand block per D13.
    registerNoDuplicateFamily();
    // TAGTOENUM-CODE TC-3 (census rank 3): tagToEnum# (Int# -> a) lowers in
    // Codegen through the op's result_tycon (ADR 0017); the Spec emitter
    // throws. Lives under the current hand block per D13, migrate later.
    registerTagToEnumFamily();
  }

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_OBJECT_ARR = CD_Object.arrayType();
  private static final ClassDesc CD_MVAR = ClassDesc.of("ghcjvm.rts.MVar");
  private static final MethodTypeDesc MT_MVAR_INIT = MethodTypeDesc.of(CD_void);
  private static final MethodTypeDesc MT_MVAR_FIBER_I = MethodTypeDesc.of(CD_int, CD_FIBER);
  private static final ClassDesc CD_HS_EXCEPTION = ClassDesc.of("ghcjvm.rts.HsException");
  private static final ClassDesc CD_HS_ARRAY = ClassDesc.of("ghcjvm.rts.HsArray");
  private static final ClassDesc CD_MUTVAR = ClassDesc.of("ghcjvm.rts.MutVar");
  private static final ClassDesc CD_STM = ClassDesc.of("ghcjvm.rts.Stm");
  private static final ClassDesc CD_TVAR = ClassDesc.of("ghcjvm.rts.TVar");
  private static final MethodTypeDesc MT_STM_NEW_TVAR =
      MethodTypeDesc.of(CD_TVAR, CD_Object);
  private static final MethodTypeDesc MT_STM_READ_TVAR =
      MethodTypeDesc.of(CD_Object, CD_FIBER, CD_TVAR);
  private static final MethodTypeDesc MT_STM_WRITE_TVAR =
      MethodTypeDesc.of(CD_void, CD_FIBER, CD_TVAR, CD_Object);
  private static final MethodTypeDesc MT_STM_READ_TVAR_IO =
      MethodTypeDesc.of(CD_Object, CD_TVAR);
  private static final MethodTypeDesc MT_MUTVAR_INIT =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_READ =
      MethodTypeDesc.of(CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_WRITE =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_CAX =
      MethodTypeDesc.of(CD_Object, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_HS_EXCEPTION =
      MethodTypeDesc.of(CD_void, CD_String, CD_Object);
  private static final MethodTypeDesc MT_RAISE = MethodTypeDesc.of(CD_int, CD_HS_EXCEPTION);
  private static final MethodTypeDesc MT_NEW_FILLED =
      MethodTypeDesc.of(CD_HS_ARRAY, CD_int, CD_Object);
  private static final MethodTypeDesc MT_ARRAY_WRITE =
      MethodTypeDesc.of(CD_void, CD_int, CD_Object);
  private static final MethodTypeDesc MT_ARRAY_READ =
      MethodTypeDesc.of(CD_Object, CD_int);
  private static final MethodTypeDesc MT_UNSAFE_FREEZE =
      MethodTypeDesc.of(CD_HS_ARRAY);
  private static final MethodTypeDesc MT_FREEZE_SLICE =
      MethodTypeDesc.of(CD_HS_ARRAY, CD_int, CD_int);
  private static final MethodTypeDesc MT_CLONE_SLICE =
      MethodTypeDesc.of(CD_HS_ARRAY, CD_int, CD_int);
  private static final MethodTypeDesc MT_COPY_TO =
      MethodTypeDesc.of(CD_void, CD_HS_ARRAY, CD_int, CD_int, CD_int);
  private static final MethodTypeDesc MT_ARRAY_CAX =
      MethodTypeDesc.of(CD_Object, CD_int, CD_Object, CD_Object);
  /** AR-7 / AS-6: Int# → Java int must not silently truncate via {@code l2i}. */
  private static final MethodTypeDesc MT_TO_INT_EXACT =
      MethodTypeDesc.of(CD_int, CD_long);

  /** Load a long local and narrow with {@link Math#toIntExact(long)}. */
  private static void emitExactInt(CodeBuilder cb, int longSlot) {
    cb.lload(longSlot);
    cb.invokestatic(CD_MATH, "toIntExact", MT_TO_INT_EXACT);
  }

  /**
   * W1.10 exception-family Spec rows. {@code State#} is {@link Rep#VOID};
   * function / exception payloads are {@link Rep#LIFTED} reference lanes.
   * Polymorphic document lanes are admitted via {@link #argRepPoly}/{@link #resultRepPoly}.
   */
  private static void registerExceptionFamily() {
    Emitter raiseEmit = (cb, a, r) -> {
      cb.aload(1);
      cb.new_(CD_HS_EXCEPTION);
      cb.dup();
      cb.ldc("user");
      cb.aload(a[0]);
      cb.invokespecial(CD_HS_EXCEPTION, "<init>", MT_HS_EXCEPTION);
      cb.invokevirtual(CD_FIBER, "raise", MT_RAISE);
      cb.ireturn();
    };
    SPECS.put("raise#", new Spec(1, 1, List.of(Rep.LIFTED), List.of(Rep.LIFTED), raiseEmit));
    SPECS.put("raiseIO#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), raiseEmit));

    // catch#: Codegen owns CatchFrame + trampoline emission.
    Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("catch# must be emitted by Codegen");
    };
    SPECS.put("catch#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), codegenOwned));

    // mask*: STG-saturated shape from primops TABLE type_sig + GHC dump
    // (action + State# → (# State#, a #)). Codegen owns MaskFrame install.
    Emitter maskOwned = (cb, a, r) -> {
      throw new IllegalStateException("mask primop must be emitted by Codegen");
    };
    SPECS.put("maskAsyncExceptions#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), maskOwned));
    SPECS.put("maskUninterruptible#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), maskOwned));
    SPECS.put("unmaskAsyncExceptions#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), maskOwned));

    SPECS.put("getMaskingState#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT), (cb, a, r) -> {
          cb.aload(1);
          cb.getfield(CD_FIBER, "mask", CD_int);
          cb.i2l();
          cb.lstore(r[0]);
        }));
  }

  /**
   * W1.12 Array# / SmallArray# Spec rows from {@code primops/generated/table.jsonl}
   * under the STG saturation rule (operand_reps already include {@code State#};
   * result tuples are flattened). Array carriers are {@link Rep#UNLIFTED};
   * element payloads are {@link Rep#LIFTED} (rep-poly); {@code State#} is
   * {@link Rep#VOID}. Slice admits core new/read/write plus AR-2 shapes
   * (copy/freeze/unsafeFreeze/clone/cas); remaining family rows stay refused.
   * No blocking paths → no ReEnter/RETURN_POINT (RC-2 N/A).
   */
  private static void registerArrayFamily() {
    Emitter newArr = (cb, a, r) -> {
      emitExactInt(cb, a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_HS_ARRAY, "newFilled", MT_NEW_FILLED);
      cb.astore(r[0]);
    };
    Emitter writeArr = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      emitExactInt(cb, a[1]);
      cb.aload(a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "write", MT_ARRAY_WRITE);
    };
    Emitter readArr = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      emitExactInt(cb, a[1]);
      cb.invokevirtual(CD_HS_ARRAY, "read", MT_ARRAY_READ);
      cb.astore(r[0]);
    };
    Emitter unsafeFreeze = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.invokevirtual(CD_HS_ARRAY, "unsafeFreeze", MT_UNSAFE_FREEZE);
      cb.astore(r[0]);
    };
    Emitter freezeSlice = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      emitExactInt(cb, a[1]);
      emitExactInt(cb, a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "freezeSlice", MT_FREEZE_SLICE);
      cb.astore(r[0]);
    };
    Emitter cloneSlice = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      emitExactInt(cb, a[1]);
      emitExactInt(cb, a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "cloneSlice", MT_CLONE_SLICE);
      cb.astore(r[0]);
    };
    // copyMutableArray#: src, src_off, dest, dest_off, n, State#
    Emitter copyMutable = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.aload(a[2]);
      cb.checkcast(CD_HS_ARRAY);
      emitExactInt(cb, a[1]);
      emitExactInt(cb, a[3]);
      emitExactInt(cb, a[4]);
      cb.invokevirtual(CD_HS_ARRAY, "copyTo", MT_COPY_TO);
    };
    // casArray#: arr, ix, old, new, State# → (# State#, Int#, a #)
    Emitter casArr = (cb, a, r) -> {
      Label ok = cb.newLabel();
      Label done = cb.newLabel();
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      emitExactInt(cb, a[1]);
      cb.aload(a[2]);
      cb.aload(a[3]);
      cb.invokevirtual(CD_HS_ARRAY, "compareAndExchange", MT_ARRAY_CAX);
      cb.dup();
      cb.aload(a[2]);
      cb.if_acmpeq(ok);
      cb.lconst_1();
      cb.lstore(r[0]);
      cb.astore(r[1]);
      cb.goto_(done);
      cb.labelBinding(ok);
      cb.pop();
      cb.lconst_0();
      cb.lstore(r[0]);
      cb.aload(a[3]);
      cb.astore(r[1]);
      cb.labelBinding(done);
    };

    // newArray#: Int# -> a -> State# s -> (# State# s, MutableArray# s a #)
    SPECS.put("newArray#", new Spec(3, 2,
        List.of(Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), newArr));
    // writeArray#: MutableArray# -> Int# -> a -> State# s -> State# s
    SPECS.put("writeArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID), writeArr));
    // readArray#: MutableArray# -> Int# -> State# s -> (# State# s, a #)
    SPECS.put("readArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED), readArr));

    SPECS.put("newSmallArray#", new Spec(3, 2,
        List.of(Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), newArr));
    SPECS.put("writeSmallArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID), writeArr));
    SPECS.put("readSmallArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED), readArr));

    // unsafeFreezeArray#: MutableArray# -> State# -> (# State#, Array# #)
    SPECS.put("unsafeFreezeArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), unsafeFreeze));
    SPECS.put("unsafeFreezeSmallArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), unsafeFreeze));

    // freezeArray#: MutableArray# -> Int# -> Int# -> State# -> (# State#, Array# #)
    SPECS.put("freezeArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), freezeSlice));
    SPECS.put("freezeSmallArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), freezeSlice));

    // copyMutableArray#: src -> soff -> dest -> doff -> n -> State# -> State#
    SPECS.put("copyMutableArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID), copyMutable));
    SPECS.put("copySmallMutableArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID), copyMutable));

    // cloneMutableArray#: MutableArray# -> Int# -> Int# -> State# -> (# State#, MutableArray# #)
    SPECS.put("cloneMutableArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), cloneSlice));
    SPECS.put("cloneSmallMutableArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), cloneSlice));

    // casArray#: MutableArray# -> Int# -> a -> a -> State# -> (# State#, Int#, a #)
    SPECS.put("casArray#", new Spec(5, 3,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED), casArr));
    SPECS.put("casSmallArray#", new Spec(5, 3,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED), casArr));

    // indexArray#: Array# -> Int# -> (# a #)  (no State#)
    Emitter indexArr = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      emitExactInt(cb, a[1]);
      cb.invokevirtual(CD_HS_ARRAY, "read", MT_ARRAY_READ);
      cb.astore(r[0]);
    };
    SPECS.put("indexArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT),
        List.of(Rep.LIFTED), indexArr));
    SPECS.put("indexSmallArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT),
        List.of(Rep.LIFTED), indexArr));
  }

  private static final ClassDesc CD_BA_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final MethodTypeDesc MT_J_BA = MethodTypeDesc.of(CD_BA, CD_long);
  private static final MethodTypeDesc MT_JJ_BA = MethodTypeDesc.of(CD_BA, CD_long, CD_long);
  private static final MethodTypeDesc MT_O_J = MethodTypeDesc.of(CD_long, CD_Object);
  private static final MethodTypeDesc MT_O_BA = MethodTypeDesc.of(CD_BA, CD_Object);
  private static final MethodTypeDesc MT_OJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long);
  private static final MethodTypeDesc MT_OJ_BA = MethodTypeDesc.of(CD_BA, CD_Object, CD_long);
  private static final MethodTypeDesc MT_OJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long);
  private static final MethodTypeDesc MT_OJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long);
  private static final MethodTypeDesc MT_OJJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_long);
  private static final MethodTypeDesc MT_OJOJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_Object, CD_long, CD_long);
  private static final MethodTypeDesc MT_OJOJJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_Object, CD_long, CD_long);

  private static final java.util.Set<String> BYTEARRAY_FAMILY = java.util.Set.of(
      "newByteArray#",
      "newPinnedByteArray#",
      "newAlignedPinnedByteArray#",
      "isMutableByteArrayPinned#",
      "isByteArrayPinned#",
      "isByteArrayWeaklyPinned#",
      "isMutableByteArrayWeaklyPinned#",
      "shrinkMutableByteArray#",
      "resizeMutableByteArray#",
      "unsafeFreezeByteArray#",
      "unsafeThawByteArray#",
      "sizeofByteArray#",
      "sizeofMutableByteArray#",
      "getSizeofMutableByteArray#",
      "indexCharArray#",
      "indexWideCharArray#",
      "indexIntArray#",
      "indexWordArray#",
      "indexFloatArray#",
      "indexDoubleArray#",
      "indexInt8Array#",
      "indexWord8Array#",
      "indexInt16Array#",
      "indexWord16Array#",
      "indexInt32Array#",
      "indexWord32Array#",
      "indexInt64Array#",
      "indexWord64Array#",
      "indexWord8ArrayAsChar#",
      "indexWord8ArrayAsWideChar#",
      "indexWord8ArrayAsInt#",
      "indexWord8ArrayAsWord#",
      "indexWord8ArrayAsFloat#",
      "indexWord8ArrayAsDouble#",
      "indexWord8ArrayAsInt16#",
      "indexWord8ArrayAsWord16#",
      "indexWord8ArrayAsInt32#",
      "indexWord8ArrayAsWord32#",
      "indexWord8ArrayAsInt64#",
      "indexWord8ArrayAsWord64#",
      "readCharArray#",
      "readWideCharArray#",
      "readIntArray#",
      "readWordArray#",
      "readFloatArray#",
      "readDoubleArray#",
      "readInt8Array#",
      "readWord8Array#",
      "readInt16Array#",
      "readWord16Array#",
      "readInt32Array#",
      "readWord32Array#",
      "readInt64Array#",
      "readWord64Array#",
      "readWord8ArrayAsChar#",
      "readWord8ArrayAsWideChar#",
      "readWord8ArrayAsInt#",
      "readWord8ArrayAsWord#",
      "readWord8ArrayAsFloat#",
      "readWord8ArrayAsDouble#",
      "readWord8ArrayAsInt16#",
      "readWord8ArrayAsWord16#",
      "readWord8ArrayAsInt32#",
      "readWord8ArrayAsWord32#",
      "readWord8ArrayAsInt64#",
      "readWord8ArrayAsWord64#",
      "writeCharArray#",
      "writeWideCharArray#",
      "writeIntArray#",
      "writeWordArray#",
      "writeFloatArray#",
      "writeDoubleArray#",
      "writeInt8Array#",
      "writeWord8Array#",
      "writeInt16Array#",
      "writeWord16Array#",
      "writeInt32Array#",
      "writeWord32Array#",
      "writeInt64Array#",
      "writeWord64Array#",
      "writeWord8ArrayAsChar#",
      "writeWord8ArrayAsWideChar#",
      "writeWord8ArrayAsInt#",
      "writeWord8ArrayAsWord#",
      "writeWord8ArrayAsFloat#",
      "writeWord8ArrayAsDouble#",
      "writeWord8ArrayAsInt16#",
      "writeWord8ArrayAsWord16#",
      "writeWord8ArrayAsInt32#",
      "writeWord8ArrayAsWord32#",
      "writeWord8ArrayAsInt64#",
      "writeWord8ArrayAsWord64#",
      "compareByteArrays#",
      "copyByteArray#",
      "copyMutableByteArray#",
      "copyMutableByteArrayNonOverlapping#",
      "setByteArray#"
  );

  public static boolean isByteArrayFamily(String name) {
    return BYTEARRAY_FAMILY.contains(name);
  }

  private static void registerByteArrayFamily() {
    SPECS.put("newByteArray#", new Spec(2, 2,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        (cb, a, r) -> {
          cb.lload(a[0]);

          cb.invokestatic(CD_BA_OPS, "newByteArray", MT_J_BA);
          cb.astore(r[0]);
        }));
    SPECS.put("newPinnedByteArray#", new Spec(2, 2,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        (cb, a, r) -> {
          cb.lload(a[0]);

          cb.invokestatic(CD_BA_OPS, "newPinnedByteArray", MT_J_BA);
          cb.astore(r[0]);
        }));
    SPECS.put("newAlignedPinnedByteArray#", new Spec(3, 2,
        List.of(Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        (cb, a, r) -> {
          cb.lload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "newAlignedPinnedByteArray", MT_JJ_BA);
          cb.astore(r[0]);
        }));
    SPECS.put("isMutableByteArrayPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "isPinned", MT_O_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("isByteArrayPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "isPinned", MT_O_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("isByteArrayWeaklyPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "isWeaklyPinned", MT_O_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("isMutableByteArrayWeaklyPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "isWeaklyPinned", MT_O_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("shrinkMutableByteArray#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "shrink", MT_OJ_V);
        }));
    SPECS.put("resizeMutableByteArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "resize", MT_OJ_BA);
          cb.astore(r[0]);
        }));
    SPECS.put("unsafeFreezeByteArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "freeze", MT_O_BA);
          cb.astore(r[0]);
        }));
    SPECS.put("unsafeThawByteArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "thaw", MT_O_BA);
          cb.astore(r[0]);
        }));
    SPECS.put("sizeofByteArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "sizeof", MT_O_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("sizeofMutableByteArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "sizeof", MT_O_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("getSizeofMutableByteArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);

          cb.invokestatic(CD_BA_OPS, "sizeof", MT_O_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexCharArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWideCharArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWideChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexIntArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWordArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexFloatArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.FLOAT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexFloatBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexDoubleArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.DOUBLE),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexDoubleBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexInt8Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT8),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt8", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD8),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord8", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexInt16Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord16Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexInt32Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord32Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexInt64Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord64Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsChar#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsWideChar#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWideChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsInt#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsWord#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsFloat#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.FLOAT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asFloatBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsDouble#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.DOUBLE),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asDoubleBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsInt16#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsWord16#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsInt32#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsWord32#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsInt64#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("indexWord8ArrayAsWord64#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readCharArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWideCharArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWideChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readIntArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWordArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readFloatArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexFloatBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readDoubleArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.DOUBLE),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexDoubleBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readInt8Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT8),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt8", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD8),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord8", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readInt16Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord16Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readInt32Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord32Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readInt64Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexInt64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord64Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "indexWord64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsChar#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsWideChar#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWideChar", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsInt#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsWord#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsFloat#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asFloatBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsDouble#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.DOUBLE),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asDoubleBits", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsInt16#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsWord16#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD16),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord16", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsInt32#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsWord32#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord32", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsInt64#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asInt64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("readWord8ArrayAsWord64#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD64),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_BA_OPS, "asWord64", MT_OJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("writeCharArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeChar", MT_OJJ_V);
        }));
    SPECS.put("writeWideCharArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeWideChar", MT_OJJ_V);
        }));
    SPECS.put("writeIntArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeInt", MT_OJJ_V);
        }));
    SPECS.put("writeWordArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeWord", MT_OJJ_V);
        }));
    SPECS.put("writeFloatArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeFloatBits", MT_OJJ_V);
        }));
    SPECS.put("writeDoubleArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.DOUBLE, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeDoubleBits", MT_OJJ_V);
        }));
    SPECS.put("writeInt8Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT8, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeInt8", MT_OJJ_V);
        }));
    SPECS.put("writeWord8Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD8, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeWord8", MT_OJJ_V);
        }));
    SPECS.put("writeInt16Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT16, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeInt16", MT_OJJ_V);
        }));
    SPECS.put("writeWord16Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD16, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeWord16", MT_OJJ_V);
        }));
    SPECS.put("writeInt32Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeInt32", MT_OJJ_V);
        }));
    SPECS.put("writeWord32Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeWord32", MT_OJJ_V);
        }));
    SPECS.put("writeInt64Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeInt64", MT_OJJ_V);
        }));
    SPECS.put("writeWord64Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD64, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeWord64", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsChar#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsChar", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsWideChar#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsWideChar", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsInt#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsInt", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsWord#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsWord", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsFloat#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsFloatBits", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsDouble#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.DOUBLE, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsDoubleBits", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsInt16#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT16, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsInt16", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsWord16#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD16, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsWord16", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsInt32#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsInt32", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsWord32#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsWord32", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsInt64#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsInt64", MT_OJJ_V);
        }));
    SPECS.put("writeWord8ArrayAsWord64#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD64, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);

          cb.invokestatic(CD_BA_OPS, "writeAsWord64", MT_OJJ_V);
        }));
    SPECS.put("compareByteArrays#", new Spec(5, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT), List.of(Rep.INT),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.aload(a[2]);
          cb.lload(a[3]);
          cb.lload(a[4]);

          cb.invokestatic(CD_BA_OPS, "compare", MT_OJOJJ_J);
          cb.lstore(r[0]);
        }));
    SPECS.put("copyByteArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.aload(a[2]);
          cb.lload(a[3]);
          cb.lload(a[4]);

          cb.invokestatic(CD_BA_OPS, "copy", MT_OJOJJ_V);
        }));
    SPECS.put("copyMutableByteArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.aload(a[2]);
          cb.lload(a[3]);
          cb.lload(a[4]);

          cb.invokestatic(CD_BA_OPS, "copy", MT_OJOJJ_V);
        }));
    SPECS.put("copyMutableByteArrayNonOverlapping#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.aload(a[2]);
          cb.lload(a[3]);
          cb.lload(a[4]);

          cb.invokestatic(CD_BA_OPS, "copy", MT_OJOJJ_V);
        }));
    SPECS.put("setByteArray#", new Spec(5, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.lload(a[1]);
          cb.lload(a[2]);
          cb.lload(a[3]);

          cb.invokestatic(CD_BA_OPS, "set", MT_OJJJ_V);
        }));
  }

  /**
   * W1.11 MutVar-family Spec rows. Call shapes match {@code table.jsonl}
   * under {@code stg_call_arity} (no result-function saturation for this
   * family). Blocking is not used; RC-2 RETURN_POINT is not required.
   */
  private static void registerMutVarFamily() {
    // newMutVar#: a → State# → (# State#, MutVar# #)
    SPECS.put("newMutVar#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), (cb, a, r) -> {
          cb.new_(CD_MUTVAR);
          cb.dup();
          cb.aload(a[0]);
          cb.invokespecial(CD_MUTVAR, "<init>", MT_MUTVAR_INIT);
          cb.astore(r[0]);
        }));

    // readMutVar#: MutVar# → State# → (# State#, a #)
    SPECS.put("readMutVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), (cb, a, r) -> {
          cb.aload(a[0]);
          cb.checkcast(CD_MUTVAR);
          cb.invokevirtual(CD_MUTVAR, "read", MT_MUTVAR_READ);
          cb.astore(r[0]);
        }));

    // writeMutVar#: MutVar# → a → State# → State#
    SPECS.put("writeMutVar#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID), (cb, a, r) -> {
          cb.aload(a[0]);
          cb.checkcast(CD_MUTVAR);
          cb.aload(a[1]);
          cb.invokevirtual(CD_MUTVAR, "write", MT_MUTVAR_WRITE);
        }));

    // casMutVar#: mv → old → new → State# → (# State#, Int#, a #)
    // GHC: 0# = swapped, 1# = no swap; result a is final cell value.
    SPECS.put("casMutVar#", new Spec(4, 3,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED), (cb, a, r) -> {
          Label ok = cb.newLabel();
          Label done = cb.newLabel();
          cb.aload(a[0]);
          cb.checkcast(CD_MUTVAR);
          cb.aload(a[1]);
          cb.aload(a[2]);
          cb.invokevirtual(CD_MUTVAR, "compareAndExchange", MT_MUTVAR_CAX);
          // stack: prev
          cb.dup(); // prev, prev
          cb.aload(a[1]); // prev, prev, expect
          cb.if_acmpeq(ok);
          // fail: flag=1, result=prev
          cb.lconst_1();
          cb.lstore(r[0]);
          cb.astore(r[1]);
          cb.goto_(done);
          cb.labelBinding(ok);
          // success: flag=0, result=update (final cell value)
          cb.pop(); // drop prev
          cb.lconst_0();
          cb.lstore(r[0]);
          cb.aload(a[2]);
          cb.astore(r[1]);
          cb.labelBinding(done);
        }));

    // reallyUnsafePtrEquality#: a → b → Int#  (sameMutVar# desugars here)
    SPECS.put("reallyUnsafePtrEquality#", new Spec(2, 1,
        List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.INT), (cb, a, r) -> {
          Label yes = cb.newLabel();
          Label done = cb.newLabel();
          cb.aload(a[0]);
          cb.aload(a[1]);
          cb.if_acmpeq(yes);
          cb.lconst_0();
          cb.goto_(done);
          cb.labelBinding(yes);
          cb.lconst_1();
          cb.labelBinding(done);
          cb.lstore(r[0]);
        }));
  }

  /**
   * W1.17 MVar-family Spec rows. Call shapes match {@code table.jsonl} under
   * {@code stg_call_arity}. Blocking {@code takeMVar#}/{@code putMVar#}/
   * {@code readMVar#} are Codegen-owned ({@code Codegen.emitMVarBlocking}:
   * return frame + ContinueResume, MV17-1 / RC-2 / INV-STACK-003). Spec emitters
   * for those three refuse (MF17-4) so inventory cannot emit a frameless BLOCK.
   */
  private static void registerMVarFamily() {
    // newMVar#: State# → (# State#, MVar# #) — creates EMPTY
    SPECS.put("newMVar#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), (cb, a, r) -> {
          cb.new_(CD_MVAR);
          cb.dup();
          cb.invokespecial(CD_MVAR, "<init>", MT_MVAR_INIT);
          cb.astore(r[0]);
        }));

    Emitter mvarBlockingOwned = (cb, a, r) -> {
      throw new IllegalStateException("blocking MVar primop must be emitted by Codegen");
    };

    // takeMVar#: MVar# → State# → (# State#, a #)
    SPECS.put("takeMVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), mvarBlockingOwned));

    // putMVar#: MVar# → a → State# → State#
    SPECS.put("putMVar#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID), mvarBlockingOwned));

    // readMVar#: MVar# → State# → (# State#, a #)
    SPECS.put("readMVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), mvarBlockingOwned));

    // tryTakeMVar#: MVar# → State# → (# State#, Int#, a #)
    SPECS.put("tryTakeMVar#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.LIFTED), (cb, a, r) -> {
          emitMVarTry(cb, a[0], "tryTake", r[0], r[1], /*hasValue*/ true);
        }));

    // tryPutMVar#: MVar# → a → State# → (# State#, Int# #)
    SPECS.put("tryPutMVar#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT), (cb, a, r) -> {
          // value → f.r[1]
          cb.aload(1);
          cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
          cb.iconst_1();
          cb.aload(a[1]);
          cb.aastore();
          cb.aload(a[0]);
          cb.checkcast(CD_MVAR);
          cb.aload(1);
          cb.invokevirtual(CD_MVAR, "tryPut", MT_MVAR_FIBER_I);
          cb.pop(); // CONTINUE
          cb.aload(1);
          cb.getfield(CD_FIBER, "w", CD_long.arrayType());
          cb.iconst_0();
          cb.laload();
          cb.lstore(r[0]);
        }));

    // tryReadMVar#: MVar# → State# → (# State#, Int#, a #)  (MR-9)
    SPECS.put("tryReadMVar#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.LIFTED), (cb, a, r) -> {
          emitMVarTry(cb, a[0], "tryRead", r[0], r[1], true);
        }));

    // isEmptyMVar#: MVar# → State# → (# State#, Int# #) — 1# empty, 0# full
    SPECS.put("isEmptyMVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT), (cb, a, r) -> {
          Label empty = cb.newLabel();
          Label done = cb.newLabel();
          cb.aload(a[0]);
          cb.checkcast(CD_MVAR);
          cb.invokevirtual(CD_MVAR, "isEmpty", MethodTypeDesc.ofDescriptor("()Z"));
          cb.ifne(empty);
          cb.lconst_0();
          cb.goto_(done);
          cb.labelBinding(empty);
          cb.lconst_1();
          cb.labelBinding(done);
          cb.lstore(r[0]);
        }));
  }

  private static void emitMVarTry(
      CodeBuilder cb, int mvarSlot, String method, int flagSlot, int valueSlot, boolean hasValue) {
    cb.aload(mvarSlot);
    cb.checkcast(CD_MVAR);
    cb.aload(1);
    cb.invokevirtual(CD_MVAR, method, MT_MVAR_FIBER_I);
    cb.pop();
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.laload();
    cb.lstore(flagSlot);
    if (hasValue) {
      cb.aload(1);
      cb.getfield(CD_FIBER, "r", CD_OBJECT_ARR);
      cb.iconst_0();
      cb.aaload();
      cb.astore(valueSlot);
    }
  }

  /**
   * W1.4 STM-family Spec rows. {@code atomically#}/{@code retry#}/
   * {@code catchRetry#} are Codegen-owned control effects; TVar ops are
   * MutVar-like emitters against {@link ghcjvm.rts.Stm} / {@link ghcjvm.rts.Fiber#currentTxn}.
   * {@code catchRetry#} is Spec'd saturated (3,2) per {@code stg_call_arity}.
   */
  private static void registerStmFamily() {
    Emitter stmOwned = (cb, a, r) -> {
      throw new IllegalStateException("STM control primop must be emitted by Codegen");
    };
    SPECS.put("atomically#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), stmOwned));
    SPECS.put("retry#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), stmOwned));
    SPECS.put("catchRetry#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), stmOwned));

    SPECS.put("newTVar#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), (cb, a, r) -> {
          cb.aload(a[0]);
          cb.invokestatic(CD_STM, "newTVar", MT_STM_NEW_TVAR);
          cb.astore(r[0]);
        }));

    SPECS.put("readTVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), (cb, a, r) -> {
          cb.aload(1);
          cb.aload(a[0]);
          cb.checkcast(CD_TVAR);
          cb.invokestatic(CD_STM, "readTVar", MT_STM_READ_TVAR);
          cb.astore(r[0]);
        }));

    SPECS.put("writeTVar#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID), (cb, a, r) -> {
          cb.aload(1);
          cb.aload(a[0]);
          cb.checkcast(CD_TVAR);
          cb.aload(a[1]);
          cb.invokestatic(CD_STM, "writeTVar", MT_STM_WRITE_TVAR);
        }));

    SPECS.put("readTVarIO#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), (cb, a, r) -> {
          cb.aload(a[0]);
          cb.checkcast(CD_TVAR);
          cb.invokestatic(CD_STM, "readTVarIO", MT_STM_READ_TVAR_IO);
          cb.astore(r[0]);
        }));
  }

  /**
   * HELLO dataToTag family: {@code dataToTagSmall#} / {@code dataToTagLarge#}
   * ({@code a_levpoly -> Int#}, saturated shape (1, 1)). The representative
   * Spec arg is {@link Rep#LIFTED}; the position is rep-polymorphic
   * ({@link #argRepPoly}). Both return the zero-indexed constructor tag.
   * Lowering is Codegen-owned (ENTER the argument, read {@code info.tag - 1}),
   * so the Spec emitters throw.
   */
  private static void registerDataToTagFamily() {
    Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("dataToTag primop must be emitted by Codegen");
    };
    SPECS.put("dataToTagSmall#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.INT), codegenOwned));
    SPECS.put("dataToTagLarge#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.INT), codegenOwned));
  }

  /**
   * HELLO {@code noDuplicate#} ({@code State# s -> State# s}, saturated shape
   * (1, 1)): both positions are zero-width, so the ordinary lane ABI applies
   * with an empty emitter body (no Codegen-owned dispatch). This is exactly
   * the native {@code stg_noDuplicatezh} single-capability fast path: with
   * {@code n_capabilities == 1} native returns immediately without touching
   * the stack, pushing no frame and calling no RTS function (rts/PrimOps.cmm,
   * pinned GHC 9.14). The sequencing barrier itself is preserved by the
   * ordered bytecode (the primop application stays in program order); the
   * multi-capability suspension ({@code threadPaused}, which can park the
   * thread when two threads that both executed {@code noDuplicate#} evaluate
   * overlapping thunks) has no counterpart in this lowering and is deferred
   * to the concurrency goals (target defined here).
   */
  private static void registerNoDuplicateFamily() {
    SPECS.put("noDuplicate#", new Spec(1, 1,
        List.of(Rep.VOID), List.of(Rep.VOID), (cb, a, r) -> {
          // Zero-width in and out: the slot arrays are empty and there is
          // nothing to move. The barrier is the ordered application itself.
        }));
  }

  /**
   * TAGTOENUM-CODE TC-3: {@code tagToEnum#} ({@code Int# -> a}, saturated
   * shape (1, 1)). The argument is the zero-indexed tag; the single result
   * carries representative {@link Rep#LIFTED} for the table's bare {@code a}
   * ({@link #resultRepPoly}, so admission checks non-void only): every
   * producer-written site is the lifted enumeration value (ADR 0017 D2),
   * and caller/callee consistency still refuses a wrong-lane consumer.
   * Lowering is Codegen-owned (resolve {@code result_tycon} through the
   * {@code tycons}/{@code constructors} tables, bounds-check, jump-table to
   * the constructor with {@code tag == t+1}, raise on out-of-range), so the
   * Spec emitter throws.
   */
  private static void registerTagToEnumFamily() {
    Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("tagToEnum# primop must be emitted by Codegen");
    };
    SPECS.put("tagToEnum#", new Spec(1, 1,
        List.of(Rep.INT), List.of(Rep.LIFTED), codegenOwned));
  }
}
