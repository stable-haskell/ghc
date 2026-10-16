// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import java.lang.classfile.CodeBuilder;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.Objects;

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
 *
 * <p>SPEC-GEN S2b (R2): the emitters live in one Java class per family
 * ({@link PrimopFamilySpi}); this file keeps the {@code Spec} record, the
 * shapes (name/arity/reps), the lookup API and the digest.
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

  /* Spec inventory history. W1.10 extended the inventory with the exception
   * family (reference lanes + State# void positions). W1.14 is the governor
   * Spec-union of W1.13 (Array+ByteArray) with W1.11 MutVar / pointer-identity
   * rows. W1.17 adds the MVar family (8 rows); W1.4 adds the STM corpus
   * surface (7 rows).
   *
   * D1 (SG4-4, D6): the SPEC_ABI / SPEC_INVENTORY_DIGEST source pins are
   * retired. The inventory is additive now: removed/reshaped rows are the
   * baseline guard's verdict (tests/primops/test_spec_baseline_guard.py),
   * and the review-tag hash pin lives in the freeze test (D12).
   * inventoryDigest() below stays as the live-digest computation.
   */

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
   * {@code StmOrElse}). {@code check#} stays refused.
   */
  private static final java.util.Set<String> STM_FAMILY = java.util.Set.of(
      "atomically#",
      "retry#",
      "catchRetry#",
      "catchSTM#",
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
      case "killThread#" -> false; // concrete LIFTED exception / VOID
      case "newArray#", "newSmallArray#" -> i == 1; // a_levpoly init
      case "writeArray#", "writeSmallArray#" -> i == 2; // a_levpoly value
      case "casArray#", "casSmallArray#" -> i == 2 || i == 3; // old/new
      case "newMutVar#" -> i == 0; // a_levpoly
      case "readMutVar#" -> false; // MutVar# is UNLIFTED
      case "writeMutVar#" -> i == 1; // a_levpoly
      case "casMutVar#" -> i == 1 || i == 2; // old/new a_levpoly
      case "atomicSwapMutVar#" -> i == 1; // a_levpoly value
      case "reallyUnsafePtrEquality#" -> true; // a_levpoly, b_levpoly
      case "putMVar#", "tryPutMVar#" -> i == 1; // a_levpoly
      case "takeMVar#", "tryTakeMVar#", "readMVar#", "tryReadMVar#", "isEmptyMVar#", "newMVar#" -> false;
      case "atomically#" -> false;
      case "retry#" -> false;
      case "catchRetry#" -> false;
      case "catchSTM#" -> false; // concrete LIFTED closures + VOID (catchRetry# precedent)
      case "newTVar#" -> i == 0; // a_levpoly
      case "readTVar#", "readTVarIO#" -> false;
      case "writeTVar#" -> i == 1; // a_levpoly
      case "dataToTagSmall#", "dataToTagLarge#" -> i == 0; // a_levpoly
      case "makeStableName#" -> i == 0; // a_levpoly
      case "stableNameToInt#" -> false; // concrete StableName#
      case "touch#" -> i == 0; // a_levpoly
      case "makeStablePtr#" -> i == 0; // a_levpoly payload, never entered
      case "mkWeak#", "mkWeakNoFinalizer#" -> i == 0 || i == 1; // k/v levpoly
      case "keepAlive#" -> i == 0; // a_levpoly
      // Bare `a` is lifted-kind (pinned alphaTyVarSpec), never
      // levpoly: exact LIFTED, deliberately NOT argRepPoly. (touch# is
      // genuinely a_levpoly; these rows only resemble it.)
      case "getCurrentCCS#" -> false; // bare-a dummy, never forced
      case "getCCSOf#" -> false; // bare-a object, never forced (Goal 0024 P5)
      case "prefetchValue0#", "prefetchValue1#", "prefetchValue2#", "prefetchValue3#" -> false; // bare a
      // annotateStack# arg0 is ordinary lifted b (pinned betaTyVarSpec):
      // exact LIFTED, deliberately NOT argRepPoly (no WORD/VEC/UNLIFTED).
      default -> false;
    };
  }

  /**
   * Rep-polymorphic result position. Void vs non-void still enforced.
   */
  public static boolean resultRepPoly(String name, int i) {
    return switch (name) {
      case "raise#" -> i == 0;
      case "raiseUnderflow#", "raiseOverflow#", "raiseDivZero#" -> i == 0;
      case "raiseIO#" -> i == 1;
      case "catch#" -> i == 1;
      case "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#" -> i == 1;
      case "readArray#", "readSmallArray#" -> i == 1; // a_levpoly
      case "casArray#", "casSmallArray#" -> i == 2; // a_levpoly witness
      case "indexArray#", "indexSmallArray#" -> i == 0; // a_levpoly
      case "readMutVar#" -> i == 1; // a_levpoly
      case "casMutVar#" -> i == 2; // a_levpoly witness
      case "atomicSwapMutVar#" -> i == 1; // a_levpoly old
      // Bare `a`/`c` witnesses are lifted-kind (pinned
      // alpha/gammaTyVarSpec), never polymorphic.
      case "atomicModifyMutVar2#", "atomicModifyMutVar_#" -> false; // a/c witness
      case "takeMVar#", "readMVar#" -> i == 1; // a_levpoly
      case "tryTakeMVar#", "tryReadMVar#" -> i == 2; // a_levpoly
      case "atomically#" -> i == 1;
      case "retry#" -> i == 1;
      case "catchRetry#" -> i == 1;
      case "catchSTM#" -> i == 1; // a_levpoly (catchRetry# precedent)
      case "readTVar#", "readTVarIO#" -> i == 1;
      case "tagToEnum#" -> false; // bare `a` is lifted-kind, never poly
      case "keepAlive#" -> i == 0; // b_reppoly (representative LIFTED; Admission narrows to LIFTED)
      case "deRefWeak#" -> i == 2; // a_levpoly value
      // Bare `a` is lifted-kind (pinned alphaTyVarSpec), never
      // poly: the old A1 bare-var rule derived res_poly[1]=True and
      // this arm matched it; both are now corrected to the pinned
      // kinds (representative LIFTED; caller/callee consistency still
      // refuses wrong-lane consumers).
      case "clearCCS#" -> false;
      case "deRefStablePtr#" -> i == 1; // a_levpoly payload, never entered
      case "annotateStack#" -> i == 1; // a_reppoly value (catch# precedent)
      // Goal 0028: addrToAny# `Addr# -> (# a_levpoly #)` is boxed
      // levity-only (representative BOXED; Admission narrows the
      // result to LIFTED/UNLIFTED/BOXED, rejecting Addr/vector/
      // numeric lanes).
      case "addrToAny#" -> i == 0; // a_levpoly, boxed-only narrowing
      default -> false;
    };
  }

  /**
   * Control-effect primops: emitter / Codegen returns an Abi status and must
   * not fall through to ordinary result delivery.
   */
  public static boolean isControlEffect(String name) {
    return switch (name) {
      case "raise#", "raiseIO#", "catch#", "keepAlive#",
          "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#",
          "atomically#", "retry#", "catchRetry#", "catchSTM#",
          "raiseUnderflow#", "raiseOverflow#", "raiseDivZero#",
          "annotateStack#", // row 713: handler enters the action, Abi-status return
          "prompt#", "control0#", // control delimiters: handlers return Abi status
          "clearCCS#", // Goal 0024 P5: transparent-apply handler
          "killThread#" -> true; // self-kill returns RAISE (ThreadFamily.controlEffects)
      default -> false;
    };
  }

  private static final Map<String, Spec> SPECS = new HashMap<>();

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

  /**
   * Look up the owning family's emitter, failing fast on a missing name so a
   * shape/emitter skew breaks {@code Primops} initialisation loudly.
   */
  private static Emitter need(Map<String, Emitter> e, String name) {
    Emitter out = e.get(name);
    if (out == null) {
      throw new IllegalStateException("missing emitter for " + name);
    }
    return out;
  }

  private static void binarySpec(Map<String, Emitter> e, String name, Rep t) {
    SPECS.put(name, new Spec(2, 1, List.of(t, t), List.of(t), need(e, name)));
  }

  private static void unarySpec(Map<String, Emitter> e, String name, Rep t) {
    unarySpec(e, name, t, t);
  }

  private static void unarySpec(Map<String, Emitter> e, String name, Rep in, Rep out) {
    SPECS.put(name, new Spec(1, 1, List.of(in), List.of(out), need(e, name)));
  }

  /** Shift: the count is {@code Int#}; the JVM takes an int. */
  private static void shiftSpec(Map<String, Emitter> e, String name, Rep value) {
    SPECS.put(name, new Spec(2, 1, List.of(value, Rep.INT), List.of(value), need(e, name)));
  }

  /** A comparison yielding Int# 1 or 0. */
  private static void compareSpec(Map<String, Emitter> e, String name, Rep arg) {
    SPECS.put(name, new Spec(2, 1, List.of(arg, arg), List.of(Rep.INT), need(e, name)));
  }

  private static void doubleBinarySpec(Map<String, Emitter> e, String name) {
    SPECS.put(name, new Spec(2, 1,
        List.of(Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, name)));
  }

  private static void floatBinarySpec(Map<String, Emitter> e, String name) {
    SPECS.put(name, new Spec(2, 1,
        List.of(Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT), need(e, name)));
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
   * One width of the sized integer {@code Spec} shapes, named as GHC 9.14
   * names them. Mirrors {@code SizedFamily} (which owns the emitters);
   * {@link #need} fails fast if the two skew.
   */
  private static void sizedSpecs(Map<String, Emitter> e, int bits, boolean signed) {
    String base = signed ? "Int" : "Word";
    String type = base + bits;
    String lower = signed ? "int" : "word";
    Rep t = sizedRep(bits, signed);
    Rep other = sizedRep(bits, !signed);
    Rep wide = signed ? Rep.INT : Rep.WORD;
    binarySpec(e, "plus" + type + "#", t);
    binarySpec(e, "sub" + type + "#", t);
    binarySpec(e, "times" + type + "#", t);
    if (signed) {
      binarySpec(e, "quot" + type + "#", t);
      binarySpec(e, "rem" + type + "#", t);
      unarySpec(e, "negate" + type + "#", t);
    } else if (bits == 64) {
      binarySpec(e, "quotWord64#", t);
      binarySpec(e, "remWord64#", t);
    } else {
      // Zero-extended operands are non-negative, so signed division is exact.
      binarySpec(e, "quot" + type + "#", t);
      binarySpec(e, "rem" + type + "#", t);
    }
    // Goal 0024 BASE L5+S2: narrow simultaneous quotRem (8/16/32-bit, mirrors the family).
    if (bits < 64) {
      SPECS.put("quotRem" + type + "#", new Spec(2, 2,
          List.of(t, t), List.of(t, t), need(e, "quotRem" + type + "#")));
    }
    if (bits == 64) {
      String prefix = signed ? "uncheckedIShift" : "uncheckedShift";
      shiftSpec(e, prefix + "L64#", t);
      shiftSpec(e, prefix + "RL64#", t);
      if (signed) {
        shiftSpec(e, prefix + "RA64#", t);
      } else {
        binarySpec(e, "and64#", t);
        binarySpec(e, "or64#", t);
        binarySpec(e, "xor64#", t);
        unarySpec(e, "not64#", t);
      }
    } else if (signed) {
      shiftSpec(e, "uncheckedShiftL" + type + "#", t);
      shiftSpec(e, "uncheckedShiftRA" + type + "#", t);
      // A logical shift sees the N-bit pattern: zero-extend, shift, sign-extend.
      SPECS.put("uncheckedShiftRL" + type + "#", new Spec(2, 1,
          List.of(t, Rep.INT), List.of(t), need(e, "uncheckedShiftRL" + type + "#")));
    } else {
      shiftSpec(e, "uncheckedShiftL" + type + "#", t);
      shiftSpec(e, "uncheckedShiftRL" + type + "#", t);
      binarySpec(e, "and" + type + "#", t);
      binarySpec(e, "or" + type + "#", t);
      binarySpec(e, "xor" + type + "#", t);
      unarySpec(e, "not" + type + "#", t);
    }
    // Canonical IntN# order as signed longs, and so do zero-extended WordN# below 64 bits.
    compareSpec(e, "eq" + type + "#", t);
    compareSpec(e, "ne" + type + "#", t);
    compareSpec(e, "lt" + type + "#", t);
    compareSpec(e, "le" + type + "#", t);
    compareSpec(e, "gt" + type + "#", t);
    compareSpec(e, "ge" + type + "#", t);
    unarySpec(e, lower + "To" + type + "#", wide, t);
    unarySpec(e, lower + bits + "To" + base + "#", t, wide);
    unarySpec(e, lower + bits + "To" + (signed ? "Word" : "Int") + bits + "#", t, other);
    if (bits < 64) {
      // GHC / W0.5: narrowNInt# :: Int# -> Int# (and Word# -> Word#); result stays wide.
      unarySpec(e, "narrow" + bits + base + "#", wide, wide);
    }
  }

  static {
    Map<String, Emitter> intEmitters = new IntFamily().emitters();
    Map<String, Emitter> wordEmitters = new WordFamily().emitters();
    Map<String, Emitter> charEmitters = new CharFamily().emitters();
    Map<String, Emitter> doubleEmitters = new DoubleFamily().emitters();
    Map<String, Emitter> floatEmitters = new FloatFamily().emitters();
    Map<String, Emitter> sizedEmitters = new SizedFamily().emitters();
    Map<String, Emitter> wordArithmeticEmitters = new WordArithmeticFamily().emitters();
    Map<String, Emitter> wordQuotRem2Emitters = new WordQuotRem2Family().emitters();
    // Int#
    binarySpec(intEmitters, "+#", Rep.INT);
    binarySpec(intEmitters, "-#", Rep.INT);
    binarySpec(intEmitters, "*#", Rep.INT);
    binarySpec(intEmitters, "quotInt#", Rep.INT);
    binarySpec(intEmitters, "remInt#", Rep.INT);
    binarySpec(intEmitters, "andI#", Rep.INT);
    binarySpec(intEmitters, "orI#", Rep.INT);
    binarySpec(intEmitters, "xorI#", Rep.INT);
    unarySpec(intEmitters, "negateInt#", Rep.INT);
    unarySpec(intEmitters, "notI#", Rep.INT);
    shiftSpec(intEmitters, "uncheckedIShiftL#", Rep.INT);
    shiftSpec(intEmitters, "uncheckedIShiftRA#", Rep.INT);
    shiftSpec(intEmitters, "uncheckedIShiftRL#", Rep.INT);
    compareSpec(intEmitters, "==#", Rep.INT);
    compareSpec(intEmitters, "/=#", Rep.INT);
    compareSpec(intEmitters, "<#", Rep.INT);
    compareSpec(intEmitters, "<=#", Rep.INT);
    compareSpec(intEmitters, ">#", Rep.INT);
    compareSpec(intEmitters, ">=#", Rep.INT);
    SPECS.put("quotRemInt#", new Spec(2, 2, List.of(Rep.INT, Rep.INT), List.of(Rep.INT, Rep.INT), need(intEmitters, "quotRemInt#")));
    // Goal 0024 BASE L5: SIGNED OVERFLOW as a second INT result.
    SPECS.put("addIntC#", new Spec(2, 2, List.of(Rep.INT, Rep.INT), List.of(Rep.INT, Rep.INT), need(intEmitters, "addIntC#")));
    SPECS.put("subIntC#", new Spec(2, 2, List.of(Rep.INT, Rep.INT), List.of(Rep.INT, Rep.INT), need(intEmitters, "subIntC#")));
    // Goal 0024 BASE S2: wide multiply returns (isHighNeeded, high, low), all INT.
    SPECS.put("timesInt2#", new Spec(2, 3, List.of(Rep.INT, Rep.INT), List.of(Rep.INT, Rep.INT, Rep.INT), need(intEmitters, "timesInt2#")));
    // W2-R4 WIDE-MUL: exact sign-extension test satisfies the conservative
    // nonzero-on-possible-overflow vendor contract.
    SPECS.put("mulIntMayOflo#", new Spec(2, 1, List.of(Rep.INT, Rep.INT), List.of(Rep.INT), need(intEmitters, "mulIntMayOflo#")));

    // Word#
    binarySpec(wordEmitters, "plusWord#", Rep.WORD);
    binarySpec(wordEmitters, "minusWord#", Rep.WORD);
    binarySpec(wordEmitters, "timesWord#", Rep.WORD);
    binarySpec(wordEmitters, "quotWord#", Rep.WORD);
    binarySpec(wordEmitters, "remWord#", Rep.WORD);
    binarySpec(wordEmitters, "and#", Rep.WORD);
    binarySpec(wordEmitters, "or#", Rep.WORD);
    binarySpec(wordEmitters, "xor#", Rep.WORD);
    unarySpec(wordEmitters, "not#", Rep.WORD);
    shiftSpec(wordEmitters, "uncheckedShiftL#", Rep.WORD);
    shiftSpec(wordEmitters, "uncheckedShiftRL#", Rep.WORD);
    compareSpec(wordEmitters, "eqWord#", Rep.WORD);
    compareSpec(wordEmitters, "neWord#", Rep.WORD);
    compareSpec(wordEmitters, "ltWord#", Rep.WORD);
    compareSpec(wordEmitters, "leWord#", Rep.WORD);
    compareSpec(wordEmitters, "gtWord#", Rep.WORD);
    compareSpec(wordEmitters, "geWord#", Rep.WORD);
    // Goal 0024 BASE L4: Word bit operations, all WORD->WORD unary.
    unarySpec(wordEmitters, "popCnt8#", Rep.WORD);
    unarySpec(wordEmitters, "popCnt16#", Rep.WORD);
    unarySpec(wordEmitters, "popCnt32#", Rep.WORD);
    unarySpec(wordEmitters, "popCnt#", Rep.WORD);
    unarySpec(wordEmitters, "clz#", Rep.WORD);
    unarySpec(wordEmitters, "ctz#", Rep.WORD);
    unarySpec(wordEmitters, "byteSwap16#", Rep.WORD);
    unarySpec(wordEmitters, "byteSwap32#", Rep.WORD);
    unarySpec(wordEmitters, "byteSwap#", Rep.WORD);
    unarySpec(wordEmitters, "bitReverse#", Rep.WORD);
    // Goal 0024 BASE S2: narrow zero counts, WORD->WORD unary (mirrors WordFamily).
    unarySpec(wordEmitters, "clz8#", Rep.WORD);
    unarySpec(wordEmitters, "clz16#", Rep.WORD);
    unarySpec(wordEmitters, "clz32#", Rep.WORD);
    unarySpec(wordEmitters, "ctz8#", Rep.WORD);
    unarySpec(wordEmitters, "ctz16#", Rep.WORD);
    unarySpec(wordEmitters, "ctz32#", Rep.WORD);
    // Goal 0024 BASE S3: narrow bit-reverse, WORD->WORD unary (mirrors WordFamily).
    unarySpec(wordEmitters, "bitReverse8#", Rep.WORD);
    unarySpec(wordEmitters, "bitReverse16#", Rep.WORD);
    unarySpec(wordEmitters, "bitReverse32#", Rep.WORD);
    // Goal 0024 Word pdep/pext: parallel deposit/extract, WORD,WORD->WORD.
    SPECS.put("pdep#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pdep#")));
    SPECS.put("pext#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pext#")));
    // Goal 0024 narrow pdep/pext: low 8/16/32 bits only, WORD,WORD->WORD.
    SPECS.put("pdep8#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pdep8#")));
    SPECS.put("pdep16#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pdep16#")));
    SPECS.put("pdep32#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pdep32#")));
    SPECS.put("pext8#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pext8#")));
    SPECS.put("pext16#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pext16#")));
    SPECS.put("pext32#", new Spec(2, 1, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), need(wordEmitters, "pext32#")));
    // Goal 0024 Word64 lanes: table-exact Word64# lanes (Word64Ops shard).
    // Physically the same word-lane long as Word# (64-bit machine model).
    unarySpec(wordEmitters, "popCnt64#", Rep.WORD64, Rep.WORD);
    unarySpec(wordEmitters, "clz64#", Rep.WORD64, Rep.WORD);
    unarySpec(wordEmitters, "ctz64#", Rep.WORD64, Rep.WORD);
    unarySpec(wordEmitters, "byteSwap64#", Rep.WORD64);
    unarySpec(wordEmitters, "bitReverse64#", Rep.WORD64);
    SPECS.put("pdep64#", new Spec(2, 1, List.of(Rep.WORD64, Rep.WORD64), List.of(Rep.WORD64), need(wordEmitters, "pdep64#")));
    SPECS.put("pext64#", new Spec(2, 1, List.of(Rep.WORD64, Rep.WORD64), List.of(Rep.WORD64), need(wordEmitters, "pext64#")));
    SPECS.put("quotRemWord#", new Spec(2, 2, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.WORD), need(wordEmitters, "quotRemWord#")));
    // Goal 0024 carry: unsigned Word# add/sub with carry out, plus the wide sum.
    SPECS.put("addWordC#", new Spec(2, 2, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.INT), need(wordArithmeticEmitters, "addWordC#")));
    SPECS.put("subWordC#", new Spec(2, 2, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.INT), need(wordArithmeticEmitters, "subWordC#")));
    SPECS.put("plusWord2#", new Spec(2, 2, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.WORD), need(wordArithmeticEmitters, "plusWord2#")));
    // W2-R4 WIDE-MUL: (# high, low #) unsigned 64x64->128 (vendor order).
    SPECS.put("timesWord2#", new Spec(2, 2, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.WORD), need(wordArithmeticEmitters, "timesWord2#")));
    // Goal 0024 wide-Word: double-word unsigned divide (high, low, divisor).
    SPECS.put("quotRemWord2#", new Spec(3, 2, List.of(Rep.WORD, Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.WORD), need(wordQuotRem2Emitters, "quotRemWord2#")));

    // Conversions and Char#: a Char# is a word-lane code point. `chr#` does not
    // range-check, and GHC orders Char# unsigned (StgToCmm/Prim.hs: MO_U_Lt,
    // MO_U_Le, MO_U_Gt, MO_U_Ge), so a Char# with its top bit set sorts above
    // every code point. Spec uses WORD for Char# (no separate Char Rep yet).
    unarySpec(intEmitters, "int2Word#", Rep.INT, Rep.WORD);
    unarySpec(wordEmitters, "word2Int#", Rep.WORD, Rep.INT);
    unarySpec(intEmitters, "chr#", Rep.INT, Rep.WORD);
    unarySpec(charEmitters, "ord#", Rep.WORD, Rep.INT);
    compareSpec(charEmitters, "eqChar#", Rep.WORD);
    compareSpec(charEmitters, "neChar#", Rep.WORD);
    compareSpec(charEmitters, "ltChar#", Rep.WORD);
    compareSpec(charEmitters, "leChar#", Rep.WORD);
    compareSpec(charEmitters, "gtChar#", Rep.WORD);
    compareSpec(charEmitters, "geChar#", Rep.WORD);

    // Double#. NaN compares false except under /=.
    doubleBinarySpec(doubleEmitters, "+##");
    doubleBinarySpec(doubleEmitters, "-##");
    doubleBinarySpec(doubleEmitters, "*##");
    doubleBinarySpec(doubleEmitters, "/##");
    // Goal 0024 BASE L6: fused ternary add/subtract.
    SPECS.put("fmaddDouble#", new Spec(3, 1,
        List.of(Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE), need(doubleEmitters, "fmaddDouble#")));
    SPECS.put("fmsubDouble#", new Spec(3, 1,
        List.of(Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE), need(doubleEmitters, "fmsubDouble#")));
    // Goal 0024 BASE S2: negated fused ternary (mirrors DoubleFamily).
    SPECS.put("fnmaddDouble#", new Spec(3, 1,
        List.of(Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE), need(doubleEmitters, "fnmaddDouble#")));
    SPECS.put("fnmsubDouble#", new Spec(3, 1,
        List.of(Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE), need(doubleEmitters, "fnmsubDouble#")));
    compareSpec(doubleEmitters, "==##", Rep.DOUBLE);
    compareSpec(doubleEmitters, "/=##", Rep.DOUBLE);
    compareSpec(doubleEmitters, "<##", Rep.DOUBLE);
    compareSpec(doubleEmitters, "<=##", Rep.DOUBLE);
    compareSpec(doubleEmitters, ">##", Rep.DOUBLE);
    compareSpec(doubleEmitters, ">=##", Rep.DOUBLE);
    SPECS.put("negateDouble#", new Spec(1, 1, List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(doubleEmitters, "negateDouble#")));
    SPECS.put("int2Double#", new Spec(1, 1, List.of(Rep.INT), List.of(Rep.DOUBLE), need(intEmitters, "int2Double#")));
    SPECS.put("double2Int#", new Spec(1, 1, List.of(Rep.DOUBLE), List.of(Rep.INT), need(doubleEmitters, "double2Int#")));
    // Math.sqrt is correctly rounded (its specification); fabs clears the sign bit, as C fabs does.
    SPECS.put("sqrtDouble#", new Spec(1, 1, List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(doubleEmitters, "sqrtDouble#")));
    unarySpec(doubleEmitters, "fabsDouble#", Rep.DOUBLE);
    SPECS.put("word2Double#", new Spec(1, 1, List.of(Rep.WORD), List.of(Rep.DOUBLE), need(intEmitters, "word2Double#")));
    unarySpec(doubleEmitters, "castDoubleToWord64#", Rep.DOUBLE, Rep.WORD64);
    unarySpec(doubleEmitters, "castWord64ToDouble#", Rep.WORD64, Rep.DOUBLE);
    // Goal 0024 float-conversions: narrowing conversion.
    SPECS.put("double2Float#", new Spec(1, 1, List.of(Rep.DOUBLE), List.of(Rep.FLOAT), need(doubleEmitters, "double2Float#")));
    // Goal 0024 P2b fpdecode: bit-exact decodes (C1 section (a), FPEXACT-001 zero-sign pin).
    // decodeDouble_2Int# :: Double# -> (# Int#, Word#, Word#, Int# #), (sign, man_high, man_low, exp).
    SPECS.put("decodeDouble_2Int#", new Spec(1, 4, List.of(Rep.DOUBLE),
        List.of(Rep.INT, Rep.WORD, Rep.WORD, Rep.INT), need(doubleEmitters, "decodeDouble_2Int#")));
    // decodeDouble_Int64# :: Double# -> (# Int64#, Int# #), (mantissa, exp).
    SPECS.put("decodeDouble_Int64#", new Spec(1, 2, List.of(Rep.DOUBLE),
        List.of(Rep.INT64, Rep.INT), need(doubleEmitters, "decodeDouble_Int64#")));

    // Float#. NaN compares false except under /=.
    floatBinarySpec(floatEmitters, "plusFloat#");
    floatBinarySpec(floatEmitters, "minusFloat#");
    floatBinarySpec(floatEmitters, "timesFloat#");
    floatBinarySpec(floatEmitters, "divideFloat#");
    // Goal 0024 BASE L6: fused ternary add/subtract.
    SPECS.put("fmaddFloat#", new Spec(3, 1,
        List.of(Rep.FLOAT, Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT), need(floatEmitters, "fmaddFloat#")));
    SPECS.put("fmsubFloat#", new Spec(3, 1,
        List.of(Rep.FLOAT, Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT), need(floatEmitters, "fmsubFloat#")));
    // Goal 0024 BASE S2: negated fused ternary (mirrors FloatFamily).
    SPECS.put("fnmaddFloat#", new Spec(3, 1,
        List.of(Rep.FLOAT, Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT), need(floatEmitters, "fnmaddFloat#")));
    SPECS.put("fnmsubFloat#", new Spec(3, 1,
        List.of(Rep.FLOAT, Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT), need(floatEmitters, "fnmsubFloat#")));
    compareSpec(floatEmitters, "eqFloat#", Rep.FLOAT);
    compareSpec(floatEmitters, "neFloat#", Rep.FLOAT);
    compareSpec(floatEmitters, "ltFloat#", Rep.FLOAT);
    compareSpec(floatEmitters, "leFloat#", Rep.FLOAT);
    compareSpec(floatEmitters, "gtFloat#", Rep.FLOAT);
    compareSpec(floatEmitters, "geFloat#", Rep.FLOAT);
    SPECS.put("negateFloat#", new Spec(1, 1, List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(floatEmitters, "negateFloat#")));
    unarySpec(floatEmitters, "fabsFloat#", Rep.FLOAT);
    SPECS.put("int2Float#", new Spec(1, 1, List.of(Rep.INT), List.of(Rep.FLOAT), need(intEmitters, "int2Float#")));
    SPECS.put("word2Float#", new Spec(1, 1, List.of(Rep.WORD), List.of(Rep.FLOAT), need(intEmitters, "word2Float#")));
    unarySpec(floatEmitters, "castFloatToWord32#", Rep.FLOAT, Rep.WORD32);
    unarySpec(floatEmitters, "castWord32ToFloat#", Rep.WORD32, Rep.FLOAT);
    // Goal 0024 float-conversions: sqrt, float-to-int, widening conversion.
    SPECS.put("sqrtFloat#", new Spec(1, 1, List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(floatEmitters, "sqrtFloat#")));
    SPECS.put("float2Int#", new Spec(1, 1, List.of(Rep.FLOAT), List.of(Rep.INT), need(floatEmitters, "float2Int#")));
    SPECS.put("float2Double#", new Spec(1, 1, List.of(Rep.FLOAT), List.of(Rep.DOUBLE), need(floatEmitters, "float2Double#")));
    // Goal 0024 P2b fpdecode: decodeFloat_Int# :: Float# -> (# Int#, Int# #), (mantissa, exp).
    SPECS.put("decodeFloat_Int#", new Spec(1, 2, List.of(Rep.FLOAT),
        List.of(Rep.INT, Rep.INT), need(floatEmitters, "decodeFloat_Int#")));

    // Sized integers: Int8# to Int64#, Word8# to Word64#.
    for (int bits : new int[] {8, 16, 32, 64}) {
      sizedSpecs(sizedEmitters, bits, true);
      sizedSpecs(sizedEmitters, bits, false);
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
    // CatchStm 1 (Goal 0024 full campaign): catchSTM# Codegen-owned
    // control effect over CatchStmFamily handlers into
    // ghcjvm.rts.CatchStmFrame/StmCatchOps. Saturated (3,2): two
    // concrete LIFTED closures plus the zero-width State# token,
    // returning (VOID, LIFTED); token positions follow the
    // registered atomicCasWordAddr# template.
    registerCatchStmFamily();
    // HELLO dataToTag family (census-top): tag reads are Codegen-owned
    // (the argument is evaluated via ENTER, H3); Spec emitters throw.
    registerDataToTagFamily();
    // HELLO noDuplicate# (census rank 4): State# -> State# is void -> void,
    // so the ordinary emitter path applies with an empty body (the native
    // n_caps == 1 fast path is exactly this no-op). Lives under the current
    // hand block per D13.
    registerNoDuplicateFamily();
    // HELLO-STABLENAME (Goal 0025 AC8): makeStableName# + stableNameToInt#.
    // Spec-path emission only (StableNameFamily); Codegen untouched.
    registerStableNameFamily();
    // TAGTOENUM-CODE TC-3 (census rank 3): tagToEnum# (Int# -> a) lowers in
    // Codegen through the op's result_tycon (ADR 0017); the Spec emitter
    // throws. Post-S2b cut (TAGTOENUM-FIX TC-R1): the emitter and handler
    // live on TagToEnumFamily; the Spec shape stays here.
    registerTagToEnumFamily();
    // HELLO-PLUSADDR-RECUT (census rank 2, post-S2b): pure Addr#+Int#->Addr#
    // over the ordinary lane ABI (reference, word) -> reference; the
    // emitter lives in AddrAddFamily and calls ghcjvm.rts.Addr.plus.
    registerPlusAddrFamily();
    // HELLO eqAddr# (census rank 6): Addr# x Addr# -> Int# over the
    // ordinary lane ABI (reference, reference) -> word; the emitter in
    // EqAddrFamily calls ghcjvm.rts.Addr.eq and delivers 1/0. Post-S2b:
    // this file keeps the Spec shape (compareSpec), the family owns the
    // emitter.
    registerEqAddrFamily();
    // HELLO readWideCharOffAddr# (census rank 5): Addr# + element index ->
    // Char# over the ordinary lane ABI (reference, word) -> word; the
    // emitter lives on WideCharFamily (post-S2b) and calls
    // ghcjvm.rts.Addr.readWideCharOff. Lives under the current hand block
    // per D13.
    registerWideCharOffAddrFamily();
    // PRIMOP-FAM-TOUCH: touch# (a -> State# -> State#) keeps the object
    // alive across the token; the emitter in TouchFamily lowers to a
    // keep-alive call edge over the ordinary lane ABI
    // (reference, void) -> void. This file keeps the Spec shape.
    registerTouchFamily();
    // Goal 0024 D1 delay#: Int# microseconds -> State#; blocking, the
    // handler on DelayFamily owns emission and the Spec emitter refuses.
    registerDelayFamily();
    // PRIMOP-FAM-CCS: getCurrentCCS# (a -> State# -> (# State#, Addr#))
    // in the supported nonprofiling profile; the emitter in CcsFamily
    // materializes Addr.nullAddr() without reading the dummy.
    registerCcsFamily();
    // PRIMOP-FAM-READWORD8 (AC15 census): Addr# + element index -> Word8#
    // over the ordinary lane ABI (reference, word) -> word; Word8 width is
    // 1 so the index is the byte offset and the emitter on ReadWord8Family
    // (post-S2b) calls the shared ghcjvm.rts.Addr.readInt8Off 1-byte path
    // and zero-extends. Lives under the current hand block per D13.
    registerReadWord8OffAddrFamily();
    // WRITEWORD8 writeWord8OffAddr# (AC15 census: 9 genuine sites): Addr# +
    // byte offset + Word8# value over the ordinary lane ABI (reference,
    // word, word) -> void; the emitter lives on WriteWord8Family (post-S2b)
    // and calls ghcjvm.rts.Addr.writeInt8Off (the same single-byte store;
    // no Word8 OffAddr RTS entry point exists). Lives under the current
    // hand block per D13.
    registerWriteWord8OffAddrFamily();
    // HEAPCLOSURE closureSize# (Goal 0028 constructor slice): a ->
    // Int# over the ordinary lane ABI (reference) -> word; the emitter
    // on HeapClosureFamily calls ghcjvm.rts.HeapClosureOps.closureSize
    // for ordinary manifest-linked DataCons only (1+max(1,packed),
    // legacy/unsupported carriers refuse). This file keeps the Spec
    // shape.
    registerHeapClosureFamily();
    // WHEREFROM whereFrom# (Goal 0028): a -> Addr# -> State# s ->
    // (# State# s, Int# #); current-info inspection only, never
    // forced. Codegen-owned handler (FAULT dispatch); no poly arms
    // (bare `a` is lifted-kind, not lev-poly).
    registerWhereFromFamily();
    // UNPACK unpackClosure# (Goal 0028): a -> (# Addr#, ByteArray#,
    // Array# b #); first profile is pointer-free nonempty full-word
    // constructors. Codegen-owned handler; concrete reps.
    registerUnpackClosureFamily();
    // COMPACT3 compactNew#/Resize#/Size# (Goal 0028 empty-region
    // slice): Compact# is UNLIFTED (pinned unliftedRepTy + exact
    // compiled JSTG; the old ADDR mirror was wrong). Plain emitters
    // on the shared reference lane.
    registerCompactRegionFamily();
    // BCO2 newBCO#/mkApUpd0# (Goal 0028 partial 2-op dialect):
    // mkApUpd0# `BCO -> (# a #)` result is LIFTED (bare `a` is
    // lifted-kind; no resultRepPoly — old A1 bare-var rule is not
    // copied into new rows). Codegen-owned handlers.
    registerBcoFamily();
    // ALLOCCOUNT setThread/setOtherThreadAllocationCounter# (Goal
    // 0028 setter slice): Int64# values, raw/offset-shaped stores.
    // Codegen-owned handlers (unresolvable-carrier FAULT); getters
    // arrive as foreign prims, limits stay refused.
    registerAllocationCounterFamily();
    // APSTACKVAL getApStackVal# (Goal 0028): a -> Int# -> (# Int#,
    // b #), stateless; miss echoes (0,input), hit reads the bounded
    // flat slot space. Both lanes LIFTED/INT concrete.
    registerApStackValFamily();
    // HEAPADDR anyToAddr#/addrToAny# (Goal 0028 bounded JVM identity
    // roundtrip): forward is lifted-only (no argRepPoly); inverse is
    // boxed-levity-only (representative BOXED + resultRepPoly arm +
    // Admission narrowing to LIFTED/UNLIFTED/BOXED). Codegen-owned
    // handlers; no unrestricted native-address compatibility.
    registerHeapAddrFamily();
    // INDEXCHAR indexCharOffAddr# (Goal 0024 named memory family for real
    // CString): Addr# + byte offset -> Char# over the ordinary lane ABI
    // (reference, word) -> word; Char width is 1 so the index is the byte
    // offset and the emitter on IndexCharFamily calls
    // ghcjvm.rts.Addr.readCharOff and widens into the Char# word lane.
    // Pure and native addresses remain refused there. Lives under the
    // current hand block per D13.
    registerIndexCharOffAddrFamily();
    // OFFADDR 18-op OffAddr read/write/index slice (Goal 0024 P3, C3
    // GO/GO-R): 8-bit rows over Addr.readInt8Off/writeInt8Off (byte
    // offset) and 32-bit/Float rows over Addr.readWideCharOff/
    // writeWideCharOff (element index, R-32); pure index emits the same
    // load (F-P1); fail-closed bounds (F-B1). Emitters on
    // OffAddrFamily. Lives under the current hand block per D13.
    registerOffAddrFamily();
    // PREFETCH 16 cache-hint erasures (Goal 0024 P1, C2 READY): empty
    // emitters on PrefetchFamily; ReadWriteEffect ordering is
    // structural. Lives under the current hand block per D13.
    registerPrefetchFamily();
    // BULK setAddrRange# (Goal 0024 B1, F-N1-narrow): NATIVE-only range
    // fill over Addr.setRange(JJ)V; fail-closed bounds, no fence.
    registerBulkFamily();
    // BYTEARRAYATOMIC ten word/32/64 atomics (Goal 0024, ADR 0022 D4):
    // MutableByteArray# element-indexed lanes over the frozen A1
    // ByteArrayOps entries (single-witness CAS, volatile R/W, fetch
    // add/sub/and/or/xor). Ordinary emitters, no handlers.
    registerByteArrayAtomicFamily();
    // STABLEPTR trio (Goal 0024 S1): StableTable-backed carriers on the
    // ADDR lane; levpoly payload positions via argRepPoly/resultRepPoly.
    registerStablePtrFamily();
    // OFFADDR64 thirty 64-bit lanes (Goal 0024 P6): ordinary emitters.
    registerOffAddr64Family();
    // OFFADDR32BYTE thirteen 32-bit byte-offset lanes (Goal 0024 P7):
    // ordinary emitters.
    registerOffAddr32ByteFamily();
    // OFFADDR16 twelve 16-bit lanes (Goal 0024 Root16): ordinary emitters.
    registerOffAddr16Family();
    // CONCURRENCY yield# (Goal 0024): handler-owned emission.
    registerConcurrencyFamily();
    // OFFADDRATOMIC nine Addr word-atomic lanes (Goal 0024 W6).
    registerOffAddrAtomicFamily();
    // ADDRCOPY two Addr copies + BYTEARRAYADDRCOPY three ByteArray<->Addr
    // copies (Goal 0024 W5, S2+S3): ordinary emitters over the adopted
    // AddrCopyOps/ByteArrayAddrCopyOps seam (H1 locked staging in source,
    // H2 owner barriers in the slice corpora).
    registerAddrCopyFamily();
    registerByteArrayAddrCopyFamily();
    // ETCTRACE trio (Goal 0024): event/binary/marker over TraceSink.
    registerEtcTraceFamily();
    // NATIVEMATH 34 foreign math primops (Goal 0024 W1, Batch B):
    // raw-bit word-lane invokestatic edges over ghcjvm.rts.NativeMath.
    registerNativeMathFamily();
    // MINMAX 4 float min/max (Goal 0024 fp-exact slice, Q4-YES):
    // JVM Math facet over MinMaxFamily emitters (decode rows P2b-owned).
    registerMinMaxFamily();
    // F-A2 readAddrOffAddr# (Goal 0024 native pointer-cell bridge):
    // trusted-cell load over AddrPointerFamily emitter (IPE link path).
    registerAddrPointerFamily();
    // L2a offaddr-pointer 7 (Goal 0024 full campaign): F-A2-pattern
    // pointer loads/stores + Addr<->Int coercions over
    // OffAddrPointerFamily emitters.
    registerOffAddrPointerFamily();
    // L2b bytearray-pointer 6 (Goal 0024 full campaign): F-A2-BA
    // bytearray-carrier Addr-target pointer loads/stores over
    // ByteArrayPointerFamily emitters.
    registerByteArrayPointerFamily();
    // F-CAS32/64 narrow-Addr CAS 2 (Goal 0024 full campaign): single
    // strong witness CAS over NarrowAddrCasFamily emitters. Logical
    // reps are exactly WORD32/WORD64 (table/vendor); the emitters
    // carry them on long lanes.
    registerNarrowAddrCasFamily();
    // SubwordAddrCas 2 (Goal 0024 narrow-Addr gate): 8/16-bit CAS over
    // the Subword delegate (single gated path). Registered once here;
    // Narrow keeps 32/64 only.
    registerSubwordAddrCasFamily();
    // AnnotateStack 1 (Goal 0024 row 713): representative LIFTED lanes
    // + resultRepPoly value position; emission via Codegen handlers.
    registerAnnotateStackFamily();
    // ThreadObserve 1 (Goal 0024 M1): listThreads# census read (1, 2,
    // [VOID], [VOID, UNLIFTED]) via ThreadObserveFamily emitter.
    registerThreadObserveFamily();
    // PromptTag 2 + Continuation 1 (Goal 0024 control port): fresh tag,
    // prompt delimiter, and bundle-aware control0# (representative Spec;
    // S4 admission bypasses the fixed result comparison for control0#).
    registerPromptTagFamily();
    registerContinuationFamily();
    // NarrowByteArrayCas 2 (Goal 0024 full campaign): exact 1/2-byte
    // compare-and-swap over NarrowByteArrayCasFamily emitters into
    // ghcjvm.rts.NarrowByteArrayCasOps. UNLIFTED carrier, INT offset,
    // exact INT8/INT16 expected/update/witness lanes, State#/VOID
    // token positions.
    registerNarrowByteArrayCasFamily();
    // AddrPointerAtomic 2 (Goal 0024 full campaign): typed 8-byte
    // pointer-cell CAS/exchange over AddrPointerAtomicFamily
    // emitters into ghcjvm.rts.AddrPointerAtomicOps. ADDR lanes
    // throughout, State#/VOID token positions, witness-carrying
    // (# State#, Addr# #) results, exact pinned arities.
    registerAddrPointerAtomicFamily();
    // StablePtrCell 12 (Goal 0024 full campaign): StablePtr#/Word8-as-
    // StablePtr index/read/write over ByteArray and OffAddr carriers on
    // the frozen owner-scoped lifted-cell contract, over
    // StablePtrCellFamily emitters into ghcjvm.rts.StablePtrCells.
    registerStablePtrCellFamily();
    // Thread 2 (Goal 0024 fork slice, first residents): myThreadId# over
    // the ADR 0023 holder seam (slot-1 fiber into ThreadId.forFiber) and
    // threadStatus# over ThreadOps.status, over ThreadFamily emitters.
    registerThreadFamily();
    // Fork two (Goal 0024 fork slice): fork#/forkOn# over ForkFamily
    // emitters into ForkOps on the frozen forkConfigured seam.
    registerForkTwoFamily();
    // Spark four (Goal 0024 spark slice): par#/spark#/getSpark#/
    // numSparks# over SparkFamily emitters into SparkPrimopOps on
    // the calling fiber's shared scheduler pool.
    registerSparkFamily();
    // waitRead#/waitWrite# (Goal 0024 fd-wait row): (Int#, State#)
    // -> State# over Codegen-owned FdWaitFamily handlers into the
    // FdWaitOps poll service (delay# precedent). Not control effects.
    registerWaitFamily();
    // fetchNandWordAddr#/fetchNandIntArray# (Goal 0024 D5 NAND):
    // handler-owned non-parking resumable SC RMW over NandFamily
    // handlers into NandResume (3W/1R frames, fail=YIELD+retain,
    // success=RETURN once). Not control effects.
    registerNandFamily();
    // MEM180-ByteArray (Goal 0024 SIMD memory): six templates over the
    // pinned 30 vector shapes, 180 concrete index/read/write names over
    // VecByteArrayFamily emitters into ghcjvm.rts.VecByteArrayOps.
    registerVecByteArrayFamily();
    // INTDIV48 (Goal 0024 SIMD integer): two templates over the pinned
    // 24 integral vector shapes, 48 concrete quot/rem names over
    // VecIntegralFamily emitters into ghcjvm.rts.VecIntegralOps.
    registerVecIntegralFamily();
    // ARITH114 (Goal 0024 SIMD arithmetic): five templates over the
    // pinned 30 vector shapes, 114 concrete plus/minus/times/divide/
    // negate names over VecArithFamily emitters into
    // ghcjvm.rts.VecArithOps.
    registerVecArithFamily();
    // FMAMINMAX84 (Goal 0024 SIMD FMA/minmax): six templates, 84
    // concrete fused/min/max names over VecFmaMinMaxFamily emitters
    // into ghcjvm.rts.VecFmaOps/VecMinMaxOps.
    registerVecFmaMinMaxFamily();
    // STRUCT150 (Goal 0024 SIMD structure): five templates over the
    // pinned 30 vector shapes, 150 concrete broadcast/pack/unpack/
    // insert/shuffle names over VecStructFamily emitters into
    // ghcjvm.rts.VecStructOps.
    registerVecStructFamily();
    // OFFADDR180 (Goal 0024 SIMD memory): six templates over the
    // pinned 30 vector shapes, 180 concrete index/read/write (+As)
    // names over VecOffAddrFamily emitters into
    // ghcjvm.rts.VecOffAddrOps.
    registerVecOffAddrFamily();
    // MUTABLECONTENTS mutableByteArrayContents# (Goal 0024 bridge for the
    // Text pinned-buffer path): MutableByteArray# -> Addr# over the
    // ordinary lane ABI (reference) -> reference; the emitter on
    // MutableByteArrayContentsFamily calls
    // ghcjvm.rts.ByteArrayOps.mutableByteArrayContents. Mutable +
    // declared-pinned checks precede pin mutation in the RTS. Lives
    // under the current hand block per D13.
    registerMutableByteArrayContentsFamily();
    // WIDEWRITE writeWideCharOffAddr# (Goal 0024 neighbor in
    // Text.$wwriteBlocks): Addr# + element index + Char# value over the
    // ordinary lane ABI (reference, word, word, void) -> void; the
    // emitter on WriteWideCharFamily calls
    // ghcjvm.rts.Addr.writeWideCharOff (index*4, low32 store). Source
    // ReadWriteEffect preserved; the ordinary emitter is NOT a pure
    // write. Lives under the current hand block per D13.
    registerWriteWideCharOffAddrFamily();
    // IMMUTABLECONTENTS byteArrayContents# (Goal 0024 alloca-path
    // bridge): ByteArray# -> Addr# over the ordinary lane ABI
    // (reference) -> reference; the emitter on ByteArrayContentsFamily
    // calls ghcjvm.rts.ByteArrayOps.byteArrayContents. Frozen + pinned
    // is required before canonical materialization in the RTS. Lives
    // under the current hand block per D13.
    registerByteArrayContentsFamily();
    // KEEPALIVE keepAlive# (Goal 0024 alloca-path barrier): kept ref +
    // State# + action over (reference, void, reference) -> reference; the
    // handler on KeepAliveFamily is Codegen-owned (the ordinary emitter
    // throws). Lives under the current hand block per D13.
    registerKeepAliveFamily();
    // WEAK mkWeak#/mkWeakNoFinalizer#/addCFinalizerToWeak#/deRefWeak#/
    // finalizeWeak# (Goal 0024 weak family): all five handlers on
    // WeakFamily are Codegen-owned (status dispatch plus the M1 resume and
    // return-frame protocol; the ordinary emitters throw). Key/value
    // levpoly positions are representative LIFTED plus argRepPoly; Weak#
    // positions are UNLIFTED reference lanes. Lives under the current
    // hand block per D13.
    registerWeakFamily();
  }

  /**
   * W1.10 exception-family Spec rows. {@code State#} is {@link Rep#VOID};
   * function / exception payloads are {@link Rep#LIFTED} reference lanes.
   * Polymorphic document lanes are admitted via {@link #argRepPoly}/{@link #resultRepPoly}.
   */
  private static void registerExceptionFamily() {
    Map<String, Emitter> e = new ExceptionFamily().emitters();
    SPECS.put("raise#", new Spec(1, 1, List.of(Rep.LIFTED), List.of(Rep.LIFTED), need(e, "raise#")));
    SPECS.put("raiseIO#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "raiseIO#")));

    // Raise trio (Goal 0024 P4, C4 §3): State# RealWorld -> a (# # arg,
    // lifted placeholder result). Control-effect emitters on
    // ExceptionFamily; polymorphic result lanes via resultRepPoly.
    SPECS.put("raiseUnderflow#", new Spec(1, 1,
        List.of(Rep.VOID), List.of(Rep.LIFTED), need(e, "raiseUnderflow#")));
    SPECS.put("raiseOverflow#", new Spec(1, 1,
        List.of(Rep.VOID), List.of(Rep.LIFTED), need(e, "raiseOverflow#")));
    SPECS.put("raiseDivZero#", new Spec(1, 1,
        List.of(Rep.VOID), List.of(Rep.LIFTED), need(e, "raiseDivZero#")));

    // catch#: Codegen owns CatchFrame + trampoline emission.
    SPECS.put("catch#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "catch#")));

    // mask*: STG-saturated shape from primops TABLE type_sig + GHC dump
    // (action + State# → (# State#, a #)). Codegen owns MaskFrame install.
    SPECS.put("maskAsyncExceptions#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "maskAsyncExceptions#")));
    SPECS.put("maskUninterruptible#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "maskUninterruptible#")));
    SPECS.put("unmaskAsyncExceptions#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "unmaskAsyncExceptions#")));

    SPECS.put("getMaskingState#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT), need(e, "getMaskingState#")));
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
    Map<String, Emitter> e = new ArrayFamily().emitters();
    // copyMutableArray#: src, src_off, dest, dest_off, n, State#
    // casArray#: arr, ix, old, new, State# → (# State#, Int#, a #)

    // newArray#: Int# -> a -> State# s -> (# State# s, MutableArray# s a #)
    SPECS.put("newArray#", new Spec(3, 2,
        List.of(Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newArray#")));
    // writeArray#: MutableArray# -> Int# -> a -> State# s -> State# s
    SPECS.put("writeArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID), need(e, "writeArray#")));
    // readArray#: MutableArray# -> Int# -> State# s -> (# State# s, a #)
    SPECS.put("readArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED), need(e, "readArray#")));

    SPECS.put("newSmallArray#", new Spec(3, 2,
        List.of(Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newSmallArray#")));
    SPECS.put("writeSmallArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID), need(e, "writeSmallArray#")));
    SPECS.put("readSmallArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED), need(e, "readSmallArray#")));

    // unsafeFreezeArray#: MutableArray# -> State# -> (# State#, Array# #)
    SPECS.put("unsafeFreezeArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "unsafeFreezeArray#")));
    SPECS.put("unsafeFreezeSmallArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "unsafeFreezeSmallArray#")));

    // freezeArray#: MutableArray# -> Int# -> Int# -> State# -> (# State#, Array# #)
    SPECS.put("freezeArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "freezeArray#")));
    SPECS.put("freezeSmallArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "freezeSmallArray#")));

    // copyMutableArray#: src -> soff -> dest -> doff -> n -> State# -> State#
    SPECS.put("copyMutableArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID), need(e, "copyMutableArray#")));
    SPECS.put("copySmallMutableArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID), need(e, "copySmallMutableArray#")));

    // cloneMutableArray#: MutableArray# -> Int# -> Int# -> State# -> (# State#, MutableArray# #)
    SPECS.put("cloneMutableArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "cloneMutableArray#")));
    SPECS.put("cloneSmallMutableArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "cloneSmallMutableArray#")));

    // Goal 0024 Luna arrayview: immutable-array views (pure clone; thaw/unsafeThaw).
    // cloneArray#: Array# -> Int# -> Int# -> Array# (pure, no State#).
    SPECS.put("cloneArray#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT),
        List.of(Rep.UNLIFTED), need(e, "cloneArray#")));
    SPECS.put("cloneSmallArray#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT),
        List.of(Rep.UNLIFTED), need(e, "cloneSmallArray#")));
    // thawArray#: Array# -> Int# -> Int# -> State# -> (# State#, MutableArray# #).
    SPECS.put("thawArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "thawArray#")));
    SPECS.put("thawSmallArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "thawSmallArray#")));
    // unsafeThawArray#: Array# -> State# -> (# State#, MutableArray# #).
    SPECS.put("unsafeThawArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "unsafeThawArray#")));
    SPECS.put("unsafeThawSmallArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "unsafeThawSmallArray#")));

    // casArray#: MutableArray# -> Int# -> a -> a -> State# -> (# State#, Int#, a #)
    SPECS.put("casArray#", new Spec(5, 3,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED), need(e, "casArray#")));
    SPECS.put("casSmallArray#", new Spec(5, 3,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED), need(e, "casSmallArray#")));

    // indexArray#: Array# -> Int# -> (# a #)  (no State#)
    SPECS.put("indexArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT),
        List.of(Rep.LIFTED), need(e, "indexArray#")));
    SPECS.put("indexSmallArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT),
        List.of(Rep.LIFTED), need(e, "indexSmallArray#")));

    // W2-R2 ARRAY-SIZE: total NoEffect logical-length queries over the
    // shared HsArray carrier (primops.txt.pp Sizeof*Op). One emitter serves
    // all five rows; getSizeof State# positions elide (precedent:
    // getSizeofMutableByteArray#, same 2|2 shape).
    SPECS.put("sizeofArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "sizeofArray#")));
    SPECS.put("sizeofMutableArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "sizeofMutableArray#")));
    SPECS.put("sizeofSmallArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "sizeofSmallArray#")));
    SPECS.put("sizeofSmallMutableArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "sizeofSmallMutableArray#")));
    SPECS.put("getSizeofSmallMutableArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "getSizeofSmallMutableArray#")));

    // W2-R2 copy continuation: frozen-source 6-arg/state-only copies sharing
    // the existing copyMutable emitter body (HsArray.copyTo). Same 6|1 shape
    // as copyMutableArray#; cross-state alias stays outside claims (native UB).
    SPECS.put("copyArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID), need(e, "copyArray#")));
    SPECS.put("copySmallArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID), need(e, "copySmallArray#")));

    // W2-SHRINK: SmallMutableArray# logical shrink over the shared HsArray
    // carrier (ShrinkSmallMutableArrayOp_Char; newSize <= oldSize, grow and
    // negative refuse). Same 3|1 state-only shape as shrinkMutableByteArray#.
    SPECS.put("shrinkSmallMutableArray#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID),
        List.of(Rep.VOID), need(e, "shrinkSmallMutableArray#")));
  }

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
    Map<String, Emitter> e = new ByteArrayFamily().emitters();
    SPECS.put("newByteArray#", new Spec(2, 2,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newByteArray#")));
    SPECS.put("newPinnedByteArray#", new Spec(2, 2,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newPinnedByteArray#")));
    SPECS.put("newAlignedPinnedByteArray#", new Spec(3, 2,
        List.of(Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newAlignedPinnedByteArray#")));
    SPECS.put("isMutableByteArrayPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "isMutableByteArrayPinned#")));
    SPECS.put("isByteArrayPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "isByteArrayPinned#")));
    SPECS.put("isByteArrayWeaklyPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "isByteArrayWeaklyPinned#")));
    SPECS.put("isMutableByteArrayWeaklyPinned#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "isMutableByteArrayWeaklyPinned#")));
    SPECS.put("shrinkMutableByteArray#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "shrinkMutableByteArray#")));
    SPECS.put("resizeMutableByteArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "resizeMutableByteArray#")));
    SPECS.put("unsafeFreezeByteArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "unsafeFreezeByteArray#")));
    SPECS.put("unsafeThawByteArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "unsafeThawByteArray#")));
    SPECS.put("sizeofByteArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "sizeofByteArray#")));
    SPECS.put("sizeofMutableByteArray#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "sizeofMutableByteArray#")));
    SPECS.put("getSizeofMutableByteArray#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT), need(e, "getSizeofMutableByteArray#")));
    SPECS.put("indexCharArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), need(e, "indexCharArray#")));
    SPECS.put("indexWideCharArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), need(e, "indexWideCharArray#")));
    SPECS.put("indexIntArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT), need(e, "indexIntArray#")));
    SPECS.put("indexWordArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), need(e, "indexWordArray#")));
    SPECS.put("indexFloatArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.FLOAT), need(e, "indexFloatArray#")));
    SPECS.put("indexDoubleArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.DOUBLE), need(e, "indexDoubleArray#")));
    SPECS.put("indexInt8Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT8), need(e, "indexInt8Array#")));
    SPECS.put("indexWord8Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD8), need(e, "indexWord8Array#")));
    SPECS.put("indexInt16Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT16), need(e, "indexInt16Array#")));
    SPECS.put("indexWord16Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD16), need(e, "indexWord16Array#")));
    SPECS.put("indexInt32Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT32), need(e, "indexInt32Array#")));
    SPECS.put("indexWord32Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD32), need(e, "indexWord32Array#")));
    SPECS.put("indexInt64Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT64), need(e, "indexInt64Array#")));
    SPECS.put("indexWord64Array#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD64), need(e, "indexWord64Array#")));
    SPECS.put("indexWord8ArrayAsChar#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), need(e, "indexWord8ArrayAsChar#")));
    SPECS.put("indexWord8ArrayAsWideChar#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), need(e, "indexWord8ArrayAsWideChar#")));
    SPECS.put("indexWord8ArrayAsInt#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT), need(e, "indexWord8ArrayAsInt#")));
    SPECS.put("indexWord8ArrayAsWord#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD), need(e, "indexWord8ArrayAsWord#")));
    SPECS.put("indexWord8ArrayAsFloat#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.FLOAT), need(e, "indexWord8ArrayAsFloat#")));
    SPECS.put("indexWord8ArrayAsDouble#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.DOUBLE), need(e, "indexWord8ArrayAsDouble#")));
    SPECS.put("indexWord8ArrayAsInt16#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT16), need(e, "indexWord8ArrayAsInt16#")));
    SPECS.put("indexWord8ArrayAsWord16#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD16), need(e, "indexWord8ArrayAsWord16#")));
    SPECS.put("indexWord8ArrayAsInt32#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT32), need(e, "indexWord8ArrayAsInt32#")));
    SPECS.put("indexWord8ArrayAsWord32#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD32), need(e, "indexWord8ArrayAsWord32#")));
    SPECS.put("indexWord8ArrayAsInt64#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.INT64), need(e, "indexWord8ArrayAsInt64#")));
    SPECS.put("indexWord8ArrayAsWord64#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.WORD64), need(e, "indexWord8ArrayAsWord64#")));
    SPECS.put("readCharArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), need(e, "readCharArray#")));
    SPECS.put("readWideCharArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), need(e, "readWideCharArray#")));
    SPECS.put("readIntArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT), need(e, "readIntArray#")));
    SPECS.put("readWordArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), need(e, "readWordArray#")));
    SPECS.put("readFloatArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT), need(e, "readFloatArray#")));
    SPECS.put("readDoubleArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.DOUBLE), need(e, "readDoubleArray#")));
    SPECS.put("readInt8Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT8), need(e, "readInt8Array#")));
    SPECS.put("readWord8Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD8), need(e, "readWord8Array#")));
    SPECS.put("readInt16Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT16), need(e, "readInt16Array#")));
    SPECS.put("readWord16Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD16), need(e, "readWord16Array#")));
    SPECS.put("readInt32Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32), need(e, "readInt32Array#")));
    SPECS.put("readWord32Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32), need(e, "readWord32Array#")));
    SPECS.put("readInt64Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT64), need(e, "readInt64Array#")));
    SPECS.put("readWord64Array#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD64), need(e, "readWord64Array#")));
    SPECS.put("readWord8ArrayAsChar#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), need(e, "readWord8ArrayAsChar#")));
    SPECS.put("readWord8ArrayAsWideChar#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), need(e, "readWord8ArrayAsWideChar#")));
    SPECS.put("readWord8ArrayAsInt#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT), need(e, "readWord8ArrayAsInt#")));
    SPECS.put("readWord8ArrayAsWord#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), need(e, "readWord8ArrayAsWord#")));
    SPECS.put("readWord8ArrayAsFloat#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT), need(e, "readWord8ArrayAsFloat#")));
    SPECS.put("readWord8ArrayAsDouble#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.DOUBLE), need(e, "readWord8ArrayAsDouble#")));
    SPECS.put("readWord8ArrayAsInt16#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT16), need(e, "readWord8ArrayAsInt16#")));
    SPECS.put("readWord8ArrayAsWord16#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD16), need(e, "readWord8ArrayAsWord16#")));
    SPECS.put("readWord8ArrayAsInt32#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32), need(e, "readWord8ArrayAsInt32#")));
    SPECS.put("readWord8ArrayAsWord32#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32), need(e, "readWord8ArrayAsWord32#")));
    SPECS.put("readWord8ArrayAsInt64#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT64), need(e, "readWord8ArrayAsInt64#")));
    SPECS.put("readWord8ArrayAsWord64#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD64), need(e, "readWord8ArrayAsWord64#")));
    SPECS.put("writeCharArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), need(e, "writeCharArray#")));
    SPECS.put("writeWideCharArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), need(e, "writeWideCharArray#")));
    SPECS.put("writeIntArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "writeIntArray#")));
    SPECS.put("writeWordArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), need(e, "writeWordArray#")));
    SPECS.put("writeFloatArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID), need(e, "writeFloatArray#")));
    SPECS.put("writeDoubleArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.DOUBLE, Rep.VOID), List.of(Rep.VOID), need(e, "writeDoubleArray#")));
    SPECS.put("writeInt8Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT8, Rep.VOID), List.of(Rep.VOID), need(e, "writeInt8Array#")));
    SPECS.put("writeWord8Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD8, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8Array#")));
    SPECS.put("writeInt16Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT16, Rep.VOID), List.of(Rep.VOID), need(e, "writeInt16Array#")));
    SPECS.put("writeWord16Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD16, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord16Array#")));
    SPECS.put("writeInt32Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID), need(e, "writeInt32Array#")));
    SPECS.put("writeWord32Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord32Array#")));
    SPECS.put("writeInt64Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.VOID), List.of(Rep.VOID), need(e, "writeInt64Array#")));
    SPECS.put("writeWord64Array#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD64, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord64Array#")));
    SPECS.put("writeWord8ArrayAsChar#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsChar#")));
    SPECS.put("writeWord8ArrayAsWideChar#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsWideChar#")));
    SPECS.put("writeWord8ArrayAsInt#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsInt#")));
    SPECS.put("writeWord8ArrayAsWord#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsWord#")));
    SPECS.put("writeWord8ArrayAsFloat#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsFloat#")));
    SPECS.put("writeWord8ArrayAsDouble#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.DOUBLE, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsDouble#")));
    SPECS.put("writeWord8ArrayAsInt16#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT16, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsInt16#")));
    SPECS.put("writeWord8ArrayAsWord16#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD16, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsWord16#")));
    SPECS.put("writeWord8ArrayAsInt32#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsInt32#")));
    SPECS.put("writeWord8ArrayAsWord32#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsWord32#")));
    SPECS.put("writeWord8ArrayAsInt64#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsInt64#")));
    SPECS.put("writeWord8ArrayAsWord64#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD64, Rep.VOID), List.of(Rep.VOID), need(e, "writeWord8ArrayAsWord64#")));
    SPECS.put("compareByteArrays#", new Spec(5, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT), List.of(Rep.INT), need(e, "compareByteArrays#")));
    SPECS.put("copyByteArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "copyByteArray#")));
    SPECS.put("copyMutableByteArray#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "copyMutableByteArray#")));
    SPECS.put("copyMutableByteArrayNonOverlapping#", new Spec(6, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "copyMutableByteArrayNonOverlapping#")));
    SPECS.put("setByteArray#", new Spec(5, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "setByteArray#")));
  }

  /**
   * W1.11 MutVar-family Spec rows. Call shapes match {@code table.jsonl}
   * under {@code stg_call_arity} (no result-function saturation for this
   * family). Blocking is not used; RC-2 RETURN_POINT is not required.
   */
  private static void registerMutVarFamily() {
    Map<String, Emitter> e = new MutVarFamily().emitters();
    // newMutVar#: a → State# → (# State#, MutVar# #)
    SPECS.put("newMutVar#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newMutVar#")));

    // readMutVar#: MutVar# → State# → (# State#, a #)
    SPECS.put("readMutVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "readMutVar#")));

    // writeMutVar#: MutVar# → a → State# → State#
    SPECS.put("writeMutVar#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID), need(e, "writeMutVar#")));

    // casMutVar#: mv → old → new → State# → (# State#, Int#, a #)
    // GHC: 0# = swapped, 1# = no swap; result a is final cell value.
    SPECS.put("casMutVar#", new Spec(4, 3,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED), need(e, "casMutVar#")));

    // reallyUnsafePtrEquality#: a → b → Int#  (sameMutVar# desugars here)
    SPECS.put("reallyUnsafePtrEquality#", new Spec(2, 1,
        List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.INT), need(e, "reallyUnsafePtrEquality#")));

    // W2-ATOMIC: volatile exchange (levpoly value: representative LIFTED
    // plus argRepPoly/resultRepPoly, as for write/readMutVar#).
    SPECS.put("atomicSwapMutVar#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED), need(e, "atomicSwapMutVar#")));

    // W2-ATOMIC: lazy shared install via MutVar.modify2 (raw old + shared z).
    // Lifted-only per the vendor type (MutVar# s a -> (a -> c) -> ...).
    SPECS.put("atomicModifyMutVar2#", new Spec(3, 3,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED, Rep.LIFTED), need(e, "atomicModifyMutVar2#")));

    // W2-ATOMIC: same shape via MutVar.modify (installs z itself).
    SPECS.put("atomicModifyMutVar_#", new Spec(3, 3,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED, Rep.LIFTED), need(e, "atomicModifyMutVar_#")));
  }

  /**
   * W1.17 MVar-family Spec rows. Call shapes match {@code table.jsonl} under
   * {@code stg_call_arity}. Blocking {@code takeMVar#}/{@code putMVar#}/
   * {@code readMVar#} are Codegen-owned ({@code MVarFamily} blocking handler:
   * return frame + ContinueResume, MV17-1 / RC-2 / INV-STACK-003). Spec emitters
   * for those three refuse (MF17-4) so inventory cannot emit a frameless BLOCK.
   */
  private static void registerMVarFamily() {
    Map<String, Emitter> e = new MVarFamily().emitters();
    // newMVar#: State# → (# State#, MVar# #) — creates EMPTY
    SPECS.put("newMVar#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newMVar#")));

    // takeMVar#: MVar# → State# → (# State#, a #)
    SPECS.put("takeMVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "takeMVar#")));

    // putMVar#: MVar# → a → State# → State#
    SPECS.put("putMVar#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID), need(e, "putMVar#")));

    // readMVar#: MVar# → State# → (# State#, a #)
    SPECS.put("readMVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "readMVar#")));

    // tryTakeMVar#: MVar# → State# → (# State#, Int#, a #)
    SPECS.put("tryTakeMVar#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.LIFTED), need(e, "tryTakeMVar#")));

    // tryPutMVar#: MVar# → a → State# → (# State#, Int# #)
    SPECS.put("tryPutMVar#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT), need(e, "tryPutMVar#")));

    // tryReadMVar#: MVar# → State# → (# State#, Int#, a #)  (MR-9)
    SPECS.put("tryReadMVar#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.LIFTED), need(e, "tryReadMVar#")));

    // isEmptyMVar#: MVar# → State# → (# State#, Int# #) — 1# empty, 0# full
    SPECS.put("isEmptyMVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT), need(e, "isEmptyMVar#")));
  }

  /**
   * W1.4 STM-family Spec rows. {@code atomically#}/{@code retry#}/
   * {@code catchRetry#} are Codegen-owned control effects; TVar ops are
   * MutVar-like emitters against {@link ghcjvm.rts.Stm} / {@link ghcjvm.rts.Fiber#currentTxn}.
   * {@code catchRetry#} is Spec'd saturated (3,2) per {@code stg_call_arity}.
   */
  private static void registerStmFamily() {
    Map<String, Emitter> e = new StmFamily().emitters();
    SPECS.put("atomically#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "atomically#")));
    SPECS.put("retry#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "retry#")));
    SPECS.put("catchRetry#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "catchRetry#")));

    SPECS.put("newTVar#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newTVar#")));

    SPECS.put("readTVar#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "readTVar#")));

    SPECS.put("writeTVar#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID), need(e, "writeTVar#")));

    SPECS.put("readTVarIO#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "readTVarIO#")));
  }

  /**
   * CatchStm 1 (Goal 0024 full campaign): {@code catchSTM#} Spec row.
   * Codegen-owned control effect over {@link CatchStmFamily} handlers
   * into {@code ghcjvm.rts.CatchStmFrame}. Pinned shape from {@code
   * CatchSTMOp}: saturated (3,2) per {@code stg_call_arity} — two
   * concrete LIFTED closures plus the zero-width State# token,
   * returning (VOID, LIFTED); token positions follow the registered
   * {@code atomicCasWordAddr#} template (last arg VOID, first result
   * VOID). Result value is {@code a_levpoly} ({@link #resultRepPoly}).
   */
  private static void registerCatchStmFamily() {
    Map<String, Emitter> e = new CatchStmFamily().emitters();
    SPECS.put("catchSTM#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        need(e, "catchSTM#")));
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
    Map<String, Emitter> e = new TagFamily().emitters();
    SPECS.put("dataToTagSmall#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.INT), need(e, "dataToTagSmall#")));
    SPECS.put("dataToTagLarge#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.INT), need(e, "dataToTagLarge#")));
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
    Map<String, Emitter> e = new NoDuplicateFamily().emitters();
    SPECS.put("noDuplicate#", new Spec(1, 1,
        List.of(Rep.VOID), List.of(Rep.VOID), need(e, "noDuplicate#")));
  }

  /**
   * HELLO-STABLENAME (Goal 0025 AC8): {@code makeStableName#}
   * ({@code a_levpoly -> State# RealWorld -> (# State# RealWorld, StableName# a #)},
   * saturated shape (2, 2)) and {@code stableNameToInt#}
   * ({@code StableName# a -> Int#}, saturated shape (1, 1)). The value
   * argument of {@code makeStableName#} is levity-polymorphic (representative
   * {@link Rep#LIFTED}); the {@code StableName#} carrier is
   * {@link Rep#UNLIFTED}. Neither parks nor needs Codegen-owned dispatch.
   */
  private static void registerStableNameFamily() {
    Map<String, Emitter> e = new StableNameFamily().emitters();
    SPECS.put("makeStableName#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED), need(e, "makeStableName#")));
    SPECS.put("stableNameToInt#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.INT), need(e, "stableNameToInt#")));
  }

  /**
   * PRIMOP-FAM-TOUCH: {@code touch#} ({@code a_levpoly -> State# s ->
   * State# s}, saturated shape (2, 1)). The object position carries
   * representative {@link Rep#LIFTED} and is rep-polymorphic
   * ({@link #argRepPoly}); the state positions are zero-width, so the
   * emitter slot arrays carry only the object reference. Lowering is the
   * ordinary emitter path ({@code TouchFamily}: a keep-alive call edge),
   * matching native {@code touch#} (no code emitted, but {@code
   * ReadWriteEffect} keeps the call ordered so the object stays alive
   * across the token).
   */
  private static void registerTouchFamily() {
    Map<String, Emitter> e = new TouchFamily().emitters();
    SPECS.put("touch#", new Spec(2, 1,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID), need(e, "touch#")));
  }

  /**
   * Goal 0024 D1: {@code delay#} ({@code Int# -> State# s -> State# s},
   * saturated shape (2, 1)). The blocking lowering lives in the
   * Codegen-owned {@code DelayFamily} handler (MVar precedent); the
   * Spec emitter refuses (MF17-4). Not a control effect.
   */
  private static void registerDelayFamily() {
    Map<String, Emitter> e = new DelayFamily().emitters();
    SPECS.put("delay#", new Spec(2, 1,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID), need(e, "delay#")));
  }

  /**
   * PRIMOP-FAM-CCS: {@code getCurrentCCS#} ({@code a -> State# s -> (# State#
   * s, Addr# #)}, saturated shape (2, 2)) in the supported nonprofiling
   * profile: always NULL, dummy never forced. The object position carries
   * representative {@link Rep#LIFTED} and is rep-polymorphic
   * ({@link #argRepPoly}); the state positions are zero-width, so the
   * emitter slot arrays carry the dummy reference (unread) and the Addr
   * result. Lowering is the ordinary emitter path ({@code CcsFamily}:
   * materialize {@code Addr.nullAddr()}), matching native nonprofiling
   * {@code getCurrentCCS#} (a primop lowering, not a Cmm foreign symbol).
   */
  private static void registerCcsFamily() {
    Map<String, Emitter> e = new CcsFamily().emitters();
    SPECS.put("getCurrentCCS#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR), need(e, "getCurrentCCS#")));
    // Goal 0024 P5 (C6 §5): getCCSOf# mirrors getCurrentCCS# (NULL, never forced).
    SPECS.put("getCCSOf#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR), need(e, "getCCSOf#")));
    // Goal 0024 P5 (C6 §5, Q2-YES): clearCCS# transparent-apply control-effect handler.
    SPECS.put("clearCCS#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), need(e, "clearCCS#")));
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
    Map<String, Emitter> e = new TagToEnumFamily().emitters();
    SPECS.put("tagToEnum#", new Spec(1, 1,
        List.of(Rep.INT), List.of(Rep.LIFTED), need(e, "tagToEnum#")));
  }

  private static void registerHeapClosureFamily() {
    Map<String, Emitter> e = new HeapClosureFamily().emitters();
    SPECS.put("closureSize#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.INT), need(e, "closureSize#")));
  }

  private static void registerWhereFromFamily() {
    Map<String, Emitter> e = new WhereFromFamily().emitters();
    SPECS.put("whereFrom#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "whereFrom#")));
  }

  private static void registerUnpackClosureFamily() {
    Map<String, Emitter> e = new UnpackClosureFamily().emitters();
    SPECS.put("unpackClosure#", new Spec(1, 3,
        List.of(Rep.LIFTED), List.of(Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED),
        need(e, "unpackClosure#")));
  }

  private static void registerCompactRegionFamily() {
    Map<String, Emitter> e = new CompactRegionFamily().emitters();
    SPECS.put("compactNew#", new Spec(2, 2,
        List.of(Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "compactNew#")));
    SPECS.put("compactResize#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "compactResize#")));
    SPECS.put("compactSize#", new Spec(2, 2,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "compactSize#")));
    SPECS.put("compactContains#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "compactContains#")));
    SPECS.put("compactContainsAny#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "compactContainsAny#")));
    SPECS.put("compactGetFirstBlock#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR, Rep.WORD),
        need(e, "compactGetFirstBlock#")));
    SPECS.put("compactGetNextBlock#", new Spec(3, 3,
        List.of(Rep.UNLIFTED, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR, Rep.WORD),
        need(e, "compactGetNextBlock#")));
    SPECS.put("compactAllocateBlock#", new Spec(3, 2,
        List.of(Rep.WORD, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "compactAllocateBlock#")));
    SPECS.put("compactFixupPointers#", new Spec(3, 3,
        List.of(Rep.ADDR, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED, Rep.ADDR),
        need(e, "compactFixupPointers#")));
    SPECS.put("compactAdd#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        need(e, "compactAdd#")));
    SPECS.put("compactAddWithSharing#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        need(e, "compactAddWithSharing#")));
  }

  private static void registerBcoFamily() {
    Map<String, Emitter> e = new BcoFamily().emitters();
    SPECS.put("newBCO#", new Spec(6, 2,
        List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newBCO#")));
    SPECS.put("mkApUpd0#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.LIFTED), need(e, "mkApUpd0#")));
  }

  private static void registerAllocationCounterFamily() {
    Map<String, Emitter> e = new AllocationCounterFamily().emitters();
    SPECS.put("setThreadAllocationCounter#", new Spec(2, 1,
        List.of(Rep.INT64, Rep.VOID), List.of(Rep.VOID),
        need(e, "setThreadAllocationCounter#")));
    SPECS.put("setOtherThreadAllocationCounter#", new Spec(3, 1,
        List.of(Rep.INT64, Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID),
        need(e, "setOtherThreadAllocationCounter#")));
  }

  private static void registerApStackValFamily() {
    Map<String, Emitter> e = new ApStackValFamily().emitters();
    SPECS.put("getApStackVal#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.INT), List.of(Rep.INT, Rep.LIFTED),
        need(e, "getApStackVal#")));
  }

  private static void registerHeapAddrFamily() {
    Map<String, Emitter> e = new HeapAddrFamily().emitters();
    SPECS.put("anyToAddr#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "anyToAddr#")));
    SPECS.put("addrToAny#", new Spec(1, 1,
        List.of(Rep.ADDR), List.of(Rep.BOXED),
        need(e, "addrToAny#")));
  }

  /**
   * HELLO {@code plusAddr#} ({@code Addr# -> Int# -> Addr#}, saturated shape
   * (2, 1)): adds the signed byte offset to the address via
   * {@link ghcjvm.rts.Addr#plus(long)} (emitter in {@link AddrAddFamily}).
   * Pure, no park, no control effect, so the ordinary emitter path applies
   * (no Codegen-owned dispatch): the reference-lane operand is the
   * {@code Addr} object, the word lane the offset. Pure and native
   * profiles add with wraparound {@code long} arithmetic, matching native
   * address arithmetic bit for bit; static-profile operands move the token
   * offset within the same owner (H2a).
   *
   * <p>W2-R3 ADDR-ARITH adds {@code minusAddr#} ({@code Addr# -> Addr# ->
   * Int#}) and {@code remAddr#} ({@code Addr# -> Int# -> Int#}), same (2,
   * 1) shape: same-owner wraparound difference and unsigned remainder
   * (GHC {@code mo_wordURem}) on the word lane.
   */
  private static void registerPlusAddrFamily() {
    Map<String, Emitter> e = new AddrAddFamily().emitters();
    SPECS.put("plusAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR), need(e, "plusAddr#")));
    SPECS.put("minusAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.ADDR), List.of(Rep.INT), need(e, "minusAddr#")));
    SPECS.put("remAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT), need(e, "remAddr#")));
  }

  /**
   * HELLO {@code eqAddr#} ({@code Addr# -> Addr# -> Int#}, saturated shape
   * (2, 1)): machine-word pointer equality (GHC {@code mo_wordEq}, pinned
   * GHC 9.14 {@code StgToCmm/Prim.hs}); the emitter in {@link EqAddrFamily}
   * delegates to {@code ghcjvm.rts.Addr#eq(Addr)} and delivers 1/0 on the
   * word lane. Pure straight-line lowering with no park and no control
   * effect, so the ordinary emitter path applies (no Codegen-owned
   * dispatch). Cross-profile comparison is false in both orders inside
   * {@code Addr.eq} (G1: NULLADDR-M2)
   * (target-defined, pre-existing {@code Addr} contract).
   *
   * <p>W2-R1 ADDR-ORD adds the unsigned order row ({@code ltAddr#}, {@code
   * leAddr#}, {@code gtAddr#}, {@code geAddr#}, GHC {@code mo_wordULt} and
   * friends) plus {@code neAddr#} (inverted {@code eq}), same (2, 1) shape.
   */
  private static void registerEqAddrFamily() {
    Map<String, Emitter> e = new EqAddrFamily().emitters();
    compareSpec(e, "eqAddr#", Rep.ADDR);
    compareSpec(e, "ltAddr#", Rep.ADDR);
    compareSpec(e, "leAddr#", Rep.ADDR);
    compareSpec(e, "gtAddr#", Rep.ADDR);
    compareSpec(e, "geAddr#", Rep.ADDR);
    compareSpec(e, "neAddr#", Rep.ADDR);
  }

  /**
   * HELLO {@code readWideCharOffAddr#} ({@code Addr# -> Int# -> State# s ->
   * (# State# s, Char# #)}, saturated shape (3, 2)): reads the 32-bit
   * WideChar at element {@code index} (GHC scales by the 4-byte width) by
   * delegating to {@link ghcjvm.rts.Addr#readWideCharOff(long)}. Pure
   * straight-line lowering with no park and no control effect, so the
   * ordinary emitter path applies (no Codegen-owned dispatch): the
   * reference-lane operand is the {@code Addr} object, the word lane the
   * element index, and the {@code Char#} result rides the word lane (no
   * separate Char lane yet, like {@code readWideCharArray#}). Native
   * addresses read little-endian and zero-extend; pure and static
   * addresses refuse inside {@code Addr.readWideCharOff}
   * (target-defined). Post-S2b: the emitter lives on
   * {@link WideCharFamily}; this file keeps the {@code Spec} shape.
   */
  private static void registerWideCharOffAddrFamily() {
    Map<String, Emitter> e = new WideCharFamily().emitters();
    SPECS.put("readWideCharOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "readWideCharOffAddr#")));
  }

  /**
   * PRIMOP-FAM-READWORD8 {@code readWord8OffAddr#} ({@code Addr# -> Int# ->
   * State# s -> (# State# s, Word8# #)}, saturated shape (3, 2)): reads the
   * byte at element {@code index} (Word8 width is 1, so the index is the
   * byte offset, no scaling) by delegating to the shared 1-byte native
   * path {@link ghcjvm.rts.Addr#readInt8Off(long)} and zero-extending into
   * the word lane. Pure straight-line lowering with no park and no control
   * effect, so the ordinary emitter path applies (no Codegen-owned
   * dispatch): the reference-lane operand is the {@code Addr} object, the
   * word lane the element index, and the {@code Word8#} result rides the
   * word lane (long slot, like {@code readWord8Array#}). Native addresses
   * read the byte; pure and static addresses refuse inside {@code
   * Addr.readInt8Off} (target-defined), naming the shared {@code
   * readInt8OffAddr#} read path. Post-S2b: the emitter lives on
   * {@link ReadWord8Family}; this file keeps the {@code Spec} shape.
   */
  private static void registerReadWord8OffAddrFamily() {
    Map<String, Emitter> e = new ReadWord8Family().emitters();
    SPECS.put("readWord8OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD8),
        need(e, "readWord8OffAddr#")));
  }

  /**
   * WRITEWORD8 {@code writeWord8OffAddr#} ({@code Addr# -> Int# -> Word8# ->
   * State# s -> State# s}, saturated shape (4, 1)): stores the low 8 bits of
   * the value at {@code base+offset} (GHC byte offset, no element scaling)
   * by delegating to {@link ghcjvm.rts.Addr#writeInt8Off(long, byte)}. Pure
   * straight-line lowering with no park and no control effect, so the
   * ordinary emitter path applies (no Codegen-owned dispatch): the
   * reference-lane operand is the {@code Addr} object, the word lanes the
   * offset and the value, and the {@code State#} result is zero-width
   * (elided). The emitter truncates the value lane ({@code l2i+i2b},
   * mirroring {@code ByteArrayOps.writeWord8}'s {@code (byte) v}); pure and
   * static addresses refuse inside {@code Addr.writeInt8Off}
   * (target-defined). Post-S2b: the emitter lives on
   * {@link WriteWord8Family}; this file keeps the {@code Spec} shape.
   */
  private static void registerWriteWord8OffAddrFamily() {
    Map<String, Emitter> e = new WriteWord8Family().emitters();
    SPECS.put("writeWord8OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD8, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddr#")));
  }

  /**
   * INDEXCHAR {@code indexCharOffAddr#} ({@code Addr# -> Int# -> Char#},
   * saturated shape (2, 1)): reads the byte at element {@code index} (Char
   * width is 1, so the index is the byte offset, no scaling) by delegating
   * to {@link ghcjvm.rts.Addr#readCharOff(long)} and widening into the
   * {@code Char#} word lane. Pure straight-line lowering with no park and
   * no control effect, so the ordinary emitter path applies (no
   * Codegen-owned dispatch). Static literals only; pure and native
   * addresses remain refused in {@code Addr}.
   */
  private static void registerIndexCharOffAddrFamily() {
    Map<String, Emitter> e = new IndexCharFamily().emitters();
    SPECS.put("indexCharOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD),
        need(e, "indexCharOffAddr#")));
  }

  /**
   * OFFADDR 18-op slice (Goal 0024 P3, C3 GO/GO-R): 8-bit rows delegate
   * to {@link ghcjvm.rts.Addr#readInt8Off(long)}/{@code writeInt8Off}
   * (byte offset, no scaling) with emitter-side sign/zero extension;
   * 32-bit/Float rows delegate to {@link
   * ghcjvm.rts.Addr#readWideCharOff(long)}/{@code writeWideCharOff}
   * (element index scaled x4, R-32) with Int32 sign re-extension and
   * bit-exact Float passthrough. Pure {@code index*} emits the same
   * load (F-P1); bounds fail closed (F-B1). Ordinary emitters, no
   * park, no control effect; emitters live on {@link OffAddrFamily}.
   */
  private static void registerOffAddrFamily() {
    Map<String, Emitter> e = new OffAddrFamily().emitters();
    SPECS.put("readInt8OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT8),
        need(e, "readInt8OffAddr#")));
    SPECS.put("writeInt8OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT8, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeInt8OffAddr#")));
    SPECS.put("readCharOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "readCharOffAddr#")));
    SPECS.put("writeCharOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeCharOffAddr#")));
    SPECS.put("readWord8OffAddrAsChar#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "readWord8OffAddrAsChar#")));
    SPECS.put("writeWord8OffAddrAsChar#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsChar#")));
    SPECS.put("readInt32OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32),
        need(e, "readInt32OffAddr#")));
    SPECS.put("readWord32OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32),
        need(e, "readWord32OffAddr#")));
    SPECS.put("writeInt32OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeInt32OffAddr#")));
    SPECS.put("writeWord32OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord32OffAddr#")));
    SPECS.put("readFloatOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT),
        need(e, "readFloatOffAddr#")));
    SPECS.put("writeFloatOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeFloatOffAddr#")));
    SPECS.put("indexInt8OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT8),
        need(e, "indexInt8OffAddr#")));
    SPECS.put("indexWord8OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD8),
        need(e, "indexWord8OffAddr#")));
    SPECS.put("indexWord8OffAddrAsChar#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD),
        need(e, "indexWord8OffAddrAsChar#")));
    SPECS.put("indexInt32OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT32),
        need(e, "indexInt32OffAddr#")));
    SPECS.put("indexWord32OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD32),
        need(e, "indexWord32OffAddr#")));
    SPECS.put("indexFloatOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.FLOAT),
        need(e, "indexFloatOffAddr#")));
  }

  /**
   * MUTABLECONTENTS {@code mutableByteArrayContents#} ({@code
   * MutableByteArray# s -> Addr#}, saturated shape (1, 1)): exposes the
   * pinned array's storage as a native {@code Addr#} by delegating to
   * {@link ghcjvm.rts.ByteArrayOps#mutableByteArrayContents(Object)}.
   * Pure straight-line lowering with no park and no control effect, so
   * the ordinary emitter path applies (no Codegen-owned dispatch). The
   * RTS refuses unpinned, frozen, and invalid-type operands before any
   * pin mutation; existing addresses retain their original storage
   * after replacement/unpin.
   */
  private static void registerMutableByteArrayContentsFamily() {
    Map<String, Emitter> e = new MutableByteArrayContentsFamily().emitters();
    SPECS.put("mutableByteArrayContents#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.ADDR),
        need(e, "mutableByteArrayContents#")));
  }

  /**
   * PREFETCH 16 cache-hint erasures (Goal 0024 P1, C2 READY): non-faulting,
   * non-forcing hints (PPC parity) lowered to empty emitters. No argument
   * is read, nothing is ENTERed, nothing is dereferenced; the ordered
   * application is the {@code ReadWriteEffect} barrier. Locality levels
   * lower identically. Emitters live on {@link PrefetchFamily}.
   */
  private static void registerPrefetchFamily() {
    Map<String, Emitter> e = new PrefetchFamily().emitters();
    SPECS.put("prefetchByteArray0#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchByteArray0#")));
    SPECS.put("prefetchByteArray1#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchByteArray1#")));
    SPECS.put("prefetchByteArray2#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchByteArray2#")));
    SPECS.put("prefetchByteArray3#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchByteArray3#")));
    SPECS.put("prefetchMutableByteArray0#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchMutableByteArray0#")));
    SPECS.put("prefetchMutableByteArray1#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchMutableByteArray1#")));
    SPECS.put("prefetchMutableByteArray2#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchMutableByteArray2#")));
    SPECS.put("prefetchMutableByteArray3#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchMutableByteArray3#")));
    SPECS.put("prefetchAddr0#", new Spec(3, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchAddr0#")));
    SPECS.put("prefetchAddr1#", new Spec(3, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchAddr1#")));
    SPECS.put("prefetchAddr2#", new Spec(3, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchAddr2#")));
    SPECS.put("prefetchAddr3#", new Spec(3, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchAddr3#")));
    SPECS.put("prefetchValue0#", new Spec(2, 1,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchValue0#")));
    SPECS.put("prefetchValue1#", new Spec(2, 1,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchValue1#")));
    SPECS.put("prefetchValue2#", new Spec(2, 1,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchValue2#")));
    SPECS.put("prefetchValue3#", new Spec(2, 1,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID),
        need(e, "prefetchValue3#")));
  }

  /**
   * WIDEWRITE {@code writeWideCharOffAddr#} ({@code Addr# -> Int# ->
   * Char# -> State# s -> State# s}, saturated shape (4, 1)): stores the
   * low 32 bits at element {@code index} (index*4 byte offset, no
   * scaling beyond the width) by delegating to {@link
   * ghcjvm.rts.Addr#writeWideCharOff(long, long)}. Pure straight-line
   * lowering with no park and no control effect, so the ordinary
   * emitter path applies (no Codegen-owned dispatch). The source
   * ReadWriteEffect is preserved: the ordinary emitter is NOT a pure
   * write.
   */
  private static void registerWriteWideCharOffAddrFamily() {
    Map<String, Emitter> e = new WriteWideCharFamily().emitters();
    SPECS.put("writeWideCharOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWideCharOffAddr#")));
  }

  /**
   * IMMUTABLECONTENTS {@code byteArrayContents#} ({@code ByteArray# ->
   * Addr#}, saturated shape (1, 1)): exposes a frozen pinned array's
   * canonical storage as a native {@code Addr#} by delegating to {@link
   * ghcjvm.rts.ByteArrayOps#byteArrayContents(Object)}. Pure
   * straight-line lowering with no park and no control effect, so the
   * ordinary emitter path applies (no Codegen-owned dispatch). Frozen
   * payload mutation stays refused; existing addresses retain their
   * original storage after replacement/unpin.
   */
  private static void registerByteArrayContentsFamily() {
    Map<String, Emitter> e = new ByteArrayContentsFamily().emitters();
    SPECS.put("byteArrayContents#", new Spec(1, 1,
        List.of(Rep.UNLIFTED), List.of(Rep.ADDR),
        need(e, "byteArrayContents#")));
  }

  /**
   * KEEPALIVE keepAlive# (Goal 0024 alloca-path barrier): kept object,
   * State# token, and action over (reference, void, reference) with one
   * lifted result. The kept lane is levity-polymorphic ({@link #argRepPoly});
   * the representative here is LIFTED. Lowering is Codegen-owned via
   * KeepAliveFamily (the action runs under the keeper frame), so the Spec
   * emitter throws.
   */
  private static void registerKeepAliveFamily() {
    Map<String, Emitter> e = new KeepAliveFamily().emitters();
    SPECS.put("keepAlive#", new Spec(3, 1,
        List.of(Rep.LIFTED, Rep.VOID, Rep.LIFTED), List.of(Rep.LIFTED),
        need(e, "keepAlive#")));
  }

  /**
   * Goal 0024 weak-family Spec rows (pinned GHC 9.14 {@code primops.txt.pp}
   * MkWeakOp/MkWeakNoFinalizerOp/AddCFinalizerToWeakOp/DeRefWeakOp/
   * FinalizeWeakOp). Key/value levpoly positions carry representative
   * {@link Rep#LIFTED} plus {@link #argRepPoly}; the finalizer function and
   * the finalize action result are concrete {@link Rep#LIFTED}; {@code Weak#}
   * positions are {@link Rep#UNLIFTED} reference lanes; {@code State#} is
   * {@link Rep#VOID}; flags are {@link Rep#INT} word lanes. Every emitter
   * throws (Codegen-owned handlers on {@link WeakFamily}).
   */
  private static void registerWeakFamily() {
    Map<String, Emitter> e = new WeakFamily().emitters();
    SPECS.put("mkWeak#", new Spec(4, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "mkWeak#")));
    SPECS.put("mkWeakNoFinalizer#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "mkWeakNoFinalizer#")));
    SPECS.put("addCFinalizerToWeak#", new Spec(6, 2,
        List.of(Rep.ADDR, Rep.ADDR, Rep.INT, Rep.ADDR, Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT),
        need(e, "addCFinalizerToWeak#")));
    SPECS.put("deRefWeak#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED),
        need(e, "deRefWeak#")));
    SPECS.put("finalizeWeak#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.INT, Rep.LIFTED),
        need(e, "finalizeWeak#")));
  }

  // Goal 0024 B1 (F-N1-narrow): setAddrRange# bulk fill over Addr.
  private static void registerBulkFamily() {
    Map<String, Emitter> e = new BulkFamily().emitters();
    SPECS.put("setAddrRange#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "setAddrRange#")));
  }

  /**
   * Goal 0024 bytearray-atomic: ten MutableByteArray# atomics (ADR 0022
   * D4). Element-indexed lanes; results carry the witness. Ordinary
   * emitters on {@code ByteArrayAtomicFamily} (no handlers, no control
   * effects, no parks).
   */
  private static void registerByteArrayAtomicFamily() {
    Map<String, Emitter> e = new ByteArrayAtomicFamily().emitters();
    SPECS.put("atomicReadIntArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "atomicReadIntArray#")));
    SPECS.put("atomicWriteIntArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "atomicWriteIntArray#")));
    SPECS.put("casIntArray#", new Spec(5, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.INT), need(e, "casIntArray#")));
    SPECS.put("casInt32Array#", new Spec(5, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.INT32, Rep.VOID),
        List.of(Rep.VOID, Rep.INT32), need(e, "casInt32Array#")));
    SPECS.put("casInt64Array#", new Spec(5, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.INT64, Rep.VOID),
        List.of(Rep.VOID, Rep.INT64), need(e, "casInt64Array#")));
    SPECS.put("fetchAddIntArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.INT), need(e, "fetchAddIntArray#")));
    SPECS.put("fetchSubIntArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.INT), need(e, "fetchSubIntArray#")));
    SPECS.put("fetchAndIntArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.INT), need(e, "fetchAndIntArray#")));
    SPECS.put("fetchOrIntArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.INT), need(e, "fetchOrIntArray#")));
    SPECS.put("fetchXorIntArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
        List.of(Rep.VOID, Rep.INT), need(e, "fetchXorIntArray#")));
  }

  /**
   * Goal 0024 S1 stable pointers: carriers ride the ADDR lane
   * (StableTable.StablePtr objects); payload positions are levpoly
   * (representative LIFTED plus argRepPoly/resultRepPoly). Ordinary
   * emitters on {@code StablePtrFamily}; no handlers, no control
   * effects, no parks. Casts/native transport stay refused (F-S2).
   */
  private static void registerStablePtrFamily() {
    Map<String, Emitter> e = new StablePtrFamily().emitters();
    SPECS.put("makeStablePtr#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "makeStablePtr#")));
    SPECS.put("deRefStablePtr#", new Spec(2, 2,
        List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        need(e, "deRefStablePtr#")));
    SPECS.put("eqStablePtr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.ADDR), List.of(Rep.INT), need(e, "eqStablePtr#")));
  }

  /**
   * Goal 0024 P6 offaddr64: thirty 64-bit OffAddr read/write/index
   * lanes (Int/Word/Int64/Word64/Double element + Word8As). Int/Word
   * are 64-bit on this profile; Double is raw-bits identity (rides
   * the long lane). Ordinary emitters on {@code OffAddr64Family}.
   */
  private static void registerOffAddr64Family() {
    Map<String, Emitter> e = new OffAddr64Family().emitters();
    SPECS.put("readIntOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "readIntOffAddr#")));
    SPECS.put("writeIntOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeIntOffAddr#")));
    SPECS.put("indexIntOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT), need(e, "indexIntOffAddr#")));
    SPECS.put("readWordOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "readWordOffAddr#")));
    SPECS.put("writeWordOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWordOffAddr#")));
    SPECS.put("indexWordOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD), need(e, "indexWordOffAddr#")));
    SPECS.put("readInt64OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT64),
        need(e, "readInt64OffAddr#")));
    SPECS.put("writeInt64OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT64, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeInt64OffAddr#")));
    SPECS.put("indexInt64OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT64), need(e, "indexInt64OffAddr#")));
    SPECS.put("readWord64OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD64),
        need(e, "readWord64OffAddr#")));
    SPECS.put("writeWord64OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD64, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord64OffAddr#")));
    SPECS.put("indexWord64OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD64), need(e, "indexWord64OffAddr#")));
    SPECS.put("readDoubleOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.DOUBLE),
        need(e, "readDoubleOffAddr#")));
    SPECS.put("writeDoubleOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.DOUBLE, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeDoubleOffAddr#")));
    SPECS.put("indexDoubleOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.DOUBLE), need(e, "indexDoubleOffAddr#")));
    SPECS.put("readWord8OffAddrAsInt#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "readWord8OffAddrAsInt#")));
    SPECS.put("writeWord8OffAddrAsInt#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsInt#")));
    SPECS.put("indexWord8OffAddrAsInt#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT), need(e, "indexWord8OffAddrAsInt#")));
    SPECS.put("readWord8OffAddrAsWord#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "readWord8OffAddrAsWord#")));
    SPECS.put("writeWord8OffAddrAsWord#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsWord#")));
    SPECS.put("indexWord8OffAddrAsWord#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD), need(e, "indexWord8OffAddrAsWord#")));
    SPECS.put("readWord8OffAddrAsInt64#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT64),
        need(e, "readWord8OffAddrAsInt64#")));
    SPECS.put("writeWord8OffAddrAsInt64#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT64, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsInt64#")));
    SPECS.put("indexWord8OffAddrAsInt64#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT64), need(e, "indexWord8OffAddrAsInt64#")));
    SPECS.put("readWord8OffAddrAsWord64#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD64),
        need(e, "readWord8OffAddrAsWord64#")));
    SPECS.put("writeWord8OffAddrAsWord64#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD64, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsWord64#")));
    SPECS.put("indexWord8OffAddrAsWord64#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD64),
        need(e, "indexWord8OffAddrAsWord64#")));
    SPECS.put("readWord8OffAddrAsDouble#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.DOUBLE),
        need(e, "readWord8OffAddrAsDouble#")));
    SPECS.put("writeWord8OffAddrAsDouble#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.DOUBLE, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsDouble#")));
    SPECS.put("indexWord8OffAddrAsDouble#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.DOUBLE),
        need(e, "indexWord8OffAddrAsDouble#")));
  }

  /**
   * OFFADDR32BYTE thirteen 32-bit byte-offset lanes (Goal 0024 P7): 12
   * Word8As read/write/index rows over the adopted
   * Addr.readInt32OffAt/writeInt32OffAt seam plus indexWideCharOffAddr#
   * over the existing Addr.readWideCharOff (R-32). Ordinary emitters.
   */
  private static void registerOffAddr32ByteFamily() {
    Map<String, Emitter> e = new OffAddr32ByteFamily().emitters();
    SPECS.put("readWord8OffAddrAsWideChar#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "readWord8OffAddrAsWideChar#")));
    SPECS.put("writeWord8OffAddrAsWideChar#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsWideChar#")));
    SPECS.put("indexWord8OffAddrAsWideChar#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD),
        need(e, "indexWord8OffAddrAsWideChar#")));
    SPECS.put("readWord8OffAddrAsInt32#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32),
        need(e, "readWord8OffAddrAsInt32#")));
    SPECS.put("writeWord8OffAddrAsInt32#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsInt32#")));
    SPECS.put("indexWord8OffAddrAsInt32#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT32),
        need(e, "indexWord8OffAddrAsInt32#")));
    SPECS.put("readWord8OffAddrAsWord32#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32),
        need(e, "readWord8OffAddrAsWord32#")));
    SPECS.put("writeWord8OffAddrAsWord32#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsWord32#")));
    SPECS.put("indexWord8OffAddrAsWord32#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD32),
        need(e, "indexWord8OffAddrAsWord32#")));
    SPECS.put("readWord8OffAddrAsFloat#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT),
        need(e, "readWord8OffAddrAsFloat#")));
    SPECS.put("writeWord8OffAddrAsFloat#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsFloat#")));
    SPECS.put("indexWord8OffAddrAsFloat#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.FLOAT),
        need(e, "indexWord8OffAddrAsFloat#")));
    SPECS.put("indexWideCharOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD),
        need(e, "indexWideCharOffAddr#")));
  }

  /**
   * OFFADDR16 twelve 16-bit lanes (Goal 0024 Root16): element and
   * Word8As Int16/Word16 read/write/index rows. Ordinary emitters.
   */
  private static void registerOffAddr16Family() {
    Map<String, Emitter> e = new OffAddr16Family().emitters();
    SPECS.put("readInt16OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT16),
        need(e, "readInt16OffAddr#")));
    SPECS.put("writeInt16OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT16, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeInt16OffAddr#")));
    SPECS.put("indexInt16OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT16),
        need(e, "indexInt16OffAddr#")));
    SPECS.put("readWord16OffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD16),
        need(e, "readWord16OffAddr#")));
    SPECS.put("writeWord16OffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD16, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord16OffAddr#")));
    SPECS.put("indexWord16OffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD16),
        need(e, "indexWord16OffAddr#")));
    SPECS.put("readWord8OffAddrAsInt16#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT16),
        need(e, "readWord8OffAddrAsInt16#")));
    SPECS.put("writeWord8OffAddrAsInt16#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.INT16, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsInt16#")));
    SPECS.put("indexWord8OffAddrAsInt16#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT16),
        need(e, "indexWord8OffAddrAsInt16#")));
    SPECS.put("readWord8OffAddrAsWord16#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD16),
        need(e, "readWord8OffAddrAsWord16#")));
    SPECS.put("writeWord8OffAddrAsWord16#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD16, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsWord16#")));
    SPECS.put("indexWord8OffAddrAsWord16#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD16),
        need(e, "indexWord8OffAddrAsWord16#")));
  }

  /**
   * CONCURRENCY yield# (Goal 0024): State# only, both lanes zero-width.
   * Codegen-owned {@code ConcurrencyFamily} handler; the Spec emitter
   * refuses (DelayFamily precedent). Not a control effect.
   */
  private static void registerConcurrencyFamily() {
    Map<String, Emitter> e = new ConcurrencyFamily().emitters();
    SPECS.put("yield#", new Spec(1, 1,
        List.of(Rep.VOID), List.of(Rep.VOID), need(e, "yield#")));
  }

  /**
   * OFFADDRATOMIC nine Addr word-atomic lanes (Goal 0024 W6): read/write/
   * CAS/exchange/fetchAdd/fetchSub/fetchAnd/fetchOr/fetchXor over the
   * adopted Addr word-atomic seam (single INVOKEVIRTUAL pins, no
   * double-invoke). Ordinary emitters.
   */
  private static void registerOffAddrAtomicFamily() {
    Map<String, Emitter> e = new OffAddrAtomicFamily().emitters();
    SPECS.put("atomicReadWordAddr#", new Spec(2, 2,
        List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "atomicReadWordAddr#")));
    SPECS.put("atomicWriteWordAddr#", new Spec(3, 1,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        need(e, "atomicWriteWordAddr#")));
    SPECS.put("atomicCasWordAddr#", new Spec(4, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.WORD, Rep.VOID),
        List.of(Rep.VOID, Rep.WORD), need(e, "atomicCasWordAddr#")));
    SPECS.put("atomicExchangeWordAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "atomicExchangeWordAddr#")));
    SPECS.put("fetchAddWordAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "fetchAddWordAddr#")));
    SPECS.put("fetchSubWordAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "fetchSubWordAddr#")));
    SPECS.put("fetchAndWordAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "fetchAndWordAddr#")));
    SPECS.put("fetchOrWordAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "fetchOrWordAddr#")));
    SPECS.put("fetchXorWordAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "fetchXorWordAddr#")));
  }

  /**
   * ADDRCOPY two Addr copies (Goal 0024 W5, S2): overlapping and
   * non-overlapping Addr-to-Addr copies over {@code AddrCopyOps}.
   */
  private static void registerAddrCopyFamily() {
    Map<String, Emitter> e = new AddrCopyFamily().emitters();
    SPECS.put("copyAddrToAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "copyAddrToAddr#")));
    SPECS.put("copyAddrToAddrNonOverlapping#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "copyAddrToAddrNonOverlapping#")));
  }

  /**
   * BYTEARRAYADDRCOPY three ByteArray&lt;-&gt;Addr copies (Goal 0024 W5,
   * S3): array element lanes are UNLIFTED carriers (copyByteArray#
   * precedent) over {@code ByteArrayAddrCopyOps}.
   */
  private static void registerByteArrayAddrCopyFamily() {
    Map<String, Emitter> e = new ByteArrayAddrCopyFamily().emitters();
    SPECS.put("copyByteArrayToAddr#", new Spec(5, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "copyByteArrayToAddr#")));
    SPECS.put("copyMutableByteArrayToAddr#", new Spec(5, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "copyMutableByteArrayToAddr#")));
    SPECS.put("copyAddrToByteArray#", new Spec(5, 1,
        List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "copyAddrToByteArray#")));
  }

  /**
   * ETCTRACE trio (Goal 0024): event/binary/marker out-of-line primcalls
   * over {@code TraceSink} (trio-only; M1 saturation/refusal in source).
   */
  private static void registerEtcTraceFamily() {
    Map<String, Emitter> e = new EtcTraceFamily().emitters();
    SPECS.put("traceEvent#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "traceEvent#")));
    SPECS.put("traceBinaryEvent#", new Spec(3, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "traceBinaryEvent#")));
    SPECS.put("traceMarker#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "traceMarker#")));
  }

  /**
   * NATIVEMATH 34 foreign math primops (Goal 0024 W1, Batch B): sixteen
   * unary {@code Double#}, sixteen unary {@code Float#}, plus {@code **##}
   * and {@code powerFloat#}, over the frozen {@code NativeMath} libm seam.
   * Raw-bit word lanes both sides; ordinary emitters on
   * {@code NativeMathFamily}, no handlers, no control effect.
   */
  private static void registerNativeMathFamily() {
    Map<String, Emitter> e = new NativeMathFamily().emitters();
    SPECS.put("expDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "expDouble#")));
    SPECS.put("expm1Double#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "expm1Double#")));
    SPECS.put("logDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "logDouble#")));
    SPECS.put("log1pDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "log1pDouble#")));
    SPECS.put("sinDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "sinDouble#")));
    SPECS.put("cosDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "cosDouble#")));
    SPECS.put("tanDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "tanDouble#")));
    SPECS.put("asinDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "asinDouble#")));
    SPECS.put("acosDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "acosDouble#")));
    SPECS.put("atanDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "atanDouble#")));
    SPECS.put("sinhDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "sinhDouble#")));
    SPECS.put("coshDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "coshDouble#")));
    SPECS.put("tanhDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "tanhDouble#")));
    SPECS.put("asinhDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "asinhDouble#")));
    SPECS.put("acoshDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "acoshDouble#")));
    SPECS.put("atanhDouble#", new Spec(1, 1,
        List.of(Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "atanhDouble#")));
    SPECS.put("**##", new Spec(2, 1,
        List.of(Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE), need(e, "**##")));
    SPECS.put("expFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "expFloat#")));
    SPECS.put("expm1Float#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "expm1Float#")));
    SPECS.put("logFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "logFloat#")));
    SPECS.put("log1pFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "log1pFloat#")));
    SPECS.put("sinFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "sinFloat#")));
    SPECS.put("cosFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "cosFloat#")));
    SPECS.put("tanFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "tanFloat#")));
    SPECS.put("asinFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "asinFloat#")));
    SPECS.put("acosFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "acosFloat#")));
    SPECS.put("atanFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "atanFloat#")));
    SPECS.put("sinhFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "sinhFloat#")));
    SPECS.put("coshFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "coshFloat#")));
    SPECS.put("tanhFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "tanhFloat#")));
    SPECS.put("asinhFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "asinhFloat#")));
    SPECS.put("acoshFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "acoshFloat#")));
    SPECS.put("atanhFloat#", new Spec(1, 1,
        List.of(Rep.FLOAT), List.of(Rep.FLOAT), need(e, "atanhFloat#")));
    SPECS.put("powerFloat#", new Spec(2, 1,
        List.of(Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT), need(e, "powerFloat#")));
  }

  /**
   * MINMAX 4 float min/max (Goal 0024 fp-exact slice, Q4-YES adopted
   * JVM-Math facet): binary Double/Float emitters over
   * {@code MinMaxFamily}. Decode rows stay P2b-owned (not duplicated).
   */
  private static void registerMinMaxFamily() {
    Map<String, Emitter> e = new MinMaxFamily().emitters();
    doubleBinarySpec(e, "minDouble#");
    doubleBinarySpec(e, "maxDouble#");
    floatBinarySpec(e, "minFloat#");
    floatBinarySpec(e, "maxFloat#");
  }

  /**
   * F-A2 {@code readAddrOffAddr#} ({@code Addr# -> Int# -> State# s ->
   * (# State# s, Addr# #)}): trusted-cell pointer load over {@code
   * AddrPointerFamily} (source-scoped table, volatile acquire before the
   * raw load; unregistered/stale/closed refuse). IPE link path.
   */
  private static void registerAddrPointerFamily() {
    Map<String, Emitter> e = new AddrPointerFamily().emitters();
    SPECS.put("readAddrOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readAddrOffAddr#")));
  }

  /**
   * L2a offaddr-pointer 7 (Goal 0024 full campaign): offaddr-carrier
   * Addr-target pointer loads/stores on the frozen F-A2 trusted-cell
   * contract plus bit-preserving Addr&lt;-&gt;Int coercions, over
   * {@code OffAddrPointerFamily} emitters.
   */
  private static void registerOffAddrPointerFamily() {
    Map<String, Emitter> e = new OffAddrPointerFamily().emitters();
    SPECS.put("indexAddrOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexAddrOffAddr#")));
    SPECS.put("writeAddrOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeAddrOffAddr#")));
    SPECS.put("indexWord8OffAddrAsAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexWord8OffAddrAsAddr#")));
    SPECS.put("readWord8OffAddrAsAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readWord8OffAddrAsAddr#")));
    SPECS.put("writeWord8OffAddrAsAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsAddr#")));
    SPECS.put("addr2Int#", new Spec(1, 1,
        List.of(Rep.ADDR), List.of(Rep.INT), need(e, "addr2Int#")));
    SPECS.put("int2Addr#", new Spec(1, 1,
        List.of(Rep.INT), List.of(Rep.ADDR), need(e, "int2Addr#")));
  }

  /**
   * L2b bytearray-pointer 6 (Goal 0024 full campaign):
   * bytearray-carrier Addr-target pointer loads/stores on the frozen
   * F-A2-BA source-scoped trusted-cell contract, over {@code
   * ByteArrayPointerFamily} emitters.
   */
  private static void registerByteArrayPointerFamily() {
    Map<String, Emitter> e = new ByteArrayPointerFamily().emitters();
    SPECS.put("indexAddrArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexAddrArray#")));
    SPECS.put("readAddrArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readAddrArray#")));
    SPECS.put("writeAddrArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeAddrArray#")));
    SPECS.put("indexWord8ArrayAsAddr#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexWord8ArrayAsAddr#")));
    SPECS.put("readWord8ArrayAsAddr#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readWord8ArrayAsAddr#")));
    SPECS.put("writeWord8ArrayAsAddr#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8ArrayAsAddr#")));
  }

  /**
   * F-CAS32/64 narrow-Addr CAS 2 (Goal 0024 full campaign): single strong
   * witness compare-and-exchange over {@code NarrowAddrCasFamily} emitters.
   * Logical reps exactly WORD32/WORD64 per table/vendor rows 612/613.
   */
  private static void registerNarrowAddrCasFamily() {
    Map<String, Emitter> e = new NarrowAddrCasFamily().emitters();
    SPECS.put("atomicCasWord32Addr#", new Spec(4, 2,
        List.of(Rep.ADDR, Rep.WORD32, Rep.WORD32, Rep.VOID),
        List.of(Rep.VOID, Rep.WORD32),
        need(e, "atomicCasWord32Addr#")));
    SPECS.put("atomicCasWord64Addr#", new Spec(4, 2,
        List.of(Rep.ADDR, Rep.WORD64, Rep.WORD64, Rep.VOID),
        List.of(Rep.VOID, Rep.WORD64),
        need(e, "atomicCasWord64Addr#")));
  }

  /**
   * SubwordAddrCas 2 (Goal 0024 narrow-Addr gate, post-green
   * registration): 8/16-bit CAS over {@code SubwordAddrCasFamily}
   * emitters into {@code ghcjvm.rts.SubwordAddrCasOps}, the thin
   * delegate over the single gated {@code NarrowAddrCasOps} path
   * (exactly one narrow-CAS implementation, never a fork).
   * Each name is registered ONCE: Narrow keeps 32/64, Subword owns
   * 8/16. {@code NarrowAddrCasFamily}'s 8/16 emitter-map entries
   * remain its unit contract (exact-emitters check) but are not
   * SPECS-referenced. Logical reps exactly WORD8/WORD16 per pinned
   * CasAddrOp_Word8/16 rows.
   */
  private static void registerSubwordAddrCasFamily() {
    Map<String, Emitter> e = new SubwordAddrCasFamily().emitters();
    SPECS.put("atomicCasWord8Addr#", new Spec(4, 2,
        List.of(Rep.ADDR, Rep.WORD8, Rep.WORD8, Rep.VOID),
        List.of(Rep.VOID, Rep.WORD8),
        need(e, "atomicCasWord8Addr#")));
    SPECS.put("atomicCasWord16Addr#", new Spec(4, 2,
        List.of(Rep.ADDR, Rep.WORD16, Rep.WORD16, Rep.VOID),
        List.of(Rep.VOID, Rep.WORD16),
        need(e, "atomicCasWord16Addr#")));
  }

  /**
   * AnnotateStack 1 (Goal 0024 row 713): {@code annotateStack# :: b ->
   * (State# s -> (# State# s, a_reppoly #)) -> State# s -> (# State# s,
   * a_reppoly #)}. Representative LIFTED lanes with {@link
   * #resultRepPoly} on the value position (catch# precedent); the
   * per-site word/ref geometry comes from the document result reps at
   * emission. The SPECS emitter is the family's throwing codegen-owned
   * stub: real emission routes through the Codegen handlers table
   * (family must be listed there), which pushes the per-site {@code
   * AnnotateStackFrame} and enters the action.
   */
  private static void registerAnnotateStackFamily() {
    Map<String, Emitter> e = new AnnotateStackFamily().emitters();
    SPECS.put("annotateStack#", new Spec(3, 2,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED),
        need(e, "annotateStack#")));
  }

  /**
   * ThreadObserve 1 (Goal 0024 M1): {@code listThreads# :: State#
   * RealWorld -> (# State# RealWorld, Array# ThreadId# #)}. Zero-width
   * state arg (no lane read); UNLIFTED array result. The emitter reads
   * the running fiber from local slot 1 (myThreadId# precedent) and
   * calls the M1 census entry, returning a fresh frozen HsArray of
   * canonical holders. Never parks, never a control effect.
   */
  private static void registerThreadObserveFamily() {
    Map<String, Emitter> e = new ThreadObserveFamily().emitters();
    SPECS.put("listThreads#", new Spec(1, 2,
        List.of(Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "listThreads#")));
  }

  /**
   * PromptTag 2 (Goal 0024 control port): {@code newPromptTag# :: State#
   * -> (# State#, PromptTag# #)} and {@code prompt# :: PromptTag# -> IO
   * action -> State# -> (# State#, a #)}. Tag carrier is UNLIFTED; the
   * action and result are concrete LIFTED (bare {@code a} is lifted,
   * betaTyVarSpec precedent). {@code prompt#} emits through the Codegen
   * handlers table (family must be listed there).
   */
  private static void registerPromptTagFamily() {
    Map<String, Emitter> e = new PromptTagFamily().emitters();
    SPECS.put("newPromptTag#", new Spec(1, 2,
        List.of(Rep.VOID),
        List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "newPromptTag#")));
    SPECS.put("prompt#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED),
        need(e, "prompt#")));
  }

  /**
   * Continuation 1 (Goal 0024 control port): {@code control0#} with a
   * representative {@code (3, 2, [UNLIFTED, LIFTED, VOID], [VOID,
   * LIFTED])} Spec. The representative result is INERT: observed
   * bundles are {@code []}, {@code [lifted]}, {@code
   * [int,double,lifted]}, so no fixed resultReps is honest. Admission
   * intercepts control0# before the fixed-size gate (dedicated branch
   * validating 3 args + concrete normalized bundle lanes + per-bank
   * capacity) and the bundle-aware handler emits from the op's actual
   * reps. Emits through the Codegen handlers table.
   */
  private static void registerContinuationFamily() {
    Map<String, Emitter> e = new ContinuationFamily().emitters();
    SPECS.put("control0#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID),
        List.of(Rep.VOID, Rep.LIFTED),
        need(e, "control0#")));
  }

  /**
   * NarrowByteArrayCas 2 (Goal 0024 full campaign): exact 1/2-byte
   * compare-and-swap over {@link NarrowByteArrayCasFamily} emitters
   * into {@code ghcjvm.rts.NarrowByteArrayCasOps}. Exact replacement,
   * State#/VOID token positions, UNLIFTED carrier, INT offset.
   */
  private static void registerNarrowByteArrayCasFamily() {
    Map<String, Emitter> e = new NarrowByteArrayCasFamily().emitters();
    SPECS.put("casInt8Array#", new Spec(5, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT8, Rep.INT8, Rep.VOID),
        List.of(Rep.VOID, Rep.INT8),
        need(e, "casInt8Array#")));
    SPECS.put("casInt16Array#", new Spec(5, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT16, Rep.INT16, Rep.VOID),
        List.of(Rep.VOID, Rep.INT16),
        need(e, "casInt16Array#")));
  }

  /**
   * AddrPointerAtomic 2 (Goal 0024 full campaign): typed 8-byte
   * pointer-cell CAS/exchange over {@link AddrPointerAtomicFamily}
   * emitters into {@code ghcjvm.rts.AddrPointerAtomicOps}. ADDR
   * lanes, State#/VOID token positions, witness-carrying
   * result tuples.
   */
  private static void registerAddrPointerAtomicFamily() {
    Map<String, Emitter> e = new AddrPointerAtomicFamily().emitters();
    SPECS.put("atomicCasAddrAddr#", new Spec(4, 2,
        List.of(Rep.ADDR, Rep.ADDR, Rep.ADDR, Rep.VOID),
        List.of(Rep.VOID, Rep.ADDR),
        need(e, "atomicCasAddrAddr#")));
    SPECS.put("atomicExchangeAddrAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.ADDR, Rep.VOID),
        List.of(Rep.VOID, Rep.ADDR),
        need(e, "atomicExchangeAddrAddr#")));
  }

  /**
   * StablePtrCell 12 (Goal 0024 full campaign): StablePtr# and
   * Word8-as-StablePtr index/read/write over ByteArray (UNLIFTED lane)
   * and OffAddr (ADDR lane) carriers. StablePtr# rides the ADDR lane
   * (StableTable.StablePtr objects, S1 convention). Exact replacement
   * and disjoint merge admitted; partial lifted overlap and cross-kind
   * intersection refuse (F-STAB + follow-up). Over {@code
   * StablePtrCellFamily} emitters.
   */
  private static void registerStablePtrCellFamily() {
    Map<String, Emitter> e = new StablePtrCellFamily().emitters();
    SPECS.put("indexStablePtrArray#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexStablePtrArray#")));
    SPECS.put("readStablePtrArray#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readStablePtrArray#")));
    SPECS.put("writeStablePtrArray#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeStablePtrArray#")));
    SPECS.put("indexWord8ArrayAsStablePtr#", new Spec(2, 1,
        List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexWord8ArrayAsStablePtr#")));
    SPECS.put("readWord8ArrayAsStablePtr#", new Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readWord8ArrayAsStablePtr#")));
    SPECS.put("writeWord8ArrayAsStablePtr#", new Spec(4, 1,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8ArrayAsStablePtr#")));
    SPECS.put("indexStablePtrOffAddr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexStablePtrOffAddr#")));
    SPECS.put("readStablePtrOffAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readStablePtrOffAddr#")));
    SPECS.put("writeStablePtrOffAddr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeStablePtrOffAddr#")));
    SPECS.put("indexWord8OffAddrAsStablePtr#", new Spec(2, 1,
        List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR),
        need(e, "indexWord8OffAddrAsStablePtr#")));
    SPECS.put("readWord8OffAddrAsStablePtr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        need(e, "readWord8OffAddrAsStablePtr#")));
    SPECS.put("writeWord8OffAddrAsStablePtr#", new Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID),
        need(e, "writeWord8OffAddrAsStablePtr#")));
  }

  /**
   * Thread 2 (Goal 0024 fork slice, first residents): {@code myThreadId#
   * :: State# RealWorld -> (# State# RealWorld, ThreadId# #)} reads the
   * running fiber's holder; {@code threadStatus# :: ThreadId# -> State#
   * RealWorld -> (# State# RealWorld, Int#, Int#, Int# #)} snapshots
   * (status, cap, locked). Over {@code ThreadFamily} emitters.
   */
  private static void registerThreadFamily() {
    Map<String, Emitter> e = new ThreadFamily().emitters();
    SPECS.put("myThreadId#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "myThreadId#")));
    SPECS.put("threadStatus#", new Spec(2, 4,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.INT, Rep.INT),
        need(e, "threadStatus#")));
    // killThread#: ThreadId# -> a -> State# s -> State# s (codegen-owned
    // blocking handler; the emitter entry is the REFUSING stub only).
    SPECS.put("killThread#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID),
        need(e, "killThread#")));
    // labelThread#: ThreadId# -> ByteArray# -> State# s -> State# s.
    SPECS.put("labelThread#", new Spec(3, 1,
        List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID),
        need(e, "labelThread#")));
    // threadLabel#: ThreadId# -> State# s -> (# State# s, Int#, ByteArray# #).
    SPECS.put("threadLabel#", new Spec(2, 3,
        List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.UNLIFTED),
        need(e, "threadLabel#")));
    // isCurrentThreadBound#: State# RealWorld -> (# State# RealWorld, Int# #).
    SPECS.put("isCurrentThreadBound#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "isCurrentThreadBound#")));
  }

  /**
   * Fork two (Goal 0024 fork slice): {@code fork# :: a -> State# s ->
   * (# State# s, ThreadId# #)} over {@code ForkOps.fork} and {@code
   * forkOn# :: Int# -> a -> State# s -> (# State# s, ThreadId# #)} over
   * {@code ForkOps.forkOn}, over ForkFamily emitters into the frozen
   * {@code Scheduler.forkConfigured} seam.
   */
  private static void registerForkTwoFamily() {
    Map<String, Emitter> e = new ForkFamily().emitters();
    SPECS.put("fork#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "fork#")));
    SPECS.put("forkOn#", new Spec(3, 2,
        List.of(Rep.INT, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.UNLIFTED),
        need(e, "forkOn#")));
  }

  /**
   * Spark four (Goal 0024 spark slice): {@code par# :: a -> Int#}
   * (sparks lazily, always 1), {@code spark# :: a -> State# s ->
   * (# State# s, a #)}, {@code getSpark# :: State# s ->
   * (# State# s, Int#, a #)} (never blocks; {@code (0, False)} on
   * empty), {@code numSparks# :: State# s -> (# State# s, Int# #)},
   * over SparkFamily emitters into SparkPrimopOps.
   */
  private static void registerSparkFamily() {
    Map<String, Emitter> e = new SparkFamily().emitters();
    SPECS.put("par#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.INT),
        need(e, "par#")));
    SPECS.put("spark#", new Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        need(e, "spark#")));
    SPECS.put("getSpark#", new Spec(1, 3,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.LIFTED),
        need(e, "getSpark#")));
    SPECS.put("numSparks#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "numSparks#")));
  }

  /**
   * fetchNandWordAddr#/fetchNandIntArray# (Goal 0024 D5 NAND):
   * {@code (3, 2)} and {@code (4, 2)}. The resumable lowering
   * lives in the Codegen-owned {@code NandFamily} handlers; the
   * Spec emitters refuse. Not control effects.
   */
  private static void registerNandFamily() {
    Map<String, Emitter> e = new NandFamily().emitters();
    SPECS.put("fetchNandWordAddr#", new Spec(3, 2,
        List.of(Rep.ADDR, Rep.WORD, Rep.VOID), List.of(Rep.VOID, Rep.WORD),
        need(e, "fetchNandWordAddr#")));
    SPECS.put("fetchNandIntArray#", new Spec(4, 2,
        List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        need(e, "fetchNandIntArray#")));
  }

  /**
   * waitRead#/waitWrite# (Goal 0024 fd-wait row): saturated shape
   * (2, 1). The blocking lowering lives in the Codegen-owned
   * {@code FdWaitFamily} handlers (delay# precedent); the Spec
   * emitters refuse. Not control effects.
   */
  private static void registerWaitFamily() {
    Map<String, Emitter> e = new FdWaitFamily().emitters();
    SPECS.put("waitRead#", new Spec(2, 1,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "waitRead#")));
    SPECS.put("waitWrite#", new Spec(2, 1,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID),
        need(e, "waitWrite#")));
  }

  /**
   * MEM180-ByteArray (Goal 0024 SIMD memory): six pinned templates over the
   * pinned 30 vector shapes, 180 concrete names. Ordinary indices scale by
   * the full vector width; {@code ArrayAs} indices scale by the matching
   * scalar element width. Specs per the ByteArray seam memo: index
   * {@code (2,1)}, read {@code (3,2)}, write {@code (4,1)}; the vector lane
   * is one exact {@code vec:N:E} reference (F-VEC-REF-001). Name formulas
   * and shape order mirror {@link VecByteArrayFamily#emitters()}; {@link
   * #need} fails class init loudly on any drift.
   */
  private static void registerVecByteArrayFamily() {
    Map<String, Emitter> e = new VecByteArrayFamily().emitters();
    String[][] shapes = {
      {"Int8", "16"}, {"Int16", "8"}, {"Int32", "4"}, {"Int64", "2"},
      {"Int8", "32"}, {"Int16", "16"}, {"Int32", "8"}, {"Int64", "4"},
      {"Int8", "64"}, {"Int16", "32"}, {"Int32", "16"}, {"Int64", "8"},
      {"Word8", "16"}, {"Word16", "8"}, {"Word32", "4"}, {"Word64", "2"},
      {"Word8", "32"}, {"Word16", "16"}, {"Word32", "8"}, {"Word64", "4"},
      {"Word8", "64"}, {"Word16", "32"}, {"Word32", "16"}, {"Word64", "8"},
      {"Float", "4"}, {"Double", "2"},
      {"Float", "8"}, {"Double", "4"},
      {"Float", "16"}, {"Double", "8"},
    };
    for (String[] shape : shapes) {
      String element = shape[0];
      int lanes = Integer.parseInt(shape[1]);
      String vector = element + "X" + lanes;
      Rep vec = Rep.vec(lanes, element.toLowerCase(java.util.Locale.ROOT));
      for (String verb : new String[] {"index", "read", "write"}) {
        String ordinary = verb + vector + "Array#";
        String asForm = verb + element + "ArrayAs" + vector + "#";
        if (verb.equals("index")) {
          SPECS.put(ordinary, new Spec(2, 1,
              List.of(Rep.UNLIFTED, Rep.INT), List.of(vec),
              need(e, ordinary)));
          SPECS.put(asForm, new Spec(2, 1,
              List.of(Rep.UNLIFTED, Rep.INT), List.of(vec),
              need(e, asForm)));
        } else if (verb.equals("read")) {
          SPECS.put(ordinary, new Spec(3, 2,
              List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, vec),
              need(e, ordinary)));
          SPECS.put(asForm, new Spec(3, 2,
              List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, vec),
              need(e, asForm)));
        } else {
          SPECS.put(ordinary, new Spec(4, 1,
              List.of(Rep.UNLIFTED, Rep.INT, vec, Rep.VOID), List.of(Rep.VOID),
              need(e, ordinary)));
          SPECS.put(asForm, new Spec(4, 1,
              List.of(Rep.UNLIFTED, Rep.INT, vec, Rep.VOID), List.of(Rep.VOID),
              need(e, asForm)));
        }
      }
    }
  }

  /**
   * INTDIV48 (Goal 0024 SIMD integer): two pinned templates over the
   * pinned 24 integral vector shapes, 48 concrete names. Specs per
   * the integral-division seam memo: {@code (2,1,[V,V],[V])} with
   * exact count and element on every rep and no State#/VOID
   * position; the vector lane is one exact {@code vec:N:E} reference
   * (F-VEC-REF-001). Name formulas and shape order mirror {@link
   * VecIntegralFamily#emitters()}; {@link #need} fails class init
   * loudly on any drift.
   */
  private static void registerVecIntegralFamily() {
    Map<String, Emitter> e = new VecIntegralFamily().emitters();
    String[][] shapes = {
      {"Int8", "16"}, {"Int8", "32"}, {"Int8", "64"},
      {"Int16", "8"}, {"Int16", "16"}, {"Int16", "32"},
      {"Int32", "4"}, {"Int32", "8"}, {"Int32", "16"},
      {"Int64", "2"}, {"Int64", "4"}, {"Int64", "8"},
      {"Word8", "16"}, {"Word8", "32"}, {"Word8", "64"},
      {"Word16", "8"}, {"Word16", "16"}, {"Word16", "32"},
      {"Word32", "4"}, {"Word32", "8"}, {"Word32", "16"},
      {"Word64", "2"}, {"Word64", "4"}, {"Word64", "8"},
    };
    for (String[] shape : shapes) {
      String element = shape[0];
      int lanes = Integer.parseInt(shape[1]);
      String vector = element + "X" + lanes;
      Rep vec = Rep.vec(lanes, element.toLowerCase(java.util.Locale.ROOT));
      SPECS.put("quot" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "quot" + vector + "#")));
      SPECS.put("rem" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "rem" + vector + "#")));
    }
  }

  /**
   * Pinned {@code ALL_VECTOR_TYPES} order for the ARITH114 and
   * FMAMINMAX84 registrations (method-local tables, INTDIV-style:
   * static fields declared here would run after the registration
   * block). Indices 0-11 are signed int, 12-23 unsigned, 24-29
   * float/double. Mirrors {@code VecArithFamily.KIND_SUFFIXES} and
   * {@code VecFmaMinMaxFamily.SHAPES}; {@link #need} fails class init
   * loudly on any name drift against the family emitters.
   */
  private static Rep vecShape(String[] shape) {
    return Rep.vec(Integer.parseInt(shape[1]),
        shape[0].toLowerCase(java.util.Locale.ROOT));
  }

  private static String vecName(String[] shape) {
    return shape[0] + "X" + shape[1];
  }

  /**
   * ARITH114 (Goal 0024 SIMD arithmetic): five pinned templates over
   * the 30 vector kinds, 114 concrete names. Specs per the
   * arithmetic seam: binary {@code (2,1,[V,V],[V])}, negate unary
   * {@code (1,1,[V],[V])} with exact count and element on every rep
   * and no State#/VOID position; the vector lane is one exact {@code
   * vec:N:E} reference (F-VEC-REF-001). Name formulas and shape order
   * mirror {@link VecArithFamily#emitters()}.
   */
  private static void registerVecArithFamily() {
    Map<String, Emitter> e = new VecArithFamily().emitters();
    String[][] shapes = {
        {"Int8", "16"}, {"Int16", "8"}, {"Int32", "4"}, {"Int64", "2"},
        {"Int8", "32"}, {"Int16", "16"}, {"Int32", "8"}, {"Int64", "4"},
        {"Int8", "64"}, {"Int16", "32"}, {"Int32", "16"}, {"Int64", "8"},
        {"Word8", "16"}, {"Word16", "8"}, {"Word32", "4"}, {"Word64", "2"},
        {"Word8", "32"}, {"Word16", "16"}, {"Word32", "8"}, {"Word64", "4"},
        {"Word8", "64"}, {"Word16", "32"}, {"Word32", "16"}, {"Word64", "8"},
        {"Float", "4"}, {"Double", "2"},
        {"Float", "8"}, {"Double", "4"},
        {"Float", "16"}, {"Double", "8"},
    };
    int[] floatKinds = {24, 25, 26, 27, 28, 29};
    int[] signedKinds = {
        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 24, 25, 26, 27, 28, 29,
    };
    for (String[] shape : shapes) {
      String vector = vecName(shape);
      Rep vec = vecShape(shape);
      SPECS.put("plus" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "plus" + vector + "#")));
      SPECS.put("minus" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "minus" + vector + "#")));
      SPECS.put("times" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "times" + vector + "#")));
    }
    for (int i : floatKinds) {
      String vector = vecName(shapes[i]);
      Rep vec = vecShape(shapes[i]);
      SPECS.put("divide" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "divide" + vector + "#")));
    }
    for (int i : signedKinds) {
      String vector = vecName(shapes[i]);
      Rep vec = vecShape(shapes[i]);
      SPECS.put("negate" + vector + "#", new Spec(1, 1,
          List.of(vec), List.of(vec),
          need(e, "negate" + vector + "#")));
    }
  }

  /**
   * FMAMINMAX84 (Goal 0024 SIMD FMA/minmax): six pinned templates,
   * 84 concrete names. Fused {@code (3,1,[V,V,V],[V])} over the 6
   * float shapes, min/max {@code (2,1,[V,V],[V])} over all 30
   * shapes; the vector lane is one exact {@code vec:N:E} reference
   * (F-VEC-REF-001). Name formulas and shape order mirror {@link
   * VecFmaMinMaxFamily#emitters()}.
   */
  private static void registerVecFmaMinMaxFamily() {
    Map<String, Emitter> e = new VecFmaMinMaxFamily().emitters();
    String[][] shapes = {
        {"Int8", "16"}, {"Int16", "8"}, {"Int32", "4"}, {"Int64", "2"},
        {"Int8", "32"}, {"Int16", "16"}, {"Int32", "8"}, {"Int64", "4"},
        {"Int8", "64"}, {"Int16", "32"}, {"Int32", "16"}, {"Int64", "8"},
        {"Word8", "16"}, {"Word16", "8"}, {"Word32", "4"}, {"Word64", "2"},
        {"Word8", "32"}, {"Word16", "16"}, {"Word32", "8"}, {"Word64", "4"},
        {"Word8", "64"}, {"Word16", "32"}, {"Word32", "16"}, {"Word64", "8"},
        {"Float", "4"}, {"Double", "2"},
        {"Float", "8"}, {"Double", "4"},
        {"Float", "16"}, {"Double", "8"},
    };
    int[] floatKinds = {24, 25, 26, 27, 28, 29};
    String[] fused = {"fmadd", "fmsub", "fnmadd", "fnmsub"};
    for (int i : floatKinds) {
      String vector = vecName(shapes[i]);
      Rep vec = vecShape(shapes[i]);
      for (String verb : fused) {
        SPECS.put(verb + vector + "#", new Spec(3, 1,
            List.of(vec, vec, vec), List.of(vec),
            need(e, verb + vector + "#")));
      }
    }
    for (String[] shape : shapes) {
      String vector = vecName(shape);
      Rep vec = vecShape(shape);
      SPECS.put("min" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "min" + vector + "#")));
      SPECS.put("max" + vector + "#", new Spec(2, 1,
          List.of(vec, vec), List.of(vec),
          need(e, "max" + vector + "#")));
    }
  }

  /**
   * Exact scalar {@link Rep} for a pinned vector element (STRUCT150
   * lane positions; F32/F64 ride the word lane as bits).
   */
  private static Rep vecScalar(String element) {
    return switch (element) {
      case "Int8" -> Rep.INT8;
      case "Int16" -> Rep.INT16;
      case "Int32" -> Rep.INT32;
      case "Int64" -> Rep.INT64;
      case "Word8" -> Rep.WORD8;
      case "Word16" -> Rep.WORD16;
      case "Word32" -> Rep.WORD32;
      case "Word64" -> Rep.WORD64;
      case "Float" -> Rep.FLOAT;
      case "Double" -> Rep.DOUBLE;
      default -> throw new IllegalArgumentException("not a vector element: " + element);
    };
  }

  /**
   * STRUCT150 (Goal 0024 SIMD structure): five pinned templates over
   * the 30 vector kinds, 150 concrete names. Scalar lanes use the
   * exact per-element rep; pack/unpack/shuffle carry lane-count
   * positions (wide unpack to 64 results rides the 64-bank
   * target profile). Name formulas and shape order mirror {@link
   * VecStructFamily#emitters()}.
   */
  private static void registerVecStructFamily() {
    Map<String, Emitter> e = new VecStructFamily().emitters();
    String[][] shapes = {
        {"Int8", "16"}, {"Int16", "8"}, {"Int32", "4"}, {"Int64", "2"},
        {"Int8", "32"}, {"Int16", "16"}, {"Int32", "8"}, {"Int64", "4"},
        {"Int8", "64"}, {"Int16", "32"}, {"Int32", "16"}, {"Int64", "8"},
        {"Word8", "16"}, {"Word16", "8"}, {"Word32", "4"}, {"Word64", "2"},
        {"Word8", "32"}, {"Word16", "16"}, {"Word32", "8"}, {"Word64", "4"},
        {"Word8", "64"}, {"Word16", "32"}, {"Word32", "16"}, {"Word64", "8"},
        {"Float", "4"}, {"Double", "2"},
        {"Float", "8"}, {"Double", "4"},
        {"Float", "16"}, {"Double", "8"},
    };
    for (String[] shape : shapes) {
      String vector = vecName(shape);
      Rep vec = vecShape(shape);
      Rep scalar = vecScalar(shape[0]);
      int lanes = Integer.parseInt(shape[1]);
      SPECS.put("broadcast" + vector + "#", new Spec(1, 1,
          List.of(scalar), List.of(vec),
          need(e, "broadcast" + vector + "#")));
      List<Rep> packArgs = new ArrayList<>(lanes);
      for (int i = 0; i < lanes; i++) {
        packArgs.add(scalar);
      }
      SPECS.put("pack" + vector + "#", new Spec(lanes, 1,
          List.copyOf(packArgs), List.of(vec),
          need(e, "pack" + vector + "#")));
      List<Rep> unpackRes = new ArrayList<>(lanes);
      for (int i = 0; i < lanes; i++) {
        unpackRes.add(scalar);
      }
      SPECS.put("unpack" + vector + "#", new Spec(1, lanes,
          List.of(vec), List.copyOf(unpackRes),
          need(e, "unpack" + vector + "#")));
      SPECS.put("insert" + vector + "#", new Spec(3, 1,
          List.of(vec, scalar, Rep.INT), List.of(vec),
          need(e, "insert" + vector + "#")));
      List<Rep> shuffleArgs = new ArrayList<>(2 + lanes);
      shuffleArgs.add(vec);
      shuffleArgs.add(vec);
      for (int i = 0; i < lanes; i++) {
        shuffleArgs.add(Rep.INT);
      }
      SPECS.put("shuffle" + vector + "#", new Spec(2 + lanes, 1,
          List.copyOf(shuffleArgs), List.of(vec),
          need(e, "shuffle" + vector + "#")));
    }
  }

  /**
   * OFFADDR180 (Goal 0024 SIMD memory): six pinned templates over
   * the 30 vector kinds, 180 concrete names. Pure {@code index}
   * rows carry no State#/VOID position; {@code read}/{@code write}
   * rows thread the token exactly like the scalar OffAddr family.
   * Name formulas and shape order mirror {@link
   * VecOffAddrFamily#emitters()}.
   */
  private static void registerVecOffAddrFamily() {
    Map<String, Emitter> e = new VecOffAddrFamily().emitters();
    String[][] shapes = {
        {"Int8", "16"}, {"Int16", "8"}, {"Int32", "4"}, {"Int64", "2"},
        {"Int8", "32"}, {"Int16", "16"}, {"Int32", "8"}, {"Int64", "4"},
        {"Int8", "64"}, {"Int16", "32"}, {"Int32", "16"}, {"Int64", "8"},
        {"Word8", "16"}, {"Word16", "8"}, {"Word32", "4"}, {"Word64", "2"},
        {"Word8", "32"}, {"Word16", "16"}, {"Word32", "8"}, {"Word64", "4"},
        {"Word8", "64"}, {"Word16", "32"}, {"Word32", "16"}, {"Word64", "8"},
        {"Float", "4"}, {"Double", "2"},
        {"Float", "8"}, {"Double", "4"},
        {"Float", "16"}, {"Double", "8"},
    };
    for (String[] shape : shapes) {
      String vector = vecName(shape);
      Rep vec = vecShape(shape);
      SPECS.put("index" + vector + "OffAddr#", new Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(vec),
          need(e, "index" + vector + "OffAddr#")));
      SPECS.put("read" + vector + "OffAddr#", new Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, vec),
          need(e, "read" + vector + "OffAddr#")));
      SPECS.put("write" + vector + "OffAddr#", new Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, vec, Rep.VOID), List.of(Rep.VOID),
          need(e, "write" + vector + "OffAddr#")));
      String as = shape[0] + "OffAddrAs" + vector;
      SPECS.put("index" + as + "#", new Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(vec),
          need(e, "index" + as + "#")));
      SPECS.put("read" + as + "#", new Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, vec),
          need(e, "read" + as + "#")));
      SPECS.put("write" + as + "#", new Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, vec, Rep.VOID), List.of(Rep.VOID),
          need(e, "write" + as + "#")));
    }
  }
}
