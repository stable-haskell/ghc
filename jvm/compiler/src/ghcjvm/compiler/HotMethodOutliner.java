// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Wave 19 Track 4: hot-method bytecode budgeting.
 *
 * <p>On AArch64 Temurin 25, HotSpot C2's default {@code FreqInlineSize} is
 * {@value #FREQ_INLINE_SIZE} bytes: a {@code b<N>$direct} method at or above
 * that size fails hot inlining ({@code callee is too large}) unless outlined.
 * This class mints compact synthetic {@code private static} helpers on the
 * generated {@code Code} class ({@code slowPushRet$...} /
 * {@code slowBounce$...}) that carry the cold slow-path tails — suspend/bounce
 * frame materialization, the {@code Enter} non-WHNF setup, and the
 * {@code reserveFailed} fallbacks — so the hot WHNF/register {@code $direct}
 * body stays comfortably below the budget.
 *
 * <p>Helpers are shared per {@code (words, refs)} shape across every call site
 * in the class (the ledger below), so repeated cold lanes collapse to one
 * helper plus a call each. Semantics are byte-identical to the inline
 * sequences they replace (same push/store order, same {@code Info} values,
 * same return codes); only the Java-stack shape differs, and every helper is
 * bounded straight-line code with no suspension point
 * ({@code INV-STACK-001..005}: no unique live Haskell state ever lives only
 * in a helper's Java locals — the explicit frame is materialized first,
 * exactly as on the inline path).
 *
 * <p>Codegen delegates at three sites (all gated to {@code $direct} bodies):
 * {@code enterThenCase} continuation materialization, the {@code directCall}
 * bounce lane, and the {@code shadowLeafCall} slow lanes.
 */
public final class HotMethodOutliner {
  /**
   * AArch64 Temurin 25 default {@code FreqInlineSize}: {@code $direct}
   * methods must stay below this many {@code code_length} bytes for hot C2
   * inlining.
   */
  public static final int FREQ_INLINE_SIZE = 325;

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  /**
   * See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
   * the lane array descriptors below are class-load constants. {@code
   * ClassDesc.arrayType()} allocates a fresh descriptor per call, so the
   * per-helper bounce bodies used to rebuild both on every outlined
   * method; the emitted bytes are identical.
   */
  private static final ClassDesc CD_LONG_ARRAY = ConstantDescs.CD_long.arrayType();
  private static final ClassDesc CD_OBJECT_ARRAY = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_OBJECT = ConstantDescs.CD_Object;
  private static final ClassDesc CD_INT = ConstantDescs.CD_int;
  private static final ClassDesc CD_LONG = ConstantDescs.CD_long;
  private static final ClassDesc CD_VOID = ConstantDescs.CD_void;
  private static final MethodTypeDesc MT_PUSH_W =
      MethodTypeDesc.of(CD_VOID, CD_LONG);
  private static final MethodTypeDesc MT_PUSH_R =
      MethodTypeDesc.of(CD_VOID, CD_OBJECT);
  private static final MethodTypeDesc MT_PUSH_INFO =
      MethodTypeDesc.of(CD_VOID, CD_INFO);

  /** Minted helpers in first-use order: helper name to (words, refs, bounce). */
  private final Map<String, int[]> helpers = new LinkedHashMap<>();

  /** Mint (or reuse) the frame-materialization helper for a shape. */
  public String pushRetHelper(int words, int refs) {
    return helper(false, words, refs);
  }

  /** Mint (or reuse) the bounce-materialization helper for a shape. */
  public String bounceHelper(int words, int refs) {
    return helper(true, words, refs);
  }

  private String helper(boolean bounce, int words, int refs) {
    String name =
        (bounce ? "slowBounce$" : "slowPushRet$") + words + "w" + refs + "r";
    // B3 V2: probe before minting so repeat call sites for one shape reuse
    // the ledger entry with no per-call int[] allocation (misses still mint
    // exactly once; verdicts and names are unchanged).
    if (!helpers.containsKey(name)) {
      helpers.put(name, new int[] {words, refs, bounce ? 1 : 0});
    }
    return name;
  }

  /**
   * B3 V2: memoized helper descriptors by shape. {@link #helperMt} runs per
   * minted helper; repeated shapes across classes rebuild the identical
   * immutable {@code MethodTypeDesc}. General: keyed by lane counts only.
   */
  private static final ConcurrentHashMap<Long, MethodTypeDesc> HELPER_MT_CACHE =
      new ConcurrentHashMap<>();

  /** Method type of a minted helper: {@code (Fiber, Info, longs.., Objects..)}. */
  public static MethodTypeDesc helperMt(int words, int refs, boolean returnsInt) {
    long key = ((long) words << 33) | ((long) refs << 1) | (returnsInt ? 1L : 0L);
    MethodTypeDesc hit = HELPER_MT_CACHE.get(key);
    if (hit != null) {
      return hit;
    }
    ClassDesc[] params = new ClassDesc[2 + words + refs];
    params[0] = CD_FIBER;
    params[1] = CD_INFO;
    for (int i = 0; i < words; i++) {
      params[2 + i] = CD_LONG;
    }
    for (int i = 0; i < refs; i++) {
      params[2 + words + i] = CD_OBJECT;
    }
    MethodTypeDesc mt = MethodTypeDesc.of(returnsInt ? CD_INT : CD_VOID, params);
    HELPER_MT_CACHE.put(key, mt);
    return mt;
  }

  /**
   * Emit every minted helper into the class under construction. Call once
   * from {@code buildClass}, after the {@code $direct} fixpoint, so helper
   * bodies never disturb block sweeping.
   */
  public void emitHelpers(ClassBuilder clb) {
    for (Map.Entry<String, int[]> e : helpers.entrySet()) {
      String name = e.getKey();
      // See Note [B3 Compiler Lowering Perf]: one ledger read per helper
      // (the triple index used to probe the entry three times).
      int[] shape = e.getValue();
      int words = shape[0];
      int refs = shape[1];
      boolean bounce = shape[2] == 1;
      MethodTypeDesc mt = helperMt(words, refs, bounce);
      clb.withMethodBody(name, mt,
          ClassFile.ACC_PRIVATE | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL,
          cb -> {
            if (bounce) {
              emitBounceBody(cb, words, refs);
            } else {
              emitPushRetBody(cb, words, refs);
            }
          });
    }
  }

  /**
   * Frame-materialization body: {@code pushW*} then {@code pushR*} then
   * {@code pushContinuation}, in the exact order of the inline sites. Slots:
   * 0 = fiber, 1 = return {@code Info}, words from 2 (two slots each), then
   * refs.
   */
  private static void emitPushRetBody(CodeBuilder cb, int words, int refs) {
    int s = 2;
    for (int i = 0; i < words; i++) {
      cb.aload(0);
      cb.lload(s);
      cb.invokevirtual(CD_FIBER, "pushW", MT_PUSH_W);
      s += 2;
    }
    for (int i = 0; i < refs; i++) {
      cb.aload(0);
      cb.aload(s);
      cb.invokevirtual(CD_FIBER, "pushR", MT_PUSH_R);
      s += 1;
    }
    cb.aload(0);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "pushContinuation", MT_PUSH_INFO);
    cb.return_();
  }

  /**
   * Bounce body: write the call arguments into the register banks, install
   * {@code next}, and return {@code CONTINUE} — the exact inline bounce
   * sequence. Slots mirror {@link #emitPushRetBody}.
   */
  private static void emitBounceBody(CodeBuilder cb, int words, int refs) {
    int s = 2;
    for (int i = 0; i < words; i++) {
      cb.aload(0);
      cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
      cb.ldc(i);
      cb.lload(s);
      cb.lastore();
      s += 2;
    }
    for (int i = 0; i < refs; i++) {
      cb.aload(0);
      cb.getfield(CD_FIBER, "r", CD_OBJECT_ARRAY);
      cb.ldc(i);
      cb.aload(s);
      cb.aastore();
      s += 1;
    }
    cb.aload(0);
    cb.aload(1);
    cb.putfield(CD_FIBER, "next", CD_INFO);
    // Folded at compile time (the Codegen precedent: ldc of the constant, so
    // generated code names no new class and the Loader allowlist is untouched).
    cb.ldc(ghcjvm.rts.Abi.CONTINUE);
    cb.ireturn();
  }

  /**
   * Measured {@code code_length} bytes of one method in built class bytes
   * (the same {@code CodeAttribute.codeLength()} the post-build assertion
   * uses).
   *
   * @throws IllegalArgumentException when the method has no code
   */
  public static int codeBytes(byte[] classBytes, String methodName) {
    ClassModel cm = ClassFile.of().parse(classBytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalArgumentException("no measurable code: " + methodName);
      }
      return attr.codeLength();
    }
    throw new IllegalArgumentException("no such method: " + methodName);
  }
}
