// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Generic apply of one argument to an unknown function value (Goal 0006).
 *
 * <p>The target is a {@link Pap} (including a zero-capture function value). A
 * thunk must be entered before apply. Undersaturation leaves a larger PAP in
 * {@code f.r[0]} and returns {@link Abi#RETURN}; saturation installs arguments
 * and returns {@link Abi#CONTINUE} with {@code f.next} set to the function
 * entry. Oversaturation and apply-of-thunk push an {@link ApplyFrame} on the
 * explicit stack (ADR 0013 §4) then ENTER or continue as needed.
 *
 * <p>W3-4: when the caller's remaining arguments already sit on the fiber as
 * contiguous {@link ApplyFrame}s (the shape {@code Codegen.genericApply}
 * pushes), a {@link Pap} with {@code arityLeft > 1} drains them in place:
 * exact saturation enters the function with zero intermediate PAPs and zero
 * dispatcher bounces, and a shorter run folds head plus frames into one
 * combined PAP instead of one PAP per frame.
 */
public final class Apply {
  private Apply() {}

  private static final boolean ALLOW_USER_FFI = Boolean.getBoolean("ghcjvm.allowUserFfi");

  /** Head-lane kinds for {@link #drainApply}: word, reference, void. */
  static final int HEAD_WORD = 0;
  static final int HEAD_REF = 1;
  static final int HEAD_VOID = 2;

  /**
   * Whether the in-place stack drain may run: the same async/checking
   * discipline as the old saturating fast path. Draining crosses no safe
   * point (frames become PAP arguments, one status returns), so it neither
   * consumes nor violates any of these guards; it simply stays out of the
   * way while any of them is armed.
   */
  static boolean drainGateOpen(Fiber f) {
    return ALLOW_USER_FFI
        && !f.checking
        && !f.deliveringAsync
        && !f.allocLimitEnabled
        && !f.skipAsyncPoll
        && f.deferredAsync == null
        && !f.hasPendingAsync();
  }

  /**
   * Drain contiguous {@link ApplyFrame}s on top of {@code f} for a
   * {@link Pap} with {@code arityLeft > 1} plus one head argument of the
   * given lane kind.
   *
   * <ul>
   *   <li>Enough frames to saturate: pop them and enter the function in
   *       place (the old {@code enterFromStack} path).</li>
   *   <li>A shorter run of {@code k >= 1} frames: pop them and return one
   *       combined PAP holding head plus all {@code k} arguments.</li>
   *   <li>No drainable frames, or the gate closed: {@code -1} (caller falls
   *       back to the single-argument path).</li>
   * </ul>
   *
   * <p>Saturating enters with {@link Abi#CONTINUE} (or {@link Abi#YIELD} on
   * fuel exhaustion); the combined PAP returns {@link Abi#RETURN} with the
   * PAP in {@code f.r[0]}, exactly as sequential single-argument applies
   * would after the same frames drain one bounce at a time.
   */
  static int drainApply(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    int need = pap.arityLeft - 1;
    if (need <= 0 || !drainGateOpen(f)) {
      return -1;
    }
    int k = f.contiguousApplyFrameCount(need);
    if (k >= need) {
      int st = Pap.enterFromStack(f, pap, headKind, headW, headR);
      // A negative status means the saturated image overflows the register
      // file: keep the legacy single-step fallback (unchanged behavior),
      // never a partial fold (it would demand arityLeft 0).
      return st;
    }
    if (k >= 1) {
      f.r[0] = combineDrained(f, pap, headKind, headW, headR, k);
      return Abi.RETURN;
    }
    return -1;
  }

  /**
   * Pop {@code k} contiguous {@link ApplyFrame}s (top first) and fold them
   * with the head argument into one combined PAP. Requires {@code
   * 1 <= k <= pap.arityLeft - 2}, so the result stays undersaturated.
   * Argument order (head, then top-down pops) and lane/rep correspondence
   * match sequential {@link Pap#applyWord}/{@link Pap#applyRef}/{@link
   * Pap#applyVoid} exactly: word lanes append in pop order, ref lanes append
   * in pop order, and the rep vector interleaves them in application order
   * (marker-only void frames consume a formal with no lane and no rep).
   */
  static Pap combineDrained(Fiber f, Pap pap, int headKind, long headW, Object headR, int k) {
    int[] kinds = new int[k];
    long[] wVals = new long[k];
    Object[] rVals = new Object[k];
    int wNew = 0;
    int rNew = 0;
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    for (int i = 0; i < k; i++) {
      Info top = f.topInfo();
      f.popR();
      if (top == refFrame) {
        rVals[i] = f.popR();
        kinds[i] = HEAD_REF;
        rNew++;
      } else if (top == wordFrame) {
        wVals[i] = f.popW();
        kinds[i] = HEAD_WORD;
        wNew++;
      } else {
        kinds[i] = HEAD_VOID;
      }
    }
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    byte[] pa = pap.argReps;
    int headLane = headKind == HEAD_VOID ? 0 : 1;
    long[] nw = Arrays.copyOf(pw, pw.length + wNew + (headKind == HEAD_WORD ? 1 : 0));
    Object[] nr = Arrays.copyOf(pr, pr.length + rNew + (headKind == HEAD_REF ? 1 : 0));
    byte[] na = Arrays.copyOf(pa, pa.length + headLane + wNew + rNew);
    int wi = pw.length;
    int ri = pr.length;
    int ci = pa.length;
    if (headKind == HEAD_WORD) {
      nw[wi++] = headW;
      na[ci++] = Abi.REP_INT;
    } else if (headKind == HEAD_REF) {
      nr[ri++] = headR;
      na[ci++] = Abi.REP_REF;
    }
    for (int i = 0; i < k; i++) {
      if (kinds[i] == HEAD_WORD) {
        nw[wi++] = wVals[i];
        na[ci++] = Abi.REP_INT;
      } else if (kinds[i] == HEAD_REF) {
        nr[ri++] = rVals[i];
        na[ci++] = Abi.REP_REF;
      }
    }
    // W7-3: nw/nr/na are freshly allocated above and never escape: adopt.
    return Pap.adopt(pap.info, pap.fun, nw, nr, na, pap.arityLeft - 1 - k);
  }

  /** Apply one word-lane argument to {@code target}. */
  public static int applyWord(Fiber f, Object target, long w) {
    if (target instanceof Thunk thunk) {
      return enterThenApplyWord(f, thunk, w);
    }
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 1) {
      return Pap.enterWithWord(f, pap, w);
    }
    int drained = drainApply(f, pap, HEAD_WORD, w, null);
    if (drained >= 0) {
      return drained;
    }
    Object result = pap.applyWord(w);
    return finish(f, result);
  }

  /** Apply one reference-lane argument to {@code target}. */
  public static int applyRef(Fiber f, Object target, Object arg) {
    if (target instanceof Thunk thunk) {
      return enterThenApplyRef(f, thunk, arg);
    }
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 1) {
      return Pap.enterWithRef(f, pap, arg);
    }
    int drained = drainApply(f, pap, HEAD_REF, 0L, arg);
    if (drained >= 0) {
      return drained;
    }
    Object result = pap.applyRef(arg);
    return finish(f, result);
  }

  /**
   * Apply two reference-lane arguments to an unknown function value (W3-4,
   * the {@code stg_ap_pp} analogue).
   *
   * <ul>
   *   <li>Arity 2 (saturated): install both arguments and enter, exactly as
   *       two sequential {@link #applyRef} calls that find their frames.</li>
   *   <li>Arity &gt; 2: one combined PAP holding both arguments (no
   *       intermediate PAP); returns {@link Abi#RETURN}.</li>
   *   <li>Arity 1 (oversaturated): push {@code a1}'s frame, then enter with
   *       {@code a0}, exactly as the frame protocol would.</li>
   *   <li>Thunk: push both frames ({@code a0}'s on top, so it applies first)
   *       and {@link Abi#ENTER}.</li>
   * </ul>
   *
   * <p>Reserve failures report via {@link Fiber#reserveFailed} with no stack
   * mutation (single upfront reserve).
   */
  public static int applyRR(Fiber f, Object fn, Object a0, Object a1) {
    if (fn instanceof Thunk thunk) {
      if (!f.reserve(0, 4)) {
        return f.reserveFailed();
      }
      f.pushR(a1);
      f.pushInfo(ApplyFrame.ref());
      f.pushR(a0);
      f.pushInfo(ApplyFrame.ref());
      f.r[0] = thunk;
      return Abi.ENTER;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 2) {
      return enterSaturatedRR(f, pap, a0, a1);
    }
    if (pap.arityLeft == 1) {
      if (!f.reserve(0, 2)) {
        return f.reserveFailed();
      }
      f.pushR(a1);
      f.pushInfo(ApplyFrame.ref());
      return Pap.enterWithRef(f, pap, a0);
    }
    // W7-3: appended lanes are fresh; pap.words is post-seal immutable: adopt.
    f.r[0] =
        Pap.adopt(
            pap.info,
            pap.fun,
            pap.words,
            appendRefs(pap.refs, a0, a1),
            appendReps(pap.argReps, Abi.REP_REF, Abi.REP_REF),
            pap.arityLeft - 2);
    return Abi.RETURN;
  }

  /**
   * Apply a reference-lane then a word-lane argument (W3-4, {@code stg_ap_pv}
   * analogue for a word actual). Arity/thunk/oversaturation rules match
   * {@link #applyRR}.
   */
  public static int applyRW(Fiber f, Object fn, Object a0, long a1) {
    if (fn instanceof Thunk thunk) {
      if (!f.reserve(1, 3)) {
        return f.reserveFailed();
      }
      f.pushW(a1);
      f.pushInfo(ApplyFrame.word());
      f.pushR(a0);
      f.pushInfo(ApplyFrame.ref());
      f.r[0] = thunk;
      return Abi.ENTER;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 2) {
      return enterSaturatedRW(f, pap, a0, a1);
    }
    if (pap.arityLeft == 1) {
      if (!f.reserve(1, 1)) {
        return f.reserveFailed();
      }
      f.pushW(a1);
      f.pushInfo(ApplyFrame.word());
      return Pap.enterWithRef(f, pap, a0);
    }
    // W7-3: appended lanes are fresh: adopt instead of cloning them again.
    f.r[0] =
        Pap.adopt(
            pap.info,
            pap.fun,
            appendWords(pap.words, a1),
            appendRefs(pap.refs, a0),
            appendReps(pap.argReps, Abi.REP_REF, Abi.REP_INT),
            pap.arityLeft - 2);
    return Abi.RETURN;
  }

  /**
   * Apply a word-lane then a reference-lane argument (W3-4). Arity/thunk/
   * oversaturation rules match {@link #applyRR}.
   */
  public static int applyWR(Fiber f, Object fn, long a0, Object a1) {
    if (fn instanceof Thunk thunk) {
      if (!f.reserve(1, 3)) {
        return f.reserveFailed();
      }
      f.pushR(a1);
      f.pushInfo(ApplyFrame.ref());
      f.pushW(a0);
      f.pushInfo(ApplyFrame.word());
      f.r[0] = thunk;
      return Abi.ENTER;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 2) {
      return enterSaturatedWR(f, pap, a0, a1);
    }
    if (pap.arityLeft == 1) {
      if (!f.reserve(0, 2)) {
        return f.reserveFailed();
      }
      f.pushR(a1);
      f.pushInfo(ApplyFrame.ref());
      return Pap.enterWithWord(f, pap, a0);
    }
    // W7-3: appended lanes are fresh: adopt instead of cloning them again.
    f.r[0] =
        Pap.adopt(
            pap.info,
            pap.fun,
            appendWords(pap.words, a0),
            appendRefs(pap.refs, a1),
            appendReps(pap.argReps, Abi.REP_INT, Abi.REP_REF),
            pap.arityLeft - 2);
    return Abi.RETURN;
  }

  /**
   * Apply two word-lane arguments (W3-4). Arity/thunk/oversaturation rules
   * match {@link #applyRR}.
   */
  public static int applyWW(Fiber f, Object fn, long a0, long a1) {
    if (fn instanceof Thunk thunk) {
      if (!f.reserve(2, 2)) {
        return f.reserveFailed();
      }
      f.pushW(a1);
      f.pushInfo(ApplyFrame.word());
      f.pushW(a0);
      f.pushInfo(ApplyFrame.word());
      f.r[0] = thunk;
      return Abi.ENTER;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 2) {
      return enterSaturatedWW(f, pap, a0, a1);
    }
    if (pap.arityLeft == 1) {
      if (!f.reserve(1, 1)) {
        return f.reserveFailed();
      }
      f.pushW(a1);
      f.pushInfo(ApplyFrame.word());
      return Pap.enterWithWord(f, pap, a0);
    }
    // W7-3: appended lanes are fresh; pap.refs is post-seal immutable: adopt.
    f.r[0] =
        Pap.adopt(
            pap.info,
            pap.fun,
            appendWords(pap.words, a0, a1),
            pap.refs,
            appendReps(pap.argReps, Abi.REP_INT, Abi.REP_INT),
            pap.arityLeft - 2);
    return Abi.RETURN;
  }

  private static int enterSaturatedRR(Fiber f, Pap pap, Object a0, Object a1) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wLen = pw.length;
    int rLen = pr.length + 2;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    if (wLen > 0) {
      System.arraycopy(pw, 0, f.w, 0, wLen);
    }
    if (pr.length > 0) {
      System.arraycopy(pr, 0, f.r, 0, pr.length);
    }
    f.r[pr.length] = a0;
    f.r[pr.length + 1] = a1;
    if (!ALLOW_USER_FFI || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = pap.fun;
    return ALLOW_USER_FFI && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterSaturatedRW(Fiber f, Pap pap, Object a0, long a1) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wLen = pw.length + 1;
    int rLen = pr.length + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    if (pw.length > 0) {
      System.arraycopy(pw, 0, f.w, 0, pw.length);
    }
    f.w[pw.length] = a1;
    if (pr.length > 0) {
      System.arraycopy(pr, 0, f.r, 0, pr.length);
    }
    f.r[pr.length] = a0;
    if (!ALLOW_USER_FFI || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = pap.fun;
    return ALLOW_USER_FFI && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterSaturatedWR(Fiber f, Pap pap, long a0, Object a1) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wLen = pw.length + 1;
    int rLen = pr.length + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    if (pw.length > 0) {
      System.arraycopy(pw, 0, f.w, 0, pw.length);
    }
    f.w[pw.length] = a0;
    if (pr.length > 0) {
      System.arraycopy(pr, 0, f.r, 0, pr.length);
    }
    f.r[pr.length] = a1;
    if (!ALLOW_USER_FFI || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = pap.fun;
    return ALLOW_USER_FFI && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterSaturatedWW(Fiber f, Pap pap, long a0, long a1) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wLen = pw.length + 2;
    int rLen = pr.length;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    if (pw.length > 0) {
      System.arraycopy(pw, 0, f.w, 0, pw.length);
    }
    f.w[pw.length] = a0;
    f.w[pw.length + 1] = a1;
    if (rLen > 0) {
      System.arraycopy(pr, 0, f.r, 0, rLen);
    }
    if (!ALLOW_USER_FFI || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    } else if (rLen == 0) {
      f.r[0] = null;
    }
    f.next = pap.fun;
    return ALLOW_USER_FFI && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static long[] appendWords(long[] base, long... more) {
    long[] out = Arrays.copyOf(base, base.length + more.length);
    System.arraycopy(more, 0, out, base.length, more.length);
    return out;
  }

  private static Object[] appendRefs(Object[] base, Object... more) {
    Object[] out = Arrays.copyOf(base, base.length + more.length);
    System.arraycopy(more, 0, out, base.length, more.length);
    return out;
  }

  private static byte[] appendReps(byte[] base, byte... more) {
    byte[] out = Arrays.copyOf(base, base.length + more.length);
    System.arraycopy(more, 0, out, base.length, more.length);
    return out;
  }

  /**
   * Deliver one void actual to {@code target} (ADR 0018 §1/§3, the
   * {@code stg_ap_v} analogue with the thunk path).
   *
   * <ul>
   *   <li>PAP or FUNCTION with formal arity ≥ 1: decrement by exactly one;
   *       enter at 0.
   *   <li>THUNK (any state; blackhole behaviour belongs to {@link Thunk#enter})
   *       or FUNCTION with formal arity 0: push the marker-only void frame,
   *       then ENTER.
   *   <li>Anything else: the named fault (target-defined, unreachable from
   *       admitted GHC output).
   * </ul>
   */
  public static int applyVoid(Fiber f, Object target) {
    if (target instanceof Thunk thunk) {
      return enterThenApplyVoid(f, thunk);
    }
    // D-089: an ApStack action (e.g. a suspended mkWeak# finalizer) enters
    // like a thunk instead of faulting: push the void frame, then ENTER,
    // which runs the suspended computation via the Dispatcher ApStack arm.
    if (target instanceof ApStack ap) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(ApplyFrame.voidFrame());
      f.r[0] = ap;
      return Abi.ENTER;
    }
    if (target instanceof Pap pap) {
      if (pap.arityLeft == 1) {
        return Pap.enterWithVoid(f, pap);
      }
      int drained = drainApply(f, pap, HEAD_VOID, 0L, null);
      if (drained >= 0) {
        return drained;
      }
      Object result = pap.applyVoid();
      return finish(f, result);
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      if (info.formalArity == 0) {
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushInfo(ApplyFrame.voidFrame());
        f.next = info;
        return Abi.CONTINUE;
      }
      Pap pap = Pap.ofFunction(info);
      if (pap.arityLeft == 1) {
        return Pap.enterWithVoid(f, pap);
      }
      int drained = drainApply(f, pap, HEAD_VOID, 0L, null);
      if (drained >= 0) {
        return drained;
      }
      Object result = pap.applyVoid();
      return finish(f, result);
    }
    f.fault("apply of void# to a non-function value: "
        + (target == null ? "null" : target.getClass().getName()));
    return Abi.FAULT;
  }

  /** Force {@code thunk}, then apply the word argument to the result. */
  private static int enterThenApplyWord(Fiber f, Thunk thunk, long w) {
    if (!f.reserve(1, 2)) {
      return f.reserveFailed();
    }
    f.pushW(w);
    f.pushInfo(ApplyFrame.word());
    f.r[0] = thunk;
    return Abi.ENTER;
  }

  /** Force {@code thunk}, then apply the reference argument to the result. */
  private static int enterThenApplyRef(Fiber f, Thunk thunk, Object arg) {
    if (!f.reserve(0, 3)) {
      return f.reserveFailed();
    }
    f.pushR(arg);
    f.pushInfo(ApplyFrame.ref());
    f.r[0] = thunk;
    return Abi.ENTER;
  }

  /** Force {@code thunk}, then deliver the void to the forced function (VD-2 case (a)). */
  private static int enterThenApplyVoid(Fiber f, Thunk thunk) {
    if (!f.reserve(0, 1)) {
      return f.reserveFailed();
    }
    f.pushInfo(ApplyFrame.voidFrame());
    f.r[0] = thunk;
    return Abi.ENTER;
  }

  private static Pap asPap(Fiber f, Object target) {
    if (target instanceof Pap pap) {
      return pap;
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      if (info.formalArity < 1) {
        f.fault("apply of lane argument to formal-0 function (entered, never a value): " + info.name);
        return null;
      }
      return Pap.ofFunction(info);
    }
    f.fault(
        "apply of non-function: " + (target == null ? "null" : target.getClass().getName()));
    return null;
  }

  private static int finish(Fiber f, Object result) {
    if (result instanceof Pap pap) {
      f.r[0] = pap;
      return Abi.RETURN;
    }
    if (result instanceof Pap.Saturated sat) {
      return Pap.enter(f, sat);
    }
    return f.fault("PAP apply returned unexpected " + result.getClass().getName());
  }
}
