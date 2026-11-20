// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Map;

/**
 * Wave 29T: Fiber hot-path unwind fast checks ({@link Fiber}).
 *
 * <p>Covers the Wave 29T {@code unwindRangeFast} split (hot prefix plus the
 * unbudgeted {@link Fiber} walk), the {@code noteSpecialPushSlow} handler-less
 * early return, the top-down catch scan, and the {@code
 * skipDefaultFramesToNextSpecial} single-trim rewrite:
 *
 * <ul>
 *   <li>Bytecode budgets via {@code java.lang.classfile} on {@code
 *       Fiber.class}: {@code unwindRangeFast <= 260 B}, {@code
 *       noteSpecialPushSlow <= 110 B}, {@code raise <= 80 B}.</li>
 *   <li>Handler-less {@code raise} leaves the stack untouched with {@code
 *       unwindFastJumps == 0}.</li>
 *   <li>{@code CatchFrame} already on top returns {@code Abi.RAISE} cleanly
 *       with no jump.</li>
 *   <li>Bulk skip above a {@code CatchFrame} nulls every skipped {@code rs}
 *       slot (INV-HEAP-002), updates {@code (rsp, wsp)}, truncates the causal
 *       stack, counts exactly one jump, and stops with the handler on
 *       top.</li>
 *   <li>Multi-layer {@code MaskFrame} + default frames + {@code CatchFrame}
 *       (the {@code bracket_} shape) restores exact mask values, nulls every
 *       skipped/popped slot, truncates causal entries, and stops with the
 *       handler on top.</li>
 *   <li>Stale side-stack entries above {@code rsp} and slot-reused stale
 *       entries are dropped cleanly.</li>
 *   <li>{@code ThunkUpdate} above a {@code CatchFrame} still runs its unwind
 *       (blackhole settlement) before the pre-pass reaches the handler.</li>
 *   <li>{@code checking}, {@code deliveringAsync}, and multi-segment stacks
 *       bail out with the stack untouched.</li>
 *   <li>{@code noteSpecialPushSlow} fast-returns for non-catch pushes while
 *       {@code lowestCatchRsp} is empty without allocating side-stack
 *       banks.</li>
 *   <li>{@code canUseSpecialUnwindIndex} /
 *       {@code skipDefaultFramesToNextSpecial} parity across stale entries,
 *       default frames, and special-on-top shapes.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic: passes in default mode and
 * with {@code -Dghcjvm.fastRuntime=true}.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29TFiberUnwindFastCheck}.
 */
public final class Wave29TFiberUnwindFastCheck {
  private Wave29TFiberUnwindFastCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Field fiberField(String name) throws Exception {
    Field f = Fiber.class.getDeclaredField(name);
    f.setAccessible(true);
    return f;
  }

  private static int fiberInt(Fiber f, String name) throws Exception {
    return fiberField(name).getInt(f);
  }

  private static int rspOf(Fiber f) {
    return f.rsp;
  }

  private static int wspOf(Fiber f) throws Exception {
    return fiberInt(f, "wsp");
  }

  private static Object refSlot(Fiber f, int i) {
    return f.rs[i];
  }

  private static int lowestCatchRsp(Fiber f) throws Exception {
    return fiberInt(f, "lowestCatchRsp");
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Default-unwind frame shape (ordinary generated return point). */
  private static final class PlainCode extends Code {
    static final PlainCode CODE = new PlainCode();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<w29t-plain>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29t plain ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Shared counting body for updatee thunks (must never run). */
  private static final class NeverBody extends Code {
    private final Info self = Info.thunk(this, 0, "w29t-never");
    int count;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      return f.fault("w29t never-body ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for unclaimed dummy updatees (never entered, never claimed). */
  private static final class DummyBody extends Code {
    private final Info self = Info.thunk(this, 0, "w29t-dummy");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29t dummy ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Records nothing; only its Info identity matters for catch pushes. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w29t-handler", 0, 1, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29t handler ran on the pre-pass path");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk dummyThunk() {
    return new Thunk(new DummyBody().entry());
  }

  private static Thunk claimedThunk(Fiber f, NeverBody body) {
    Thunk t = new Thunk(body.entry());
    if (!t.tryClaimForTest()) {
      throw new AssertionError("claim failed");
    }
    t.installUpdateFrameForTest(f);
    return t;
  }

  private static void pushCases(Fiber f, int n) {
    for (int k = 0; k < n; k++) {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("reserve failed: " + f.faultMessage());
      }
      f.pushInfo(PlainCode.FRAME);
    }
  }

  private static void pushCatch(Fiber f, RecordingHandler h) {
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed: " + f.faultMessage());
    }
  }

  private static void pushMask(Fiber f, int savedMask) {
    if (!MaskFrame.push(f, savedMask)) {
      throw new AssertionError("mask reserve failed: " + f.faultMessage());
    }
  }

  // -------------------------------------------------------- bytecode budget

  private static Map<String, Integer> codeSizes(Class<?> c) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        String name = mm.methodName().stringValue();
        int sum = 0;
        boolean present = false;
        var code = mm.code();
        if (code.isPresent()) {
          present = true;
          CodeModel cmodel = code.get();
          for (CodeElement e : cmodel) {
            if (e instanceof Instruction i) {
              sum += i.sizeInBytes();
            }
          }
        }
        if (present) {
          out.putIfAbsent(name, sum);
        }
      }
    }
    return out;
  }

  private static void checkBytecodeBudgets() throws Exception {
    Map<String, Integer> sizes = codeSizes(Fiber.class);
    Integer unwind = sizes.get("unwindRangeFast");
    Integer slow = sizes.get("noteSpecialPushSlow");
    Integer raise = sizes.get("raise");
    check("w29t-bytecode-unwind-present", unwind != null, "missing");
    check("w29t-bytecode-push-present", slow != null, "missing");
    check("w29t-bytecode-raise-present", raise != null, "missing");
    check("w29t-bytecode-unwind-budget",
        unwind != null && unwind <= 260, "unwindRangeFast=" + unwind);
    check("w29t-bytecode-push-budget",
        slow != null && slow <= 110, "noteSpecialPushSlow=" + slow);
    check("w29t-bytecode-raise-budget",
        raise != null && raise <= 80, "raise=" + raise);
    System.out.println("w29t-bytecode unwindRangeFast=" + unwind
        + " noteSpecialPushSlow=" + slow + " raise=" + raise);
  }

  // ------------------------------------------------- handler-less and top

  private static void checkHandlerlessRaiseUntouched() throws Exception {
    Fiber f = fiber();
    pushCases(f, 3);
    if (!f.reserve(2, 0)) {
      throw new AssertionError("reserve failed");
    }
    f.pushW(111L);
    f.pushW(222L);
    int rspBefore = rspOf(f);
    int wspBefore = wspOf(f);
    Object[] refsBefore = f.rs.clone();
    HsException ex = new HsException(HsException.USER, new Object());
    int st = f.raise(ex);
    check("w29t-handlerless-status", st == Abi.RAISE, "st=" + st);
    check("w29t-handlerless-raised", f.raised == ex, "raised moved");
    check("w29t-handlerless-rsp", rspOf(f) == rspBefore,
        "rsp " + rspOf(f) + " != " + rspBefore);
    check("w29t-handlerless-wsp", wspOf(f) == wspBefore,
        "wsp " + wspOf(f) + " != " + wspBefore);
    check("w29t-handlerless-slots", Arrays.equals(f.rs, refsBefore), "slots moved");
    check("w29t-handlerless-jumps", f.unwindFastJumps == 0,
        "jumps=" + f.unwindFastJumps);
    check("w29t-handlerless-top", f.specialTop == 0, "top=" + f.specialTop);
    check("w29t-handlerless-low", lowestCatchRsp(f) == Integer.MAX_VALUE,
        "low=" + lowestCatchRsp(f));
  }

  private static void checkCatchOnTop() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int rspBefore = rspOf(f);
    int wspBefore = wspOf(f);
    HsException ex = new HsException(HsException.USER, new Object());
    int st = f.raise(ex);
    check("w29t-ontop-status", st == Abi.RAISE, "st=" + st);
    check("w29t-ontop-raised", f.raised == ex, "raised moved");
    check("w29t-ontop-rsp", rspOf(f) == rspBefore,
        "rsp " + rspOf(f) + " != " + rspBefore);
    check("w29t-ontop-wsp", wspOf(f) == wspBefore,
        "wsp " + wspOf(f) + " != " + wspBefore);
    check("w29t-ontop-jumps", f.unwindFastJumps == 0,
        "jumps=" + f.unwindFastJumps);
    check("w29t-ontop-frame", refSlot(f, rspBefore - 1) == CatchFrame.frame(),
        "top=" + refSlot(f, rspBefore - 1));
    check("w29t-ontop-index", f.specialTop == 1 && f.specialInfo[0] == CatchFrame.frame(),
        "top=" + f.specialTop);
  }

  // ------------------------------------------------------- bulk skip path

  private static void checkBulkSkipAboveCatch() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int catchRsp = rspOf(f);
    int catchWsp = wspOf(f);
    pushCases(f, 5);
    int depthBefore = rspOf(f);
    check("w29t-bulk-can-index", f.canUseSpecialUnwindIndex(), "no index");
    // Arm causal entries inside the skipped range and above the handler.
    f.pushCausalFrame(111L, 222L);
    check("w29t-bulk-causal-armed", f.peekCausalFrameRsp() == catchRsp + 5,
        "frameRsp=" + f.peekCausalFrameRsp());
    Object payload = new Object();
    int st = f.raiseUser(payload);
    check("w29t-bulk-status", st == Abi.RAISE, "st=" + st);
    check("w29t-bulk-raised", f.raised != null && f.raised.payload() == payload,
        "raised=" + f.raised);
    check("w29t-bulk-jumps", f.unwindFastJumps == 1,
        "jumps=" + f.unwindFastJumps);
    check("w29t-bulk-rsp", rspOf(f) == catchRsp,
        "rsp " + rspOf(f) + " != " + catchRsp);
    check("w29t-bulk-wsp", wspOf(f) == catchWsp,
        "wsp " + wspOf(f) + " != " + catchWsp);
    boolean tailNull = true;
    for (int i = catchRsp; i < depthBefore; i++) {
      if (refSlot(f, i) != null) {
        tailNull = false;
      }
    }
    check("w29t-bulk-tail-nulled", tailNull, "skipped slots retained");
    check("w29t-bulk-catch-on-top", refSlot(f, catchRsp - 1) == CatchFrame.frame(),
        "top=" + refSlot(f, catchRsp - 1));
    check("w29t-bulk-index-top", f.specialTop == 1, "top=" + f.specialTop);
    check("w29t-bulk-causal-truncated", f.peekCausalFrameRsp() == -1
        && f.activeThunkUpdateDepth == 0, "depth=" + f.activeThunkUpdateDepth);
  }

  // --------------------------------------------------------- bracket shape

  private static void checkBracketMaskRestore() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int catchRsp = rspOf(f);
    int catchWsp = wspOf(f);
    int savedA = 5;
    int savedB = 7;
    pushMask(f, savedA);
    pushCases(f, 3);
    pushMask(f, savedB);
    pushCases(f, 2);
    int depthBefore = rspOf(f);
    check("w29t-bracket-can-index", f.canUseSpecialUnwindIndex(), "no index");
    f.pushCausalFrame(333L, 444L);
    // Perturb the live mask so both inline restores are observable through
    // the final value (pops run top-down: B first, then A wins last).
    f.mask = 99;
    Object payload = new Object();
    int st = f.raiseUser(payload);
    check("w29t-bracket-status", st == Abi.RAISE, "st=" + st);
    check("w29t-bracket-jumps", f.unwindFastJumps == 2,
        "jumps=" + f.unwindFastJumps);
    check("w29t-bracket-rsp", rspOf(f) == catchRsp,
        "rsp " + rspOf(f) + " != " + catchRsp);
    check("w29t-bracket-wsp", wspOf(f) == catchWsp,
        "wsp " + wspOf(f) + " != " + catchWsp);
    check("w29t-bracket-mask", f.mask == savedA,
        "mask=" + f.mask + " want=" + savedA);
    boolean tailNull = true;
    for (int i = catchRsp; i < depthBefore; i++) {
      if (refSlot(f, i) != null) {
        tailNull = false;
      }
    }
    check("w29t-bracket-tail-nulled", tailNull, "skipped slots retained");
    check("w29t-bracket-catch-on-top", refSlot(f, catchRsp - 1) == CatchFrame.frame(),
        "top=" + refSlot(f, catchRsp - 1));
    check("w29t-bracket-index-top",
        f.specialTop == 1 && f.specialInfo[0] == CatchFrame.frame()
            && f.specialInfo[1] == null,
        "top=" + f.specialTop);
    check("w29t-bracket-causal-truncated", f.peekCausalFrameRsp() == -1,
        "frameRsp=" + f.peekCausalFrameRsp());
  }

  // ---------------------------------------------------------- stale shapes

  private static void checkStaleAboveTrimmed() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int catchRsp = rspOf(f);
    // A recorded update frame that is popped again: stale above the top.
    Thunk dummy = dummyThunk();
    if (!f.reserve(0, 1)) {
      throw new AssertionError("reserve failed");
    }
    f.pushR(dummy);
    f.pushInfo(ThunkUpdate.frame());
    check("w29t-stale-setup-top", f.specialTop == 2, "top=" + f.specialTop);
    f.popR();
    f.popR();
    check("w29t-stale-setup-rsp", rspOf(f) == catchRsp, "rsp=" + rspOf(f));
    Object payload = new Object();
    int st = f.raiseUser(payload);
    check("w29t-stale-status", st == Abi.RAISE, "st=" + st);
    check("w29t-stale-rsp", rspOf(f) == catchRsp, "rsp moved");
    check("w29t-stale-jumps", f.unwindFastJumps == 0,
        "jumps=" + f.unwindFastJumps);
    check("w29t-stale-top", f.specialTop == 1, "top=" + f.specialTop);
    check("w29t-stale-nulled", f.specialInfo[0] == CatchFrame.frame()
        && f.specialInfo[1] == null, "stale entry retained");
    check("w29t-stale-catch-on-top", refSlot(f, catchRsp - 1) == CatchFrame.frame(),
        "top=" + refSlot(f, catchRsp - 1));
  }

  private static void checkSlotReusedStaleDropped() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int catchRsp = rspOf(f);
    // Record an update frame, pop it, then reuse its slots with default
    // frames: the entry is stale but at/below rsp, so only the slot check
    // can drop it.
    Thunk dummy = dummyThunk();
    if (!f.reserve(0, 1)) {
      throw new AssertionError("reserve failed");
    }
    f.pushR(dummy);
    f.pushInfo(ThunkUpdate.frame());
    int updateRsp = rspOf(f);
    f.popR();
    f.popR();
    pushCases(f, 2);
    check("w29t-reused-setup-depth", rspOf(f) == updateRsp, "rsp=" + rspOf(f));
    check("w29t-reused-setup-slot", refSlot(f, updateRsp - 1) == PlainCode.FRAME,
        "slot=" + refSlot(f, updateRsp - 1));
    int st = f.raiseUser(new Object());
    check("w29t-reused-status", st == Abi.RAISE, "st=" + st);
    check("w29t-reused-jumps", f.unwindFastJumps == 1,
        "jumps=" + f.unwindFastJumps);
    check("w29t-reused-rsp", rspOf(f) == catchRsp,
        "rsp " + rspOf(f) + " != " + catchRsp);
    check("w29t-reused-top", f.specialTop == 1 && f.specialInfo[1] == null,
        "top=" + f.specialTop);
    boolean tailNull = true;
    for (int i = catchRsp; i < updateRsp; i++) {
      if (refSlot(f, i) != null) {
        tailNull = false;
      }
    }
    check("w29t-reused-tail-nulled", tailNull, "skipped slots retained");
    check("w29t-reused-catch-on-top", refSlot(f, catchRsp - 1) == CatchFrame.frame(),
        "top=" + refSlot(f, catchRsp - 1));
  }

  // --------------------------------------------------- special slow unwind

  private static void checkThunkUpdateRunsBeforeCatch() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int catchRsp = rspOf(f);
    NeverBody body = new NeverBody();
    Thunk t = claimedThunk(f, body);
    int updateRsp = rspOf(f);
    check("w29t-update-setup-slot", refSlot(f, updateRsp - 1) == ThunkUpdate.frame(),
        "slot=" + refSlot(f, updateRsp - 1));
    pushCases(f, 2);
    int depthBefore = rspOf(f);
    check("w29t-update-setup-top", f.specialTop == 2, "top=" + f.specialTop);
    Object payload = new Object();
    int st = f.raise(new HsException(HsException.USER, payload));
    check("w29t-update-status", st == Abi.RAISE, "st=" + st);
    // The USER raise publishes a re-raise indirection (never a revert):
    // the pre-pass ran the real ThunkUpdate unwind before the handler.
    check("w29t-update-published", t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
    check("w29t-update-body-idle", body.count == 0, "count=" + body.count);
    check("w29t-update-jumps", f.unwindFastJumps == 1,
        "jumps=" + f.unwindFastJumps);
    check("w29t-update-rsp", rspOf(f) == catchRsp,
        "rsp " + rspOf(f) + " != " + catchRsp);
    boolean tailNull = true;
    for (int i = catchRsp; i < depthBefore; i++) {
      if (refSlot(f, i) != null) {
        tailNull = false;
      }
    }
    check("w29t-update-tail-nulled", tailNull, "skipped slots retained");
    check("w29t-update-catch-on-top", refSlot(f, catchRsp - 1) == CatchFrame.frame(),
        "top=" + refSlot(f, catchRsp - 1));
    // The update entry was consumed by the slow step; only the handler entry
    // remains tracked. updateRsp names the post-push depth of the update
    // frame, so the live side stack is exactly [catch].
    check("w29t-update-index", f.specialTop == 1, "top=" + f.specialTop);
    check("w29t-update-slot-cleared", refSlot(f, updateRsp - 1) == null,
        "slot=" + refSlot(f, updateRsp - 1));
  }

  // -------------------------------------------------------------- bailouts

  private static void checkCheckingBailout() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    pushCases(f, 3);
    int rspBefore = rspOf(f);
    int wspBefore = wspOf(f);
    Object[] refsBefore = f.rs.clone();
    int topBefore = f.specialTop;
    int st = f.raiseUser(new Object());
    check("w29t-checking-status", st == Abi.RAISE, "st=" + st);
    check("w29t-checking-rsp", rspOf(f) == rspBefore, "rsp moved");
    check("w29t-checking-wsp", wspOf(f) == wspBefore, "wsp moved");
    check("w29t-checking-slots", Arrays.equals(f.rs, refsBefore), "slots moved");
    check("w29t-checking-jumps", f.unwindFastJumps == 0,
        "jumps=" + f.unwindFastJumps);
    check("w29t-checking-top", f.specialTop == topBefore, "top moved");
  }

  private static void checkDeliveringAsyncBailout() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    pushCases(f, 3);
    int rspBefore = rspOf(f);
    int wspBefore = wspOf(f);
    Object[] refsBefore = f.rs.clone();
    Method prepass = Fiber.class.getDeclaredMethod("unwindRangeFast");
    prepass.setAccessible(true);
    f.deliveringAsync = true;
    int st = (int) prepass.invoke(f);
    check("w29t-async-status", st == Abi.RAISE, "st=" + st);
    check("w29t-async-rsp", rspOf(f) == rspBefore, "rsp moved");
    check("w29t-async-wsp", wspOf(f) == wspBefore, "wsp moved");
    check("w29t-async-slots", Arrays.equals(f.rs, refsBefore), "slots moved");
    check("w29t-async-jumps", f.unwindFastJumps == 0,
        "jumps=" + f.unwindFastJumps);
    // Disarmed again, the same stack unwinds through the pre-pass.
    f.deliveringAsync = false;
    int st2 = f.raiseUser(new Object());
    check("w29t-async-retry-status", st2 == Abi.RAISE, "st=" + st2);
    check("w29t-async-retry-jumps", f.unwindFastJumps == 1,
        "jumps=" + f.unwindFastJumps);
  }

  private static void checkSegmentedBailout() throws Exception {
    Fiber f = fiber();
    // Overflow the initial 64-slot banks past the 1024-slot segment
    // quantum: the reserve path spills into a fresh segment, so committedR
    // goes nonzero and the pre-pass must bail.
    for (int k = 0; k < 1100; k++) {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("reserve failed at " + k + ": " + f.faultMessage());
      }
      f.pushInfo(PlainCode.FRAME);
    }
    check("w29t-seg-spilled", f.committedR > 0, "committedR=" + f.committedR);
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    pushCases(f, 2);
    int rspBefore = rspOf(f);
    int wspBefore = wspOf(f);
    Object payload = new Object();
    int st = f.raiseUser(payload);
    check("w29t-seg-status", st == Abi.RAISE, "st=" + st);
    check("w29t-seg-raised", f.raised != null && f.raised.payload() == payload,
        "raised=" + f.raised);
    check("w29t-seg-rsp", rspOf(f) == rspBefore, "rsp moved");
    check("w29t-seg-wsp", wspOf(f) == wspBefore, "wsp moved");
    check("w29t-seg-jumps", f.unwindFastJumps == 0,
        "jumps=" + f.unwindFastJumps);
  }

  // ------------------------------------------------- push fast-path return

  private static void checkSpecialPushFastReturn() throws Exception {
    Fiber f = fiber();
    check("w29t-push-initial-low", lowestCatchRsp(f) == Integer.MAX_VALUE,
        "low=" + lowestCatchRsp(f));
    Field sw = fiberField("specialWsp");
    // Outside any catch#, non-catch specials record nothing and allocate
    // nothing: 1M churn would previously still route through the cold path.
    f.pushInfo(MaskFrame.frame());
    f.pushInfo(ThunkUpdate.frame());
    check("w29t-push-noop-top", f.specialTop == 0, "top=" + f.specialTop);
    check("w29t-push-noop-banks", sw.get(f) == null, "banks allocated");
    check("w29t-push-noop-low", lowestCatchRsp(f) == Integer.MAX_VALUE,
        "low=" + lowestCatchRsp(f));
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    check("w29t-push-catch-top", f.specialTop == 1, "top=" + f.specialTop);
    check("w29t-push-catch-banks", sw.get(f) != null, "banks missing");
    check("w29t-push-catch-low", lowestCatchRsp(f) == rspOf(f),
        "low=" + lowestCatchRsp(f) + " rsp=" + rspOf(f));
    // Inside the catch, the same frames record (fast append leg).
    f.pushInfo(MaskFrame.frame());
    check("w29t-push-inside-top", f.specialTop == 2
        && f.specialInfo[1] == MaskFrame.frame(), "top=" + f.specialTop);
  }

  // ------------------------------------------------------- index parity

  private static void checkIndexParity() throws Exception {
    // Special already on top: the index consults, the skipper stands down.
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int rspBefore = rspOf(f);
    check("w29t-parity-top-index", f.canUseSpecialUnwindIndex(), "no index");
    check("w29t-parity-top-skip", !f.skipDefaultFramesToNextSpecial(), "skipped");
    check("w29t-parity-top-rsp", rspOf(f) == rspBefore, "rsp moved");
    check("w29t-parity-top-depth", f.specialTop == 1, "top=" + f.specialTop);

    // Default frames above the special: one bulk skip, then stand down.
    Fiber g = fiber();
    pushCatch(g, h);
    int catchRsp = rspOf(g);
    pushCases(g, 3);
    int depthBefore = rspOf(g);
    check("w29t-parity-skip-index", g.canUseSpecialUnwindIndex(), "no index");
    check("w29t-parity-skip-ran", g.skipDefaultFramesToNextSpecial(), "no skip");
    check("w29t-parity-skip-rsp", rspOf(g) == catchRsp,
        "rsp " + rspOf(g) + " != " + catchRsp);
    boolean tailNull = true;
    for (int i = catchRsp; i < depthBefore; i++) {
      if (refSlot(g, i) != null) {
        tailNull = false;
      }
    }
    check("w29t-parity-skip-nulled", tailNull, "skipped slots retained");
    check("w29t-parity-skip-depth", g.specialTop == 1, "top=" + g.specialTop);
    check("w29t-parity-skip-again", !g.skipDefaultFramesToNextSpecial(), "skipped");
    check("w29t-parity-skip-again-rsp", rspOf(g) == catchRsp, "rsp moved");

    // Slot-reused stale entry: dropped, then the live special resolves.
    Fiber e = fiber();
    pushCatch(e, h);
    int catchRspE = rspOf(e);
    Thunk dummy = dummyThunk();
    if (!e.reserve(0, 1)) {
      throw new AssertionError("reserve failed");
    }
    e.pushR(dummy);
    e.pushInfo(ThunkUpdate.frame());
    int updateRsp = rspOf(e);
    e.popR();
    e.popR();
    pushCases(e, 2);
    check("w29t-parity-stale-index", e.canUseSpecialUnwindIndex(), "no index");
    check("w29t-parity-stale-skip", e.skipDefaultFramesToNextSpecial(), "no skip");
    check("w29t-parity-stale-rsp", rspOf(e) == catchRspE,
        "rsp " + rspOf(e) + " != " + catchRspE);
    check("w29t-parity-stale-depth", e.specialTop == 1 && e.specialInfo[1] == null,
        "top=" + e.specialTop);
    boolean tailNullE = true;
    for (int i = catchRspE; i < updateRsp; i++) {
      if (refSlot(e, i) != null) {
        tailNullE = false;
      }
    }
    check("w29t-parity-stale-nulled", tailNullE, "slots retained");
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    checkBytecodeBudgets();
    checkHandlerlessRaiseUntouched();
    checkCatchOnTop();
    checkBulkSkipAboveCatch();
    checkBracketMaskRestore();
    checkStaleAboveTrimmed();
    checkSlotReusedStaleDropped();
    checkThunkUpdateRunsBeforeCatch();
    checkCheckingBailout();
    checkDeliveringAsyncBailout();
    checkSegmentedBailout();
    checkSpecialPushFastReturn();
    checkIndexParity();
    System.out.println("wave29t-fiber-unwind-fast " + checks + " checks failures "
        + failures + (FAST_MODE ? " fast" : " default"));
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
