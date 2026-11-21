// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.reflect.Field;
import java.util.HashMap;
import java.util.Map;

/**
 * Wave 29X checks: the C2-inlinable 1-stale-entry in-place overwrite prefix on
 * {@code Fiber.noteSpecialPushCold}, the {@code rhw}-bounded guarded bank
 * scrub in {@code StackBankPool}, and the reusable fiber-private {@code
 * listOpsScratch} in {@code ListOps}.
 *
 * <ul>
 *   <li>Bytecode budgets via {@code java.lang.classfile} on {@code
 *       Fiber.class}: {@code unwindRangeFast <= 260 B}, {@code
 *       noteSpecialPushSlow <= 110 B}, {@code noteSpecialPushCold <= 85 B},
 *       {@code raise <= 80 B}.</li>
 *   <li>1-stale-entry overwrite: {@code ==} and strict-{@code >} single stale
 *       entries above {@code lowestCatchRsp} overwrite in place (top, low,
 *       and live entries unchanged); {@code >= 2} stale entries fall through
 *       to the slowest leg (both trimmed and nulled); a push at or below the
 *       lowest catch resets wholesale; a handler-less non-catch push stays a
 *       no-op without allocating side-stack banks.</li>
 *   <li>Nested {@code bracket_} unwind correctness through the new prefix
 *       (exact mask restore, handler on top, skipped slots nulled).</li>
 *   <li>{@code StackBankPool}: the 3-arg release scrubs exactly {@code [0,
 *       liveRhw)} (a zero extent retains everything, proving boundedness)
 *       while {@code acquireHits}/{@code acquireMisses}/{@code pooledPairs}
 *       accounting stays identical for pooled fork fibers.</li>
 *   <li>{@code ListOps} lanes ({@code appendEvaluated}, {@code
 *       wspanEvaluated}, {@code reverseEvaluated}, {@code reverse1Evaluated},
 *       {@code unsafeTakeEvaluated}) reuse one 256-slot fiber scratch past
 *       4 heads with zero {@code new Object[]} allocations in {@code
 *       ListOps}, publish identical results, and scrub every written slot
 *       on every return path (including {@code NO_PROGRESS} aborts).</li>
 *   <li>The {@code listOpsCooldown} anti-rewalk guard: a lane that walks
 *       {@code k >= 4} cells and bails out arms {@code min(k, 64)}; later
 *       entries decrement without re-walking and re-engage cleanly at
 *       zero.</li>
 *   <li>INV-HEAP-002: {@code releaseDoneStorage} and {@code
 *       resetForUpcallPoolReuse} null {@code listOpsScratch}, and pooled
 *       banks carry zero stale references.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic: passes in default mode and
 * with {@code -Dghcjvm.fastRuntime=true}.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29XSpecialOverwriteBankScratchCheck}.
 */
public final class Wave29XSpecialOverwriteBankScratchCheck {
  private Wave29XSpecialOverwriteBankScratchCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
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

  private static int lowestCatchRsp(Fiber f) throws Exception {
    return fiberInt(f, "lowestCatchRsp");
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Default-unwind frame shape (ordinary generated return point). */
  private static final class PlainCode extends Code {
    static final PlainCode CODE = new PlainCode();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<w29x-plain>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29x plain ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Records nothing; only its Info identity matters for catch pushes. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w29x-handler", 0, 1, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29x handler ran on the pre-pass path");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Never-entered thunk entry (proves the lanes never force). */
  private static final class NeverCode extends Code {
    static final NeverCode CODE = new NeverCode();
    static final Info ENTRY = Info.thunk(CODE, 0, "w29x-never");

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29x never-body ran");
    }

    @Override
    public Info info(int label) {
      return ENTRY;
    }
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

  /** Simulate a normal return of the top mask frame (Info ref, then word). */
  private static void dropMask(Fiber f) {
    f.rs[--f.rsp] = null;
    f.popW();
  }

  /** Simulate a normal return of the top direct catch frame. */
  private static void dropCatch(Fiber f) {
    f.rs[--f.rsp] = null;
    f.rs[--f.rsp] = null;
    f.popW();
  }

  /** Simulate a normal return of one default case frame. */
  private static void dropCase(Fiber f) {
    f.rs[--f.rsp] = null;
  }

  // -------------------------------------------------------- bytecode budget

  private static Map<String, Integer> codeSizes(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = cls.getSimpleName() + ".class";
    try (var raw = cls.getResourceAsStream(res)) {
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
    Integer cold = sizes.get("noteSpecialPushCold");
    Integer raise = sizes.get("raise");
    check("w29x-bytecode-unwind-present", unwind != null, "missing");
    check("w29x-bytecode-push-present", slow != null, "missing");
    check("w29x-bytecode-cold-present", cold != null, "missing");
    check("w29x-bytecode-raise-present", raise != null, "missing");
    check("w29x-bytecode-unwind-budget",
        unwind != null && unwind <= 260, "unwindRangeFast=" + unwind);
    check("w29x-bytecode-push-budget",
        slow != null && slow <= 110, "noteSpecialPushSlow=" + slow);
    check("w29x-bytecode-cold-budget",
        cold != null && cold <= 85, "noteSpecialPushCold=" + cold);
    check("w29x-bytecode-raise-budget",
        raise != null && raise <= 80, "raise=" + raise);
    System.out.println("w29x-bytecode unwindRangeFast=" + unwind
        + " noteSpecialPushSlow=" + slow + " noteSpecialPushCold=" + cold
        + " raise=" + raise);
  }

  // ------------------------------------------------- stale overwrite shapes

  private static void checkStaleEqOverwrite() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int low = lowestCatchRsp(f);
    check("w29x-eq-low", low == rspOf(f), "low=" + low + " rsp=" + rspOf(f));
    pushMask(f, 0);
    check("w29x-eq-top-2", f.specialTop == 2, "top=" + f.specialTop);
    dropMask(f);
    int stale = f.specialRsp[1];
    check("w29x-eq-stale", stale > rspOf(f),
        "stale=" + stale + " rsp=" + rspOf(f));
    pushMask(f, 1);
    check("w29x-eq-top-stable", f.specialTop == 2, "top=" + f.specialTop);
    check("w29x-eq-overwrite", f.specialRsp[1] == rspOf(f)
        && f.specialInfo[1] == MaskFrame.frame(),
        "rsp-slot=" + f.specialRsp[1] + " rsp=" + rspOf(f));
    check("w29x-eq-live-kept", f.specialRsp[0] == low
        && f.specialInfo[0] == CatchFrame.frame(),
        "live entry moved");
    check("w29x-eq-low-kept", lowestCatchRsp(f) == low,
        "low=" + lowestCatchRsp(f));
  }

  private static void checkStaleGtOverwrite() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int low = lowestCatchRsp(f);
    pushMask(f, 0);
    pushCases(f, 1);
    pushMask(f, 0);
    check("w29x-gt-top-3", f.specialTop == 3, "top=" + f.specialTop);
    int[] swBefore = (int[]) fiberField("specialWsp").get(f);
    dropMask(f);
    dropCase(f);
    int staleTop = f.specialRsp[2];
    check("w29x-gt-stale", staleTop > rspOf(f) + 1,
        "stale=" + staleTop + " rsp=" + rspOf(f));
    pushMask(f, 2);
    check("w29x-gt-top-stable", f.specialTop == 3, "top=" + f.specialTop);
    check("w29x-gt-overwrite", f.specialRsp[2] == rspOf(f)
        && f.specialInfo[2] == MaskFrame.frame(),
        "rsp-slot=" + f.specialRsp[2] + " rsp=" + rspOf(f));
    check("w29x-gt-below-kept", f.specialRsp[1] < rspOf(f)
        && f.specialInfo[1] == MaskFrame.frame(),
        "below=" + f.specialRsp[1] + " rsp=" + rspOf(f));
    check("w29x-gt-low-kept", lowestCatchRsp(f) == low,
        "low=" + lowestCatchRsp(f));
    check("w29x-gt-no-growth", fiberField("specialWsp").get(f) == swBefore,
        "banks regrown");
  }

  private static void checkTwoStaleSlowest() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int low = lowestCatchRsp(f);
    pushMask(f, 0);
    pushMask(f, 0);
    check("w29x-2stale-top-3", f.specialTop == 3, "top=" + f.specialTop);
    dropMask(f);
    dropMask(f);
    check("w29x-2stale-depth", rspOf(f) == low, "rsp=" + rspOf(f));
    pushMask(f, 3);
    check("w29x-2stale-top", f.specialTop == 2, "top=" + f.specialTop);
    check("w29x-2stale-live", f.specialRsp[0] == low
        && f.specialInfo[0] == CatchFrame.frame(),
        "live entry moved");
    check("w29x-2stale-append", f.specialRsp[1] == rspOf(f)
        && f.specialInfo[1] == MaskFrame.frame(),
        "slot=" + f.specialRsp[1] + " rsp=" + rspOf(f));
    check("w29x-2stale-trim-nulled", f.specialInfo[2] == null,
        "second stale retained");
    check("w29x-2stale-low-kept", lowestCatchRsp(f) == low,
        "low=" + lowestCatchRsp(f));
  }

  private static void checkWholesaleReset() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    dropCatch(f);
    check("w29x-reset-depth", rspOf(f) == 0, "rsp=" + rspOf(f));
    pushMask(f, 4);
    check("w29x-reset-top", f.specialTop == 0, "top=" + f.specialTop);
    check("w29x-reset-low", lowestCatchRsp(f) == Integer.MAX_VALUE,
        "low=" + lowestCatchRsp(f));
    check("w29x-reset-nulled", f.specialInfo[0] == null,
        "wholesale entry retained");
  }

  private static void checkHandlerlessNoop() throws Exception {
    Fiber f = fiber();
    Field sw = fiberField("specialWsp");
    f.pushInfo(MaskFrame.frame());
    f.pushInfo(ThunkUpdate.frame());
    check("w29x-noop-top", f.specialTop == 0, "top=" + f.specialTop);
    check("w29x-noop-banks", sw.get(f) == null, "banks allocated");
    check("w29x-noop-low", lowestCatchRsp(f) == Integer.MAX_VALUE,
        "low=" + lowestCatchRsp(f));
  }

  private static void checkNestedBracketUnwind() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int catchRsp = rspOf(f);
    int catchWsp = fiberInt(f, "wsp");
    int savedA = 5;
    int savedB = 7;
    pushMask(f, savedA);
    pushCases(f, 2);
    pushMask(f, savedB);
    pushCases(f, 1);
    int depthBefore = rspOf(f);
    f.mask = 99;
    Object payload = new Object();
    int st = f.raiseUser(payload);
    check("w29x-bracket-status", st == Abi.RAISE, "st=" + st);
    check("w29x-bracket-jumps", f.unwindFastJumps == 2,
        "jumps=" + f.unwindFastJumps);
    check("w29x-bracket-rsp", rspOf(f) == catchRsp,
        "rsp " + rspOf(f) + " != " + catchRsp);
    check("w29x-bracket-wsp", fiberInt(f, "wsp") == catchWsp,
        "wsp moved");
    check("w29x-bracket-mask", f.mask == savedA,
        "mask=" + f.mask + " want=" + savedA);
    boolean tailNull = true;
    for (int i = catchRsp; i < depthBefore; i++) {
      if (f.rs[i] != null) {
        tailNull = false;
      }
    }
    check("w29x-bracket-tail-nulled", tailNull, "skipped slots retained");
    check("w29x-bracket-catch-on-top", f.rs[catchRsp - 1] == CatchFrame.frame(),
        "top=" + f.rs[catchRsp - 1]);
  }

  // ------------------------------------------------------- listOps scratch

  private static final Info CONS_INFO = Info.constructor("w29x-:", 1, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("w29x-[]", 0, new byte[0]);
  private static final Info CHAR_INFO = Info.constructor("w29x-C#", 1, new byte[0]);
  private static final Object NIL = new Object();

  private static Object consList(Object[] heads) {
    Object out = NIL;
    for (int i = heads.length - 1; i >= 0; i--) {
      out = new Con.R2(CONS_INFO, heads[i], out);
    }
    return out;
  }

  private static Object[] consHeads(Object list, int n) {
    Object[] heads = new Object[n];
    Object cur = list;
    for (int i = 0; i < n; i++) {
      if (!(cur instanceof Con.R2 c) || c.info != CONS_INFO) {
        throw new AssertionError("result spine broke at " + i + ": " + cur);
      }
      heads[i] = c.r0;
      cur = c.r1;
    }
    if (cur != NIL) {
      throw new AssertionError("result tail is not NIL: " + cur);
    }
    return heads;
  }

  private static boolean scratchAllNull(Fiber f) {
    Object[] s = f.listOpsScratch;
    if (s == null) {
      return true;
    }
    for (Object o : s) {
      if (o != null) {
        return false;
      }
    }
    return true;
  }

  private static void checkAppendScratch() {
    Fiber f = fiber();
    Object[] heads = new Object[6];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    Object ysHead = new Object();
    Object xs = consList(heads);
    Object ys = new Con.R2(CONS_INFO, ysHead, NIL);
    int st = ListOps.appendEvaluated(f, xs, ys, CONS_INFO, NIL_INFO, NIL);
    check("w29x-append-done", st == ListOps.DONE, "st=" + st);
    Object[] got = consHeads(f.r[0], 7);
    boolean shape = true;
    for (int i = 0; i < 6; i++) {
      shape &= got[i] == heads[i];
    }
    check("w29x-append-shape", shape && got[6] == ysHead, "shape mismatch");
    check("w29x-append-scratch", f.listOpsScratch != null
        && f.listOpsScratch.length == 256, "no 256-slot scratch");
    check("w29x-append-scrubbed", scratchAllNull(f), "slots retained");
    Object[] before = f.listOpsScratch;
    int st2 = ListOps.appendEvaluated(f, xs, ys, CONS_INFO, NIL_INFO, NIL);
    check("w29x-append-reuse", st2 == ListOps.DONE && f.listOpsScratch == before,
        "scratch not reused");
    check("w29x-append-rescrubbed", scratchAllNull(f), "slots retained");
  }

  private static void checkAppendAbortScrubbed() {
    Fiber f = fiber();
    Object[] heads = new Object[5];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    // Five evaluated cells (spill used once) then an unevaluated tail.
    Object tail = new Thunk(NeverCode.ENTRY);
    Object cur = tail;
    for (int i = heads.length - 1; i >= 0; i--) {
      cur = new Con.R2(CONS_INFO, heads[i], cur);
    }
    int st = ListOps.appendEvaluated(f, cur, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-append-abort", st == ListOps.NO_PROGRESS, "st=" + st);
    check("w29x-append-abort-scrubbed", scratchAllNull(f), "slots retained");
    check("w29x-append-abort-regs", f.r[0] == null, "regs clobbered");
  }

  private static void checkWspanScratch() {
    Fiber f = fiber();
    Info fun = Info.block(
        PlainCode.CODE, 0, Abi.FUNCTION, "GHC.Internal.Unicode.isDigit", 0, 1, 0, 0);
    Pap pred = Pap.of0(Pap.descriptor("w29x-isDigit/pap"), fun, 1);
    // Six ASCII digits then a non-digit: the prefix copies through scratch.
    Object[] heads = new Object[6];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Con.W1(CHAR_INFO, (long) ('0' + i));
    }
    Object missTail = new Con.R2(
        CONS_INFO, new Con.W1(CHAR_INFO, (long) 'x'), NIL);
    Object cur = missTail;
    for (int i = heads.length - 1; i >= 0; i--) {
      cur = new Con.R2(CONS_INFO, heads[i], cur);
    }
    int st = ListOps.wspanEvaluated(f, pred, cur, CONS_INFO, NIL_INFO, NIL, CHAR_INFO);
    check("w29x-wspan-done", st == ListOps.DONE, "st=" + st);
    Object[] got = consHeads(f.r[0], 6);
    boolean shape = true;
    for (int i = 0; i < 6; i++) {
      shape &= got[i] == heads[i];
    }
    check("w29x-wspan-shape", shape, "prefix mismatch");
    check("w29x-wspan-suffix", f.r[1] == missTail, "suffix moved");
    check("w29x-wspan-scrubbed", scratchAllNull(f), "slots retained");
  }

  private static void checkUnsafeTakeScratch() {
    Fiber f = fiber();
    Object[] heads = new Object[8];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    Object xs = consList(heads);
    int st = ListOps.unsafeTakeEvaluated(f, 6L, xs, CONS_INFO, NIL_INFO, NIL);
    check("w29x-take-done", st == ListOps.DONE, "st=" + st);
    Object[] got = consHeads(f.r[0], 6);
    boolean shape = true;
    for (int i = 0; i < 6; i++) {
      shape &= got[i] == heads[i];
    }
    check("w29x-take-shape", shape, "prefix mismatch");
    check("w29x-take-scrubbed", scratchAllNull(f), "slots retained");
  }

  private static void checkReverse1Scratch() {
    Fiber f = fiber();
    Object[] heads = new Object[200];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    Object xs = consList(heads);
    int st = ListOps.reverse1Evaluated(f, xs, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-rev1-done", st == ListOps.DONE, "st=" + st);
    Object[] got = consHeads(f.r[0], 200);
    boolean shape = true;
    for (int i = 0; i < 200; i++) {
      shape &= got[i] == heads[199 - i];
    }
    check("w29x-rev1-shape", shape, "reversed prefix mismatch");
    check("w29x-rev1-scratch", f.listOpsScratch != null
        && f.listOpsScratch.length == 256, "no 256-slot scratch");
    check("w29x-rev1-scrubbed", scratchAllNull(f), "slots retained");
    Object[] before = f.listOpsScratch;
    int st2 = ListOps.reverse1Evaluated(f, xs, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-rev1-reuse", st2 == ListOps.DONE && f.listOpsScratch == before,
        "scratch not reused");
    check("w29x-rev1-rescrubbed", scratchAllNull(f), "slots retained");
  }

  private static void checkReverseOverlongCooldown() {
    Fiber f = fiber();
    Object[] heads = new Object[300];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    int st = ListOps.reverse1Evaluated(f, consList(heads), NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-rev1-long", st == ListOps.NO_PROGRESS, "st=" + st);
    check("w29x-rev1-long-cool", f.listOpsCooldown == 64,
        "cooldown=" + f.listOpsCooldown);
    check("w29x-rev1-long-scrubbed", scratchAllNull(f), "slots retained");
  }

  private static void checkReverseThunkCooldown() {
    Fiber f = fiber();
    Object[] heads = new Object[10];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    Object cur = new Thunk(NeverCode.ENTRY);
    for (int i = heads.length - 1; i >= 0; i--) {
      cur = new Con.R2(CONS_INFO, heads[i], cur);
    }
    int st = ListOps.reverse1Evaluated(f, cur, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-rev1-thunk", st == ListOps.NO_PROGRESS, "st=" + st);
    check("w29x-rev1-thunk-cool", f.listOpsCooldown == 10,
        "cooldown=" + f.listOpsCooldown);
    check("w29x-rev1-thunk-scrubbed", scratchAllNull(f), "slots retained");
    check("w29x-rev1-thunk-regs", f.r[0] == null, "regs clobbered");
  }

  private static void checkListOpsCooldown() {
    Fiber f = fiber();
    Object[] heads = new Object[100];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    Object longXs = consList(heads);
    int st = ListOps.appendEvaluated(f, longXs, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-cool-long", st == ListOps.NO_PROGRESS, "st=" + st);
    check("w29x-cool-armed", f.listOpsCooldown == 64,
        "cooldown=" + f.listOpsCooldown);
    check("w29x-cool-scrubbed", scratchAllNull(f), "slots retained");
    // A short list that would succeed is still refused while cooling down:
    // the guard skips the re-walk in one instruction.
    Object[] two = new Object[] {new Object(), new Object()};
    Object shortXs = consList(two);
    int st2 = ListOps.appendEvaluated(f, shortXs, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-cool-skip", st2 == ListOps.NO_PROGRESS
        && f.listOpsCooldown == 63, "cooldown=" + f.listOpsCooldown);
    check("w29x-cool-skip-scrubbed", scratchAllNull(f), "slots retained");
    while (f.listOpsCooldown > 0) {
      int s = ListOps.appendEvaluated(f, shortXs, NIL, CONS_INFO, NIL_INFO, NIL);
      if (s != ListOps.NO_PROGRESS) {
        check("w29x-cool-drain", false, "drain returned " + s);
        return;
      }
    }
    check("w29x-cool-drained", f.listOpsCooldown == 0,
        "cooldown=" + f.listOpsCooldown);
    int st3 = ListOps.appendEvaluated(f, shortXs, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-cool-reengage", st3 == ListOps.DONE, "st=" + st3);
    Object[] got = consHeads(f.r[0], 2);
    check("w29x-cool-shape", got[0] == two[0] && got[1] == two[1], "shape mismatch");
    check("w29x-cool-rescrubbed", scratchAllNull(f), "slots retained");
    // A 20-cell run into an unevaluated tail arms exactly 20.
    Fiber g = fiber();
    Object[] twenty = new Object[20];
    for (int i = 0; i < twenty.length; i++) {
      twenty[i] = new Object();
    }
    Object cur = new Thunk(NeverCode.ENTRY);
    for (int i = twenty.length - 1; i >= 0; i--) {
      cur = new Con.R2(CONS_INFO, twenty[i], cur);
    }
    int st4 = ListOps.appendEvaluated(g, cur, NIL, CONS_INFO, NIL_INFO, NIL);
    check("w29x-cool-thunk", st4 == ListOps.NO_PROGRESS, "st=" + st4);
    check("w29x-cool-thunk-armed", g.listOpsCooldown == 20,
        "cooldown=" + g.listOpsCooldown);
    check("w29x-cool-thunk-scrubbed", scratchAllNull(g), "slots retained");
  }

  // ------------------------------------------------------- bank pool bounds

  private static void checkBankPoolRhwBounded() {
    StackBankPool pool = new StackBankPool();
    check("w29x-pool-empty", pool.pooledPairs() == 0, "pairs=" + pool.pooledPairs());
    StackBankPool.BankPair miss = pool.acquire();
    check("w29x-pool-miss", miss == null && pool.acquireMisses() == 1,
        "misses=" + pool.acquireMisses());
    long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
    Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
    Object m0 = new Object();
    Object m1 = new Object();
    Object m2 = new Object();
    rs[0] = m0;
    rs[1] = m1;
    rs[2] = m2;
    check("w29x-pool-release", pool.release(ws, rs, 3), "rejected");
    check("w29x-pool-pairs", pool.pooledPairs() == 1, "pairs=" + pool.pooledPairs());
    StackBankPool.BankPair hit = pool.acquire();
    check("w29x-pool-hit", hit != null && pool.acquireHits() == 1,
        "hits=" + pool.acquireHits());
    boolean scrubbed = true;
    for (Object o : hit.rs()) {
      if (o != null) {
        scrubbed = false;
      }
    }
    check("w29x-pool-scrubbed", scrubbed && hit.ws() == ws, "live slots retained");
    check("w29x-pool-drained", pool.pooledPairs() == 0,
        "pairs=" + pool.pooledPairs());
    // A zero live extent retains everything, proving the scrub is bounded.
    Object[] rs2 = new Object[Fiber.INITIAL_BANK_SLOTS];
    Object stuck = new Object();
    rs2[10] = stuck;
    long[] ws2 = new long[Fiber.INITIAL_BANK_SLOTS];
    check("w29x-pool-release-zero", pool.release(ws2, rs2, 0), "rejected");
    StackBankPool.BankPair hit2 = pool.acquire();
    check("w29x-pool-zero-bounded", hit2 != null && hit2.rs()[10] == stuck,
        "zero extent scrubbed");
    // Wrong shapes still decline.
    check("w29x-pool-decline-size",
        !pool.release(new long[128], new Object[128])
            && !pool.release(null, new Object[Fiber.INITIAL_BANK_SLOTS]),
        "accepted bad shape");
    // Two-arg release keeps full-length scrubbing for existing callers.
    Object[] rs3 = new Object[Fiber.INITIAL_BANK_SLOTS];
    rs3[Fiber.INITIAL_BANK_SLOTS - 1] = new Object();
    long[] ws3 = new long[Fiber.INITIAL_BANK_SLOTS];
    check("w29x-pool-release2", pool.release(ws3, rs3), "rejected");
    StackBankPool.BankPair hit3 = pool.acquire();
    boolean full = true;
    for (Object o : hit3.rs()) {
      if (o != null) {
        full = false;
      }
    }
    check("w29x-pool-full-scrub", hit3 != null && full, "tail slot retained");
  }

  // ------------------------------------------------------- zero retention

  private static void checkDoneZeroRetention() throws Exception {
    Fiber f = fiber();
    Object[] heads = new Object[6];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Object();
    }
    Object ys = new Con.R2(CONS_INFO, new Object(), NIL);
    int st = ListOps.appendEvaluated(f, consList(heads), ys, CONS_INFO, NIL_INFO, NIL);
    check("w29x-ret-lane", st == ListOps.DONE, "st=" + st);
    check("w29x-ret-scratch-live", f.listOpsScratch != null, "no scratch");
    if (!f.reserve(0, 3)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    Object live0 = new Object();
    Object live1 = new Object();
    Object live2 = new Object();
    f.pushR(live0);
    f.pushR(live1);
    f.pushR(live2);
    int liveRhw = fiberInt(f, "rhw");
    check("w29x-ret-rhw", liveRhw >= 3, "rhw=" + liveRhw);
    f.releaseDoneStorage();
    check("w29x-ret-scratch-null", f.listOpsScratch == null, "scratch pinned");
    boolean rsNull = true;
    for (Object o : f.rs) {
      if (o != null) {
        rsNull = false;
      }
    }
    boolean rNull = true;
    for (Object o : f.r) {
      if (o != null) {
        rNull = false;
      }
    }
    check("w29x-ret-rs-null", rsNull, "bank refs retained");
    check("w29x-ret-r-null", rNull, "register refs retained");
    check("w29x-ret-rhw-zero", fiberInt(f, "rhw") == 0, "rhw kept");
  }

  private static void checkUpcallScratchNull() {
    Fiber f = fiber();
    f.acquireListOpsScratch();
    check("w29x-upcall-live", f.listOpsScratch != null, "no scratch");
    boolean reused = f.resetForUpcallPoolReuse();
    check("w29x-upcall-reused", reused, "not reusable");
    check("w29x-upcall-null", f.listOpsScratch == null, "scratch pinned");
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    boolean fast = Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
    System.out.println("w29x-mode fast=" + fast);
    checkBytecodeBudgets();
    checkStaleEqOverwrite();
    checkStaleGtOverwrite();
    checkTwoStaleSlowest();
    checkWholesaleReset();
    checkHandlerlessNoop();
    checkNestedBracketUnwind();
    checkAppendScratch();
    checkAppendAbortScrubbed();
    checkWspanScratch();
    checkUnsafeTakeScratch();
    checkReverse1Scratch();
    checkReverseOverlongCooldown();
    checkReverseThunkCooldown();
    checkListOpsCooldown();
    checkBankPoolRhwBounded();
    checkDoneZeroRetention();
    checkUpcallScratchNull();
    System.out.println("w29x-checks " + checks + " failures=" + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " Wave29X checks failed");
    }
  }
}
