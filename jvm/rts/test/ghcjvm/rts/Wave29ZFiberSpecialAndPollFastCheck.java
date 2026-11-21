// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.reflect.Field;
import java.util.ArrayDeque;
import java.util.HashMap;
import java.util.Map;

/**
 * Wave 29Z checks: the multi-stale-entry {@code noteSpecialPushCold} fast
 * paths (2 and 3 stale entries above {@code lowestCatchRsp}, plus the
 * root-level catch re-push / non-catch reset) and the outlined
 * {@code refreshPollFlags} hot path.
 *
 * <ul>
 *   <li>Bytecode budgets via {@code java.lang.classfile} on {@code
 *       Fiber.class}: {@code noteSpecialPushSlow <= 110 B}, {@code
 *       refreshPollFlags <= 75 B}.</li>
 *   <li>1, 2, 3, and 4 stale entries above {@code lowestCatchRsp} (a {@code
 *       modifyMVar_}-shaped {@code CatchFrame} + nested {@code MaskFrame}
 *       push / normal-pop / re-push cycle): exact {@code specialTop}, exact
 *       {@code lowestCatchRsp}, zero stale {@code specialInfo[specialTop..]}
 *       references (INV-HEAP-002), and exact unwind behavior when throwing
 *       after the re-push.</li>
 *   <li>Root-level ({@code postPushRsp <= lowestCatchRsp}) catch re-push
 *       ({@code top == 1, 2, 3, 4}) and root-level non-catch reset ({@code
 *       top == 1, 2, 3, 4}): {@code specialInfo} scrubbing and {@code
 *       lowestCatchRsp} repair.</li>
 *   <li>{@code refreshPollFlags} parity across mounted/unmounted
 *       capabilities and every combination of {@code deliveringAsync},
 *       {@code allocLimitEnabled}, {@code skipAsyncPoll}, {@code
 *       deferredAsync}, and {@code pending}.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic: passes in default mode and
 * with {@code -Dghcjvm.fastRuntime=true}.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29ZFiberSpecialAndPollFastCheck}.
 */
public final class Wave29ZFiberSpecialAndPollFastCheck {
  private Wave29ZFiberSpecialAndPollFastCheck() {}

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

  private static Info[] specialInfoOf(Fiber f) {
    return f.specialInfo;
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Records nothing; only its Info identity matters for catch pushes. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w29z-handler", 0, 1, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w29z handler ran on the pre-pass path");
    }

    @Override
    public Info info(int label) {
      return self;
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

  /** True when every {@code specialInfo} slot at/above {@code top} is null. */
  private static boolean tailScrubbed(Fiber f, int top) {
    Info[] si = specialInfoOf(f);
    if (si == null) {
      return true;
    }
    for (int i = top; i < si.length && i < top + 8; i++) {
      if (si[i] != null) {
        return false;
      }
    }
    return true;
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
    Integer slow = sizes.get("noteSpecialPushSlow");
    Integer refresh = sizes.get("refreshPollFlags");
    check("w29z-bytecode-push-present", slow != null, "missing");
    check("w29z-bytecode-refresh-present", refresh != null, "missing");
    check("w29z-bytecode-push-budget",
        slow != null && slow <= 110, "noteSpecialPushSlow=" + slow);
    check("w29z-bytecode-refresh-budget",
        refresh != null && refresh <= 75, "refreshPollFlags=" + refresh);
    System.out.println("w29z-bytecode noteSpecialPushSlow=" + slow
        + " refreshPollFlags=" + refresh);
  }

  // --------------------------------------- stale shapes above lowest catch

  /**
   * Build {@code n} stale entries above the lowest catch: one catch plus
   * {@code n} masks, all popped by normal return. Returns the catch depth.
   */
  private static int buildStaleAbove(Fiber f, RecordingHandler h, int n) throws Exception {
    pushCatch(f, h);
    int low = lowestCatchRsp(f);
    for (int k = 0; k < n; k++) {
      pushMask(f, 10 + k);
    }
    check("w29z-stale" + n + "-top", f.specialTop == 1 + n, "top=" + f.specialTop);
    for (int k = 0; k < n; k++) {
      dropMask(f);
    }
    check("w29z-stale" + n + "-depth", rspOf(f) == low,
        "rsp=" + rspOf(f) + " low=" + low);
    return low;
  }

  private static void checkStaleRepush(int n, int wantTop) throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    int low = buildStaleAbove(f, h, n);
    pushMask(f, 77);
    int postPush = rspOf(f);
    check("w29z-stale" + n + "-retop", f.specialTop == wantTop,
        "top=" + f.specialTop + " want=" + wantTop);
    check("w29z-stale" + n + "-low", lowestCatchRsp(f) == low,
        "low=" + lowestCatchRsp(f) + " want=" + low);
    check("w29z-stale" + n + "-live",
        f.specialRsp[0] == low && specialInfoOf(f)[0] == CatchFrame.frame(),
        "live entry moved");
    check("w29z-stale" + n + "-slot",
        f.specialRsp[wantTop - 1] == postPush
            && specialInfoOf(f)[wantTop - 1] == MaskFrame.frame(),
        "slot=" + f.specialRsp[wantTop - 1] + " postPush=" + postPush);
    check("w29z-stale" + n + "-scrubbed", tailScrubbed(f, wantTop),
        "stale Info retained at/above " + wantTop);
  }

  private static void checkOneStale() throws Exception {
    checkStaleRepush(1, 2);
  }

  private static void checkTwoStale() throws Exception {
    checkStaleRepush(2, 2);
  }

  private static void checkThreeStale() throws Exception {
    checkStaleRepush(3, 2);
  }

  private static void checkFourStale() throws Exception {
    // Four stale entries exceed the 3-entry fast lanes and fall through to
    // the slowest leg: trim all four, append one (catch + mask).
    checkStaleRepush(4, 2);
  }

  private static void checkUnwindAfterRepush() throws Exception {
    Fiber f = fiber();
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    int catchRsp = rspOf(f);
    int catchWsp = fiberInt(f, "wsp");
    pushMask(f, 5);
    dropMask(f);
    check("w29z-unwind-stale", f.specialRsp[1] > rspOf(f), "no stale entry");
    pushMask(f, 9);
    check("w29z-unwind-retop", f.specialTop == 2, "top=" + f.specialTop);
    int depthBefore = rspOf(f);
    f.mask = 99;
    Object payload = new Object();
    int st = f.raiseUser(payload);
    check("w29z-unwind-status", st == Abi.RAISE, "st=" + st);
    check("w29z-unwind-rsp", rspOf(f) == catchRsp,
        "rsp " + rspOf(f) + " != " + catchRsp);
    check("w29z-unwind-wsp", fiberInt(f, "wsp") == catchWsp, "wsp moved");
    check("w29z-unwind-mask", f.mask == 9, "mask=" + f.mask + " want=9");
    boolean tailNull = true;
    for (int i = catchRsp; i < depthBefore; i++) {
      if (f.rs[i] != null) {
        tailNull = false;
      }
    }
    check("w29z-unwind-tail-nulled", tailNull, "skipped slots retained");
    check("w29z-unwind-catch-on-top", f.rs[catchRsp - 1] == CatchFrame.frame(),
        "top=" + f.rs[catchRsp - 1]);
    check("w29z-unwind-scrubbed", tailScrubbed(f, f.specialTop), "side refs retained");
  }

  // ------------------------------------------------------- root re-push/reset

  /** Root setup: catch + {@code n - 1} masks, everything popped by return. */
  private static void buildStaleRoot(Fiber f, int n) throws Exception {
    RecordingHandler h = new RecordingHandler();
    pushCatch(f, h);
    for (int k = 1; k < n; k++) {
      pushMask(f, 20 + k);
    }
    check("w29z-root" + n + "-top", f.specialTop == n, "top=" + f.specialTop);
    for (int k = 1; k < n; k++) {
      dropMask(f);
    }
    dropCatch(f);
    check("w29z-root" + n + "-depth", rspOf(f) == 0, "rsp=" + rspOf(f));
  }

  private static void checkRootCatchRepush(int n) throws Exception {
    Fiber f = fiber();
    buildStaleRoot(f, n);
    RecordingHandler h2 = new RecordingHandler();
    pushCatch(f, h2);
    int postPush = rspOf(f);
    check("w29z-rootcatch" + n + "-top", f.specialTop == 1, "top=" + f.specialTop);
    check("w29z-rootcatch" + n + "-low", lowestCatchRsp(f) == postPush,
        "low=" + lowestCatchRsp(f) + " postPush=" + postPush);
    check("w29z-rootcatch" + n + "-slot",
        f.specialRsp[0] == postPush && specialInfoOf(f)[0] == CatchFrame.frame(),
        "slot0 not the re-pushed catch");
    boolean scrubbed = true;
    Info[] si = specialInfoOf(f);
    for (int i = 1; i < n && i < si.length; i++) {
      if (si[i] != null) {
        scrubbed = false;
      }
    }
    check("w29z-rootcatch" + n + "-scrubbed", scrubbed, "upper Info retained");
  }

  private static void checkRootNonCatchReset(int n) throws Exception {
    Fiber f = fiber();
    buildStaleRoot(f, n);
    pushMask(f, 4);
    check("w29z-rootreset" + n + "-top", f.specialTop == 0, "top=" + f.specialTop);
    check("w29z-rootreset" + n + "-low",
        lowestCatchRsp(f) == Integer.MAX_VALUE, "low=" + lowestCatchRsp(f));
    boolean scrubbed = true;
    Info[] si = specialInfoOf(f);
    for (int i = 0; i < n && i < si.length; i++) {
      if (si[i] != null) {
        scrubbed = false;
      }
    }
    check("w29z-rootreset" + n + "-scrubbed", scrubbed, "upper Info retained");
  }

  // ------------------------------------------------------- poll flag parity

  private static AsyncReq asyncReq() {
    return new AsyncReq(0L, new HsException(HsException.USER, "w29z"), "w29z-test");
  }

  @SuppressWarnings("unchecked")
  private static void setPending(Fiber f, ArrayDeque<AsyncReq> q) throws Exception {
    Field p = fiberField("pending");
    p.set(f, q);
  }

  private static int expectedWord(
      boolean inbox, boolean delivering, boolean limit, boolean skip, boolean queued) {
    int p = 0;
    if (inbox) {
      p |= Fiber.POLL_INBOX_BIT;
    }
    if (delivering) {
      p |= Fiber.POLL_DELIVERING_BIT;
    }
    if (limit) {
      p |= Fiber.POLL_LIMIT_BIT;
    }
    if (skip) {
      p |= Fiber.POLL_SKIP_BIT;
    }
    if (queued) {
      p |= Fiber.POLL_QUEUED_BIT;
    }
    return p;
  }

  private static void checkRefreshPollParity() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      Capability cap = s.caps.get(0);
      int combos = 0;
      for (boolean delivering : new boolean[] {false, true}) {
        for (boolean limit : new boolean[] {false, true}) {
          for (boolean skip : new boolean[] {false, true}) {
            for (int q = 0; q < 4; q++) {
              for (boolean inbox : new boolean[] {false, true}) {
                Fiber f = fiber();
                f.scheduler = s;
                f.capId = 0;
                f.deliveringAsync = delivering;
                f.allocLimitEnabled = limit;
                f.skipAsyncPoll = skip;
                boolean queued;
                switch (q) {
                  case 0 -> {
                    f.deferredAsync = null;
                    setPending(f, null);
                    queued = false;
                  }
                  case 1 -> {
                    f.deferredAsync = null;
                    setPending(f, new ArrayDeque<>());
                    queued = false;
                  }
                  case 2 -> {
                    f.deferredAsync = null;
                    ArrayDeque<AsyncReq> dq = new ArrayDeque<>();
                    dq.add(asyncReq());
                    setPending(f, dq);
                    queued = true;
                  }
                  default -> {
                    f.deferredAsync = asyncReq();
                    setPending(f, null);
                    queued = true;
                  }
                }
                int want =
                    expectedWord(inbox, delivering, limit, skip, queued);
                // Mounted leg: inbox bit from the mounted capability.
                cap.inboxPending = inbox;
                f.mountedCap = cap;
                int mounted = f.refreshPollFlags();
                // Unmounted leg: inbox bit from the scheduler walk.
                f.mountedCap = null;
                int unmounted = f.refreshPollFlags();
                combos++;
                if (mounted != want || unmounted != want || f.pollFlags != unmounted) {
                  check("w29z-poll-d" + delivering + "-l" + limit + "-s" + skip
                      + "-q" + q + "-i" + inbox, false,
                      "mounted=" + mounted + " unmounted=" + unmounted
                          + " want=" + want + " pollFlags=" + f.pollFlags);
                }
              }
            }
          }
        }
      }
      check("w29z-poll-parity64", combos == 64, "combos=" + combos);
      // Unmounted edge legs: null scheduler and out-of-range cap id read false.
      Fiber g = fiber();
      g.scheduler = null;
      g.capId = 0;
      g.mountedCap = null;
      g.deliveringAsync = true;
      check("w29z-poll-nosched", g.refreshPollFlags()
          == expectedWord(false, true, false, false, false),
          "got=" + g.refreshPollFlags());
      Fiber o = fiber();
      o.scheduler = s;
      o.capId = 5;
      o.mountedCap = null;
      o.skipAsyncPoll = true;
      check("w29z-poll-badcap", o.refreshPollFlags()
          == expectedWord(false, false, false, true, false),
          "got=" + o.refreshPollFlags());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    boolean fast = Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
    System.out.println("w29z-mode fast=" + fast);
    checkBytecodeBudgets();
    checkOneStale();
    checkTwoStale();
    checkThreeStale();
    checkFourStale();
    checkUnwindAfterRepush();
    for (int n = 1; n <= 4; n++) {
      checkRootCatchRepush(n);
    }
    for (int n = 1; n <= 4; n++) {
      checkRootNonCatchReset(n);
    }
    checkRefreshPollParity();
    System.out.println("w29z-checks " + checks + " failures=" + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " Wave29Z checks failed");
    }
  }
}
