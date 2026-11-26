// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Slice 4–6 verification: zero-deopt {@link DapRuntimeGate}, peek-without-
 * forcing {@link ShadowEvalContext}, all-stop {@link DebugStackSnapshot},
 * and {@link ThunkRevertJournal} undo.
 *
 * <p>Run: {@code java -ea -Xmx2g -cp <classes>
 * ghcjvm.rts.DapRuntimeGateCheck}. Exits non-zero on any failure.
 */
public final class DapRuntimeGateCheck {
  private DapRuntimeGateCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------------- scaffolds

  /** Minimal thunk body block. */
  private static final class ValueBlock extends Code {
    final Object value;
    final Info self;

    ValueBlock(Object value, String name) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1_000_000, false);
  }

  private static Con intBox(long value) {
    Info info = Info.constructor("DapCheck.IntBox", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {value}, new Object[0]);
  }

  // ---------------------------------------------------------------- gate

  private static void gateDisarmedByDefault() {
    DapRuntimeGate.setArmed(false);
    DapRuntimeGate.untrapAll();
    check("gate-disarmed-by-default", !DapRuntimeGate.isArmedFast(), "armed without request");
    Fiber f = freshFiber();
    DapRuntimeGate.markStepping(f);
    // Stepping mark alone never bounces while the gate is disarmed.
    check(
        "gate-disarmed-no-bounce",
        !DapRuntimeGate.shouldBounce(f, 1L, null),
        "bounce while disarmed");
    DapRuntimeGate.clearStepping(f);
    check(
        "gate-poll-bit-cleared",
        (f.pollFlags & DapRuntimeGate.POLL_DEBUG_BIT) == 0,
        "POLL_DEBUG_BIT stuck, pollFlags=" + f.pollFlags);
    check(
        "gate-poll-bit-no-alias",
        (DapRuntimeGate.POLL_DEBUG_BIT
                & (Fiber.POLL_INBOX_BIT
                    | Fiber.POLL_DELIVERING_BIT
                    | Fiber.POLL_LIMIT_BIT
                    | Fiber.POLL_SKIP_BIT
                    | Fiber.POLL_QUEUED_BIT))
            == 0,
        "POLL_DEBUG_BIT aliases an existing poll bit");
  }

  private static void gateArmedBounce() {
    DapRuntimeGate.setArmed(true);
    try {
      Fiber plain = freshFiber();
      ValueBlock b = new ValueBlock(intBox(1), "DapCheck.plain");
      check(
          "gate-armed-untraced-no-bounce",
          !DapRuntimeGate.shouldBounce(plain, b.self.lexicalCostCenterId, b.self),
          "untraced fiber bounces on armed gate");

      Fiber stepping = freshFiber();
      DapRuntimeGate.markStepping(stepping);
      check(
          "gate-stepping-bounces",
          DapRuntimeGate.shouldBounce(stepping, 0L, null),
          "stepping fiber does not bounce");
      check("gate-is-stepping", DapRuntimeGate.isStepping(stepping), "mark lost");
      DapRuntimeGate.clearStepping(stepping);
      check(
          "gate-cleared-no-bounce",
          !DapRuntimeGate.shouldBounce(stepping, 0L, null),
          "cleared fiber still bounces");

      long cc = 701L;
      DapRuntimeGate.trapCostCenter(cc);
      check(
          "gate-trapped-cc-bounces",
          DapRuntimeGate.shouldBounce(plain, cc, null),
          "trapped cc does not bounce");
      check(
          "gate-other-cc-quiet",
          !DapRuntimeGate.shouldBounce(plain, cc + 1, null),
          "untrapped cc bounces");
      DapRuntimeGate.untrapCostCenter(cc);
      check(
          "gate-untrapped-cc-quiet",
          !DapRuntimeGate.shouldBounce(plain, cc, null),
          "untrap failed");

      ValueBlock tb = new ValueBlock(intBox(2), "DapCheck.trapped");
      DapRuntimeGate.trapInfo(tb.self, DapRuntimeGate.TRAP_ENTRY);
      check(
          "gate-trap-flags",
          DapRuntimeGate.trapFlagsOf(tb.self) == DapRuntimeGate.TRAP_ENTRY,
          "flags mismatch");
      check(
          "gate-trapped-info-bounces",
          DapRuntimeGate.shouldBounce(plain, 0L, tb.self),
          "trapped info does not bounce");
      DapRuntimeGate.untrapInfo(tb.self);
      check(
          "gate-untrapped-info-quiet",
          !DapRuntimeGate.shouldBounce(plain, 0L, tb.self)
              && DapRuntimeGate.trapFlagsOf(tb.self) == 0,
          "untrap info failed");
      check("gate-traps-released", !DapRuntimeGate.hasTraps(), "trap table not empty");
    } finally {
      DapRuntimeGate.untrapAll();
      DapRuntimeGate.setArmed(false);
    }
    check("gate-disarmed-again", !DapRuntimeGate.isArmedFast(), "still armed");
  }

  // ---------------------------------------------------------------- peek

  private static void peekNeverClaims() {
    ValueBlock b = new ValueBlock(intBox(7), "DapCheck.peekThunk");
    Thunk t = Thunk.of(b.self, new long[] {1L, 2L}, new Object[] {intBox(3)});
    ShadowEvalContext ctx = new ShadowEvalContext(1L);
    for (int i = 0; i < 10_000; i++) {
      String s = ctx.peek(t);
      if (i == 0) {
        check("peek-renders-thunk", s.startsWith("<thunk: DapCheck.peekThunk"), "got: " + s);
      }
    }
    check(
        "peek-zero-claim-unevaluated",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "peek mutated state to " + t.stateAcquire());
    check("peek-zero-claim-owner", t.blackholeOwner() == null, "peek installed a blackhole");
    check(
        "peek-env-intact",
        t.refCount() == 1 && t.wordCount() == 2,
        "peek disturbed env: refs=" + t.refCount() + " words=" + t.wordCount());
    check("peek-memo-empty", ctx.memoSize() == 0, "pure peek memoized");
  }

  private static void peekBlackholed() {
    Fiber owner = freshFiber();
    Fiber paused = freshFiber();
    ValueBlock b = new ValueBlock(intBox(9), "DapCheck.bhThunk");
    Thunk t = new Thunk(b.self);
    boolean claimed = t.tryClaimUnevaluated(owner);
    check("peek-bh-setup-claimed", claimed, "test claim failed");
    ShadowEvalContext ctx = new ShadowEvalContext(2L);
    ctx.addPausedFiber(paused, 7);
    // Owner is `owner`, not in the paused table: generic running-fiber label.
    check(
        "peek-bh-running-owner",
        ctx.peek(t).equals("<blackholed by running fiber>"),
        "got: " + ctx.peek(t));
    ctx.addPausedFiber(owner, 3);
    check(
        "peek-bh-paused-owner",
        ctx.peek(t).equals("<blackholed by paused Fiber #3>"),
        "got: " + ctx.peek(t));
    Set<Fiber> pausedSet = new HashSet<>();
    pausedSet.add(owner);
    check(
        "peek-bh-paused-detect",
        ShadowEvalContext.isBlackholedByPaused(t, pausedSet),
        "paused-owner not detected");
    check(
        "peek-bh-stranger-quiet",
        !ShadowEvalContext.isBlackholedByPaused(t, new HashSet<>()),
        "false positive on empty paused set");
    // Owner-death revert restores UNEVALUATED (journal path covers this too).
    t.revertBlackhole();
    check(
        "peek-bh-reverted",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());
  }

  private static void shadowWatchRules() {
    ShadowEvalContext ctx = new ShadowEvalContext(3L);
    ValueBlock b = new ValueBlock(intBox(11), "DapCheck.watchThunk");
    Thunk t = new Thunk(b.self);
    Object r1 = ctx.resolveShadow(t);
    Object r2 = ctx.resolveShadow(t);
    check("watch-shadow-identity", r1 == t && r2 == t, "unevaluated thunk mis-resolved");
    check("watch-shadow-memo", ctx.memoSize() == 1, "memo size=" + ctx.memoSize());
    check(
        "watch-shadow-no-claim",
        t.stateAcquire() == Thunk.UNEVALUATED && t.blackholeOwner() == null,
        "shadow resolve claimed");
    ctx.discard();
    check("watch-discard", ctx.memoSize() == 0, "discard leaked memo");

    String[] fenced = {"writeMutVar#", "takeMVar#", "putMVar#", "retry#", "ffiCall"};
    for (String prim : fenced) {
      boolean aborted = false;
      String rendered = "";
      try {
        ctx.fenceMutating(prim, "Watch.hs:1:1");
      } catch (ShadowEvalContext.PureFenceAbort a) {
        aborted = true;
        rendered = a.render();
      }
      check("watch-fence-" + prim, aborted, "no abort for " + prim);
      if (aborted) {
        check(
            "watch-fence-render-" + prim,
            rendered.contains(prim) && rendered.contains("Force In-Place"),
            "render: " + rendered);
      }
    }
  }

  private static void peekEvaluatedChain() {
    Con v = intBox(42);
    ValueBlock b = new ValueBlock(v, "DapCheck.settled");
    Thunk t = new Thunk(b.self);
    check("peek-setup-claimed", t.tryClaimUnevaluated(freshFiber()), "claim failed");
    t.publish(v);
    check("peek-setup-published", t.stateAcquire() == Thunk.INDIRECTION, "not published");
    String s = ShadowEvalContext.peekStatic(t);
    check("peek-published", s.contains("42"), "got: " + s);
    String cs = ShadowEvalContext.peekStatic(v);
    check("peek-con", cs.contains("42"), "got: " + cs);
  }

  // ---------------------------------------------------------------- P7-1 wiring

  private static final String DAP_PROBE = "hs/test/DapProbe";

  /** Probe whose static method mirrors the emitted gate prologue shape. */
  static byte[] dapProbeBytes() {
    ClassDesc self = ClassDesc.ofInternalName(DAP_PROBE);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc gate = ClassDesc.of("ghcjvm.rts.DapRuntimeGate");
    return ClassFile.of()
        .build(
            self,
            clb -> {
              clb.withSuperclass(code);
              clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
              clb.withMethodBody(
                  "<init>",
                  MethodTypeDesc.of(ConstantDescs.CD_void),
                  ClassFile.ACC_PUBLIC,
                  cb -> {
                    cb.aload(0);
                    cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
                    cb.return_();
                  });
              clb.withMethodBody(
                  "run",
                  MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
                  ClassFile.ACC_PUBLIC,
                  cb -> {
                    cb.ldc(Abi.DONE);
                    cb.ireturn();
                  });
              clb.withMethodBody(
                  "info",
                  MethodTypeDesc.of(info, ConstantDescs.CD_int),
                  ClassFile.ACC_PUBLIC,
                  cb -> {
                    cb.aconst_null();
                    cb.areturn();
                  });
              // static boolean probeArmed(): the emitted safe-point prologue
              // (isArmedFast gate call, constant-folded away while disarmed).
              clb.withMethodBody(
                  "probeArmed",
                  MethodTypeDesc.of(ConstantDescs.CD_boolean),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                  cb -> {
                    cb.invokestatic(
                        gate, "isArmedFast", MethodTypeDesc.of(ConstantDescs.CD_boolean));
                    cb.ireturn();
                  });
            });
  }

  private static void loaderAdmitsDapGate() {
    DapRuntimeGate.setArmed(false);
    check(
        "loader-dap-gate-allowlisted",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/DapRuntimeGate"),
        "DapRuntimeGate missing from Loader.RTS_ALLOWLIST");
    byte[] bytes = dapProbeBytes();
    try {
      Loader.check(DAP_PROBE, DAP_PROBE, bytes);
      check("loader-dap-gate-verify", true, "");
    } catch (Loader.Rejected rejected) {
      check("loader-dap-gate-verify", false, rejected.getMessage());
      return;
    }
    // Negative control: java.util.ArrayList is outside every allowlist.
    ClassDesc self = ClassDesc.ofInternalName("hs/test/BadProbe");
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc arrayList = ClassDesc.of("java.util.ArrayList");
    byte[] bad =
        ClassFile.of()
            .build(
                self,
                clb -> {
                  clb.withSuperclass(code);
                  clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withMethodBody(
                      "<init>",
                      MethodTypeDesc.of(ConstantDescs.CD_void),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.aload(0);
                        cb.invokespecial(
                            code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
                        cb.return_();
                      });
                  clb.withMethodBody(
                      "run",
                      MethodTypeDesc.of(
                          ConstantDescs.CD_int,
                          ConstantDescs.CD_int,
                          ClassDesc.of("ghcjvm.rts.Fiber")),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.ldc(Abi.DONE);
                        cb.ireturn();
                      });
                  clb.withMethodBody(
                      "info",
                      MethodTypeDesc.of(
                          ClassDesc.of("ghcjvm.rts.Info"), ConstantDescs.CD_int),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.aconst_null();
                        cb.areturn();
                      });
                  clb.withMethodBody(
                      "probeBad",
                      MethodTypeDesc.of(arrayList),
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                      cb -> {
                        // A bare descriptor Utf8 grants no capability and is
                        // not a scanned pool entry; the checkcast names
                        // java/util/ArrayList as a ClassEntry, which the
                        // namespace rule must refuse.
                        cb.aconst_null();
                        cb.checkcast(arrayList);
                        cb.areturn();
                      });
                });
    boolean refused = false;
    try {
      Loader.check("hs/test/BadProbe", "hs/test/BadProbe", bad);
    } catch (Loader.Rejected expected) {
      refused = true;
    }
    check("loader-non-allowlisted-refused", refused, "ArrayList reference passed verify");
    // The probe links and its prologue executes the real gate call.
    try {
      Class<?> probe = new Loader(Map.of(DAP_PROBE, bytes)).load(DAP_PROBE, DAP_PROBE);
      Object out = probe.getMethod("probeArmed").invoke(null);
      check("loader-probe-links-runs", Boolean.FALSE.equals(out), "gate reads armed");
    } catch (Exception e) {
      check("loader-probe-links-runs", false, e.toString());
    }
  }

  private static void dispatcherDebugHook() {
    DapRuntimeGate.untrapAll();
    DapRuntimeGate.setTrapHandler(null);
    DapRuntimeGate.setArmed(false);
    Fiber f = freshFiber();
    AtomicInteger calls = new AtomicInteger();
    DapRuntimeGate.setTrapHandler((fiber, info) -> calls.incrementAndGet());
    // Disarmed: the safe-point poll is a no-op, zero listener traffic.
    Dispatcher.drainAtSafePoint(f);
    check("dispatch-hook-disarmed-quiet", calls.get() == 0, "calls=" + calls.get());
    // Armed + stepping: the slow-path drain fires the listener exactly once.
    DapRuntimeGate.setArmed(true);
    try {
      DapRuntimeGate.markStepping(f);
      Dispatcher.drainAtSafePoint(f);
      check("dispatch-hook-fires", calls.get() == 1, "calls=" + calls.get());
      Dispatcher.drainAtSafePoint(f);
      check("dispatch-hook-fires-again", calls.get() == 2, "calls=" + calls.get());
      // Cleared: stepping fibers go quiet while a trapped closure still
      // bounces (predicate coverage for both hook legs).
      DapRuntimeGate.clearStepping(f);
      Dispatcher.drainAtSafePoint(f);
      check("dispatch-hook-cleared-quiet", calls.get() == 2, "calls=" + calls.get());
      DapRuntimeGate.trapCostCenter(4242L);
      f.currentCostCenterId = 4242L;
      Dispatcher.drainAtSafePoint(f);
      check("dispatch-hook-trapped-cc", calls.get() == 3, "calls=" + calls.get());
    } finally {
      DapRuntimeGate.clearStepping(f);
      DapRuntimeGate.untrapAll();
      DapRuntimeGate.setTrapHandler(null);
      DapRuntimeGate.setArmed(false);
    }
    Dispatcher.drainAtSafePoint(f);
    check("dispatch-hook-reset-quiet", calls.get() == 3, "calls=" + calls.get());
  }

  // ---------------------------------------------------------------- P7-2 snapshots

  /** Same-depth mutation must be restored, not just trimmed (prefix fix). */
  private static void snapshotPrefixOverwrite() {
    Fiber f = freshFiber();
    f.pushW(11L);
    f.pushW(22L);
    Object v1 = intBox(1);
    f.pushR(v1);
    DebugStackSnapshot s = DebugStackSnapshot.capture(f, 0L);
    // Pop everything and push different frames at identical depths.
    f.popW();
    f.popW();
    f.popR();
    f.pushW(999L);
    f.pushW(888L);
    Object v2 = intBox(2);
    f.pushR(v2);
    boolean ok = s.restoreOnto(f);
    Fiber.StackView v = f.exportForClone();
    check("snap-prefix-restored", ok, "restore refused");
    check(
        "snap-prefix-depth",
        v.wsp == 2 && v.rsp == 1,
        "wsp=" + v.wsp + " rsp=" + v.rsp);
    check(
        "snap-prefix-words",
        v.ws[0] == 11L && v.ws[1] == 22L,
        "word lane kept the mutation");
    check("snap-prefix-refs", v.rs[0] == v1, "ref lane kept the mutation");
  }

  /** Mixed wsp/rsp deltas must restore without NegativeArraySizeException. */
  private static void snapshotMixedDeltas() {
    Fiber f = freshFiber();
    f.pushW(11L);
    f.pushW(22L);
    Object v1 = intBox(1);
    f.pushR(v1);
    DebugStackSnapshot s = DebugStackSnapshot.capture(f, 0L);
    // Shrink words below the checkpoint while growing refs above it.
    f.popW();
    f.popW();
    f.popR();
    f.pushR(intBox(7));
    f.pushR(intBox(8));
    f.pushR(intBox(9));
    boolean ok = false;
    try {
      ok = s.restoreOnto(f);
    } catch (NegativeArraySizeException e) {
      check("snap-mixed-no-crash", false, "NegativeArraySizeException");
      return;
    }
    check("snap-mixed-no-crash", true, "");
    Fiber.StackView v = f.exportForClone();
    check("snap-mixed-restored", ok, "restore refused");
    check(
        "snap-mixed-depth",
        v.wsp == 2 && v.rsp == 1,
        "wsp=" + v.wsp + " rsp=" + v.rsp);
    check(
        "snap-mixed-words",
        v.ws[0] == 11L && v.ws[1] == 22L,
        "word lane changed");
    check("snap-mixed-refs", v.rs[0] == v1, "ref lane changed");
  }

  /** Semantic fiber state (mask/next/raised/async/cost-center/side-stack). */
  private static void snapshotSemanticState() {
    Fiber f = freshFiber();
    ValueBlock b = new ValueBlock(intBox(3), "DapCheck.semState");
    f.mask = 3;
    f.next = b.self;
    f.raised = new HsException(HsException.USER, "boom");
    f.deliveringAsync = true;
    f.skipAsyncPoll = true;
    f.currentCostCenterId = 4242L;
    f.activeThunkUpdateDepth = 0;
    f.fuel = 12345L;
    if (!f.reserve(0, 2)) {
      check("snap-sem-setup-reserve", false, f.faultMessage());
      return;
    }
    f.pushR("handler-token");
    f.pushInfo(CatchFrame.frame());
    DapRuntimeGate.markStepping(f);
    DebugStackSnapshot s = DebugStackSnapshot.capture(f, 9L);
    check("snap-sem-journal-seq", s.journalSeq() == 9L, "seq=" + s.journalSeq());
    // Mutate every captured lane, then restore.
    f.mask = 0;
    f.next = null;
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = false;
    f.currentCostCenterId = 0L;
    f.fuel = 1L;
    f.popR();
    f.popR();
    DapRuntimeGate.clearStepping(f);
    boolean ok = s.restoreOnto(f);
    check("snap-sem-restored", ok, "restore refused");
    check("snap-sem-mask", f.mask == 3, "mask=" + f.mask);
    check("snap-sem-next", f.next == b.self, "next=" + f.next);
    check(
        "snap-sem-raised",
        f.raised != null && HsException.USER.equals(f.raised.tag()),
        "raised=" + f.raised);
    check("snap-sem-delivering", f.deliveringAsync, "deliveringAsync lost");
    check("snap-sem-skip", f.skipAsyncPoll, "skipAsyncPoll lost");
    check(
        "snap-sem-cc",
        f.currentCostCenterId == 4242L,
        "cc=" + f.currentCostCenterId);
    check("snap-sem-fuel", f.fuel == 12345L, "fuel=" + f.fuel);
    check("snap-sem-stepping", DapRuntimeGate.isStepping(f), "stepping lost");
    check(
        "snap-sem-poll",
        (f.pollFlags & DapRuntimeGate.POLL_DEBUG_BIT) != 0,
        "pollFlags=" + f.pollFlags);
    Fiber.StackView v = f.exportForClone();
    check("snap-sem-depth", v.wsp == 0 && v.rsp == 2, "wsp=" + v.wsp + " rsp=" + v.rsp);
    check("snap-sem-catch-top", v.rs[1] == CatchFrame.frame(), "catch frame lost");
    check("snap-sem-topcatch", f.topCatchRsp == 2, "topCatchRsp=" + f.topCatchRsp);
    DapRuntimeGate.clearStepping(f);
  }

  /** Unmounted scheduled fibers restore parked register lanes. */
  private static void snapshotUnmountedParked() {
    Fiber f = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 1_000_000, false);
    Object v0 = intBox(10);
    Object v3 = intBox(30);
    f.writeHandoffRef(0, v0);
    f.writeHandoffWord(0, 111L);
    f.writeHandoffWord(1, 222L);
    f.writeHandoffRef(3, v3);
    f.pushW(7L);
    f.pushR(intBox(1));
    DebugStackSnapshot s = DebugStackSnapshot.capture(f, 0L);
    // Mutate the parked lanes and the stack, then restore.
    f.writeHandoffRef(0, intBox(99));
    f.writeHandoffWord(0, 999L);
    f.writeHandoffWord(1, 888L);
    f.writeHandoffRef(3, intBox(98));
    f.popW();
    f.popR();
    boolean ok = s.restoreOnto(f);
    check("snap-parked-restored", ok, "restore refused");
    check("snap-parked-r0", f.readHandoffRef(0) == v0, "parkR0 lost");
    check("snap-parked-r3", f.readHandoffRef(3) == v3, "savedR lost");
    check("snap-parked-w0", f.readHandoffWord(0) == 111L, "parkW0 lost");
    check("snap-parked-w1", f.readHandoffWord(1) == 222L, "parkW1 lost");
    Fiber.StackView v = f.exportForClone();
    check(
        "snap-parked-depth",
        v.wsp == 1 && v.rsp == 1 && v.ws[0] == 7L,
        "wsp=" + v.wsp + " rsp=" + v.rsp);
  }

  // ---------------------------------------------------------------- P7-3 concurrency + journal

  /** The debug bit survives concurrent foreign inbox posts (no wipe/loss). */
  private static void pollDebugSurvivesConcurrency() {
    check(
        "poll-debug-bit-identity",
        Fiber.POLL_DEBUG_BIT == DapRuntimeGate.POLL_DEBUG_BIT,
        "Fiber=" + Fiber.POLL_DEBUG_BIT + " Gate=" + DapRuntimeGate.POLL_DEBUG_BIT);
    Fiber f = freshFiber();
    DapRuntimeGate.markStepping(f);
    int threads = 8;
    int iterations = 2000;
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(threads);
    for (int t = 0; t < threads; t++) {
      Thread worker =
          new Thread(
              () -> {
                ready.countDown();
                try {
                  go.await();
                } catch (InterruptedException e) {
                  Thread.currentThread().interrupt();
                }
                for (int i = 0; i < iterations; i++) {
                  f.markInboxPending();
                }
                done.countDown();
              });
      worker.setDaemon(true);
      worker.start();
    }
    try {
      ready.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    go.countDown();
    try {
      done.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    // Every recompute folds the debugger-owned mark back in: the bit is
    // never wiped by a foreign post, and the inbox leg is never lost.
    int word = f.pollFlags;
    check(
        "poll-debug-survives-storm",
        (word & DapRuntimeGate.POLL_DEBUG_BIT) != 0 && DapRuntimeGate.isStepping(f),
        "pollFlags=" + word);
    check(
        "poll-inbox-preserved",
        (word & Fiber.POLL_INBOX_BIT) != 0,
        "pollFlags=" + word);
    DapRuntimeGate.clearStepping(f);
    f.refreshPollFlags();
    check(
        "poll-debug-cleared-exact",
        f.pollFlags == 0 && !DapRuntimeGate.isStepping(f),
        "pollFlags=" + f.pollFlags);
  }

  /** Every SingleEntry shape reverts its cleared environment exactly. */
  private static void singleEntryRevert() {
    ValueBlock b = new ValueBlock(intBox(0), "DapCheck.singleEntry");
    Object r0 = intBox(101);
    Object r1 = intBox(102);
    Object r2 = intBox(103);
    List<Thunk> cells = new ArrayList<>();
    cells.add(Thunk.singleEntryOfRef2(b.self, r0, r1));
    cells.add(Thunk.singleEntryOfRef3(b.self, r0, r1, r2));
    cells.add(Thunk.singleEntryOfWord1(b.self, 11L));
    cells.add(Thunk.singleEntryOfWord2(b.self, 11L, 22L));
    cells.add(Thunk.singleEntryOfWord1Ref1(b.self, 11L, r0));
    cells.add(Thunk.singleEntryOfWord1Ref2(b.self, 11L, r0, r1));
    cells.add(Thunk.singleEntryOfWord2Ref1(b.self, 11L, 22L, r0));
    cells.add(Thunk.singleEntryOfWord2Ref2(b.self, 11L, 22L, r0, r1));
    cells.add(new Thunk.SingleEntry(b.self, new long[] {11L, 22L}, new Object[] {r0}));
    int index = 0;
    for (Thunk t : cells) {
      String tag = "single-entry-" + index;
      Fiber f = freshFiber();
      ThunkRevertJournal journal = new ThunkRevertJournal();
      int refsBefore = t.refCount();
      int wordsBefore = t.wordCount();
      journal.checkpoint(t);
      int st = t.enter(f);
      check(tag + "-entered", st == Abi.CONTINUE, "status=" + st);
      check(
          tag + "-env-cleared",
          t.refCount() + t.wordCount() == 0,
          "refs=" + t.refCount() + " words=" + t.wordCount());
      ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
      check(tag + "-reverted", out.reverted == 1, "reverted=" + out.reverted);
      check(
          tag + "-env-shape",
          t.refCount() == refsBefore && t.wordCount() == wordsBefore,
          "refs=" + t.refCount() + "/" + refsBefore + " words=" + t.wordCount() + "/" + wordsBefore);
      boolean content = true;
      Object[] refs = t.refs();
      long[] words = t.words();
      for (Object r : refs) {
        if (r != r0 && r != r1 && r != r2) {
          content = false;
        }
      }
      for (long w : words) {
        if (w != 11L && w != 22L) {
          content = false;
        }
      }
      check(tag + "-env-content", content, "env content changed");
      index++;
    }
  }

  /** A re-claimed ApStack suspension reverts to INDIRECTION, not UNEVAL. */
  private static void reclaimedSuspensionRevert() {
    Fiber f = freshFiber();
    ValueBlock b = new ValueBlock(intBox(0), "DapCheck.suspension");
    Thunk t = new Thunk(b.self);
    f.r[0] = t;
    int claimed = t.enter(f);
    check("suspension-setup-claimed", claimed == Abi.CONTINUE, "status=" + claimed);
    ApStack ap = new ApStack(List.of());
    t.publishApStack(ap);
    check(
        "suspension-setup-published",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire());
    ThunkRevertJournal journal = new ThunkRevertJournal();
    journal.checkpoint(t);
    f.r[0] = t;
    int resumed = t.enter(f);
    check(
        "suspension-setup-reclaimed",
        resumed == Abi.CONTINUE && t.stateAcquire() == Thunk.BLACKHOLE,
        "status=" + resumed + " state=" + t.stateAcquire());
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("suspension-reverted", out.reverted == 1, "reverted=" + out.reverted);
    check(
        "suspension-suspension-intact",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire());
  }

  /** discard() releases the memo and the paused-fiber table (INV-HEAP-002). */
  private static void shadowDiscardReleases() {
    ShadowEvalContext ctx = new ShadowEvalContext(77L);
    Fiber paused = freshFiber();
    ctx.addPausedFiber(paused, 1);
    ValueBlock b = new ValueBlock(intBox(5), "DapCheck.discardThunk");
    Thunk t = new Thunk(b.self);
    ctx.resolveShadow(t);
    check("discard-setup-memo", ctx.memoSize() == 1, "memo=" + ctx.memoSize());
    check("discard-setup-paused", ctx.pausedCountForTests() == 1, "paused leaking early");
    ctx.discard();
    check("discard-memo", ctx.memoSize() == 0, "memo=" + ctx.memoSize());
    check(
        "discard-paused",
        ctx.pausedCountForTests() == 0,
        "paused=" + ctx.pausedCountForTests());
  }

  // ---------------------------------------------------------------- P7 POSITIVE (+) legs

  /**
   * POSITIVE (+) valid-corpus boundary for the repaired P7-1 path: a valid
   * armed {@link Dispatcher} safe-point breakpoint fires exactly once, and a
   * valid {@link DebugStackSnapshot} full-bank round-trip restores both the
   * empty (wsp=0, rsp=0) boundary and a non-empty multi-frame boundary.
   */
  private static void dispatcherValidBreakpointPositive() {
    DapRuntimeGate.untrapAll();
    DapRuntimeGate.setTrapHandler(null);
    DapRuntimeGate.setArmed(false);
    Fiber f = freshFiber();
    AtomicInteger calls = new AtomicInteger();
    DapRuntimeGate.setTrapHandler((fiber, info) -> calls.incrementAndGet());
    try {
      // Valid empty-corpus boundary: capture at wsp=0, rsp=0, push frames,
      // then step back to empty.
      DebugStackSnapshot emptySnap = DebugStackSnapshot.capture(f, 0L);
      Fiber.StackView emptyView = f.exportForClone();
      check(
          "positive-empty-depth",
          emptyView.wsp == 0 && emptyView.rsp == 0,
          "wsp=" + emptyView.wsp + " rsp=" + emptyView.rsp);
      f.pushW(5L);
      f.pushR(intBox(1));
      check(
          "positive-empty-restore",
          emptySnap.restoreOnto(f),
          "empty valid-corpus snapshot refused restore");
      Fiber.StackView backToEmpty = f.exportForClone();
      check(
          "positive-empty-roundtrip",
          backToEmpty.wsp == 0 && backToEmpty.rsp == 0,
          "wsp=" + backToEmpty.wsp + " rsp=" + backToEmpty.rsp);
      // Valid non-empty multi-frame boundary: two word frames + one ref frame.
      f.pushW(11L);
      f.pushW(22L);
      Object v1 = intBox(1);
      f.pushR(v1);
      DebugStackSnapshot fullSnap = DebugStackSnapshot.capture(f, 0L);
      // Valid safe-point breakpoint: armed + stepping drains exactly once.
      DapRuntimeGate.setArmed(true);
      DapRuntimeGate.markStepping(f);
      Dispatcher.drainAtSafePoint(f);
      check(
          "positive-dispatch-breakpoint-fires",
          calls.get() == 1,
          "valid breakpoint did not fire, calls=" + calls.get());
      // Mutate both lanes, then the valid snapshot restores the full bank.
      f.popW();
      f.popW();
      f.popR();
      f.pushW(999L);
      f.pushR(intBox(2));
      check(
          "positive-fullbank-restored",
          fullSnap.restoreOnto(f),
          "valid multi-frame snapshot refused restore");
      Fiber.StackView v = f.exportForClone();
      check(
          "positive-fullbank-depth",
          v.wsp == 2 && v.rsp == 1,
          "valid boundary depth lost: wsp=" + v.wsp + " rsp=" + v.rsp);
      check(
          "positive-fullbank-words",
          v.ws[0] == 11L && v.ws[1] == 22L,
          "valid word bank changed");
      check("positive-fullbank-refs", v.rs[0] == v1, "valid ref bank changed");
    } finally {
      DapRuntimeGate.clearStepping(f);
      DapRuntimeGate.untrapAll();
      DapRuntimeGate.setTrapHandler(null);
      DapRuntimeGate.setArmed(false);
    }
    Dispatcher.drainAtSafePoint(f);
    check("positive-dispatch-reset-quiet", calls.get() == 1, "calls=" + calls.get());
  }

  /**
   * POSITIVE (+) valid-corpus boundary for the repaired P7-3 path: a valid
   * {@link Thunk} {@code SingleEntry} environment replays exactly after a
   * revert, and a valid empty-journal revert is a no-op boundary.
   */
  private static void singleEntryValidReplayPositive() {
    ValueBlock b = new ValueBlock(intBox(0), "DapCheck.positiveSingleEntry");
    Object r0 = intBox(201);
    Object r1 = intBox(202);
    Thunk t = Thunk.singleEntryOfWord2Ref2(b.self, 11L, 22L, r0, r1);
    Fiber f = freshFiber();
    ThunkRevertJournal journal = new ThunkRevertJournal();
    int refsBefore = t.refCount();
    int wordsBefore = t.wordCount();
    journal.checkpoint(t);
    int st = t.enter(f);
    check("positive-single-entry-entered", st == Abi.CONTINUE, "status=" + st);
    check(
        "positive-single-entry-env-cleared",
        t.refCount() + t.wordCount() == 0,
        "refs=" + t.refCount() + " words=" + t.wordCount());
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("positive-single-entry-reverted", out.reverted == 1, "reverted=" + out.reverted);
    check(
        "positive-single-entry-env-shape",
        t.refCount() == refsBefore && t.wordCount() == wordsBefore,
        "valid replay changed shape: refs=" + t.refCount() + "/" + refsBefore
            + " words=" + t.wordCount() + "/" + wordsBefore);
    Object[] refs = t.refs();
    long[] words = t.words();
    boolean content = refs.length == 2 && words.length == 2
        && refs[0] == r0 && refs[1] == r1 && words[0] == 11L && words[1] == 22L;
    check("positive-single-entry-env-content", content, "valid replay changed content");
    // Valid empty-journal boundary: reverting nothing reverts nothing.
    ThunkRevertJournal emptyJournal = new ThunkRevertJournal();
    ThunkRevertJournal.RevertOutcome noop = emptyJournal.revertTo(0);
    check(
        "positive-journal-empty-noop",
        noop.reverted == 0,
        "empty valid-corpus revert claimed " + noop.reverted);
  }

  // ---------------------------------------------------------------- snapshots

  private static void snapshotRoundTrip() {
    Fiber f = freshFiber();
    f.pushW(11L);
    f.pushW(22L);
    f.pushR(intBox(1));
    ThunkRevertJournal journal = new ThunkRevertJournal();
    DebugStackSnapshot.Ring ring = new DebugStackSnapshot.Ring(8, 1);
    long seq = journal.sequence();
    DebugStackSnapshot s0 = ring.captureForced(f, seq);
    check("snap-captured", ring.size() == 1, "ring size=" + ring.size());
    f.pushW(33L);
    f.pushR(intBox(2));
    // Step forward then back: detach path.
    long t0 = System.nanoTime();
    boolean ok = s0.restoreOnto(f);
    long dtNs = System.nanoTime() - t0;
    check("snap-stepback", ok, "restore refused");
    Fiber.StackView v = f.exportForClone();
    check("snap-depth", v.wsp == 2 && v.rsp == 1, "wsp=" + v.wsp + " rsp=" + v.rsp);
    check("snap-words", v.ws[0] == 11L && v.ws[1] == 22L, "word lane changed");
    System.out.println(
        "info snap-stepback-ns=" + dtNs + " (" + dtNs / 1000 + "us)");
    check("snap-stepback-fast", dtNs < 100_000_000L, dtNs + "ns >= 100ms");
    // Pop below the checkpoint, then step back forward: restore path.
    f.popW();
    f.popW();
    f.popR();
    Fiber.StackView empty = f.exportForClone();
    check("snap-emptied", empty.wsp == 0 && empty.rsp == 0, "pop failed");
    long t1 = System.nanoTime();
    boolean ok2 = s0.restoreOnto(f);
    long dt2 = System.nanoTime() - t1;
    check("snap-restore-push", ok2, "push-restore refused");
    Fiber.StackView v2 = f.exportForClone();
    check("snap-depth-2", v2.wsp == 2 && v2.rsp == 1, "wsp=" + v2.wsp + " rsp=" + v2.rsp);
    System.out.println("info snap-restore-ns=" + dt2 + " (" + dt2 / 1000 + "us)");
    ring.clear();
    check("snap-ring-cleared", ring.size() == 0, "ring retained checkpoints");
  }

  private static void journalUndo() {
    Fiber owner = freshFiber();
    ValueBlock b = new ValueBlock(intBox(5), "DapCheck.journalThunk");
    Thunk t = new Thunk(b.self);
    ThunkRevertJournal journal = new ThunkRevertJournal();
    long s0 = journal.checkpoint(t);
    check("journal-checkpoint", journal.size() == 1, "size=" + journal.size());
    check("journal-seq", s0 == 1, "seq=" + s0);
    boolean claimed = t.tryClaimUnevaluated(owner);
    check("journal-setup-claimed", claimed, "claim failed");
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("journal-reverted", out.reverted == 1, "reverted=" + out.reverted);
    check(
        "journal-unevaluated",
        t.stateAcquire() == Thunk.UNEVALUATED && t.blackholeOwner() == null,
        "state=" + t.stateAcquire());
    check("journal-no-false-loop", journal.size() == 0, "entries retained");

    // Published values are irreversible fences, never silent un-publishes.
    Thunk p = new Thunk(b.self);
    journal.checkpoint(p);
    check("journal-fence-setup-claimed", p.tryClaimUnevaluated(owner), "claim failed");
    p.publish(intBox(6));
    ThunkRevertJournal.RevertOutcome out2 = journal.revertAll();
    check(
        "journal-published-fence",
        out2.irreversibleFences == 1 && p.stateAcquire() == Thunk.INDIRECTION,
        "fences=" + out2.irreversibleFences + " state=" + p.stateAcquire());
    journal.clear();
    check("journal-cleared", journal.size() == 0 && journal.sequence() == 0, "leak");
  }

  // ---------------------------------------------------------------- Slice 4: paused-TSO
  // frame and closure inspection (PRD Part II, Slice 4). Observers only:
  // disarmed calls return constants with no fiber field read, armed calls
  // render TSO state, cost-centre/eval traces, and closure descriptions
  // without forcing, claiming, or mutating anything.

  private static void inspectDisarmedFastPath() {
    DapRuntimeGate.setArmed(false);
    DapRuntimeGate.untrapAll();
    Fiber f = freshFiber();
    f.mask = Abi.UNMASKED;
    check(
        "inspect-disarmed-tso",
        DapRuntimeGate.tsoStateOf(f).equals(DapRuntimeGate.INSPECT_DISARMED),
        "got: " + DapRuntimeGate.tsoStateOf(f));
    check(
        "inspect-disarmed-cc",
        DapRuntimeGate.costCentreTraceOf(f).equals(DapRuntimeGate.INSPECT_DISARMED),
        "leak");
    check(
        "inspect-disarmed-eval",
        DapRuntimeGate.evalTraceOf(f).equals(DapRuntimeGate.INSPECT_DISARMED),
        "leak");
    ValueBlock b = new ValueBlock(intBox(1), "DapCheck.inspDis");
    Thunk t = new Thunk(b.self);
    check(
        "inspect-disarmed-closure",
        DapRuntimeGate.closureDescribe(t).equals(DapRuntimeGate.INSPECT_DISARMED),
        "leak");
    check(
        "inspect-disarmed-table",
        DapRuntimeGate.pausedTsoTable(List.of(f)).isEmpty(),
        "non-empty while disarmed");
    check(
        "inspect-disarmed-null-fiber",
        DapRuntimeGate.tsoStateOf(null).equals(DapRuntimeGate.INSPECT_DISARMED),
        "null fiber read while disarmed");
    // Null inputs fail closed even while disarmed.
    check(
        "inspect-null-table",
        DapRuntimeGate.pausedTsoTable(null).isEmpty(),
        "null table threw or leaked");
  }

  private static void inspectArmedSnapshots() {
    DapRuntimeGate.setArmed(true);
    try {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      f.currentCostCenterId = 4242L;
      String tso = DapRuntimeGate.tsoStateOf(f);
      check("inspect-tso-id", tso.contains("tso id=" + f.id), "got: " + tso);
      check("inspect-tso-mask", tso.contains("mask=Unmasked"), "got: " + tso);
      check("inspect-tso-cc", tso.contains("cc=4242"), "got: " + tso);
      check("inspect-tso-blocked", tso.contains("blockedOn=<none>"), "got: " + tso);
      String cc = DapRuntimeGate.costCentreTraceOf(f);
      check("inspect-cc-path", cc.startsWith("cc id="), "got: " + cc);
      check("inspect-cc-depth", cc.contains("thunkUpdateDepth=0"), "got: " + cc);
      String eval = DapRuntimeGate.evalTraceOf(f);
      check("inspect-eval-fuel", eval.contains("eval fuel="), "got: " + eval);
      check(
          "inspect-eval-no-claim",
          f.debugStepping == false && (f.pollFlags & DapRuntimeGate.POLL_DEBUG_BIT) == 0,
          "inspection marked the fiber");
      check(
          "inspect-null-fiber",
          DapRuntimeGate.tsoStateOf(null).equals(DapRuntimeGate.INSPECT_NO_FIBER),
          "null fiber not refused");
      check(
          "inspect-null-closure",
          DapRuntimeGate.closureDescribe(null).equals("<unknown var null>"),
          "null closure not refused");

      // Unevaluated thunk renders without claiming; state is unchanged.
      ValueBlock b = new ValueBlock(intBox(3), "DapCheck.inspThunk");
      Thunk t = new Thunk(b.self);
      String desc = DapRuntimeGate.closureDescribe(t);
      check("inspect-thunk-renders", desc.contains("thunk"), "got: " + desc);
      check(
          "inspect-thunk-no-claim",
          t.stateAcquire() == Thunk.UNEVALUATED && t.blackholeOwner() == null,
          "inspection claimed the thunk");

      // Blackholed thunk names the paused owner fiber by id.
      Fiber owner = freshFiber();
      Thunk bh = new Thunk(b.self);
      check("inspect-bh-setup", bh.tryClaimUnevaluated(owner), "claim failed");
      String bhDesc = DapRuntimeGate.closureDescribe(bh);
      check(
          "inspect-bh-names-owner",
          bhDesc.equals("<blackholed by paused Fiber #" + owner.id + ">"),
          "got: " + bhDesc);
      bh.revertBlackhole();

      // Constructor renders its tag; plain values render their class.
      String conDesc = DapRuntimeGate.closureDescribe(intBox(9));
      check("inspect-con-tag", conDesc.contains("tag=1"), "got: " + conDesc);

      // Multi-fiber table is id-sorted and deterministic.
      Fiber g = freshFiber();
      List<String> rows = DapRuntimeGate.pausedTsoTable(List.of(g, f));
      check("inspect-table-size", rows.size() == 2, "rows=" + rows.size());
      int first = rows.get(0).indexOf("tso id=");
      int second = rows.get(1).indexOf("tso id=");
      check(
          "inspect-table-sorted",
          rows.get(0).contains("tso id=" + Math.min(f.id, g.id))
              && rows.get(1).contains("tso id=" + Math.max(f.id, g.id)),
          "unsorted: " + rows);
      check("inspect-table-deterministic", first >= 0 && second >= 0, "shape");
      // Input order must not matter: the table sorts by fiber id, so both
      // input orders render the same id-sorted row set.
      List<String> again = DapRuntimeGate.pausedTsoTable(List.of(f, g));
      List<String> sortedRows = new ArrayList<>(rows);
      List<String> sortedAgain = new ArrayList<>(again);
      sortedRows.sort(null);
      sortedAgain.sort(null);
      check("inspect-table-stable", sortedRows.equals(sortedAgain), "order-dependent");
    } finally {
      DapRuntimeGate.untrapAll();
      DapRuntimeGate.setArmed(false);
    }
    check("inspect-reset-quiet", !DapRuntimeGate.isArmedFast(), "still armed");
  }

  // ---------------------------------------------------------------- main

  public static void main(String[] args) {
    gateDisarmedByDefault();
    gateArmedBounce();
    loaderAdmitsDapGate();
    dispatcherDebugHook();
    pollDebugSurvivesConcurrency();
    peekNeverClaims();
    peekBlackholed();
    shadowWatchRules();
    shadowDiscardReleases();
    peekEvaluatedChain();
    dispatcherValidBreakpointPositive();
    singleEntryValidReplayPositive();
    snapshotRoundTrip();
    snapshotPrefixOverwrite();
    snapshotMixedDeltas();
    snapshotSemanticState();
    snapshotUnmountedParked();
    journalUndo();
    singleEntryRevert();
    reclaimedSuspensionRevert();
    inspectDisarmedFastPath();
    inspectArmedSnapshots();
    System.out.println("checks=" + checks + " failures=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILED: " + FAILURES);
      System.exit(1);
    }
    System.out.println("DapRuntimeGateCheck: all green");
  }
}
