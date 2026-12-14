// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Tier-2/3 RTS regression probes (worker slice): the OPT-10 specialized
 * {@code Thunk} factories, the OPT-14 {@code Linker} binding index, CAF
 * dedup, and lazy {@code HeapInfo} materialization, plus the repaired RTS
 * defects D-069 through D-142 that are unit-testable in-process.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.RtsTier2AndDefectsCheck}. Also driven by {@link SelfCheck}.
 *
 * <p>Flag hygiene: probes that set {@code ghcjvm.allowUserFfi} or
 * {@code ghcjvm.checkPrimBounds} save and restore the previous value, so
 * later suites observe the ambient profile. System properties set on the
 * command line are left untouched.
 *
 * <p>D-071 (z-decode fallback), D-084 (foreign-export root walk), D-088
 * (census-retained idle scan), D-090 (label {@code what} gate), D-100
 * (CAF/Pap trace carve-out), D-102 (terminal safe-point drain), D-124
 * (settled waiter park), and D-125 (zero-timeout EINTR) need native
 * libraries, generated {@code hs.main} classes, or worker timing that no
 * deterministic in-process probe can observe; they are covered by code
 * review against the cited call sites instead of a probe here.
 */
@SuppressWarnings("restricted")
public final class RtsTier2AndDefectsCheck {
  private RtsTier2AndDefectsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void expectRefused(String name, Runnable action) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      boolean refused = e.getMessage() != null && e.getMessage().contains("REFUSED");
      check(name, refused, "wrong refusal: " + e);
      return;
    } catch (Throwable t) {
      check(name, false, "wrong exception: " + t);
      return;
    }
    check(name, false, "expected REFUSED, nothing thrown");
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      opt10ThunkFactories();
    } catch (Throwable t) {
      check("tier2-opt10-ran", false, t.toString());
    }
    try {
      opt14LazyHeapInfo();
    } catch (Throwable t) {
      check("tier2-opt14-heap-ran", false, t.toString());
    }
    try {
      opt14LinkerIndex();
    } catch (Throwable t) {
      check("tier2-opt14-index-ran", false, t.toString());
    }
    try {
      freeBorrowRefused();
    } catch (Throwable t) {
      check("tier2-free-ran", false, t.toString());
    }
    try {
      stackLimitsInherited();
    } catch (Throwable t) {
      check("tier2-stack-ran", false, t.toString());
    }
    try {
      osOpenFlags();
    } catch (Throwable t) {
      check("tier2-oflags-ran", false, t.toString());
    }
    try {
      crossSchedulerThrowToAck();
    } catch (Throwable t) {
      check("tier2-xcap-ran", false, t.toString());
    }
    try {
      apStackApplyVoid();
    } catch (Throwable t) {
      check("tier2-apstack-ran", false, t.toString());
    }
    try {
      cFinalizerValidationBeforeClaim();
    } catch (Throwable t) {
      check("tier2-cfin-ran", false, t.toString());
    }
    try {
      faultRevertsBeforeRelease();
    } catch (Throwable t) {
      check("tier2-fault-ran", false, t.toString());
    }
    try {
      catchClearsStackFault();
    } catch (Throwable t) {
      check("tier2-catch-ran", false, t.toString());
    }
    try {
      loaderChecksUnderUserFfi();
    } catch (Throwable t) {
      check("tier2-loader-ran", false, t.toString());
    }
    try {
      byteArrayAddrCopyValidation();
    } catch (Throwable t) {
      check("tier2-copy-ran", false, t.toString());
    }
    try {
      pointerLoadRefusals();
    } catch (Throwable t) {
      check("tier2-ptr-ran", false, t.toString());
    }
    try {
      stablePtrCellsStrict();
    } catch (Throwable t) {
      check("tier2-stable-ran", false, t.toString());
    }
    try {
      allocationChargeAtomic();
    } catch (Throwable t) {
      check("tier2-charge-ran", false, t.toString());
    }
    try {
      addrArithmeticRefusals();
    } catch (Throwable t) {
      check("tier2-addr-ran", false, t.toString());
    }
    try {
      byteArrayZeroLengthBounds();
    } catch (Throwable t) {
      check("tier2-ba-ran", false, t.toString());
    }
    try {
      strerrorLaneLifecycle();
    } catch (Throwable t) {
      check("tier2-strerror-ran", false, t.toString());
    }
    try {
      stmStackFaultCleared();
    } catch (Throwable t) {
      check("tier2-stm-ran", false, t.toString());
    }
    try {
      ffiLabelRows();
    } catch (Throwable t) {
      check("tier2-ffi-ran", false, t.toString());
    }
    try {
      libcHeapFree();
    } catch (Throwable t) {
      check("tier2-libc-ran", false, t.toString());
    }
    try {
      realpathCallerBuffer();
    } catch (Throwable t) {
      check("tier2-realpath-ran", false, t.toString());
    }
    try {
      unpinnedAddrArrayFfi();
    } catch (Throwable t) {
      check("tier2-unpinned-ran", false, t.toString());
    }
    try {
      cWrittenAddrCells();
    } catch (Throwable t) {
      check("tier2-caddr-ran", false, t.toString());
    }
    try {
      cWrittenStableCells();
    } catch (Throwable t) {
      check("tier2-cstable-ran", false, t.toString());
    }
    try {
      fileLockTracking();
    } catch (Throwable t) {
      check("tier2-flock-ran", false, t.toString());
    }
    try {
      terminalNoRewrite();
    } catch (Throwable t) {
      check("tier2-term-ran", false, t.toString());
    }
    try {
      weakBatchPrevalidation();
    } catch (Throwable t) {
      check("tier2-weakbatch-ran", false, t.toString());
    }
    try {
      crossOwnerMinus();
    } catch (Throwable t) {
      check("tier2-minus-ran", false, t.toString());
    }
    try {
      heapInfoConcurrent();
    } catch (Throwable t) {
      check("tier2-heapconc-ran", false, t.toString());
    }
    try {
      linkerStructuredKeys();
    } catch (Throwable t) {
      check("tier2-linkkey-ran", false, t.toString());
    }
    try {
      staticCopyZeroNoNul();
    } catch (Throwable t) {
      check("tier2-static0-ran", false, t.toString());
    }
    try {
      freshPinnedDowncallOwner();
    } catch (Throwable t) {
      check("tier2-d125-ran", false, t.toString());
    }
    try {
      idleCensusReplacesStaleRetention();
    } catch (Throwable t) {
      check("tier2-d128-ran", false, t.toString());
    }
    try {
      idleNoFinalizerDeathStillDeadlocks();
    } catch (Throwable t) {
      check("tier2-d129-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  /** A Code whose only block returns DONE. */
  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "tier2-done", 0, 0, 0, 0);
    }
  }

  /** A Code whose only block returns FAULT. */
  private static final class Fault extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.FAULT;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "tier2-fault", 0, 0, 0, 0);
    }
  }

  // ---------------------------------------------------------- OPT-10

  private static void opt10ThunkFactories() {
    Done code = new Done();
    Info info = Info.thunk(code, 0, "tier2-thunk");
    Thunk empty1 = Thunk.of(info, new long[0], new Object[0]);
    Thunk empty2 = Thunk.of(info, null, null);
    check("opt10-of-empty-canonical",
        empty1.words().length == 0 && empty1.refs().length == 0
            && empty1.words() == empty2.words() && empty1.refs() == empty2.refs(),
        "zero-capture thunks retain distinct empty arrays");
    check("opt10-of-dynamic", !empty1.caf, "of() must be dynamic");
    Thunk caf = Thunk.cafThunk(info);
    check("opt10-caf-empty-canonical",
        caf.caf && caf.words() == empty1.words() && caf.refs() == empty1.refs(),
        "cafThunk() must share the canonical empty lanes");
    Thunk r1 = Thunk.ofRef1(info, "r");
    check("opt10-ofRef1", r1.refs().length == 1 && "r".equals(r1.refs()[0])
        && r1.words().length == 0 && r1.words() == empty1.words(), "ofRef1 shape");
    Thunk r2 = Thunk.ofRef2(info, "a", "b");
    check("opt10-ofRef2", r2.refs().length == 2
        && "a".equals(r2.refs()[0]) && "b".equals(r2.refs()[1]), "ofRef2 shape");
    Thunk w1 = Thunk.ofWord1(info, 7L);
    check("opt10-ofWord1", w1.words().length == 1 && w1.words()[0] == 7L
        && w1.refs() == empty1.refs(), "ofWord1 shape");
    Thunk w1r1 = Thunk.ofWord1Ref1(info, 9L, "z");
    check("opt10-ofWord1Ref1", w1r1.words().length == 1 && w1r1.words()[0] == 9L
        && w1r1.refs().length == 1 && "z".equals(w1r1.refs()[0]), "ofWord1Ref1 shape");
    Thunk zero = Thunk.of0(info);
    check("opt10-of0", zero.words() == empty1.words() && zero.refs() == empty1.refs()
        && !zero.caf, "of0 shape");
  }

  // ---------------------------------------------------------- OPT-14

  private static void opt14LazyHeapInfo() {
    // A lazy factory materializes exactly once; later queries reuse it.
    Done code = new Done();
    Info info = Info.thunk(code, 0, "tier2-lazy");
    NativeSegment s1 = new NativeSegment(16);
    NativeSegment s2 = new NativeSegment(16);
    final int[] calls = {0};
    info.attachHeapInfoLazy(() -> {
      calls[0]++;
      return new Info.HeapInfo(s1.addr(0), s2.addr(0), 1, 0, 0, 1, new int[] {0});
    });
    Info.HeapInfo first = info.heapInfo();
    Info.HeapInfo second = info.heapInfo();
    check("opt14-lazy-once", first != null && first == second && calls[0] == 1,
        "calls=" + calls[0]);
    // A failing factory leaves the descriptor unavailable, like the eager
    // best-effort catch.
    Info bad = Info.thunk(code, 0, "tier2-lazy-bad");
    bad.attachHeapInfoLazy(() -> null);
    check("opt14-lazy-failure-null", bad.heapInfo() == null, "failed factory must read null");
    // Eager attach still works and double attach still refuses.
    Info eager = Info.thunk(code, 0, "tier2-eager");
    eager.attachHeapInfo(new Info.HeapInfo(s1.addr(0), s2.addr(0), 1, 0, 0, 1, new int[] {0}));
    boolean threw = false;
    try {
      eager.attachHeapInfo(new Info.HeapInfo(s1.addr(0), s2.addr(0), 1, 0, 0, 1, new int[] {0}));
    } catch (IllegalStateException expected) {
      threw = true;
    }
    check("opt14-eager-double-refused", threw, "second attach must throw");
    boolean lazyThrew = false;
    try {
      eager.attachHeapInfoLazy(() -> null);
    } catch (IllegalStateException expected) {
      lazyThrew = true;
    }
    check("opt14-lazy-after-eager-refused", lazyThrew, "lazy attach after eager must throw");
    s1.close();
    s2.close();
  }

  private static Map<String, Object> tier2BindingId(String unit, String module, String name) {
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding");
    id.put("unit", unit);
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "v");
    return id;
  }

  private static void opt14LinkerIndex() throws Exception {
    Map<String, Object> mainId = tier2BindingId("u", "M", "main");
    Map<String, Object> otherId = tier2BindingId("u", "M", "other");
    Map<String, Object> mainBinding = new HashMap<>();
    mainBinding.put("id", mainId);
    mainBinding.put("refs", List.of());
    mainBinding.put("kind", "function");
    Map<String, Object> otherBinding = new HashMap<>();
    otherBinding.put("id", otherId);
    otherBinding.put("refs", List.of());
    otherBinding.put("kind", "function");
    Map<String, Object> manifest = new HashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 3);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", "u");
    manifest.put("module", "M");
    manifest.put("bindings", List.of(mainBinding, otherBinding));
    manifest.put("constructors", List.of());
    Map<String, byte[]> files = new HashMap<>();
    files.put("M.link.json", Json.render(manifest).getBytes(StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    // OPT-14: indexed lookups resolve without rescanning all bindings.
    check("opt14-index-hit", linker.hasBinding("M", "main"), "M.main missing");
    check("opt14-index-hit2", linker.hasBinding("M", "other"), "M.other missing");
    check("opt14-index-miss", !linker.hasBinding("M", "absent"), "phantom binding found");
    check("opt14-index-miss-module", !linker.hasBinding("N", "main"), "cross-module binding found");
  }

  // ---------------------------------------------------------- D-069/D-083

  private static void freeBorrowRefused() {
    // D-069: freeing an external borrow keeps the owner's loud refusal
    // instead of handing the address to libc free.
    NativeSegment ext = NativeSegment.borrowExternal(
        java.lang.foreign.MemorySegment.ofAddress(0x10000L));
    Addr borrowed = ext.addr(0);
    expectRefused("d069-free-borrow-refused", () -> MallocOps.free(borrowed));
    // Faithful edges are unchanged: null is a no-op, malloc/free pairs,
    // and double free stays a silent no-op.
    MallocOps.free(null);
    MallocOps.free(Addr.nullAddr());
    Addr mem = MallocOps.malloc(8);
    MallocOps.free(mem);
    MallocOps.free(mem);
    check("d069-free-double-noop", true, "");
  }

  // ---------------------------------------------------------- D-075/D-076

  private static void stackLimitsInherited() {
    Scheduler s = new Scheduler(1);
    Done code = new Done();
    Info entry = code.info(0);
    Fiber root = s.newRoot(0, 100, 7777, false, entry, false);
    check("d076-configured-limit", s.configuredStackLimit() == 7777,
        "limit=" + s.configuredStackLimit());
    Fiber up = s.newUpcallFiber();
    try {
      // D-075: upcall fibers inherit the configured limit, not 1_048_576.
      check("d075-upcall-limit", up.stackLimit() == 7777, "limit=" + up.stackLimit());
    } finally {
      s.finishUpcallFiber(up);
    }
    synchronized (RtsLock.LOCK) {
      root.state = FiberState.DONE;
    }
  }

  // ---------------------------------------------------------- D-077

  private static void osOpenFlags() {
    String os = System.getProperty("os.name", "");
    boolean linux = os.equals("Linux");
    boolean mac = os.startsWith("Mac");
    if (!linux && !mac) {
      check("d077-unknown-os", false, "os.name=" + os);
      return;
    }
    check("d077-o-append", PosixSignalOps.oAppend() == (linux ? 02000 : 8),
        "append=" + PosixSignalOps.oAppend());
    check("d077-o-creat", PosixSignalOps.oCreat() == (linux ? 0100 : 0x200),
        "creat=" + PosixSignalOps.oCreat());
    check("d077-o-trunc", PosixSignalOps.oTrunc() == (linux ? 01000 : 0x400),
        "trunc=" + PosixSignalOps.oTrunc());
    check("d077-o-excl", PosixSignalOps.oExcl() == (linux ? 0200 : 0x800),
        "excl=" + PosixSignalOps.oExcl());
    check("d077-o-noctty", PosixSignalOps.oNoctty() == (linux ? 0400 : 0x20000),
        "noctty=" + PosixSignalOps.oNoctty());
    check("d077-invoke-o-creat",
        ((Number) MallocOps.invokeForeign("__hscore_o_creat", "->int64", new Object[0])).longValue()
            == (linux ? 0100 : 0x200),
        "invokeForeign o_creat mismatch");
  }

  // ---------------------------------------------------------- D-081

  private static void crossSchedulerThrowToAck() {
    // D-081: a cross-scheduler ack wakes the sender on its own scheduler.
    Scheduler targetSched = new Scheduler(1);
    Scheduler senderSched = new Scheduler(1);
    Fiber sender = new Fiber(100, 64, false);
    sender.scheduler = senderSched;
    sender.capId = 0;
    Fiber target = new Fiber(100, 64, false);
    target.scheduler = targetSched;
    sender.state = FiberState.BLOCKED;
    sender.blockedOn = target;
    targetSched.releaseThrowToSender(sender, target, "tier2");
    boolean onSenderSched;
    boolean onTargetSched;
    synchronized (RtsLock.LOCK) {
      onSenderSched = senderSched.caps.get(0).runq.contains(sender);
      onTargetSched = targetSched.caps.get(0).runq.contains(sender);
    }
    check("d081-ack-on-sender-scheduler",
        sender.state == FiberState.READY && onSenderSched && !onTargetSched,
        "state=" + sender.state + " senderSched=" + onSenderSched + " targetSched=" + onTargetSched);
  }

  // ---------------------------------------------------------- D-089

  private static void apStackApplyVoid() {
    // D-089: an ApStack finalizer action enters instead of faulting.
    Done code = new Done();
    Info doneInfo = code.info(0);
    ApStack ap = new ApStack(List.of(new ApStack.FrameSnap(doneInfo, new long[0], new Object[0])));
    Fiber f = new Fiber(100, 256, false);
    int st = Apply.applyVoid(f, ap);
    check("d089-apstack-enters", st == Abi.ENTER && f.faultMessage() == null,
        "status=" + st + " fault=" + f.faultMessage());
  }

  // ---------------------------------------------------------- D-099

  private static void cFinalizerValidationBeforeClaim() {
    // D-099: a refused C finalizer is diagnosed before the winning claim,
    // so the weak stays LIVE with its Haskell action intact.
    Addr rel = LibdwDisabled.poolReleaseAddress();
    Weak.CFinalizer good = new Weak.CFinalizer(rel, Addr.nullAddr(), 0L, Addr.nullAddr());
    Weak.validateCFinalizers(List.of(good));
    check("d099-valid-passes", true, "");
    Weak.CFinalizer badFlag = new Weak.CFinalizer(rel, Addr.nullAddr(), 1L, Addr.nullAddr());
    boolean threw = false;
    try {
      Weak.validateCFinalizers(List.of(badFlag));
    } catch (IllegalStateException e) {
      threw = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("d099-nonzero-flag-refused", threw, "nonzero flag passed validation");
    NativeSegment seg = new NativeSegment(16);
    boolean unknownThrew = false;
    try {
      Weak.CFinalizer unknown =
          new Weak.CFinalizer(seg.addr(0), Addr.nullAddr(), 0L, Addr.nullAddr());
      Weak.validateCFinalizers(List.of(unknown));
    } catch (IllegalStateException e) {
      unknownThrew = e.getMessage() != null && e.getMessage().contains("REFUSED");
    } finally {
      seg.close();
    }
    check("d099-unknown-fn-refused", unknownThrew, "unknown function passed validation");
  }

  // ---------------------------------------------------------- D-101

  private static void faultRevertsBeforeRelease() {
    // D-101: on FAULT the black-hole revert runs before done-storage
    // release, so update waiters are woken instead of stranded.
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Scheduler s = new Scheduler(1);
      Fault code = new Fault();
      Info faultInfo = code.info(0);
      Done tcode = new Done();
      Thunk t = new Thunk(Info.thunk(tcode, 0, "tier2-bh"));
      if (!t.tryClaimForTest()) {
        check("d101-claim", false, "could not claim probe thunk");
        return;
      }
      Fiber f = new Fiber(100, 256, false);
      f.scheduler = s;
      f.capId = 0;
      f.pushR(t);
      f.pushInfo(ThunkUpdate.frame());
      f.next = faultInfo;
      s.runOne(s.caps.get(0), f);
      check("d101-blackhole-reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-103

  private static void catchClearsStackFault() {
    // D-103: a handler installed for a caught overflow clears the fault on
    // every profile, so the next schedule does not die on the stale string.
    Done code = new Done();
    Info handler = code.info(0);
    Fiber f = new Fiber(100, 256, false);
    if (!CatchFrame.push(f, handler, Abi.UNMASKED)) {
      check("d103-push", false, "reserve failed");
      return;
    }
    f.raised = new HsException(HsException.USER, "boom");
    f.fault("stack limit exceeded: tier2 probe");
    int st = f.topInfo().code.unwind(f);
    check("d103-fault-cleared",
        st == Abi.CONTINUE && f.faultMessage() == null && f.raised == null,
        "status=" + st + " fault=" + f.faultMessage());
  }

  // ---------------------------------------------------------- D-107

  private static void loaderChecksUnderUserFfi() {
    // D-107: allowUserFfi skips only the strict bytecode verifier; the
    // structure parse still refuses garbage.
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      boolean threw = false;
      try {
        Loader.check("a/B", "a", new byte[] {0, 1, 2, 3});
      } catch (Loader.Rejected e) {
        threw = true;
      }
      check("d107-garbage-refused", threw, "garbage class bytes passed Loader.check");
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-108/D-141

  private static void byteArrayAddrCopyValidation() {
    String prevBounds = System.getProperty("ghcjvm.checkPrimBounds");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.checkPrimBounds", "true");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      ByteArray src = new ByteArray(16, true);
      NativeSegment seg = new NativeSegment(16);
      try {
        Addr dst = seg.addr(0);
        // D-141: zero-length copies still validate the destination profile.
        Addr pure = Addr.pure(8L);
        boolean pureThrew = false;
        try {
          ByteArrayAddrCopyOps.toAddr(src, 0, pure, 0);
        } catch (IllegalStateException e) {
          pureThrew = e.getMessage() != null && e.getMessage().contains("REFUSED");
        }
        check("d141-toAddr-zero-pure-refused", pureThrew, "zero-length toAddr on pure Addr passed");
        boolean pastEndThrew = false;
        try {
          ByteArrayAddrCopyOps.toAddr(src, 0, seg.addr(16), 0);
          ByteArrayAddrCopyOps.fromAddr(seg.addr(17), new ByteArray(16, true), 0, 0);
        } catch (IndexOutOfBoundsException e) {
          pastEndThrew = true;
        }
        check("d141-past-end-refused", pastEndThrew, "past-end zero-length copy passed");
        // D-108: a write intersecting a registered lifted cell refuses.
        StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr("tier2-key");
        try {
          StablePtrCells.writeStablePtrOffAddr(dst, 0, sp);
          boolean liftedThrew = false;
          try {
            ByteArrayAddrCopyOps.toAddr(src, 0, dst, 8);
          } catch (IllegalStateException e) {
            liftedThrew = e.getMessage() != null && e.getMessage().contains("lifted");
          }
          check("d108-lifted-intersect-refused", liftedThrew,
              "toAddr over a lifted cell passed");
        } finally {
          StableTable.RUNTIME.free(sp.id);
        }
      } finally {
        seg.close();
      }
    } finally {
      if (prevBounds == null) {
        System.clearProperty("ghcjvm.checkPrimBounds");
      } else {
        System.setProperty("ghcjvm.checkPrimBounds", prevBounds);
      }
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  // ---------------------------------------------------------- D-109/D-110/D-142

  private static void pointerLoadRefusals() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      // D-109: an unregistered nonzero word refuses even under allowUserFfi.
      NativeSegment seg = new NativeSegment(16);
      try {
        Addr base = seg.addr(0);
        base.writeInt64Off(0, 0x12345678L);
        boolean threw = false;
        try {
          base.readAddrOff(0);
        } catch (IllegalStateException e) {
          threw = e.getMessage() != null && e.getMessage().contains("unregistered");
        }
        check("d109-unregistered-refused", threw, "unregistered word decoded as pure");
      } finally {
        seg.close();
      }
      // D-110: checkPrimBounds alone does not switch ByteArray pointer
      // arrays to raw words; D-142: null stores refuse before the raw lane.
      String prevBounds = System.getProperty("ghcjvm.checkPrimBounds");
      System.clearProperty("ghcjvm.allowUserFfi");
      System.setProperty("ghcjvm.checkPrimBounds", "true");
      try {
        ByteArray carrier = new ByteArray(16, true);
        NativeSegment ptrSeg = new NativeSegment(16);
        try {
          ByteArrayPointerOps.writeAddrArray(carrier, 0, ptrSeg.addr(0));
          // Unregistered bytes may round-trip, but must never recover
          // native access, even when the matching segment is still live.
          Addr loaded = ByteArrayPointerOps.readAddrArray(carrier, 0);
          check("d110-bounds-only-inert",
              loaded.isInertWord() && loaded.token == ptrSeg.baseAddress()
                  && !loaded.eq(Addr.pure(loaded.token)),
              "unregistered pointer lost bits or acquired provenance");
          boolean threw = false;
          try {
            loaded.readInt8Off(0);
          } catch (IllegalStateException e) {
            threw = e.getMessage() != null && e.getMessage().contains("wrong-profile");
          }
          check("d110-bounds-only-strict", threw, "unregistered word allowed native access");
        } finally {
          ptrSeg.close();
        }
        boolean nullThrew = false;
        try {
          ByteArrayPointerOps.writeAddrArray(carrier, 0, null);
        } catch (IllegalStateException e) {
          nullThrew = e.getMessage() != null && e.getMessage().contains("null value");
        }
        check("d142-null-refused-bounds", nullThrew, "null store passed under checkPrimBounds");
      } finally {
        if (prevBounds == null) {
          System.clearProperty("ghcjvm.checkPrimBounds");
        } else {
          System.setProperty("ghcjvm.checkPrimBounds", prevBounds);
        }
      }
      boolean nullThrewFfi = false;
      try {
        ByteArray carrier = new ByteArray(16, true);
        ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, null);
      } catch (IllegalStateException e) {
        nullThrewFfi = e.getMessage() != null && e.getMessage().contains("null value");
      }
      check("d142-null-refused-ffi", nullThrewFfi, "null store passed under allowUserFfi");
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-111/D-133/D-134/D-137/D-140

  private static void stablePtrCellsStrict() {
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    String prevBounds = System.getProperty("ghcjvm.checkPrimBounds");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    System.setProperty("ghcjvm.checkPrimBounds", "true");
    try {
      NativeSegment seg = new NativeSegment(32);
      try {
        Addr base = seg.addr(0);
        // D-137: a missing lifted cell refuses instead of decoding a word.
        boolean missingThrew = false;
        try {
          StablePtrCells.indexStablePtrOffAddr(base, 0);
        } catch (IllegalStateException e) {
          missingThrew = e.getMessage() != null && e.getMessage().contains("unregistered");
        }
        check("d137-missing-refused", missingThrew, "missing cell decoded as a word");
        // D-140: an Addr value is not a StablePtr carrier on any profile.
        boolean addrThrew = false;
        try {
          StablePtrCells.writeStablePtrOffAddr(base, 0, base);
        } catch (IllegalStateException e) {
          addrThrew = e.getMessage() != null && e.getMessage().contains("REFUSED");
        }
        check("d140-addr-value-refused", addrThrew, "Addr stored through a StablePtr store");
        StableTable.StablePtr sp1 = StableTable.RUNTIME.mkPtr("tier2-sp1");
        StableTable.StablePtr sp2 = StableTable.RUNTIME.mkPtr("tier2-sp2");
        try {
          StablePtrCells.writeStablePtrOffAddr(base, 0, sp1);
          // D-134: a partially overlapping store refuses; the neighbor stays.
          boolean overlapThrew = false;
          try {
            StablePtrCells.writeWord8OffAddrAsStablePtr(base, 4, sp2);
          } catch (IllegalStateException e) {
            overlapThrew = e.getMessage() != null && e.getMessage().contains("REFUSED");
          }
          check("d134-partial-overlap-refused", overlapThrew, "partial overlap dropped the neighbor");
          check("d134-neighbor-kept", StablePtrCells.indexStablePtrOffAddr(base, 0) == sp1,
              "neighbor cell lost");
          // D-133: with both flags set the raw-word lane still applies for
          // StablePtr arrays (allowUserFfi traffic preserved); the strict
          // single-flag shape is covered in pointerLoadRefusals.
          ByteArray arr = new ByteArray(16, true);
          StablePtrCells.writeStablePtrArray(arr, 0, sp1);
          Object back = StablePtrCells.indexStablePtrArray(arr, 0);
          check("d133-ffi-raw-roundtrip", back instanceof Addr || back == sp1,
              "unexpected roundtrip: " + back);
          // D-111: a stale (freed) carrier refuses instead of decoding raw.
          StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr("tier2-stale");
          StablePtrCells.writeStablePtrOffAddr(base, 1, stale);
          StableTable.RUNTIME.free(stale.id);
          boolean staleThrew = false;
          try {
            StablePtrCells.readStablePtrOffAddr(base, 1);
          } catch (IllegalStateException e) {
            staleThrew = e.getMessage() != null && e.getMessage().contains("stale");
          }
          check("d111-stale-refused", staleThrew, "freed carrier decoded as an address");
        } finally {
          StableTable.RUNTIME.free(sp1.id);
          StableTable.RUNTIME.free(sp2.id);
        }
      } finally {
        seg.close();
      }
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
      if (prevBounds == null) {
        System.clearProperty("ghcjvm.checkPrimBounds");
      } else {
        System.setProperty("ghcjvm.checkPrimBounds", prevBounds);
      }
    }
  }

  // ---------------------------------------------------------- D-112

  private static void allocationChargeAtomic() {
    // D-112: concurrent charges linearize through getAndAdd (single-threaded
    // shape probe; the race itself is closed by construction).
    Fiber f = new Fiber(100, 64, false);
    long before = f.allocCounter.get();
    AllocationCounterOps.chargeCurrent(f, 100L);
    check("d112-charge-subtracts", f.allocCounter.get() == before - 100L,
        "counter=" + f.allocCounter.get());
  }

  // ---------------------------------------------------------- D-113/D-135

  private static void addrArithmeticRefusals() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      NativeSegment seg = new NativeSegment(32);
      try {
        Addr a = seg.addr(8);
        Addr b = seg.addr(0);
        check("d113-same-owner", Addr.minusCarrier(a, b) == 8L, "same-owner minus broke");
        // D-113: unknown carriers refuse instead of contributing zero.
        expectRefused("d113-unknown-refused", () -> Addr.minusCarrier("not-an-addr", b));
        expectRefused("d113-unknown-right-refused", () -> Addr.minusCarrier(a, 42L));
        // D-135: a nonzero unrelated pure token still refuses. nullPtr
        // (pure token 0) subtracts as the signed absolute word.
        expectRefused("d135-cross-profile-refused", () -> a.minus(Addr.pure(1L)));
        long d135Word = a.wordBits();
        check("d135-live-minus-null", a.minus(Addr.nullAddr()) == d135Word,
            "native-null=" + a.minus(Addr.nullAddr()));
        check("d135-null-minus-live", Addr.nullAddr().minus(a) == -d135Word,
            "null-native=" + Addr.nullAddr().minus(a));
      } finally {
        seg.close();
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-122

  private static void byteArrayZeroLengthBounds() {
    String prev = System.getProperty("ghcjvm.checkPrimBounds");
    System.setProperty("ghcjvm.checkPrimBounds", "true");
    try {
      ByteArray ba = new ByteArray(16, true);
      ByteArray other = new ByteArray(16, true);
      boolean negThrew = false;
      try {
        ByteArrayOps.set(ba, -1, 0, 0);
      } catch (IndexOutOfBoundsException e) {
        negThrew = true;
      }
      check("d122-set-negative-refused", negThrew, "negative offset zero-length set passed");
      boolean pastEndThrew = false;
      try {
        ByteArrayOps.copy(ba, 0, other, 17, 0);
      } catch (IndexOutOfBoundsException e) {
        pastEndThrew = true;
      }
      check("d122-copy-past-end-refused", pastEndThrew, "past-end zero-length copy passed");
      boolean cmpThrew = false;
      try {
        ByteArrayOps.compare(ba, 20, other, 0, 0);
      } catch (IndexOutOfBoundsException e) {
        cmpThrew = true;
      }
      check("d122-compare-past-end-refused", cmpThrew, "past-end zero-length compare passed");
      // End-exact zero-length ranges are still accepted.
      ByteArrayOps.set(ba, 16, 0, 0);
      ByteArrayOps.copy(ba, 16, other, 16, 0);
      check("d122-end-exact-ok", ByteArrayOps.compare(ba, 16, other, 16, 0) == 0L,
          "end-exact refused");
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.checkPrimBounds");
      } else {
        System.setProperty("ghcjvm.checkPrimBounds", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-126/D-127

  private static void strerrorLaneLifecycle() {
    // D-126/D-127: scheduler-owned strerror waiters detach on shutdown and
    // hold an idle foreign wait while linked.
    Scheduler s = new Scheduler(1);
    Done code = new Done();
    Fiber root = s.newRoot(0, 100, s.configuredStackLimit(), false, code.info(0), false);
    Fiber waiter = new Fiber(100, 64, false);
    waiter.scheduler = s;
    waiter.capId = 0;
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.NIO, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, waiter, 0L);
    NativeSegment taskSeg = new NativeSegment(64);
    StrerrorOps.StrerrorTask task = new StrerrorOps.StrerrorTask(
        BoundTask.OwnerKind.BOUND, waiter, edge, 0, taskSeg, 0L, 64L);
    StrerrorOps.Waiter record = new StrerrorOps.Waiter(task, waiter, task.edge);
    synchronized (RtsLock.LOCK) {
      StrerrorOps.LANE.waiters.add(record);
    }
    try {
      check("d127-pending-for", StrerrorOps.hasPendingFor(s), "linked waiter not pending");
      root.state = FiberState.RUNNING;
      check("d127-holds-foreign-wait", Main.waitForeignRoot(s, root), "idle root not held");
      StrerrorOps.detachScheduler(s);
      check("d126-detach", !StrerrorOps.hasPendingFor(s), "shutdown detach kept the waiter");
    } finally {
      synchronized (RtsLock.LOCK) {
        StrerrorOps.LANE.waiters.remove(record);
      }
      taskSeg.close();
      synchronized (RtsLock.LOCK) {
        root.state = FiberState.DONE;
      }
    }
  }

  // ---------------------------------------------------------- D-128

  private static void stmStackFaultCleared() {
    // D-128: a catchSTM handler that caught an overflow clears the fault so
    // the handler transaction is scheduled.
    Done code = new Done();
    Thunk handler = new Thunk(Info.thunk(code, 0, "tier2-stm-handler"));
    Fiber f = new Fiber(100, 256, false);
    f.fault("stack limit exceeded: tier2 stm probe");
    int st = StmCatchOps.enterHandler(f, handler, new HsException(HsException.USER, "x"));
    check("d128-enter-clears",
        (st == Abi.ENTER || st == Abi.CONTINUE) && f.faultMessage() == null,
        "status=" + st + " fault=" + f.faultMessage());
  }

  // ---------------------------------------------------------- D-129/D-130/D-131

  private static void ffiLabelRows() {
    // D-129: lockFile records an in-process lock (mkFD regular-file branch).
    PosixFdTable.resetLocksForTest();
    try {
      long rc =
          ((Number) MallocOps.invokeForeign("lockFile", "int64->int32", new Object[] {3L}))
              .longValue();
      check("d129-lockfile-tracks", rc == 0L, "lockFile rc=" + rc);
      long un =
          ((Number) MallocOps.invokeForeign("unlockFile", "int64->int32", new Object[] {3L}))
              .longValue();
      check("d129-unlockfile-tracks", un == 0L, "unlockFile rc=" + un);
    } finally {
      PosixFdTable.resetLocksForTest();
    }
    // D-130: st_mtime validates the stat carrier like statSize/statMode.
    expectRefused("d130-pure-refused", () -> PosixTermOps.statMtime(Addr.pure(8L)));
    NativeSegment seg = new NativeSegment(8);
    try {
      expectRefused("d130-short-refused", () -> PosixTermOps.statMtime(seg.addr(0)));
    } finally {
      seg.close();
    }
    // D-131: an unresolved label refuses; there is no null shortcut.
    boolean zdThrew = false;
    try {
      MallocOps.resolveLabel("zdAbsentTier2ProbeXyzzy");
    } catch (IllegalStateException e) {
      zdThrew = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("d131-zd-refused", zdThrew, "unresolved label did not refuse");
  }

  // ---------------------------------------------------------- Finding 1 (D-069/D-083)

  private static void libcHeapFree() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      NativeSegment ext = NativeSegment.borrowExternal(
          java.lang.foreign.MemorySegment.ofAddress(0x10000L));
      check("f1-external-not-libc", !ext.isLibcHeapBorrow() && ext.isNativeTouched(),
          "borrowExternal flags");
      expectRefused("f1-external-still-refused", () -> MallocOps.free(ext.addr(0)));
      NativeSegment libc = NativeSegment.borrowLibcHeap(
          java.lang.foreign.MemorySegment.ofAddress(0x20000L).reinterpret(8));
      check("f1-libc-flag", libc.isLibcHeapBorrow() && libc.isNativeTouched(), "libc flags");
      Object out = MallocOps.invokeForeign("malloc", "word64->addr", new Object[] {8L});
      if (out instanceof Addr a && a.owner instanceof NativeSegment seg) {
        check("f1-malloc-libc", seg.isLibcHeapBorrow(), "malloc must be libc borrow");
        MallocOps.free(a);
        check("f1-malloc-free", seg.isClosed(), "malloc free must close");
        MallocOps.free(a);
        check("f1-malloc-double-noop", true, "");
      } else {
        check("f1-malloc-addr", false, "malloc did not return native Addr: " + out);
      }
      // D-124: freeing a libc-heap borrow while a NativeOpLease is active
      // refuses instead of freeing under the lease; the segment stays open
      // and frees normally once the lease releases.
      Object out2 = MallocOps.invokeForeign("malloc", "word64->addr", new Object[] {32L});
      if (out2 instanceof Addr a2 && a2.owner instanceof NativeSegment seg2) {
        NativeOpLease lease = NativeOpLease.acquireSpan(a2, 32L);
        boolean leaseThrew = false;
        try {
          MallocOps.free(a2);
        } catch (IllegalStateException e) {
          leaseThrew = e.getMessage() != null && e.getMessage().contains("NativeOpLease");
        } finally {
          lease.release();
        }
        check("d124-lease-refused", leaseThrew, "free under an active lease did not refuse");
        check("d124-lease-still-open", !seg2.isClosed(), "refused free closed the segment");
        MallocOps.free(a2);
        check("d124-lease-free-after-release", seg2.isClosed(), "free after release did not close");
      } else {
        check("d124-lease-addr", false, "malloc did not return native Addr: " + out2);
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-127 (realpath caller buffer)

  private static void realpathCallerBuffer() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    NativeSegment pathSeg = new NativeSegment(8);
    NativeSegment bufSeg = new NativeSegment(4096);
    try {
      pathSeg.setByte(0, (byte) '/');
      pathSeg.setByte(1, (byte) 0);
      Addr pathAddr = pathSeg.addr(0);
      Addr bufAddr = bufSeg.addr(0);
      // Non-null caller buffer: C returns the buffer itself, so the
      // result must share the caller's segment — never a fresh
      // libc-heap borrow (which a later free would route at caller
      // storage).
      Object out =
          MallocOps.invokeForeign(
              "realpath", "addr,addr->addr", new Object[] {pathAddr, bufAddr});
      check("d127-realpath-shares-buffer",
          out instanceof Addr a && a.owner == bufSeg, "realpath result: " + out);
      check("d127-realpath-no-libc-borrow",
          !(out instanceof Addr a2
              && a2.owner instanceof NativeSegment s2
              && s2.isLibcHeapBorrow()),
          "realpath result: " + out);
      // NULL buffer: fresh libc heap, owned and freeable as before.
      Object heap =
          MallocOps.invokeForeign(
              "realpath", "addr,addr->addr", new Object[] {pathAddr, Addr.nullAddr()});
      check("d127-realpath-null-is-libc",
          heap instanceof Addr ha
              && ha.owner instanceof NativeSegment hs
              && hs.isLibcHeapBorrow(),
          "realpath null-buffer result: " + heap);
      if (heap instanceof Addr ha2 && ha2.owner instanceof NativeSegment heapSeg) {
        MallocOps.free(ha2);
        check("d127-realpath-null-free", heapSeg.isClosed(),
            "libc realpath result did not free");
      }
    } finally {
      pathSeg.close();
      bufSeg.close();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-134 (unpinned Addr arrays)

  private static void unpinnedAddrArrayFfi() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      // newByteArray# is unpinned: under allowUserFfi the write/read/index
      // lane serves raw 64-bit words instead of refusing on the unpinned
      // contents.
      ByteArray carrier = new ByteArray(16);
      check("d134-unpinned-fresh", !carrier.isPinned(), "fresh ByteArray reads pinned");
      ByteArrayPointerOps.writeAddrArray(carrier, 0, Addr.pure(0x12345678L));
      Addr back = ByteArrayPointerOps.readAddrArray(carrier, 0);
      check("d134-unpinned-read",
          back.profile() == Addr.Profile.PURE && back.token == 0x12345678L,
          "read back: " + back.profile() + "/" + back.token);
      Addr at = ByteArrayPointerOps.indexAddrArray(carrier, 0);
      check("d134-unpinned-index",
          at.profile() == Addr.Profile.PURE && at.token == 0x12345678L,
          "indexed: " + at.profile() + "/" + at.token);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- Finding 2 (D-109/D-137)

  private static void cWrittenAddrCells() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      NativeSegment seg = new NativeSegment(16);
      try {
        Addr base = seg.addr(0);
        base.writeInt64Off(0, 0x12345678L);
        boolean threw = false;
        try {
          base.readAddrOff(0);
        } catch (IllegalStateException e) {
          threw = e.getMessage() != null && e.getMessage().contains("unregistered");
        }
        check("f2-untouched-refused", threw, "untouched word decoded");
        seg.markNativeTouched();
        Addr got = base.readAddrOff(0);
        check("f2-touched-native", got != null && got.profile() == Addr.Profile.NATIVE,
            "touched must decode NATIVE, got " + got);
      } finally {
        seg.close();
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- Finding 3 (D-109/D-111/D-137)

  private static void cWrittenStableCells() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      NativeSegment seg = new NativeSegment(32);
      try {
        Addr base = seg.addr(0);
        boolean threw = false;
        try {
          StablePtrCells.indexStablePtrOffAddr(base, 0);
        } catch (IllegalStateException e) {
          threw = e.getMessage() != null && e.getMessage().contains("unregistered");
        }
        check("f3-untouched-refused", threw, "untouched lifted decoded");
        StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr("f3-key");
        try {
          seg.markNativeTouched();
          seg.setLong(0, sp.id);
          Object back = StablePtrCells.indexStablePtrOffAddr(base, 0);
          check("f3-touched-resolves", back == sp, "touched must resolve sp, got " + back);
          StableTable.StablePtr sp1 = StableTable.RUNTIME.mkPtr("f3-sp1");
          StableTable.StablePtr sp2 = StableTable.RUNTIME.mkPtr("f3-sp2");
          try {
            StablePtrCells.writeStablePtrOffAddr(base, 1, sp1);
            seg.setLong(8, sp2.id);
            Object cur = StablePtrCells.readStablePtrOffAddr(base, 1);
            check("f3-overwrite-resolves-new", cur == sp2, "C overwrite must return sp2");
          } finally {
            StableTable.RUNTIME.free(sp1.id);
            StableTable.RUNTIME.free(sp2.id);
          }
        } finally {
          StableTable.RUNTIME.free(sp.id);
        }
      } finally {
        seg.close();
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- Finding 4 (D-129)

  private static void fileLockTracking() {
    PosixFdTable.resetLocksForTest();
    try {
      check("f4-lock-shared", PosixFdTable.lockFile(10, 7L, 9L, 0) == 0, "shared lock");
      check("f4-lock-shared2", PosixFdTable.lockFile(11, 7L, 9L, 0) == 0, "second shared");
      check("f4-lock-excl-conflict", PosixFdTable.lockFile(12, 7L, 9L, 1) == -1, "excl conflict");
      check("f4-unlock", PosixFdTable.unlockFile(10) == 0, "unlock 10");
      check("f4-unlock-again", PosixFdTable.unlockFile(10) == 1, "second unlock is 1");
      check("f4-excl-still", PosixFdTable.lockFile(12, 7L, 9L, 1) == -1, "still conflicts");
      check("f4-unlock11", PosixFdTable.unlockFile(11) == 0, "unlock 11");
      check("f4-excl-now", PosixFdTable.lockFile(12, 7L, 9L, 1) == 0, "excl after release");
      check("f4-unlock12", PosixFdTable.unlockFile(12) == 0, "unlock 12");
      // D-141: repeating an exclusive lock on the same (dev, ino) and fd
      // refuses (GHC rts/FileLock.c); a shared repeat stays idempotent.
      check("d141-excl-first", PosixFdTable.lockFile(20, 100L, 200L, 1) == 0, "first excl");
      check("d141-excl-repeat-same-fd", PosixFdTable.lockFile(20, 100L, 200L, 1) == -1,
          "excl repeat on the same fd passed");
      check("d141-shared-first", PosixFdTable.lockFile(21, 101L, 201L, 0) == 0, "first shared");
      check("d141-shared-repeat-same-fd", PosixFdTable.lockFile(21, 101L, 201L, 0) == 0,
          "shared repeat on the same fd refused");
    } finally {
      PosixFdTable.resetLocksForTest();
    }
  }

  // ---------------------------------------------------------- Finding 5 (D-102)

  private static final class ExitRequest extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.EXIT_REQUEST;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "f5-exit", 0, 0, 0, 0);
    }
  }

  private static void terminalNoRewrite() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Scheduler s = new Scheduler(1);
      ExitRequest code = new ExitRequest();
      Fiber f = new Fiber(100, 256, false);
      f.scheduler = s;
      f.capId = 0;
      f.next = code.info(0);
      int rc = Dispatcher.run(f);
      check("f5-exit-request", rc == Abi.EXIT_REQUEST, "rc=" + rc);
      Fault fault = new Fault();
      Fiber g = new Fiber(100, 256, false);
      g.scheduler = s;
      g.capId = 0;
      g.next = fault.info(0);
      int frc = Dispatcher.run(g);
      check("f5-fault", frc == Abi.FAULT, "rc=" + frc);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- Finding 6 (D-099)

  private static void weakBatchPrevalidation() {
    Addr rel = LibdwDisabled.poolReleaseAddress();
    Weak.CFinalizer good = new Weak.CFinalizer(rel, Addr.nullAddr(), 0L, Addr.nullAddr());
    Weak.CFinalizer bad = new Weak.CFinalizer(rel, Addr.nullAddr(), 1L, Addr.nullAddr());
    NativeSegment seg = new NativeSegment(16);
    Weak.CFinalizer unknown =
        new Weak.CFinalizer(seg.addr(0), Addr.nullAddr(), 0L, Addr.nullAddr());
    seg.close();
    boolean threw = false;
    try {
      Weak.validateCFinalizers(java.util.List.of(good, bad));
    } catch (IllegalStateException e) {
      threw = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("f6-batch-throws", threw, "mixed batch passed");
    boolean threw2 = false;
    try {
      Weak.validateCFinalizers(java.util.List.of(good, unknown));
    } catch (IllegalStateException e) {
      threw2 = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("f6-batch-unknown-throws", threw2, "unknown batch passed");
  }

  // ---------------------------------------------------------- Finding 8 (D-135)

  private static void crossOwnerMinus() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      NativeSegment seg = new NativeSegment(32);
      try {
        Addr p = seg.addr(0);
        long base = seg.baseAddress();
        Addr q = NativeSegment.borrowExternal(
                java.lang.foreign.MemorySegment.ofAddress(base + 8).reinterpret(16))
            .addr(0);
        check("f8-borrow-minus", q.minus(p) == 8L, "q-p=" + q.minus(p));
        // D-136: an interior borrowExternal pointer also subtracts against
        // its enclosing bounded segment in the other direction.
        check("d136-bounded-minus-external", p.minus(q) == -8L, "p-q=" + p.minus(q));
        // D-136: two distinct unrelated borrowExternal segments name no
        // bounded span, so they refuse instead of subtracting across the
        // artificial Long.MAX_VALUE borrow span.
        Addr e1 = NativeSegment.borrowExternal(
                java.lang.foreign.MemorySegment.ofAddress(0x100000L).reinterpret(16))
            .addr(0);
        Addr e2 = NativeSegment.borrowExternal(
                java.lang.foreign.MemorySegment.ofAddress(0x200000L).reinterpret(16))
            .addr(0);
        expectRefused("d136-unrelated-external-refused", () -> e1.minus(e2));
        expectRefused("f8-cross-profile", () -> p.minus(Addr.pure(1L)));
        long f8Word = p.wordBits();
        check("f8-live-minus-null", p.minus(Addr.nullAddr()) == f8Word,
            "native-null=" + p.minus(Addr.nullAddr()));
        check("f8-null-minus-live", Addr.nullAddr().minus(p) == -f8Word,
            "null-native=" + Addr.nullAddr().minus(p));
      } finally {
        seg.close();
      }
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- Finding 10 (OPT-14)

  private static void heapInfoConcurrent() throws Exception {
    Done code = new Done();
    Info info = Info.thunk(code, 0, "f10-conc");
    NativeSegment s1 = new NativeSegment(16);
    NativeSegment s2 = new NativeSegment(16);
    try {
      info.attachHeapInfoLazy(
          () -> new Info.HeapInfo(s1.addr(0), s2.addr(0), 1, 0, 0, 1, new int[] {0}));
      int threads = 8;
      java.util.concurrent.ExecutorService pool =
          java.util.concurrent.Executors.newFixedThreadPool(threads);
      try {
        java.util.List<java.util.concurrent.Future<Info.HeapInfo>> futs = new java.util.ArrayList<>();
        for (int i = 0; i < threads; i++) {
          futs.add(pool.submit(info::heapInfo));
        }
        Info.HeapInfo first = null;
        boolean allNonNull = true;
        for (java.util.concurrent.Future<Info.HeapInfo> f : futs) {
          Info.HeapInfo h = f.get(30, java.util.concurrent.TimeUnit.SECONDS);
          if (h == null) {
            allNonNull = false;
          } else if (first == null) {
            first = h;
          } else if (first != h) {
            allNonNull = false;
          }
        }
        check("f10-concurrent-nonnull", allNonNull && first != null, "concurrent heapInfo");
      } finally {
        pool.shutdownNow();
      }
    } finally {
      s1.close();
      s2.close();
    }
  }

  // ---------------------------------------------------------- Finding 12 (OPT-14)

  private static void linkerStructuredKeys() throws Exception {
    Map<String, Object> idNul = tier2BindingId("u", "M", "a\u0000b");
    Map<String, Object> idPlain = tier2BindingId("u", "M", "a");
    Map<String, Object> bNul = new HashMap<>();
    bNul.put("id", idNul);
    bNul.put("refs", List.of());
    bNul.put("kind", "function");
    Map<String, Object> bPlain = new HashMap<>();
    bPlain.put("id", idPlain);
    bPlain.put("refs", List.of());
    bPlain.put("kind", "function");
    Map<String, Object> manifest = new HashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 3);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", "u");
    manifest.put("module", "M");
    manifest.put("bindings", List.of(bNul, bPlain));
    manifest.put("constructors", List.of());
    Map<String, byte[]> files = new HashMap<>();
    files.put("M.link.json", Json.render(manifest).getBytes(StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    check("f12-nul-distinct", linker.hasBinding("M", "a\u0000b") && linker.hasBinding("M", "a"),
        "NUL key collision");
    check("f12-nul-miss", !linker.hasBinding("M", "a\u0000"), "phantom NUL binding");
  }

  // ---------------------------------------------------------- Finding 15 (D-141)

  private static void staticCopyZeroNoNul() {
    byte[] payload = new byte[] {'h', 'i'};
    Addr src = Addr.staticBytes(payload);
    Addr endExact = src.plus(3);
    ByteArray dst = new ByteArray(8, true);
    dst.writeInt8(0, (byte) 0x5A);
    ByteArrayAddrCopyOps.fromAddr(endExact, dst, 0, 0);
    long kept = dst.readInt8(0);
    check("f15-zero-no-nul", kept == 0x5AL, "dst byte=" + kept);
    boolean threw = false;
    try {
      ByteArrayAddrCopyOps.fromAddr(endExact, dst, 9, 0);
    } catch (IndexOutOfBoundsException e) {
      threw = true;
    }
    check("f15-zero-past-end", threw, "past-end zero copy passed");
  }

  // ---------------------------------------------------------- D-125 (fresh pinned downcall owner)

  /**
   * D-125: a fresh pinned {@code ByteArray} has no canonical native owner
   * until the contents path runs, yet a C downcall through the pinned view
   * may write pointer cells there. The downcall must arm the sticky mark,
   * so a later {@code contentsAddr().readAddrOff(0)} decodes the C-written
   * word instead of refusing it as an unregistered cell.
   */
  private static void freshPinnedDowncallOwner() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    NativeSegment target = new NativeSegment(16);
    NativeSegment cell = new NativeSegment(8);
    try {
      ByteArray dest = ByteArrayOps.newPinnedByteArray(16);
      check("d125-fresh-no-owner", dest.nativeSegment() == null,
          "fresh pinned array already has an owner");
      cell.setLong(0, target.baseAddress());
      MallocOps.invokeForeign("memcpy", "addr,addr,word->addr",
          new Object[] {dest, cell.addr(0), 8L});
      Addr base = ByteArrayOps.mutableByteArrayContents(dest);
      Addr got = base.readAddrOff(0);
      check("d125-cwritten-native", got != null && got.profile() == Addr.Profile.NATIVE,
          "C-written cell did not decode NATIVE, got " + got);
    } finally {
      cell.close();
      target.close();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-128 (fresh census replaces stale retention)

  /**
   * D-128: a blocked fiber retained via a {@code StablePtr} (holding its
   * {@code ThreadId}, the H3 typed holder edge) stays parked across idle
   * service; once the {@code StablePtr} is freed externally (without
   * stepping any fiber), the next idle service must replace the stale
   * retention set with the fresh census and deliver {@code
   * BlockedIndefinitelyOnMVar} instead of parking forever.
   */
  private static void idleCensusReplacesStaleRetention() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    StableTable.StablePtr sp = null;
    try {
      s.attachProgram(new Linker(Map.of()));
      s.bindCarrier(0);
      try {
        Fiber blocked = s.newFiber(0);
        blocked.next = ContinueResume.frame();
        MVar mvar = new MVar(s.trace);
        int st = mvar.take(blocked);
        check("d128-park", st == Abi.BLOCK && blocked.state == FiberState.BLOCKED
            && blocked.blockedOn == mvar,
            "status=" + st + " state=" + blocked.state);
        sp = StableTable.RUNTIME.mkPtr(ThreadId.forFiber(blocked));
        boolean first = s.serviceIdleAllowUserFfi(blocked);
        check("d128-retained-stays-blocked", !first && blocked.state == FiberState.BLOCKED
            && blocked.raised == null,
            "first=" + first + " state=" + blocked.state + " raised=" + blocked.raised);
        StableTable.RUNTIME.free(sp.id);
        sp = null;
        boolean second = s.serviceIdleAllowUserFfi(blocked);
        boolean deadlocked = blocked.raised != null
            && HsException.USER.equals(blocked.raised.tag())
            && blocked.raised.payload() instanceof Con;
        check("d128-stale-replaced-deadlock", second && deadlocked,
            "second=" + second + " raised="
                + (blocked.raised == null ? null : blocked.raised.payload()));
      } finally {
        s.unbindCarrier(0);
      }
    } finally {
      if (sp != null) {
        try {
          StableTable.RUNTIME.free(sp.id);
        } catch (RuntimeException ignored) {
        }
      }
      Weak.resetForTest();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- D-129 (no-finalizer deaths are not runnable work)

  /**
   * D-129: a dying key with no Haskell action ({@code mkWeakNoFinalizer#})
   * spawns zero finalizer fibers, so idle service must continue to deadlock
   * processing and deliver {@code BlockedIndefinitelyOnMVar} to the
   * unretained blocked fiber instead of falsely reporting runnable work.
   */
  private static void idleNoFinalizerDeathStillDeadlocks() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    try {
      s.attachProgram(new Linker(Map.of()));
      s.bindCarrier(0);
      try {
        Fiber blocked = s.newFiber(0);
        blocked.next = ContinueResume.frame();
        MVar mvar = new MVar(s.trace);
        int st = mvar.take(blocked);
        check("d129-park", st == Abi.BLOCK && blocked.state == FiberState.BLOCKED
            && blocked.blockedOn == mvar,
            "status=" + st + " state=" + blocked.state);
        Info boxInfo = Info.constructor("D129.Box", 1, new byte[] {Abi.REP_REF});
        Con key = new Con.R1(boxInfo, "d129-key");
        Con val = new Con.R1(boxInfo, "d129-val");
        Fiber scratch = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        scratch.pushInfo(Stop.frame(0, 1));
        int mkSt = Weak.mkNoFinalizer(scratch, key, val);
        check("d129-mk", mkSt == Abi.RETURN && scratch.r[0] instanceof Weak,
            "status=" + mkSt + " r0=" + scratch.r[0]);
        scratch.r[0] = null;
        int before = s.fibersSnapshot().size();
        boolean idle = s.serviceIdleAllowUserFfi(blocked);
        boolean deadlocked = blocked.raised != null
            && HsException.USER.equals(blocked.raised.tag())
            && blocked.raised.payload() instanceof Con;
        int after = s.fibersSnapshot().size();
        check("d129-no-finalizer-deadlocks", idle && deadlocked && after == before,
            "idle=" + idle + " raised="
                + (blocked.raised == null ? null : blocked.raised.payload())
                + " fibers=" + before + "->" + after);
      } finally {
        s.unbindCarrier(0);
      }
    } finally {
      Weak.resetForTest();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }
}
