// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Frame-wire triad for {@code ccs-prof-frame-wire} (INV-QUAL-007).
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in
 * {@link CostCentreStack}.
 *
 * <p>Where Slices 1-7 pin the CCS algebra, the entry/exit gates, and the
 * async/STM unwinds, this check pins the remaining synchronous
 * frame-boundary contract that real compiled {@code -prof} code exercises
 * on every thunk force: a real {@link Thunk} claimed on a fiber runs its
 * body above a real {@link ThunkUpdate} frame, the body pushes its own
 * {@link CostCentreStack.SetCcsFrame} exactly like codegen-emitted
 * {@code pushCcs} entries do, and both the normal return and the
 * exceptional unwind restore the enclosing CCS instead of clobbering it.
 * The same cycle is pinned through the bounded direct-force bounces
 * ({@link Thunk#forceDirect} and {@link Thunk#forceForApplyDirect}), whose
 * disturbed-stack contract leaves the body frames for the dispatcher to
 * complete.
 *
 * <p>Positive (+): slow enter/return and enter/raise cycles through a real
 * update frame; direct-bounce return/raise (or the honest decline when the
 * direct grant is unavailable); apply-bounce raise plus the synchronous
 * Pap/Con fast paths; nested update frames; per-centre and per-path live
 * attribution; the raise-site snapshot surviving the unwind that restores
 * the carrier.
 *
 * <p>Negative (-): profiling OFF leaves every seam inert; deep
 * self-recursive push chains compress to one key with bounded maps and no
 * {@code StackOverflowError}; tiny fibers refuse pushes with a
 * {@code STACK_OVERFLOW} raise instead of crashing; allocation-only floods
 * past the centre budget stay bounded while hot keys still update; null /
 * corrupt / truncated inputs fail closed.
 *
 * <p>Regression: the exact fixed defect — the flat alloc lane
 * ({@link ProfReportEmitter#noteAlloc}) admitted unbounded new keys past
 * {@link ProfReportEmitter#MAX_LIVE_CENTRES} while every sibling writer
 * refused them — plus the pinned enclosing-CCS contract (never clobbered
 * to empty or to a CAF centre) and the neighboring Slice-1 surfaces.
 */
public final class CcsProfFrameWireCheck {
  private CcsProfFrameWireCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + why);
    } else {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private static void check(String why, boolean ok, Throwable t) {
    checks++;
    if (ok) {
      System.out.println("ok " + why);
    } else {
      failures++;
      System.out.println("FAIL " + why + " :: " + t);
    }
  }

  /** Checking fiber: direct-force gates stay closed, slow paths run. */
  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  /** Production-shaped fiber: direct-force gates may open. */
  private static Fiber fastFiber(int limit) {
    return new Fiber(Abi.DEFAULT_FUEL, limit, false);
  }

  private static void armProfXc() {
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
  }

  private static final CostCentreStack.CostCentre CC_MAIN =
      CostCentreStack.CostCentre.intern("FwMain", "main");
  private static final CostCentreStack.CostCentre CC_WORKER =
      CostCentreStack.CostCentre.intern("FwLib", "worker");
  private static final CostCentreStack.CostCentre CC_INNER =
      CostCentreStack.CostCentre.intern("FwLib", "inner");
  private static final CostCentreStack.CostCentre CC_CAF =
      CostCentreStack.CostCentre.intern("FwLib", "CAF");

  /** Body exactly like a codegen {@code pushCcs} entry, then raising. */
  static final class RaiseBody extends Code {
    final CostCentreStack.CostCentre cc;

    RaiseBody(CostCentreStack.CostCentre cc) {
      this.cc = cc;
    }

    @Override
    public int run(int label, Fiber f) {
      if (!CostCentreStack.pushCcs(f, cc)) {
        if (f.raised != null) {
          return Abi.RAISE;
        }
      }
      return RaiseOps.raise(f, "fw-boom");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "fw-raise", 0, 0, 0, 0);
    }
  }

  /** Body exactly like a codegen {@code pushCcs} entry, then returning. */
  static final class RetBody extends Code {
    final CostCentreStack.CostCentre cc;
    final Object value;

    RetBody(CostCentreStack.CostCentre cc, Object value) {
      this.cc = cc;
      this.value = value;
    }

    @Override
    public int run(int label, Fiber f) {
      if (!CostCentreStack.pushCcs(f, cc)) {
        if (f.raised != null) {
          return Abi.RAISE;
        }
      }
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "fw-ret", 0, 0, 0, 0);
    }
  }

  /** Body returning a value with no push: a local (non-top-level) thunk. */
  static final class BareBody extends Code {
    final Object value;

    BareBody(Object value) {
      this.value = value;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "fw-bare", 0, 0, 0, 0);
    }
  }

  /** Outer body: pushes its centre, then forces the inner thunk slowly. */
  static final class OuterBody extends Code {
    final CostCentreStack.CostCentre cc;
    final Thunk inner;

    OuterBody(CostCentreStack.CostCentre cc, Thunk inner) {
      this.cc = cc;
      this.inner = inner;
    }

    @Override
    public int run(int label, Fiber f) {
      if (!CostCentreStack.pushCcs(f, cc)) {
        if (f.raised != null) {
          return Abi.RAISE;
        }
      }
      f.r[0] = inner;
      int st = inner.enter(f);
      if (st == Abi.CONTINUE) {
        return Abi.CONTINUE;
      }
      return st;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "fw-outer", 0, 0, 0, 0);
    }
  }

  /** Drain a synchronous unwind frame by frame down to {@code floor}. */
  private static int drainUnwind(Fiber f, int floor) {
    int st = Abi.RAISE;
    int guard = 0;
    while (st == Abi.RAISE && f.stackDepthRefs() > floor && guard++ < 100) {
      st = f.topInfo().code.unwind(f);
    }
    return st;
  }

  /**
   * Complete a return down to {@code floor}, mirroring the dispatcher:
   * collapse update frames, run the top frame otherwise.
   */
  private static int drainReturn(Fiber f, int floor) {
    int guard = 0;
    while (guard++ < 100) {
      if (f.stackDepthRefs() <= floor) {
        return Abi.DONE;
      }
      Info top = f.topInfo();
      if (top == null) {
        return Abi.DONE;
      }
      if (top == ThunkUpdate.frame()) {
        Object raw = f.popThunkUpdatee();
        f.dropTopSpecialIf(ThunkUpdate.frame());
        if (raw instanceof Thunk thunk) {
          thunk.publish(f.r[0]);
        }
        continue;
      }
      int st = top.code.run(0, f);
      if (st != Abi.RETURN) {
        return st;
      }
    }
    return Abi.FAULT;
  }

  private static ProfReportEmitter.ProfSample sampleOf(
      List<ProfReportEmitter.ProfSample> samples, String module, String centre) {
    for (ProfReportEmitter.ProfSample s : samples) {
      if (s.module().equals(module) && s.centre().equals(centre)) {
        return s;
      }
    }
    return null;
  }

  private static ProfReportEmitter.PathSample pathOf(
      List<ProfReportEmitter.PathSample> paths, String path) {
    for (ProfReportEmitter.PathSample p : paths) {
      if (p.path().equals(path)) {
        return p;
      }
    }
    return null;
  }

  // Positive (+): slow enter/return through a real update frame.
  private static void positiveThunkReturn() {
    armProfXc();
    try {
      Fiber f = fiber();
      check("ret setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
      int floor = f.stackDepthRefs();
      RetBody body = new RetBody(CC_WORKER, Integer.valueOf(42));
      Thunk t = new Thunk(Info.thunk(body, 0, "fw-ret"));
      f.r[0] = t;
      check("ret enter continues", t.enter(f) == Abi.CONTINUE);
      check("ret update on top", f.topInfo() == ThunkUpdate.frame());
      check("ret body returns", f.next.code.run(f.next.label, f) == Abi.RETURN);
      check("ret dispatch completes", drainReturn(f, floor) == Abi.DONE);
      check("ret stack balanced", f.stackDepthRefs() == floor);
      check("ret enclosing restored",
          "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("ret value published", Integer.valueOf(42).equals(t.payload()));
      var s = sampleOf(ProfReportEmitter.snapshotSamples(), "FwLib", "worker");
      check("ret worker ticked", s != null && s.ticks() >= 1 && s.entries() >= 1);
      var p = pathOf(ProfReportEmitter.snapshotPaths(), "FwLib.worker:FwMain.main");
      check("ret path pinned", p != null && p.ticks() >= 1);
      System.out.println("FRAME-WIRE ret-enclosing " + CostCentreStack.currentOf(f).ccsPath());
    } catch (Throwable t) {
      check("thunk return cycle", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): slow enter/raise through a real update frame.
  private static void positiveThunkRaise() {
    armProfXc();
    try {
      Fiber f = fiber();
      check("raise setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
      int floor = f.stackDepthRefs();
      RaiseBody body = new RaiseBody(CC_WORKER);
      Thunk t = new Thunk(Info.thunk(body, 0, "fw-raise"));
      f.r[0] = t;
      check("raise enter continues", t.enter(f) == Abi.CONTINUE);
      check("raise body raises", f.next.code.run(f.next.label, f) == Abi.RAISE);
      check("raise raised set", f.raised != null);
      check("raise unwind drains",
          drainUnwind(f, floor) == Abi.RAISE && f.stackDepthRefs() == floor);
      check("raise enclosing restored",
          "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("raise enclosing not empty", !CostCentreStack.currentOf(f).isEmpty());
      check("raise enclosing not caf", CostCentreStack.currentOf(f).head() != CC_CAF);
      check("raise site pinned",
          f.raised.raiseCcs() != null
              && "FwLib.worker:FwMain.main".equals(f.raised.raiseCcs().ccsPath()));
      var xc = ProfReportEmitter.xcTrace(f, f.raised);
      check("raise xc names worker",
          xc.isPresent() && xc.get().contains("FwLib.worker"));
      check("raise thunk published raise", t.stateAcquire() == Thunk.INDIRECTION);
      System.out.println("FRAME-WIRE raise-enclosing " + CostCentreStack.currentOf(f).ccsPath());
      System.out.println("FRAME-WIRE raise-site " + f.raised.raiseCcs().ccsPath());
    } catch (Throwable t) {
      check("thunk raise cycle", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): nested update frames unwind inside-out with the full path.
  private static void positiveNestedUpdates() {
    armProfXc();
    try {
      Fiber f = fiber();
      check("nested setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
      int floor = f.stackDepthRefs();
      RaiseBody innerBody = new RaiseBody(CC_INNER);
      Thunk inner = new Thunk(Info.thunk(innerBody, 0, "fw-inner"));
      OuterBody outerBody = new OuterBody(CC_WORKER, inner);
      Thunk outer = new Thunk(Info.thunk(outerBody, 0, "fw-outer"));
      f.r[0] = outer;
      check("nested outer enter continues", outer.enter(f) == Abi.CONTINUE);
      int st = f.next.code.run(f.next.label, f);
      check("nested outer runs inner", st == Abi.CONTINUE);
      check("nested inner body raises",
          f.next.code.run(f.next.label, f) == Abi.RAISE);
      check("nested unwind drains",
          drainUnwind(f, floor) == Abi.RAISE && f.stackDepthRefs() == floor);
      check("nested enclosing restored",
          "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("nested site names full path",
          f.raised.raiseCcs() != null
              && "FwLib.inner:FwLib.worker:FwMain.main"
                  .equals(f.raised.raiseCcs().ccsPath()));
      System.out.println("FRAME-WIRE nested-site " + f.raised.raiseCcs().ccsPath());
    } catch (Throwable t) {
      check("nested update cycle", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): direct-force bounce. With the direct grant the body runs
  // as a bounded leaf call and leaves its frames for the dispatcher, which
  // completes them; without it the call declines honestly with the thunk
  // in r[0] and the stack untouched. Both arms preserve the carrier.
  private static void positiveDirectBounce() {
    armProfXc();
    try {
      // Raise arm.
      {
        Fiber f = fastFiber(4096);
        check("direct setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
        int floor = f.stackDepthRefs();
        ProfileFrame.push(f, "fw-cont");
        int depth = f.stackDepthRefs();
        Info cont = f.topInfo();
        RaiseBody body = new RaiseBody(CC_WORKER);
        Thunk t = new Thunk(Info.thunk(body, 0, "fw-direct-raise"));
        f.r[0] = t;
        int st = Thunk.forceDirect(f, t, cont, depth);
        if (st == Abi.ENTER && f.r[0] == t) {
          check("direct raise declines honestly", f.raised == null);
          check("direct decline touches nothing",
              f.stackDepthRefs() == depth
                  && "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
          System.out.println("FRAME-WIRE direct-mode declined");
        } else {
          check("direct raise bounces", st == Abi.RAISE && f.raised != null);
          check("direct raise unwind drains",
              drainUnwind(f, floor) == Abi.RAISE && f.stackDepthRefs() == floor);
          check("direct raise enclosing restored",
              "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
          check("direct raise site pinned",
              f.raised != null
                  && f.raised.raiseCcs() != null
                  && "FwLib.worker:FwMain.main".equals(f.raised.raiseCcs().ccsPath()));
          System.out.println("FRAME-WIRE direct-mode direct");
        }
      }
      ProfReportEmitter.resetLiveCounters();
      // Return arm.
      {
        Fiber f = fastFiber(4096);
        check("direct ret setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
        int floor = f.stackDepthRefs();
        ProfileFrame.push(f, "fw-cont");
        int depth = f.stackDepthRefs();
        Info cont = f.topInfo();
        RetBody body = new RetBody(CC_WORKER, Integer.valueOf(7));
        Thunk t = new Thunk(Info.thunk(body, 0, "fw-direct-ret"));
        int st = Thunk.forceDirect(f, t, cont, depth);
        if (st == Abi.ENTER && f.r[0] == t) {
          check("direct ret declines honestly", f.raised == null);
          check("direct ret decline touches nothing",
              f.stackDepthRefs() == depth
                  && "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
        } else {
          check("direct ret bounces", st == Abi.RETURN);
          check("direct ret dispatch completes",
              drainReturn(f, floor) == Abi.DONE && f.stackDepthRefs() == floor);
          check("direct ret enclosing restored",
              "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
          check("direct ret value published", Integer.valueOf(7).equals(t.payload()));
        }
      }
    } catch (Throwable t) {
      check("direct bounce cycle", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): apply-bounce raise plus the synchronous Pap/Con fast paths.
  private static void positiveApplyBounce() {
    armProfXc();
    try {
      // Raise arm: pushing body, disturbed stack, dispatcher completes.
      {
        Fiber f = fastFiber(4096);
        check("apply setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
        int floor = f.stackDepthRefs();
        if (!f.reserve(0, 2)) {
          check("apply reserve", false);
          return;
        }
        f.pushR(new Object());
        f.pushInfo(ApplyFrame.ref());
        int depth = f.stackDepthRefs();
        Info top = f.topInfo();
        RaiseBody body = new RaiseBody(CC_WORKER);
        Thunk t = new Thunk(Info.thunk(body, 0, "fw-apply-raise"));
        f.r[0] = t;
        int st = Thunk.forceForApplyDirect(f, t, top, depth);
        if (st == Abi.ENTER && f.raised == null) {
          check("apply raise declines honestly", f.r[0] == t);
          check("apply decline touches nothing",
              f.stackDepthRefs() == depth
                  && "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
        } else {
          check("apply raise bounces", st == Abi.RAISE && f.raised != null);
          check("apply raise unwind drains",
              drainUnwind(f, floor) == Abi.RAISE && f.stackDepthRefs() == floor);
          check("apply raise enclosing restored",
              "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
          check("apply raise site pinned",
              f.raised != null
                  && f.raised.raiseCcs() != null
                  && "FwLib.worker:FwMain.main".equals(f.raised.raiseCcs().ccsPath()));
        }
      }
      ProfReportEmitter.resetLiveCounters();
      // Synchronous Pap arm: a non-pushing body evaluates cleanly to a
      // function value and attributes to the caller.
      {
        Fiber f = fastFiber(4096);
        check("apply pap setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
        int floor = f.stackDepthRefs();
        if (!f.reserve(0, 2)) {
          check("apply pap reserve", false);
          return;
        }
        f.pushR(new Object());
        f.pushInfo(ApplyFrame.ref());
        int depth = f.stackDepthRefs();
        Info top = f.topInfo();
        Info funInfo = Info.block(new RaiseBody(CC_WORKER), 0, Abi.FUNCTION, "fw-sync-fun", 1, 0, 1, 0);
        Pap pap = Pap.ofFunction(funInfo);
        BareBody body = new BareBody(pap);
        Thunk t = new Thunk(Info.thunk(body, 0, "fw-apply-pap"));
        f.r[0] = t;
        int st = Thunk.forceForApplyDirect(f, t, top, depth);
        if (st == Integer.MIN_VALUE) {
          check("apply pap sync", f.r[0] == pap);
          check("apply pap cont on top", f.topInfo() == top && f.stackDepthRefs() == depth);
          check("apply pap caller kept",
              "FwMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
          System.out.println("FRAME-WIRE apply-pap sync");
        } else {
          check("apply pap declines honestly",
              st == Abi.ENTER && f.r[0] == t && f.raised == null);
          System.out.println("FRAME-WIRE apply-pap declined");
        }
        check("apply pap floor kept", f.stackDepthRefs() >= floor);
      }
    } catch (Throwable t) {
      check("apply bounce cycle", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): allocation attribution lands on the head centre and path.
  private static void positiveAllocAttribution() {
    armProfXc();
    try {
      Fiber f = fiber();
      check("alloc setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
      check("alloc setup pushes worker", CostCentreStack.pushCcs(f, CC_WORKER));
      check("alloc attributes", CostCentreStack.noteAlloc(f, 100));
      var s = sampleOf(ProfReportEmitter.snapshotSamples(), "FwLib", "worker");
      check("alloc flat exact",
          s != null && s.ticks() >= 1 && s.allocBytes() >= 100 && s.entries() >= 1);
      var p = pathOf(ProfReportEmitter.snapshotPaths(), "FwLib.worker:FwMain.main");
      check("alloc path exact", p != null && p.allocBytes() >= 100);
      System.out.println("FRAME-WIRE alloc-flat "
          + (s == null ? "none" : s.ticks() + " " + s.allocBytes() + " " + s.entries()));
    } catch (Throwable t) {
      check("alloc attribution", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): profiling OFF leaves every frame-wire seam inert.
  private static void negativeGatesOff() {
    RtsSwitchPoints.resetForTests();
    try {
      check("profiling off by default", !RtsSwitchPoints.isProfilingEnabled());
      Fiber f = fiber();
      int refsBefore = f.stackDepthRefs();
      check("enterThunk off inert",
          !CostCentreStack.enterThunk(f, CostCentreStack.EMPTY.push(CC_MAIN)));
      check("pushCcs off inert", !CostCentreStack.pushCcs(f, CC_MAIN));
      check("noteAlloc off inert", !CostCentreStack.noteAlloc(f, 10));
      check("off touches no refs", f.stackDepthRefs() == refsBefore);
      check("off keeps carrier empty", CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("off keeps counters empty", ProfReportEmitter.snapshotSamples().isEmpty());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): deep stacks compress with bounded maps, never a Java crash.
  private static void negativeDeepBudget() {
    armProfXc();
    try {
      CostCentreStack.CostCentre self =
          CostCentreStack.CostCentre.intern("FwDeep", "loop");
      Fiber roomy = fastFiber(1 << 20);
      int pushed = 0;
      for (int i = 0; i < 3000; i++) {
        if (!CostCentreStack.pushCcs(roomy, self)) {
          break;
        }
        pushed++;
      }
      check("deep pushes all land", pushed == 3000);
      check("deep compresses to one section",
          "FwDeep.loop".equals(CostCentreStack.currentOf(roomy).compressedPath()));
      boolean recorded = pathOf(ProfReportEmitter.snapshotPaths(), "FwDeep.loop") != null;
      check("deep compressed key recorded", recorded);
      check("deep path map bounded",
          ProfReportEmitter.snapshotPaths().size() <= ProfReportEmitter.MAX_LIVE_PATHS);
      var xc = ProfReportEmitter.xcTrace(roomy, new HsException(HsException.USER, "x"));
      check("deep xc renders", xc.isPresent());
      System.out.println("FRAME-WIRE deep-pushed " + pushed);
    } catch (StackOverflowError | OutOfMemoryError e) {
      check("deep never overflows the JVM", false, e);
    } catch (Throwable t) {
      check("deep budget", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): a tiny fiber refuses with STACK_OVERFLOW, carrier coherent.
  private static void negativeTinyFiber() {
    armProfXc();
    try {
      Fiber f = fastFiber(64);
      check("tiny setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
      CostCentreStack.CostCentre self =
          CostCentreStack.CostCentre.intern("FwDeep", "loop");
      int pushed = 0;
      boolean refused = false;
      for (int i = 0; i < 100000; i++) {
        if (!CostCentreStack.pushCcs(f, self)) {
          refused = true;
          break;
        }
        pushed++;
      }
      check("tiny refuses past its limit", refused);
      check("tiny raises stack overflow",
          f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
      check("tiny carrier stays a CCS", CostCentreStack.currentOf(f) != null);
      System.out.println("FRAME-WIRE tiny-pushed " + pushed);
    } catch (StackOverflowError e) {
      check("tiny never overflows the JVM", false, e);
    } catch (Throwable t) {
      check("tiny fiber", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): corrupt residues and invalid handles fail closed loudly.
  private static void negativeCorruptHandles() {
    armProfXc();
    try {
      Fiber f = fiber();
      int refsBefore = f.stackDepthRefs();
      check("enterThunk null fiber", !CostCentreStack.enterThunk(null, CostCentreStack.EMPTY));
      check("enterThunk null ccs", !CostCentreStack.enterThunk(f, null));
      check("pushCcs null fiber", !CostCentreStack.pushCcs(null, CC_MAIN));
      check("pushCcs null cc", !CostCentreStack.pushCcs(f, null));
      check("noteAlloc null fiber", !CostCentreStack.noteAlloc(null, 8));
      check("noteAlloc non-positive", !CostCentreStack.noteAlloc(f, 0));
      check("invalid touches nothing", f.stackDepthRefs() == refsBefore);
      boolean threw = false;
      try {
        CostCentreStack.CostCentre.intern(null, "x");
      } catch (IllegalArgumentException e) {
        threw = true;
      }
      check("intern null module refused", threw);
      threw = false;
      try {
        CostCentreStack.CostCentre.intern("M", "");
      } catch (IllegalArgumentException e) {
        threw = true;
      }
      check("intern empty name refused", threw);
      // Corrupt SetCcsFrame residue faults instead of installing.
      Fiber g = fastFiber(4096);
      g.currentCcs = CostCentreStack.EMPTY;
      check("corrupt setup pushes", CostCentreStack.SetCcsFrame.push(g, CostCentreStack.EMPTY));
      g.rs[g.rsp - 2] = "bogus-residue";
      check("corrupt return faults",
          CostCentreStack.SetCcsFrame.frame().code.run(0, g) == Abi.FAULT);
      Fiber h = fastFiber(4096);
      h.currentCcs = CostCentreStack.EMPTY;
      check("corrupt unwind setup pushes",
          CostCentreStack.SetCcsFrame.push(h, CostCentreStack.EMPTY));
      h.rs[h.rsp - 2] = Integer.valueOf(1);
      check("corrupt unwind faults",
          CostCentreStack.SetCcsFrame.frame().code.unwind(h) == Abi.FAULT);
      // Truncated frame (Info with no saved stack) faults, never throws.
      Fiber k = fastFiber(4096);
      k.pushInfo(CostCentreStack.SetCcsFrame.frame());
      int st;
      try {
        st = CostCentreStack.SetCcsFrame.frame().code.run(0, k);
      } catch (RuntimeException e) {
        st = Abi.FAULT;
      }
      check("truncated return faults", st == Abi.FAULT);
    } catch (Throwable t) {
      check("corrupt handles", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: the flat alloc lane refuses new keys past the centre
  // budget while hot keys still update. Before the frame-wire fix,
  // noteAlloc admitted unbounded keys via a bare computeIfAbsent.
  private static void regressionAllocBudget() {
    armProfXc();
    try {
      // The hot key goes first so it deterministically survives the cap;
      // the flood must then refuse every further new key.
      CostCentreStack.CostCentre first =
          CostCentreStack.CostCentre.intern("FwBud0", "c");
      ProfReportEmitter.noteAlloc(first, 16);
      for (int i = 1; i < 5000; i++) {
        ProfReportEmitter.noteAlloc(
            CostCentreStack.CostCentre.intern("FwBud" + i, "c"), 16);
      }
      check("alloc-only flood stays bounded",
          ProfReportEmitter.snapshotSamples().size() <= ProfReportEmitter.MAX_LIVE_CENTRES);
      ProfReportEmitter.noteAlloc(first, 8);
      ProfReportEmitter.noteAlloc(first, 8);
      boolean grew = false;
      for (ProfReportEmitter.ProfSample s : ProfReportEmitter.snapshotSamples()) {
        if (s.module().equals("FwBud0") && s.centre().equals("c") && s.allocBytes() >= 32) {
          grew = true;
        }
      }
      check("alloc hot centre still updates", grew);
      // The path lane matches: floods stay bounded, hot paths update.
      for (int i = 0; i < 5000; i++) {
        ProfReportEmitter.notePathAlloc(
            CostCentreStack.EMPTY.push(
                CostCentreStack.CostCentre.intern("FwBudP" + i, "p")),
            16);
      }
      check("alloc path flood stays bounded",
          ProfReportEmitter.snapshotPaths().size() <= ProfReportEmitter.MAX_LIVE_PATHS);
      System.out.println("FRAME-WIRE alloc-centres "
          + ProfReportEmitter.snapshotSamples().size());
    } catch (Throwable t) {
      check("alloc budget regression", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: the exact pinned contract — a thunk update plus an
  // exception unwind preserves the enclosing CCS instead of clobbering
  // it to empty or to a CAF centre.
  private static void regressionEnclosingNotClobbered() {
    armProfXc();
    try {
      Fiber f = fiber();
      check("regression setup pushes main", CostCentreStack.pushCcs(f, CC_MAIN));
      int floor = f.stackDepthRefs();
      RaiseBody body = new RaiseBody(CC_WORKER);
      Thunk t = new Thunk(Info.thunk(body, 0, "fw-regression"));
      f.r[0] = t;
      check("regression enter continues", t.enter(f) == Abi.CONTINUE);
      check("regression body raises", f.next.code.run(f.next.label, f) == Abi.RAISE);
      check("regression unwind drains",
          drainUnwind(f, floor) == Abi.RAISE && f.stackDepthRefs() == floor);
      CostCentreStack restored = CostCentreStack.currentOf(f);
      check("regression enclosing exact",
          "FwMain.main".equals(restored.ccsPath()));
      check("regression not empty", !restored.isEmpty());
      check("regression not caf", restored.head() != CC_CAF);
      check("regression depth one", restored.depth() == 1);
      System.out.println("FRAME-WIRE regression-enclosing " + restored.ccsPath());
    } catch (Throwable t) {
      check("enclosing regression", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: neighboring Slice-1 surfaces stay green.
  private static void regressionNeighbors() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      check("neighbor carrier defaults empty", f.currentCcs == CostCentreStack.EMPTY);
      check("neighbor update frame exists", ThunkUpdate.frame() != null);
      check("neighbor set-ccs is unwind-special",
          Fiber.isUnwindSpecial(CostCentreStack.SetCcsFrame.frame()));
      Fiber g = fiber();
      check("neighbor profile frame pushes", ProfileFrame.push(g, "fw"));
      check("neighbor profile frame returns",
          ProfileFrame.frame().code.run(0, g) == Abi.RETURN);
      check("neighbor profile frame balances", g.stackDepthRefs() == 0);
      check("neighbor gates reset off",
          !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    try {
      positiveThunkReturn();
      positiveThunkRaise();
      positiveNestedUpdates();
      positiveDirectBounce();
      positiveApplyBounce();
      positiveAllocAttribution();
      negativeGatesOff();
      negativeDeepBudget();
      negativeTinyFiber();
      negativeCorruptHandles();
      regressionAllocBudget();
      regressionEnclosingNotClobbered();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    System.out.println("FRAME-WIRE " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
