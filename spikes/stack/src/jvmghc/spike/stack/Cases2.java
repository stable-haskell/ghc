// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.util.ArrayList;
import java.util.List;

import jvmghc.spike.stack.Rt.AsyncReq;
import jvmghc.spike.stack.Rt.Block;
import jvmghc.spike.stack.Rt.BlockReason;
import jvmghc.spike.stack.Rt.Closure;
import jvmghc.spike.stack.Rt.Fiber;
import jvmghc.spike.stack.Rt.FiberState;
import jvmghc.spike.stack.Rt.Frame;
import jvmghc.spike.stack.Rt.FrameKind;
import jvmghc.spike.stack.Rt.HsExc;
import jvmghc.spike.stack.Rt.Invariant;
import jvmghc.spike.stack.Rt.Kind;

/** STACK-007 .. STACK-012. */
public final class Cases2 {
    private Cases2() {}

    // ------------------------------------------------------------ STACK-007

    /**
     * Owner of a black hole is interrupted while a contender waits on it.
     * Returns a short status string.
     */
    private static String stack007Trial(int killAfter, boolean wake) {
        Machine.Config cfg = new Machine.Config();
        cfg.yieldEvery = 1;
        cfg.wakeWaitersOnUnwind = wake;
        cfg.stepBudget = 100000;
        Machine m = new Machine(cfg);
        Closure t = m.heap.thunk("shared",
                Progs.effectThunkBody(m, "E", 12, Integer.valueOf(42)), false);
        Fiber a = m.newFiber(Progs.force(m, t, g -> Progs.done(g.ret)));
        Fiber b = m.newFiber(Progs.force(m, t, g -> Progs.done(g.ret)));

        int guard = 0;
        while (t.kind != Kind.BLACKHOLE && a.state == FiberState.RUNNABLE && guard++ < 100) m.step(a);
        if (t.kind != Kind.BLACKHOLE) return "OWNER-NEVER-CLAIMED";
        guard = 0;
        while (b.state == FiberState.RUNNABLE && b.blocked != BlockReason.BLACKHOLE && guard++ < 100) m.step(b);
        if (b.blocked != BlockReason.BLACKHOLE) return "CONTENDER-NEVER-BLOCKED";
        for (int i = 0; i < killAfter && a.state == FiberState.RUNNABLE; i++) m.step(a);

        m.throwTo(a, new HsExc("ThreadKilled"), "test");

        guard = 0;
        while (guard++ < 20000) {
            boolean progressed = false;
            for (Fiber f : List.of(a, b)) {
                if (f.state == FiberState.RUNNABLE && f.next != null) { m.step(f); progressed = true; }
            }
            if (!progressed) break;
        }
        if (b.state == FiberState.BLOCKED) return "CONTENDER-WEDGED";
        if (b.state != FiberState.DONE) return "CONTENDER-" + b.state + " uncaught=" + b.uncaught;
        return "contender=" + Cases.valueOf(b.ret) + " effects=" + m.effects + " thunk=" + t.kind;
    }

    public static Chk stack007() {
        Chk c = new Chk("STACK-007");
        Machine.Config probe = new Machine.Config();
        probe.yieldEvery = 1;
        Machine pm = new Machine(probe);
        Closure pt = pm.heap.thunk("shared",
                Progs.effectThunkBody(pm, "E", 12, Integer.valueOf(42)), false);
        Fiber pa = pm.newFiber(Progs.force(pm, pt, g -> Progs.done(g.ret)));
        pm.run(pa);
        int bodySteps = (int) pa.steps;

        int wedged = 0, wrong = 0;
        List<String> detail = new ArrayList<>();
        for (int k = 0; k <= bodySteps; k++) {
            String r = stack007Trial(k, true);
            if (r.equals("CONTENDER-WEDGED")) wedged++;
            else if (!r.startsWith("contender=42 effects=[E]")) {
                wrong++;
                if (detail.size() < 5) detail.add("kill+" + k + " -> " + r);
            }
        }
        c.arch("no permanent black hole: the contender is never wedged, at any of the "
               + (bodySteps + 1) + " points where the owner can be interrupted", wedged == 0);
        c.arch("the contender resumes the suspended computation and gets 42 with the "
               + "effect performed exactly once, at every interruption point", wrong == 0);
        if (!detail.isEmpty()) c.note("divergences: " + detail);
        c.note("exhaustive over interruption points 0.." + bodySteps + " of the owner's "
               + "evaluation, not a sample");

        String nc = stack007Trial(3, false);
        c.negControl("wake black-hole waiters on owner unwind", nc.equals("CONTENDER-WEDGED"),
                "with wakeWaitersOnUnwind=false the contender reports: " + nc);
        return c;
    }

    // ------------------------------------------------------------ STACK-008

    private static Block nestCapture(Machine m, int d) {
        return f -> {
            if (d == 0) {
                return m.requestCapture(f, g -> { g.ret = Integer.valueOf(0); return m.popBlock; });
            }
            Block cont = g -> { g.ret = ((Integer) g.ret) + 1; return m.popBlock; };
            return m.directCall(f, nestCapture(m, d - 1), cont);
        };
    }

    private static long countKind(List<Frame> fs, FrameKind k) {
        return fs.stream().filter(x -> x.kind == k).count();
    }

    public static Chk stack008() {
        Chk c = new Chk("STACK-008");
        final int d = 40;

        Machine m = new Machine(new Machine.Config());
        Fiber f = m.newFiber(nestCapture(m, d));
        m.run(f);
        List<Frame> cap = f.captured;
        c.ok("a capture was produced", cap != null);
        if (cap == null) { c.unresolved("no captured stack"); return c; }
        c.arch("capture happened outside the accelerator (accelDepth at capture = "
               + m.lastCaptureAccelDepth + ")", m.lastCaptureAccelDepth == 0);
        long retCalls = countKind(cap, FrameKind.RET_CALL);
        c.arch("capture contains all " + d + " semantic call frames (found " + retCalls + ")",
               retCalls == d);
        boolean allConts = cap.stream()
                .filter(x -> x.kind == FrameKind.RET_CALL)
                .allMatch(x -> x.cont != null);
        c.arch("every captured call frame carries its continuation", allConts);
        c.ok("the CAPTURE boundary frame is present", countKind(cap, FrameKind.CAPTURE) == 1);
        c.ok("the computation still completes correctly after the capture (" + f.ret + ")",
             Integer.valueOf(d).equals(f.ret));

        // Negative control 1: allow capture inside the accelerator.
        Machine.Config nc1 = new Machine.Config();
        nc1.captureRequiresBounce = false;
        Machine m1 = new Machine(nc1);
        Fiber f1 = m1.newFiber(nestCapture(m1, d));
        m1.run(f1);
        c.negControl("capture must bounce/materialize first", m1.lastCaptureAccelDepth > 0,
                "with captureRequiresBounce=false the capture is taken at accelDepth="
                + m1.lastCaptureAccelDepth + " instead of 0");

        // Negative control 2: keep continuations in Java locals.
        Machine.Config nc2 = new Machine.Config();
        nc2.captureRequiresBounce = false;
        nc2.deferFrames = true;
        String obs;
        boolean fired;
        try {
            Machine m2 = new Machine(nc2);
            Fiber f2 = m2.newFiber(nestCapture(m2, d));
            m2.run(f2);
            List<Frame> c2 = f2.captured;
            long stubs = c2 == null ? -1 : c2.stream()
                    .filter(x -> x.kind == FrameKind.RET_CALL && x.cont == null).count();
            obs = "captured " + (c2 == null ? "nothing" : c2.size() + " frames, " + stubs
                    + " call frames with NO continuation");
            fired = stubs > 0;
        } catch (RuntimeException e) {
            obs = e.getClass().getSimpleName() + ": " + e.getMessage();
            fired = true;
        }
        c.negControl("captured frames carry their continuations", fired,
                "with deferFrames=true (continuation in a Java local) the capture yields: " + obs);
        return c;
    }

    // ------------------------------------------------------------ STACK-009

    public static Chk stack009() {
        Chk c = new Chk("STACK-009");
        final List<String> caught = new ArrayList<>();

        Machine.Config cfg = new Machine.Config();
        Machine m = new Machine(cfg);
        Block done = Progs.done("end");
        Fiber f = m.newFiber(Progs.catchB(m,
                Progs.deep(m, 20000),
                g -> { caught.add(String.valueOf(g.ret)); return done; }));
        boolean hostSO = false;
        try {
            m.run(f);
        } catch (StackOverflowError e) {
            hostSO = true;                 // recorded as a falsification, never converted
        }
        c.arch("logical overflow does NOT surface as a host java.lang.StackOverflowError",
               !hostSO);
        c.arch("logical overflow surfaces as a catchable Haskell condition "
               + "(handler saw: " + caught + ")",
               caught.size() == 1 && "StackOverflow".equals(caught.get(0)));
        c.ok("the fiber survived the overflow and finished normally (state=" + f.state + ")",
             f.state == FiberState.DONE);
        c.ok("the explicit stack stopped at the frozen limit "
             + Thresholds.HASKELL_LOGICAL_STACK_LIMIT + " (max depth was " + f.stack.maxDepth + ")",
             f.stack.maxDepth == Thresholds.HASKELL_LOGICAL_STACK_LIMIT);
        c.note("accelerator max Java frames during the overflow: " + f.maxAccelDepth);

        // The condition must be recoverable, not terminal: reuse the same fiber's
        // machine for another deep call after the handler ran.
        Fiber again = m.newFiber(Progs.deep(m, 500));
        boolean reusable;
        try {
            m.run(again);
            reusable = Integer.valueOf(500).equals(again.ret);
        } catch (RuntimeException | StackOverflowError e) {
            reusable = false;
        }
        c.arch("the runtime is usable after a caught logical overflow (a later deep 500 "
               + "still evaluates correctly)", reusable);

        // Negative control 1: remove the logical limit check.
        Machine.Config nc1 = new Machine.Config();
        nc1.stackLimit = Integer.MAX_VALUE;
        Machine m1 = new Machine(nc1);
        List<String> caught1 = new ArrayList<>();
        Block done1 = Progs.done("end");
        Fiber f1 = m1.newFiber(Progs.catchB(m1, Progs.deep(m1, 20000),
                g -> { caught1.add(String.valueOf(g.ret)); return done1; }));
        m1.run(f1);
        c.negControl("logical stack limit raises a Haskell condition", caught1.isEmpty(),
                "with the limit check removed, deep 20000 completes with no condition; "
                + "explicit depth reached " + f1.stack.maxDepth);

        // Negative control 2: remove the fuel bounce so the Java stack becomes the stack.
        Machine.Config nc2 = new Machine.Config();
        nc2.unboundedAccel = true;
        nc2.stackLimit = Integer.MAX_VALUE;
        boolean sawHostSO = false;
        String hostDetail = "";
        try {
            Machine m2 = new Machine(nc2);
            Fiber f2 = m2.newFiber(Progs.deep(m2, 500000));
            m2.run(f2);
            hostDetail = "completed with " + f2.ret;
        } catch (StackOverflowError e) {
            sawHostSO = true;
            hostDetail = "java.lang.StackOverflowError";
        } catch (RuntimeException e) {
            hostDetail = e.getClass().getSimpleName() + ": " + e.getMessage();
        }
        c.negControl("no host StackOverflowError", sawHostSO,
                "with the fuel bounce removed and no logical limit, deep 500000 gives: "
                + hostDetail + " -- the falsifier condition is reachable, so the assertion "
                + "above is a real test");
        return c;
    }

    // ------------------------------------------------------------ STACK-010

    private static final HsExc ASYNC_A = new HsExc("AsyncA");
    private static final HsExc ASYNC_B = new HsExc("AsyncB");

    public static Chk stack010() {
        Chk c = new Chk("STACK-010");
        c.note("declared poll profile: an async request is delivered only at a dispatcher "
               + "bounce with accelDepth==0. A bounce is forced at or before "
               + Thresholds.DIRECT_CALL_FUEL + " accelerator steps (direct-call fuel) and "
               + "additionally at every allocation. Delivery latency is therefore bounded "
               + "by the fuel, independently of allocation.");

        final long armAt = 5;
        Machine.Config cfg = new Machine.Config();
        cfg.stepBudget = 100000;
        Machine m = new Machine(cfg);
        final long[] arrival = { -1, -1 };            // step, allocations
        Block loop = new Block() {
            @Override public Block exec(Fiber f) {
                if (f.steps == armAt && arrival[0] < 0) {
                    arrival[0] = f.steps;
                    arrival[1] = m.heap.allocations;
                    m.throwTo(f, ASYNC_A, "external capability");
                }
                return this;                            // non-allocating back edge
            }
        };
        List<String> caught = new ArrayList<>();
        Block done = Progs.done("end");
        Fiber f = m.newFiber(Progs.catchB(m, loop,
                g -> { caught.add(String.valueOf(g.ret)); return done; }));
        boolean budget = false;
        try { m.run(f); } catch (Invariant e) { budget = true; }
        c.arch("a pending async in a NON-ALLOCATING loop is delivered", !budget && caught.size() == 1);
        long latency = m.lastDeliveryStep - arrival[0];
        c.arch("delivery latency " + latency + " steps is within the frozen direct-call fuel "
               + Thresholds.DIRECT_CALL_FUEL, latency >= 0 && latency <= Thresholds.DIRECT_CALL_FUEL);
        c.arch("no allocation occurred between arrival and delivery (allocations "
               + arrival[1] + " -> " + m.lastDeliveryAllocations + ")",
               m.lastDeliveryAllocations == arrival[1]);

        Machine.Config nc = new Machine.Config();
        nc.pollOnlyOnAlloc = true;
        nc.stepBudget = 20000;
        Machine m2 = new Machine(nc);
        Block loop2 = new Block() {
            @Override public Block exec(Fiber f2) {
                if (f2.steps == armAt) m2.throwTo(f2, ASYNC_A, "external capability");
                return this;
            }
        };
        List<String> caught2 = new ArrayList<>();
        Block done2 = Progs.done("end");
        boolean never = false;
        try {
            m2.run(m2.newFiber(Progs.catchB(m2, loop2,
                    g -> { caught2.add(String.valueOf(g.ret)); return done2; })));
        } catch (Invariant e) {
            never = e.getMessage().contains("step budget");
        }
        c.negControl("delivery does not depend on allocation", never && caught2.isEmpty(),
                "with pollOnlyOnAlloc=true the non-allocating loop never receives the "
                + "request (deliveries=" + m2.deliveries + ", budget exhausted=" + never + ")");
        return c;
    }

    // ------------------------------------------------------------ STACK-011

    private record Race(List<String> received, long deliveries, String status,
                        boolean fiberDied, long created, long delivered, long stillPending) {}

    private static Race stack011Trial(long i, long j, Machine.Config cfg) {
        cfg.yieldEvery = 1;      // every state transition is an arrival/delivery point
        Machine m = new Machine(cfg);
        List<String> received = new ArrayList<>();
        Block[] install = new Block[1];
        Block done = Progs.done("end");
        Block handler = g -> {
            received.add(((HsExc) g.ret).name);
            return received.size() >= 2 ? done : install[0];
        };
        install[0] = f -> {
            f.stack.push(Frame.catchF(handler, f.mask));
            f.ret = null;
            return Progs.spinN(m, 120, done);
        };
        m.injections.add(new Machine.Injection(i, ASYNC_A, "cap-A"));
        m.injections.add(new Machine.Injection(j, ASYNC_B, "cap-B"));
        Fiber f = m.newFiber(install[0]);
        try {
            m.run(f);
        } catch (Invariant e) {
            return new Race(received, m.deliveries, "INVARIANT " + e.getMessage(),
                            false, m.allRequests.size(), m.deliveries, -1);
        }
        long pending = m.fibers.stream().mapToLong(x -> x.pending.size()).sum();
        long deliveredCount = m.allRequests.stream().filter(r -> r.delivered).count();
        long created = m.allRequests.size();
        boolean died = f.state == FiberState.DIED;
        String status = (deliveredCount + pending == created) ? "ok"
                : "LOST=" + (created - deliveredCount - pending);
        return new Race(received, m.deliveries, status, died, created, deliveredCount, pending);
    }

    public static Chk stack011() {
        Chk c = new Chk("STACK-011");
        Machine.Config probe = new Machine.Config();
        probe.stepBudget = 100000;
        probe.yieldEvery = 1;
        Machine pm = new Machine(probe);
        Fiber pf = pm.newFiber(Progs.spinN(pm, 120, Progs.done("end")));
        pm.run(pf);
        int t = (int) pf.steps;

        int trials = 0, lost = 0, doubled = 0, misordered = 0, killed = 0, bothCaught = 0;
        List<String> detail = new ArrayList<>();
        for (int i = 0; i <= t; i++) {
            for (int j = i; j <= t; j++) {
                Machine.Config cfg = new Machine.Config();
                cfg.stepBudget = 100000;
                Race r = stack011Trial(i, j, cfg);
                trials++;
                if (r.status().startsWith("INVARIANT")) {
                    doubled++;
                    if (detail.size() < 5) detail.add("(" + i + "," + j + ") " + r.status());
                    continue;
                }
                if (r.status().startsWith("LOST")) {
                    lost++;
                    if (detail.size() < 5) detail.add("(" + i + "," + j + ") " + r.status());
                    continue;
                }
                if (r.fiberDied()) {
                    // The first request arrived before any handler existed, so it
                    // killed the fiber. That is a legitimate delivery outcome, not a
                    // loss: the request is marked delivered and nothing is pending.
                    killed++;
                    continue;
                }
                if (r.received().equals(List.of("AsyncA", "AsyncB"))) { bothCaught++; continue; }
                misordered++;
                if (detail.size() < 5) detail.add("(" + i + "," + j + ") order=" + r.received()
                        + " status=" + r.status());
            }
        }
        c.arch("every created async request is accounted for -- delivered exactly once or "
               + "still pending -- in all " + trials + " arrival-time pairs", lost == 0);
        c.arch("no double delivery in any of the " + trials + " arrival-time pairs", doubled == 0);
        c.arch("when a handler is installed, delivery order equals arrival order "
               + "(" + bothCaught + " pairs) and no pair delivered out of order", misordered == 0);
        c.note("outcome split: " + bothCaught + " pairs caught both in arrival order, "
               + killed + " pairs delivered the first request before any handler existed "
               + "and killed the fiber (correct: an async exception to a fiber with no "
               + "CATCH frame kills it), 0 lost, 0 doubled");
        if (!detail.isEmpty()) c.note("divergences: " + detail);
        c.note("N = " + trials + " trials, exhaustive over ALL ordered arrival pairs "
               + "(i,j) with 0 <= i <= j <= " + t + " safe points, including simultaneous "
               + "arrival. This is a complete enumeration of the modelled arrival space, "
               + "not a sample, so no 3/N confidence bound applies to it. It says NOTHING "
               + "about arrivals from several real carrier threads under the JVM memory "
               + "model, which this spike does not model and which stays open.");
        c.bound("single-carrier-thread model: cross-capability arrival ordering on real "
                + "hardware is not established here");

        Machine.Config lose = new Machine.Config();
        lose.asyncQueueOverwrite = true;
        lose.stepBudget = 100000;
        Race rl = stack011Trial(3, 4, lose);
        c.negControl("no lost delivery", rl.received().size() < 2,
                "with asyncQueueOverwrite=true the target receives " + rl.received()
                + " instead of [AsyncA, AsyncB]");

        Machine.Config dbl = new Machine.Config();
        dbl.asyncPeekNotPop = true;
        dbl.stepBudget = 100000;
        Race rd = stack011Trial(3, 40, dbl);
        c.negControl("no double delivery",
                rd.status().startsWith("INVARIANT") || rd.received().equals(List.of("AsyncA", "AsyncA")),
                "with asyncPeekNotPop=true the trial reports: " + rd.status()
                + " received=" + rd.received());
        return c;
    }

    // ------------------------------------------------------------ STACK-012

    public static Chk stack012() {
        Chk c = new Chk("STACK-012");

        // (a) masked region: no delivery while uninterruptibly masked.
        Machine.Config cfg = new Machine.Config();
        cfg.stepBudget = 100000;
        Machine m = new Machine(cfg);
        final boolean[] restored = { false };
        List<String> caught = new ArrayList<>();
        Block done = Progs.done("end");
        Block afterRestore = g -> Progs.spinN(m, 200, done);
        Block endMask = g -> { restored[0] = true; return m.popBlock; };
        Block body = f -> {
            f.stack.push(Frame.retCase(afterRestore));
            f.stack.push(Frame.maskRestore(f.mask));
            f.mask = Rt.MASKED_UNINTERRUPTIBLE;
            f.ret = null;
            return Progs.spinN(m, 200, endMask);
        };
        m.injections.add(new Machine.Injection(5, ASYNC_A, "cap"));
        Fiber f = m.newFiber(Progs.catchB(m, body,
                g -> { caught.add(String.valueOf(g.ret)); return done; }));
        m.run(f);
        c.arch("no delivery while uninterruptibly masked (mask at delivery was "
               + m.lastDeliveryMask + ")", m.lastDeliveryMask == Rt.UNMASKED);
        c.arch("the masked region ran to completion before delivery", restored[0]);
        c.ok("the request was delivered after the mask was restored (delivery at step "
             + m.lastDeliveryStep + ", masked region was 200 steps)",
             caught.size() == 1 && m.lastDeliveryStep > 200);

        // (b) masked-interruptible fiber blocked on a black hole may receive.
        Machine.Config icfg = new Machine.Config();
        icfg.yieldEvery = 1;
        Machine im = new Machine(icfg);
        Closure t = im.heap.thunk("owned",
                Progs.effectThunkBody(im, "E", 10000, Integer.valueOf(1)), false);
        Fiber owner = im.newFiber(Progs.force(im, t, g -> Progs.done(g.ret)));
        List<String> icaught = new ArrayList<>();
        Block idone = Progs.done("end");
        Fiber waiter = im.newFiber(g -> {
            g.mask = Rt.MASKED_INTERRUPTIBLE;
            g.stack.push(Frame.catchF(h -> { icaught.add(String.valueOf(h.ret)); return idone; },
                                      Rt.UNMASKED));
            return Progs.force(im, t, h -> idone);
        });
        int guard = 0;
        while (t.kind != Kind.BLACKHOLE && guard++ < 100) im.step(owner);
        guard = 0;
        while (waiter.state == FiberState.RUNNABLE && guard++ < 100) im.step(waiter);
        boolean blockedOnBh = waiter.blocked == BlockReason.BLACKHOLE;
        im.throwTo(waiter, ASYNC_B, "cap");
        boolean interrupted = im.interruptBlocked(waiter);
        guard = 0;
        while (waiter.state == FiberState.RUNNABLE && waiter.next != null && guard++ < 10000) {
            im.step(waiter);
        }
        c.ok("a masked-INTERRUPTIBLE fiber blocked on a black hole was reachable",
             blockedOnBh);
        c.arch("a masked-INTERRUPTIBLE fiber blocked in an interruptible operation "
               + "receives the exception", interrupted && icaught.size() == 1);
        c.arch("the cancelled waiter was removed from the resource waiter set and "
               + "cannot be woken as if still waiting", !t.waiters.contains(waiter));

        // (c) Java interruption must not leak in as a Haskell async exception.
        Res jr = runInterruptedCarrier(false);
        c.arch("a Java thread interrupt on the carrier delivers NO Haskell async "
               + "exception (deliveries=" + jr.deliveries + ")", jr.deliveries == 0);
        c.ok("the fiber completed normally on an interrupted carrier thread (" + jr.ret + ")",
             "end".equals(jr.ret));
        c.arch("the runtime neither consumed nor translated the Java interrupt status "
               + "(still set afterwards: " + jr.stillInterrupted + ")", jr.stillInterrupted);

        Res bad = runInterruptedCarrier(true);
        c.negControl("Java interruption does not leak through",
                bad.deliveries > 0 || !"end".equals(bad.ret),
                "with javaInterruptDelivers=true the interrupted carrier produces "
                + bad.deliveries + " delivery/deliveries and result " + bad.ret
                + " (uncaught=" + bad.uncaught + ")");
        return c;
    }

    private record Res(long deliveries, Object ret, boolean stillInterrupted, Object uncaught) {}

    /** Run a fiber on a dedicated platform thread whose interrupt flag is set. */
    private static Res runInterruptedCarrier(boolean leak) {
        final Res[] out = new Res[1];
        Thread carrier = new Thread(() -> {
            Machine.Config cfg = new Machine.Config();
            cfg.javaInterruptDelivers = leak;
            cfg.stepBudget = 100000;
            Machine m = new Machine(cfg);
            Block done = Progs.done("end");
            List<String> caught = new ArrayList<>();
            Fiber f = m.newFiber(Progs.catchB(m, Progs.spinN(m, 500, done),
                    g -> { caught.add(String.valueOf(g.ret)); return done; }));
            Thread.currentThread().interrupt();          // a real carrier interrupt
            m.run(f);
            out[0] = new Res(m.deliveries, f.ret, Thread.currentThread().isInterrupted(),
                             caught.isEmpty() ? f.uncaught : caught);
        }, "capability-0");
        carrier.start();
        try { carrier.join(60000); } catch (InterruptedException e) { Thread.currentThread().interrupt(); }
        return out[0] == null ? new Res(-1, "TIMEOUT", false, null) : out[0];
    }
}
