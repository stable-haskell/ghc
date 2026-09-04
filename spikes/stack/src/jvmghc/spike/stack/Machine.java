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
import jvmghc.spike.stack.Rt.Heap;
import jvmghc.spike.stack.Rt.HsExc;
import jvmghc.spike.stack.Rt.HsRaise;
import jvmghc.spike.stack.Rt.Invariant;
import jvmghc.spike.stack.Rt.Kind;

/**
 * Dispatcher, bounded direct-call accelerator, safe points, thunk/black-hole
 * protocol, and explicit semantic unwind.
 *
 * <p>Invariants this class is built to expose (not to hide):
 * <ul>
 *   <li>Every safe point runs with {@code accelDepth == 0}: the fiber has
 *       bounced out of the Java accelerator before any semantic inspection or
 *       async delivery.</li>
 *   <li>The Java accelerator never exceeds the frozen frame cap.</li>
 *   <li>Logical stack overflow is a catchable Haskell condition; a host
 *       {@link StackOverflowError} is a falsification, never a mechanism.</li>
 * </ul>
 *
 * <p>Every {@code Config} boolean whose default is the safe value exists so a
 * defect can be deliberately reintroduced and the guarding assertion observed
 * failing (negative control), then restored.
 */
public final class Machine {

    /** Knobs. Defaults are the architecture under test; non-defaults are defects. */
    public static final class Config {
        /** Frozen. Bounces at or before this many accelerator steps. */
        public int fuel = Thresholds.DIRECT_CALL_FUEL;
        /** Frozen. */
        public int accelFrameCap = Thresholds.JAVA_ACCEL_MAX_FRAMES;
        /** Frozen. */
        public int stackLimit = Thresholds.HASKELL_LOGICAL_STACK_LIMIT;

        /** DEFECT: never bounce; let the Java stack grow with source depth. */
        public boolean unboundedAccel = false;
        /** DEFECT: keep the return continuation in a Java local instead of a frame. */
        public boolean deferFrames = false;
        /** DEFECT: only allocation is an async delivery point. */
        public boolean pollOnlyOnAlloc = false;
        /** DEFECT: do not wake black-hole waiters when the owner unwinds. */
        public boolean wakeWaitersOnUnwind = true;
        /** DEFECT: allow stack capture without bouncing out of the accelerator. */
        public boolean captureRequiresBounce = true;
        /** DEFECT: disable the dynamic hidden-local audit at safe points. */
        public boolean hiddenLocalAudit = true;
        /** MODEL: GHC-style lazy black-holing (claim deferred to the next safe point). */
        public boolean lazyBlackhole = false;
        /** DEFECT: ignore UPDATE frames while unwinding (permanent black hole). */
        public boolean resetThunkOnUnwind = true;
        /** DEFECT: a new async request replaces the queue instead of joining it. */
        public boolean asyncQueueOverwrite = false;
        /** DEFECT: deliver without dequeuing (double delivery). */
        public boolean asyncPeekNotPop = false;
        /** DEFECT: treat a Java thread interrupt as a Haskell async exception. */
        public boolean javaInterruptDelivers = false;
        /** Explorer knob: bounce every N accelerator steps (must be &lt;= fuel). */
        public int yieldEvery = 0;

        public long stepBudget = 20_000_000L;
    }

    public final Config cfg;
    public final Heap heap = new Heap();
    public final List<Fiber> fibers = new ArrayList<>();
    private long nextFiberId = 1;
    private long nextReqSeq = 1;

    /** Global observations for assertions. */
    public int maxAccelDepthGlobal;
    public long safePoints;
    public long deliveries;
    /** Observations for assertions about WHEN and WHERE a delivery happened. */
    public long lastDeliveryStep = -1;
    public int lastDeliveryMask = -1;
    public long lastDeliveryAllocations = -1;
    public int lastCaptureAccelDepth = -1;
    public final List<String> log = new ArrayList<>();
    /** Observable side effects performed by evaluated code. */
    public final List<String> effects = new ArrayList<>();
    public final List<AsyncReq> allRequests = new ArrayList<>();

    /** Injection plan: raise this request when the fiber reaches step {@code injectAtStep}. */
    public long injectAtStep = -1;
    public HsExc injectExc;
    public String injectSource = "injector";

    /** Scheduled injections: fire {@code exc} once the fiber reaches {@code atStep}. */
    public static final class Injection {
        public final long atStep;
        public final HsExc exc;
        public final String source;
        public boolean fired;
        public Injection(long atStep, HsExc exc, String source) {
            this.atStep = atStep; this.exc = exc; this.source = source;
        }
    }
    public final List<Injection> injections = new ArrayList<>();

    public Machine(Config cfg) { this.cfg = cfg; }

    public Fiber newFiber(Block entry) {
        Fiber f = new Fiber(nextFiberId++, cfg.stackLimit);
        f.next = entry;
        fibers.add(f);
        return f;
    }

    public AsyncReq throwTo(Fiber target, HsExc e, String source) {
        AsyncReq r = new AsyncReq(nextReqSeq++, e, source);
        if (cfg.asyncQueueOverwrite) target.pending.clear();     // DEFECT: lost delivery
        target.pending.addLast(r);
        allRequests.add(r);
        return r;
    }

    // ----------------------------------------------------------- safe points

    /** True when the fiber's mask permits delivering an async request now. */
    public boolean deliverable(Fiber f) {
        if (f.pending.isEmpty()) return false;
        if (f.mask == Rt.UNMASKED) return true;
        if (f.mask == Rt.MASKED_INTERRUPTIBLE) {
            // Only an interruptible blocking operation may receive while masked.
            return f.blocked == BlockReason.MVAR || f.blocked == BlockReason.BLACKHOLE;
        }
        return false; // MASKED_UNINTERRUPTIBLE
    }

    /**
     * A semantic safe point. Requires the fiber to have bounced out of the
     * accelerator, audits for hidden Java-local liveness, then delivers at most
     * one pending async request in arrival order.
     */
    public void safePoint(Fiber f, String site) {
        if (f.accelDepth != 0) {
            throw new Invariant("safe point '" + site + "' reached with accelDepth="
                    + f.accelDepth + "; the fiber did not bounce first");
        }
        safePoints++;
        if (cfg.hiddenLocalAudit && !f.issuedHandles.isEmpty()) {
            throw new Invariant("hidden Java-local liveness at safe point '" + site + "': "
                    + f.issuedHandles.size() + " issued handle(s) not recorded in an explicit frame: "
                    + f.issuedHandles);
        }
        if (injectAtStep >= 0 && f.steps >= injectAtStep && injectExc != null) {
            throwTo(f, injectExc, injectSource);
            injectExc = null;
        }
        for (Injection inj : injections) {
            if (!inj.fired && f.steps >= inj.atStep) {
                inj.fired = true;
                throwTo(f, inj.exc, inj.source);
            }
        }
        if (cfg.javaInterruptDelivers && Thread.interrupted()) {
            // DEFECT: Java interruption leaking in as a Haskell async exception.
            throwTo(f, new HsExc("ThreadKilled-from-java-interrupt"), "java-interrupt");
        }
        if (deliverable(f)) {
            AsyncReq r = cfg.asyncPeekNotPop ? f.pending.peekFirst() : f.pending.pollFirst();
            if (r.delivered) throw new Invariant("double delivery of async request " + r);
            r.delivered = true;
            deliveries++;
            lastDeliveryStep = f.steps;
            lastDeliveryMask = f.mask;
            lastDeliveryAllocations = heap.allocations;
            log.add("deliver " + r + " to fiber" + f.id + " at " + site + " step " + f.steps);
            throw new HsRaise(r.exc, true);
        }
    }

    /**
     * Allocation point. Allocation forces a bounce and marks the next
     * dispatcher poll as allocation-caused. It never delivers in place: the
     * fiber must leave the accelerator first.
     */
    public void allocPoint(Fiber f) {
        heap.allocations++;
        f.pollNow = true;
        f.fuel = 0;                       // force a bounce out of the accelerator
    }

    /**
     * A block-local safe point at an accelerator back-edge. Generated code
     * declares its live handles; anything still outstanding here is hidden
     * liveness. This is the runtime backstop only: it sees what generated code
     * declares. Code that keeps a raw reference in a Java local without
     * declaring it is invisible here and is the job of {@link Verifier}.
     */
    public void blockSafePoint(Fiber f, String site) {
        if (cfg.hiddenLocalAudit && !f.issuedHandles.isEmpty()) {
            throw new Invariant("hidden Java-local liveness at block safe point '" + site
                    + "': " + f.issuedHandles.size() + " undeclared handle(s): " + f.issuedHandles);
        }
    }

    // ---------------------------------------------------- accelerator + loop

    /**
     * Bounded direct-call accelerator. Runs generated blocks on the Java stack.
     * Returns as soon as fuel is exhausted or the frame it was entered for has
     * been popped, leaving all semantic state on the explicit stack.
     */
    public void enter(Fiber f, Block start) {
        final int base = f.stack.depth();
        f.accelDepth++;
        if (f.accelDepth > f.maxAccelDepth) f.maxAccelDepth = f.accelDepth;
        if (f.maxAccelDepth > maxAccelDepthGlobal) maxAccelDepthGlobal = f.maxAccelDepth;
        try {
            if (!cfg.unboundedAccel && f.accelDepth > cfg.accelFrameCap) {
                throw new Invariant("accelerator frame cap " + cfg.accelFrameCap + " exceeded");
            }
            Block cur = start;
            while (cur != null) {
                if (f.state != FiberState.RUNNABLE) { f.next = cur; return; }
                if (!cfg.unboundedAccel && f.fuel <= 0) { f.next = cur; f.bounces++; return; }
                if (f.stack.depth() < base) { f.next = cur; return; }   // our frame was popped
                f.fuel--;
                f.steps++;
                if (f.steps > cfg.stepBudget) {
                    throw new Invariant("step budget exceeded (no progress / never delivered)");
                }
                cur = cur.exec(f);
                if (cur == null) { cur = f.next; f.next = null; }
            }
        } finally {
            f.accelDepth--;
        }
    }

    private boolean pollHere(Fiber f) {
        if (!cfg.pollOnlyOnAlloc) return true;
        boolean p = f.pollNow;
        f.pollNow = false;
        return p;
    }

    /**
     * A non-tail direct call: push the return frame onto the EXPLICIT stack,
     * then use one Java frame as acceleration. In {@code deferFrames} mode the
     * return continuation is instead kept in a Java local, which is precisely
     * the hidden-liveness defect STACK-004 and STACK-008 must reject.
     */
    public Block directCall(Fiber f, Block callee, Block cont, Object... refs) {
        if (cfg.deferFrames) {
            // DEFECT: the explicit frame is a stub with no recorded continuation;
            // the real continuation lives in this Java accelerator frame.
            f.stack.push(Frame.retCall((Block) null));
            enter(f, callee);
            if (f.state != FiberState.RUNNABLE) return null;
            f.next = cont;                                 // recovered from a Java local
            return null;
        }
        f.stack.push(Frame.retCall(cont, refs));
        enter(f, callee);
        return null;                                       // resume from f.next
    }

    /** Dispatcher. The only place a safe point may run. */
    public void run(Fiber f) {
        while (f.state == FiberState.RUNNABLE && f.next != null) {
            step(f);
        }
    }

    /** One dispatcher round: also the scheduling point used by the explorer. */
    public void step(Fiber f) {
        if (f.state != FiberState.RUNNABLE || f.next == null) return;
        try {
            if (pollHere(f)) safePoint(f, "bounce");
            if (f.captureRequested) {
                f.captureRequested = false;
                f.captured = captureNow(f);
            }
            f.fuel = cfg.yieldEvery > 0 ? Math.min(cfg.yieldEvery, cfg.fuel) : cfg.fuel;
            Block b = f.next;
            f.next = null;
            enter(f, b);
        } catch (HsRaise r) {
            unwind(f, r.exc, r.async);
        }
    }

    /**
     * Deliver to a fiber blocked in an interruptible operation. The waiter is
     * removed from the resource's waiter set first: a cancelled waiter must not
     * later be woken as though it were still waiting (RTS-SEMANTICS section 7).
     */
    public boolean interruptBlocked(Fiber f) {
        if (f.state != FiberState.BLOCKED || !deliverable(f)) return false;
        AsyncReq r = f.pending.pollFirst();
        if (r.delivered) throw new Invariant("double delivery of async request " + r);
        r.delivered = true;
        deliveries++;
        lastDeliveryStep = f.steps;
        lastDeliveryMask = f.mask;
        if (f.blockToken instanceof Closure c) c.waiters.remove(f);
        f.state = FiberState.RUNNABLE;
        f.blocked = BlockReason.NONE;
        f.blockToken = null;
        log.add("interrupt blocked fiber" + f.id + " with " + r);
        unwind(f, r.exc, true);
        return true;
    }

    // -------------------------------------------------------- semantic unwind

    /**
     * Explicit unwind over the EXPLICIT stack. Java accelerator frames were
     * already discarded by the {@link HsRaise} throw and carried no semantic
     * state.
     *
     * <p>Synchronous raise follows GHC: each UPDATE frame's updatee is updated
     * with a shared raise closure, so re-forcing the thunk re-raises the same
     * exception and does not replay the effect.
     *
     * <p>Asynchronous raise follows GHC {@code raiseAsync}: the frames above
     * each UPDATE frame are packaged into an AP_STACK so the suspended
     * computation can be resumed rather than replayed.
     */
    public void unwind(Fiber f, HsExc e, boolean async) {
        Closure raiseClo = async ? null : heap.raiseClosure(e);
        List<Frame> acc = new ArrayList<>();
        if (async && f.next != null) {
            // The instruction pointer and result register are part of the
            // suspended computation; they go on top of the captured frames.
            final Block resume = f.next;
            final Object savedRet = f.ret;
            acc.add(Frame.retCase(g -> { g.ret = savedRet; return resume; }));
        }
        while (true) {
            if (f.stack.isEmpty()) {
                f.state = FiberState.DIED;
                f.uncaught = e;
                f.next = null;
                return;
            }
            Frame fr = f.stack.pop();
            switch (fr.kind) {
                case UPDATE -> {
                    Closure u = (Closure) fr.refs[0];
                    if (cfg.resetThunkOnUnwind) {
                        if (async) {
                            Closure ap = heap.apStack(new ArrayList<>(acc));
                            u.kind = Kind.IND;
                            u.ind = ap;
                            acc.clear();
                            acc.add(Frame.retCase(enterApStack(ap)));
                        } else {
                            u.kind = Kind.IND;
                            u.ind = raiseClo;
                        }
                        u.owner = null;
                        u.claimPending = false;
                        wake(u);
                    }
                    // DEFECT path (resetThunkOnUnwind=false): the updatee is left
                    // exactly as it was, i.e. a black hole nobody will ever fill.
                }
                case CATCH -> {
                    f.mask = (int) fr.prims[0];
                    f.ret = e;
                    f.next = fr.cont;
                    return;
                }
                case MASK_RESTORE -> f.mask = (int) fr.prims[0];
                default -> acc.add(fr);
            }
        }
    }

    private void wake(Closure c) {
        if (!cfg.wakeWaitersOnUnwind) return;
        while (!c.waiters.isEmpty()) {
            Fiber w = c.waiters.pollFirst();
            if (w.state == FiberState.BLOCKED && w.blockToken == c) {
                w.state = FiberState.RUNNABLE;
                w.blocked = BlockReason.NONE;
                w.blockToken = null;
            }
        }
    }

    // -------------------------------------------------- eval / apply / thunks

    /** Pop the top explicit frame and resume it with {@code f.ret}. */
    public final Block popBlock = f -> {
        while (true) {
            if (f.stack.isEmpty()) {
                f.state = FiberState.DONE;
                f.next = null;
                return null;
            }
            Frame fr = f.stack.pop();
            switch (fr.kind) {
                case RET_CASE, RET_CALL, APPLY -> { f.next = fr.cont; return null; }
                case UPDATE -> {
                    Closure u = (Closure) fr.refs[0];
                    Object v = f.ret;
                    if (v instanceof Closure vc) {
                        u.kind = Kind.IND;
                        u.ind = vc;
                    } else {
                        u.kind = Kind.CON;
                        u.fields = new Object[] { v };
                    }
                    u.owner = null;
                    u.claimPending = false;
                    while (!u.waiters.isEmpty()) {
                        Fiber w = u.waiters.pollFirst();
                        if (w.state == FiberState.BLOCKED && w.blockToken == u) {
                            w.state = FiberState.RUNNABLE;
                            w.blocked = BlockReason.NONE;
                            w.blockToken = null;
                        }
                    }
                }
                case MASK_RESTORE -> f.mask = (int) fr.prims[0];
                case CATCH, CAPTURE, PROFILE, FOREIGN, UNDERFLOW -> { /* transparent on return */ }
            }
        }
    };

    private Block enterApStack(Closure ap) {
        return f -> {
            List<Frame> frames = ap.suspended;
            ap.kind = Kind.BLACKHOLE;
            ap.owner = f;
            f.stack.push(Frame.update(ap));
            f.stack.restore(frames);
            return popBlock;
        };
    }

    /**
     * Generic closure entry. Distinguishes evaluated value, function, thunk,
     * black hole, indirection, PAP, raise and AP_STACK.
     */
    public Block enterClosure(Fiber f, Closure c0) {
        Closure c = c0;
        while (true) {
            switch (c.kind) {
                case IND -> c = c.ind;
                case CON, FUN, PAP -> { f.ret = c; return popBlock; }
                case RAISE -> throw new HsRaise((HsExc) c.fields[0], false);
                case THUNK -> {
                    boolean eager = !cfg.lazyBlackhole || c.noDuplicate;
                    if (eager) {
                        c.kind = Kind.BLACKHOLE;
                        c.owner = f;
                    } else {
                        c.claimPending = true;      // duplication window
                    }
                    f.stack.push(Frame.update(c));
                    return c.code;
                }
                case BLACKHOLE -> {
                    if (c.owner == f) throw new HsRaise(new HsExc("NonTermination"), false);
                    c.waiters.addLast(f);
                    f.state = FiberState.BLOCKED;
                    f.blocked = BlockReason.BLACKHOLE;
                    f.blockToken = c;
                    f.next = enterClosureBlock(c);
                    return null;
                }
                case AP_STACK -> {
                    Closure ap = c;
                    return enterApStack(ap);
                }
            }
        }
    }

    public Block enterClosureBlock(Closure c) {
        return f -> enterClosure(f, c);
    }

    // -------------------------------------------------------- stack capture

    /** Materialize the explicit stack. Only valid outside the accelerator. */
    public List<Frame> captureNow(Fiber f) {
        if (cfg.captureRequiresBounce && f.accelDepth != 0) {
            throw new Invariant("stack capture inside the accelerator (accelDepth="
                    + f.accelDepth + "): must bounce and materialize first");
        }
        lastCaptureAccelDepth = f.accelDepth;
        f.stack.push(Frame.capture());
        List<Frame> snap = f.stack.snapshot();
        f.stack.pop();
        return snap;
    }

    /**
     * Generated code asking for a capture. With the required discipline this
     * forces a bounce and the dispatcher captures at {@code accelDepth == 0}.
     * With {@code captureRequiresBounce=false} it captures in place, which is
     * the defect STACK-008 must reject.
     */
    public Block requestCapture(Fiber f, Block cont) {
        if (!cfg.captureRequiresBounce) {
            f.captured = captureNow(f);
            return cont;
        }
        f.captureRequested = true;
        f.fuel = 0;
        f.next = cont;
        return null;
    }

    // ------------------------------------------------------------- utilities

    public static boolean isFrameKindPresent(List<Frame> frames, FrameKind k) {
        for (Frame fr : frames) if (fr.kind == k) return true;
        return false;
    }
}
