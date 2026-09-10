// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.util.ArrayDeque;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.Condition;
import java.util.concurrent.locks.ReentrantLock;

/**
 * The smallest runtime model this joint needs.
 *
 * It exists so the FFM observations can be stated in the vocabulary the frozen
 * documents use -- capability, fiber, foreign frame, registered root, bound
 * thread -- rather than in raw JDK vocabulary. It is not a scheduler: Goal
 * 0001's non-goals forbid building one. Fibers are plain platform threads and
 * a capability is a single ownership token.
 *
 * RTS-SEMANTICS.md section 4: "Fibers blocked in native calls are represented
 * by foreign frames and classified by safe/unsafe/interruptible policy. Bound
 * callback threads attach before entering Haskell." Those two sentences are the
 * only frozen statements about native-call scheduling, and {@link ForeignFrame}
 * plus {@link #attachBound} are their direct encoding.
 */
final class Rt {
    private Rt() {}

    enum CallKind { SAFE, UNSAFE, INTERRUPTIBLE }

    /** A FOREIGN frame: the explicit representation of a fiber inside a call. */
    static final class ForeignFrame {
        final CallKind kind;
        final boolean capabilityReleased;
        /** Address of the native cooperative-cancel flag, or null. */
        final java.lang.foreign.MemorySegment cancelFlag;
        volatile boolean cancelRequested;

        ForeignFrame(CallKind k, boolean released, java.lang.foreign.MemorySegment cancel) {
            this.kind = k;
            this.capabilityReleased = released;
            this.cancelFlag = cancel;
        }
    }

    static final class Fiber {
        final String name;
        final long id;
        volatile Capability cap;
        volatile Thread carrier;
        volatile boolean bound;
        volatile boolean attachedFromForeignThread;
        /** Nested attachBound depth. detachBound must not drop the outer attach. */
        int attachDepth;
        final ArrayDeque<Long> rootStack = new ArrayDeque<>();
        final ArrayDeque<ForeignFrame> foreignFrames = new ArrayDeque<>();
        /** Pending asynchronous exception, delivered only at a safe point. */
        volatile String pendingAsync;
        volatile String deliveredAsync;
        volatile long progress;

        Fiber(String name, long id) {
            this.name = name;
            this.id = id;
        }
    }

    /**
     * A capability. Ownership is by fiber identity, not by a counting lock:
     * re-entry by the current owner is a no-op and therefore cannot block. That
     * identity check, not a run count, is the structural reason FFI-004 cannot
     * deadlock; the {@code nonReentrantCapability} control shows what happens
     * without it.
     */
    static final class Capability {
        final String name;
        private final ReentrantLock lock = new ReentrantLock();
        private final Condition free = lock.newCondition();
        private Fiber holder;
        /** True only while the unsafe-call observation window is open. */
        private boolean inCall;
        volatile long handoffs;

        Capability(String name) { this.name = name; }

        Fiber holder() {
            lock.lock();
            try { return holder; } finally { lock.unlock(); }
        }

        boolean ownedBy(Fiber f) { return holder() == f; }

        void acquire(Fiber f) {
            lock.lock();
            try {
                if (holder == f) return;            // reentrant by identity
                while (holder != null) free.awaitUninterruptibly();
                holder = f;
                f.cap = this;
                handoffs++;
            } finally { lock.unlock(); }
        }

        /** Non-reentrant acquire: the FFI-004 defect path. */
        boolean acquireStrict(Fiber f, long millis) {
            lock.lock();
            try {
                long deadline = System.nanoTime() + millis * 1_000_000L;
                while (holder != null) {
                    long left = deadline - System.nanoTime();
                    if (left <= 0) return false;
                    try { free.awaitNanos(left); } catch (InterruptedException e) { return false; }
                }
                holder = f;
                f.cap = this;
                handoffs++;
                return true;
            } finally { lock.unlock(); }
        }

        void release(Fiber f) {
            lock.lock();
            try {
                if (holder == f) { holder = null; free.signalAll(); }
            } finally { lock.unlock(); }
        }

        /**
         * Open the FFI-006 observation window. Must be called after acquire
         * (and after pushForeign). {@code inCall} and {@code holder} are only
         * mutated under this lock.
         */
        void enterCallWindow() {
            lock.lock();
            try { inCall = true; } finally { lock.unlock(); }
        }

        /**
         * Close the observation window BEFORE popForeign/release. An observer
         * that reads {@code inCall} and {@code holder} in one critical section
         * therefore cannot see {@code inCall && holder != A} from teardown.
         */
        void leaveCallWindow() {
            lock.lock();
            try { inCall = false; } finally { lock.unlock(); }
        }

        /**
         * @return 1 if still in the window and held by {@code f}, 0 if the
         *     window is closed, -1 if in the window but not held by {@code f}.
         */
        int sampleCallWindow(Fiber f) {
            lock.lock();
            try {
                if (!inCall) return 0;
                return holder == f ? 1 : -1;
            } finally { lock.unlock(); }
        }
    }

    // ------------------------------------------------------------ roots

    /**
     * Stable-pointer style root registration. A registered root is reachable
     * from an explicit table, never only from a Java local, so a callback can
     * find it without the host stack being consulted.
     */
    private static final ConcurrentHashMap<Long, Object> ROOTS = new ConcurrentHashMap<>();
    private static final AtomicLong NEXT_ROOT = new AtomicLong(1);
    private static final AtomicLong NEXT_FIBER = new AtomicLong(1);

    static long registerRoot(Fiber f, Object o) {
        long t = NEXT_ROOT.getAndIncrement();
        ROOTS.put(t, o);
        f.rootStack.push(t);
        return t;
    }

    static Object deRefRoot(long token) { return ROOTS.get(token); }

    static void unregisterRoot(Fiber f, long token) {
        ROOTS.remove(token);
        f.rootStack.remove(token);
    }

    static int liveRoots() { return ROOTS.size(); }

    // ------------------------------------------------- fibers and attachment

    private static final ThreadLocal<Fiber> CURRENT = new ThreadLocal<>();
    static final Map<Long, Fiber> ALL = new LinkedHashMap<>();

    static synchronized Fiber newFiber(String name) {
        Fiber f = new Fiber(name, NEXT_FIBER.getAndIncrement());
        ALL.put(f.id, f);
        return f;
    }

    static void enter(Fiber f) {
        CURRENT.set(f);
        f.carrier = Thread.currentThread();
    }

    static void leave() { CURRENT.remove(); }

    static Fiber current() { return CURRENT.get(); }

    /**
     * Attach the calling native thread before it enters Haskell. Idempotent for
     * a thread that is already carrying a fiber.
     */
    static Fiber attachBound() {
        Fiber f = CURRENT.get();
        if (f != null) {
            f.attachDepth++;
            return f;
        }
        f = newFiber("bound-" + Thread.currentThread().getName());
        f.bound = true;
        f.attachedFromForeignThread = true;
        f.attachDepth = 1;
        CURRENT.set(f);
        f.carrier = Thread.currentThread();
        return f;
    }

    static void detachBound() {
        Fiber f = CURRENT.get();
        if (f == null || !f.attachedFromForeignThread) {
            return;
        }
        f.attachDepth--;
        if (f.attachDepth <= 0) {
            CURRENT.remove();
        }
    }

    /** Every entry into modelled Haskell code goes through this gate. */
    static Fiber requireAttached() {
        Fiber f = CURRENT.get();
        if (f == null) {
            throw new IllegalStateException(
                    "unattached native thread entered Haskell: " + Thread.currentThread().getName());
        }
        return f;
    }

    // ------------------------------------------------------- foreign frames

    static ForeignFrame pushForeign(Fiber f, CallKind kind,
                                    java.lang.foreign.MemorySegment cancelFlag) {
        boolean release;
        switch (kind) {
            case SAFE -> release = !Defects.safeCallKeepsCapability;
            case UNSAFE -> release = Defects.unsafeCallReleasesCapability;
            default -> release = true;
        }
        ForeignFrame fr = new ForeignFrame(kind, release, cancelFlag);
        f.foreignFrames.push(fr);
        if (release && f.cap != null) f.cap.release(f);
        return fr;
    }

    static void popForeign(Fiber f) {
        ForeignFrame fr = f.foreignFrames.pop();
        if (fr.capabilityReleased && f.cap != null) f.cap.acquire(f);
    }

    /**
     * Model of throwTo against a fiber that is inside a foreign call. The only
     * mechanism available is the cooperative cancel flag on an INTERRUPTIBLE
     * frame; nothing here force-kills a thread executing native code.
     */
    static String throwToInForeignCall(Fiber target, String exc) {
        target.pendingAsync = exc;
        ForeignFrame fr = target.foreignFrames.peek();
        if (fr == null) return "not-in-foreign-call";
        if (fr.kind != CallKind.INTERRUPTIBLE) return "deferred-non-interruptible-frame";
        if (fr.cancelFlag == null) return "deferred-no-cancellation-channel";
        if (Defects.interruptibleIgnoresCancel) return "defect-cancel-not-signalled";
        fr.cancelRequested = true;
        fr.cancelFlag.set(Native.I32, 0, 1);
        return "cancel-requested";
    }

    /** Delivery happens only here, i.e. only at a semantic safe point. */
    static String safePoint(Fiber f) {
        String p = f.pendingAsync;
        if (p != null) {
            f.pendingAsync = null;
            f.deliveredAsync = p;
            return p;
        }
        return null;
    }
}
