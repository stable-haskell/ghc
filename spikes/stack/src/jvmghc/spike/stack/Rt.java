// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * Core runtime entities for the Goal 0001 explicit-stack spike.
 *
 * <p>Architectural claim under test: <em>no semantic state lives in a Java
 * local or a Java frame</em>. Every frame of the Haskell control stack is an
 * explicit {@link Frame} in an explicit segmented {@link Stack} owned by a
 * {@link Fiber}. The Java stack is used only as a bounded accelerator.
 *
 * <p>Forbidden and not used anywhere in this spike: {@code sun.misc.Unsafe},
 * JNI, private JVM APIs, {@code Thread.stop/suspend/resume}, Java interruption
 * as Haskell async delivery, and host stack introspection.
 */
public final class Rt {
    private Rt() {}

    // ---------------------------------------------------------------- errors

    /**
     * Internal control-flow signal used to unwind <em>accelerator</em> Java
     * frames back to the dispatcher. It carries no semantic state: the
     * semantic unwind is performed explicitly over {@link Stack} afterwards.
     */
    public static final class HsRaise extends RuntimeException {
        private static final long serialVersionUID = 1L;
        public final transient HsExc exc;
        public final boolean async;
        public HsRaise(HsExc e, boolean async) {
            super(e.name, null, false, false);
            this.exc = e;
            this.async = async;
        }
    }

    /** A runtime invariant failure. Fails loudly; never converted to a Haskell exception. */
    public static final class Invariant extends RuntimeException {
        private static final long serialVersionUID = 1L;
        public Invariant(String m) { super(m); }
    }

    /** Haskell-level exception value. */
    public static final class HsExc {
        public final String name;
        public final Object payload;
        public HsExc(String name) { this(name, null); }
        public HsExc(String name, Object payload) { this.name = name; this.payload = payload; }
        @Override public String toString() { return payload == null ? name : name + "(" + payload + ")"; }
    }

    /** The catchable Haskell condition raised when the logical stack limit is crossed. */
    public static HsExc stackOverflow() { return new HsExc("StackOverflow"); }

    // -------------------------------------------------------------- closures

    public enum Kind {
        CON, FUN, PAP, THUNK, BLACKHOLE, IND, RAISE, AP_STACK
    }

    /** A runtime-private closure described by kind + shape. */
    public static final class Closure {
        public final long id;
        public Kind kind;
        public String info;            // info-table name, for diagnostics
        public Block code;             // FUN / THUNK entry
        public int arity;              // FUN arity
        public Object[] fields;        // CON fields, PAP args, RAISE payload
        public Closure fun;            // PAP target
        public Closure ind;            // IND target
        public Fiber owner;            // BLACKHOLE claimant
        public final ArrayDeque<Fiber> waiters = new ArrayDeque<>();
        public boolean noDuplicate;    // thunk requests single-owner claim
        public List<Frame> suspended;  // AP_STACK: captured continuation frames
        public boolean claimPending;   // lazy-blackhole model: entered, not yet claimed

        Closure(long id, Kind k, String info) { this.id = id; this.kind = k; this.info = info; }
        @Override public String toString() { return info + "#" + id + ":" + kind; }
    }

    /** Allocation site. Allocation is a declared async-delivery point. */
    public static final class Heap {
        private long next = 1;
        public long allocations;

        public Closure con(String info, Object... fields) {
            Closure c = new Closure(next++, Kind.CON, info);
            c.fields = fields;
            allocations++;
            return c;
        }
        public Closure fun(String info, int arity, Block code) {
            Closure c = new Closure(next++, Kind.FUN, info);
            c.arity = arity; c.code = code;
            allocations++;
            return c;
        }
        public Closure pap(String info, Closure f, Object... args) {
            Closure c = new Closure(next++, Kind.PAP, info);
            c.fun = f; c.fields = args;
            allocations++;
            return c;
        }
        public Closure thunk(String info, Block code, boolean noDup) {
            Closure c = new Closure(next++, Kind.THUNK, info);
            c.code = code; c.noDuplicate = noDup;
            allocations++;
            return c;
        }
        public Closure raiseClosure(HsExc e) {
            Closure c = new Closure(next++, Kind.RAISE, "raise");
            c.fields = new Object[] { e };
            allocations++;
            return c;
        }
        public Closure apStack(List<Frame> frames) {
            Closure c = new Closure(next++, Kind.AP_STACK, "AP_STACK");
            c.suspended = frames;
            allocations++;
            return c;
        }
    }

    // ---------------------------------------------------------------- frames

    /** The initial frame set from docs/architecture/RTS-SEMANTICS.md section 3. */
    public enum FrameKind {
        RET_CASE, RET_CALL, UPDATE, CATCH, MASK_RESTORE, APPLY, UNDERFLOW, FOREIGN, PROFILE, CAPTURE
    }

    /** An explicit stack frame with a shape id and typed slots. */
    public static final class Frame {
        public final FrameKind kind;
        public final int shapeId;
        public final Object[] refs;
        public final long[] prims;
        public final Block cont;

        public Frame(FrameKind kind, int shapeId, Block cont, Object[] refs, long[] prims) {
            this.kind = kind; this.shapeId = shapeId; this.cont = cont;
            this.refs = refs == null ? new Object[0] : refs;
            this.prims = prims == null ? new long[0] : prims;
        }
        public static Frame retCase(Block cont, Object... refs) {
            return new Frame(FrameKind.RET_CASE, 1, cont, refs, null);
        }
        public static Frame retCall(Block cont, Object... refs) {
            return new Frame(FrameKind.RET_CALL, 2, cont, refs, null);
        }
        public static Frame update(Closure updatee) {
            return new Frame(FrameKind.UPDATE, 3, null, new Object[] { updatee }, null);
        }
        public static Frame catchF(Block handler, int priorMask) {
            return new Frame(FrameKind.CATCH, 4, handler, null, new long[] { priorMask });
        }
        public static Frame maskRestore(int priorMask) {
            return new Frame(FrameKind.MASK_RESTORE, 5, null, null, new long[] { priorMask });
        }
        public static Frame capture() {
            return new Frame(FrameKind.CAPTURE, 10, null, null, null);
        }
        @Override public String toString() { return kind + "/" + shapeId; }
    }

    // ----------------------------------------------------------------- stack

    /**
     * Explicit segmented stack. Chunks are linked; a chunk boundary is an
     * UNDERFLOW link. Logical depth is bounded by the frozen
     * {@code haskell_logical_stack_limit}; crossing it raises a catchable
     * Haskell condition, never a host {@link StackOverflowError}.
     */
    public static final class Stack {
        public static final int CHUNK = 32;

        private static final class Chunk {
            final Frame[] slots = new Frame[CHUNK];
            int sp;                 // next free index
            Chunk prev;
        }

        private Chunk top = new Chunk();
        private int depth;
        public int chunks = 1;
        public int maxDepth;
        private final int limit;

        public Stack(int limit) { this.limit = limit; }

        public int depth() { return depth; }
        public boolean isEmpty() { return depth == 0; }

        /** Push a frame. Raises the catchable Haskell StackOverflow at the limit. */
        public void push(Frame f) {
            if (depth >= limit) {
                throw new HsRaise(stackOverflow(), false);
            }
            if (top.sp == CHUNK) {
                Chunk n = new Chunk();
                n.prev = top;
                top = n;
                chunks++;
            }
            top.slots[top.sp++] = f;
            depth++;
            if (depth > maxDepth) maxDepth = depth;
        }

        public Frame pop() {
            if (depth == 0) throw new Invariant("pop from empty explicit stack");
            while (top.sp == 0) {           // UNDERFLOW link
                top = top.prev;
                chunks--;
            }
            Frame f = top.slots[--top.sp];
            top.slots[top.sp] = null;
            depth--;
            return f;
        }

        public Frame peek() {
            Chunk c = top;
            while (c != null && c.sp == 0) c = c.prev;
            if (c == null) return null;
            return c.slots[c.sp - 1];
        }

        /** Materialize the whole stack top-down. Used by CAPTURE. */
        public List<Frame> snapshot() {
            List<Frame> out = new ArrayList<>(depth);
            Chunk c = top;
            while (c != null) {
                for (int i = c.sp - 1; i >= 0; i--) out.add(c.slots[i]);
                c = c.prev;
            }
            return out;
        }

        /** Push a materialized continuation (top-down order) back onto the stack. */
        public void restore(List<Frame> frames) {
            for (int i = frames.size() - 1; i >= 0; i--) push(frames.get(i));
        }
    }

    // ----------------------------------------------------------------- fiber

    public enum FiberState { RUNNABLE, BLOCKED, DONE, DIED }
    public enum BlockReason { NONE, BLACKHOLE, MVAR }

    /** Masking state. Ordered: higher value is stronger. */
    public static final int UNMASKED = 0;
    public static final int MASKED_INTERRUPTIBLE = 1;
    public static final int MASKED_UNINTERRUPTIBLE = 2;

    /** An asynchronous exception request targeted at a fiber. */
    public static final class AsyncReq {
        public final long seq;
        public final HsExc exc;
        public final String source;
        public boolean delivered;
        public AsyncReq(long seq, HsExc exc, String source) {
            this.seq = seq; this.exc = exc; this.source = source;
        }
        @Override public String toString() { return "#" + seq + " " + exc + " from " + source; }
    }

    /** A Haskell thread (TSO). All semantic state is here, never in a Java frame. */
    public static final class Fiber {
        public final long id;
        public final Stack stack;
        public FiberState state = FiberState.RUNNABLE;
        public Block next;                 // next block to run
        public Object ret;                 // result register
        public Closure node;               // current closure register
        public Object[] argBank = new Object[0];   // argument bank
        public int mask = UNMASKED;
        public final ArrayDeque<AsyncReq> pending = new ArrayDeque<>();
        public BlockReason blocked = BlockReason.NONE;
        public Object blockToken;
        public int fuel;
        public int accelDepth;
        public int maxAccelDepth;
        public long steps;
        public long bounces;
        /** Set by an allocation point: the next dispatcher bounce is a poll site. */
        public boolean pollNow;
        /** STACK-008: a capture asked for at a point that must bounce first. */
        public boolean captureRequested;
        public List<Frame> captured;
        public HsExc uncaught;
        public final List<String> effects = new ArrayList<>();
        /** Handles issued to the current block and not yet recorded in a frame. */
        public final List<Object> issuedHandles = new ArrayList<>();

        public Fiber(long id, int stackLimit) { this.id = id; this.stack = new Stack(stackLimit); }
        @Override public String toString() { return "fiber" + id + "/" + state; }
    }

    // ------------------------------------------------------------ code block

    /**
     * A unit of generated code. Returns the next block for a tail transfer, or
     * {@code null} to hand control back to the enclosing accelerator /
     * dispatcher (which resumes from {@link Fiber#next} or the explicit stack).
     */
    public interface Block {
        Block exec(Fiber f);
    }
}
