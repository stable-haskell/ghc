// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.IntUnaryOperator;

/** Upcall stub construction and the revocable callback registry (FFI-009). */
final class Upcalls {
    private Upcalls() {}

    /** Sentinel the C side sees when a callback is refused. */
    static final int REJECTED = Integer.MIN_VALUE;

    private static final MethodHandle CALL_MH;
    private static final MethodHandle DISPATCH_MH;

    static {
        try {
            MethodHandles.Lookup l = MethodHandles.lookup();
            CALL_MH = l.findVirtual(Box.class, "call", MethodType.methodType(int.class, int.class));
            DISPATCH_MH = l.findStatic(Upcalls.class, "dispatch",
                    MethodType.methodType(int.class, long.class, int.class));
        } catch (ReflectiveOperationException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    static final class Box {
        private final IntUnaryOperator f;
        Box(IntUnaryOperator f) { this.f = f; }
        public int call(int x) { return f.applyAsInt(x); }
    }

    /** An upcall stub whose lifetime is exactly {@code arena}'s lifetime. */
    static MemorySegment stub(Arena arena, IntUnaryOperator f) {
        return Native.LINKER.upcallStub(CALL_MH.bindTo(new Box(f)), Native.CB, arena);
    }

    // ------------------------------------------------------------ registry

    /**
     * The revocable registry.
     *
     * The address handed to native code is a single stub in {@link Arena#global},
     * so it is never unmapped and a late call always lands in live JVM code. The
     * *authority* to run Haskell is a token looked up in this map, and closing an
     * owner removes the token. That separation is what makes "callback after
     * owner close" a rejection rather than a jump into freed memory.
     */
    private static final ConcurrentHashMap<Long, Entry> TABLE = new ConcurrentHashMap<>();
    private static final AtomicLong NEXT = new AtomicLong(1000);
    static volatile int rejectedCount = 0;
    static volatile int acceptedCount = 0;
    static volatile String lastRejection = "none";

    record Entry(String owner, IntUnaryOperator f) {}

    private static MemorySegment gate;

    static synchronized MemorySegment gate() {
        if (gate == null) {
            gate = Native.LINKER.upcallStub(DISPATCH_MH, Native.TCB, Arena.global());
        }
        return gate;
    }

    static long publish(String owner, IntUnaryOperator f) {
        long t = NEXT.getAndIncrement();
        TABLE.put(t, new Entry(owner, f));
        return t;
    }

    static void revoke(long token) { TABLE.remove(token); }

    static boolean isLive(long token) { return TABLE.containsKey(token); }

    // --------------------------------------- context-free callback signatures
    //
    // Many C APIs take a bare function pointer with no user-data word, so no
    // token can ride along. The only revocable shape then is one stub per
    // callback in a long-lived arena, whose Java target consults a revocation
    // flag. The stub stays mapped for the life of the process; that retention
    // is the price of never handing native code an address that can be freed.

    static final class Revocable implements IntUnaryOperator {
        private final IntUnaryOperator f;
        private volatile boolean revoked;
        MemorySegment stub;
        Revocable(IntUnaryOperator f) { this.f = f; }
        void revoke() { revoked = true; }
        @Override public int applyAsInt(int x) {
            if (revoked) {
                rejectedCount++;
                lastRejection = "revoked-standalone-stub";
                return REJECTED;
            }
            try {
                Rt.attachBound();
                Rt.requireAttached();
                acceptedCount++;
                return f.applyAsInt(x);
            } finally {
                Rt.detachBound();
            }
        }
    }

    static int retainedStubs = 0;

    /** A permanently mapped, individually revocable stub. */
    static Revocable publishStandalone(IntUnaryOperator f) {
        Revocable r = new Revocable(f);
        retainedStubs++;
        r.stub = Native.LINKER.upcallStub(CALL_MH.bindTo(new Box(r)), Native.CB, Arena.global());
        return r;
    }

    static int dispatch(long token, int arg) {
        Entry e = TABLE.get(token);
        if (e == null) {
            rejectedCount++;
            lastRejection = "no-entry-for-token";
            return REJECTED;
        }
        try {
            Rt.attachBound();
            Rt.requireAttached();
            acceptedCount++;
            return e.f().applyAsInt(arg);
        } finally {
            Rt.detachBound();
        }
    }
}
