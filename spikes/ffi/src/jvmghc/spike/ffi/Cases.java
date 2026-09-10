// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SegmentAllocator;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/** FFI-001 .. FFI-005. */
final class Cases {
    private Cases() {}

    static final int UPCALL_FAILED = -999;

    // ------------------------------------------------------------- FFI-001

    /** Recomputes every oracle key from the Java FFM side. */
    static Map<String, String> javaObservations(Arena a) throws Throwable {
        Map<String, String> m = new LinkedHashMap<>();
        m.put("add_i32", Integer.toString((int) Native.add_i32.invoke(2100000000, 47000000)));
        m.put("add_i32_neg", Integer.toString((int) Native.add_i32.invoke(-2147483648, 7)));
        m.put("mix_i64", Long.toString(
                (long) Native.mix_i64.invoke((byte) -128, (short) 32767, -3, 1234567890123L)));
        m.put("mix_fp", hex((double) Native.mix_fp.invoke(0.1f, 0.2)));

        byte[] msg = "goal-0001-ffm".getBytes(StandardCharsets.US_ASCII);
        MemorySegment buf = a.allocate(msg.length);
        MemorySegment.copy(msg, 0, buf, Native.I8, 0, msg.length);
        m.put("hash", Long.toUnsignedString((long) Native.hash_bytes.invoke(buf, msg.length)));
        m.put("nine", Long.toString(
                (long) Native.nine.invoke(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L)));

        long offA = Native.S.byteOffset(PathElement.groupElement("a"));
        long offB = Native.S.byteOffset(PathElement.groupElement("b"));
        long offC = Native.S.byteOffset(PathElement.groupElement("c"));
        MemorySegment s = (MemorySegment) Native.make_s.invoke((SegmentAllocator) a, -7, 2.5, (short) -9);
        m.put("make_s.a", Integer.toString(s.get(Native.I32, offA)));
        m.put("make_s.b", hex(s.get(Native.F64, offB)));
        m.put("make_s.c", Integer.toString(s.get(Native.I16, offC)));

        if (Defects.wrongStructLayout) {
            MemorySegment bad = a.allocate(Native.S_BAD);
            bad.fill((byte) 0);
            bad.set(Native.F64, Native.S_BAD.byteOffset(PathElement.groupElement("b")), 2.5);
            bad.set(Native.I32, Native.S_BAD.byteOffset(PathElement.groupElement("a")), -7);
            bad.set(Native.I16, Native.S_BAD.byteOffset(PathElement.groupElement("c")), (short) -9);
            m.put("sum_s", hex((double) Native.sum_s_bad.invoke(bad)));
        } else {
            m.put("sum_s", hex((double) Native.sum_s.invoke(s)));
        }

        MemorySegment p = (MemorySegment) Native.pair.invoke((SegmentAllocator) a, 0x0123456789ABCDEFL);
        m.put("pair.hi", Long.toString(p.get(Native.I64, 0)));
        m.put("pair.lo", Long.toString(p.get(Native.I64, 8)));
        m.put("pair_sum", Long.toString((long) Native.pair_sum.invoke(p)));

        MemorySegment q = (MemorySegment) Native.quad.invoke((SegmentAllocator) a, 0.5);
        for (int i = 0; i < 4; i++) m.put("quad.v" + i, hex(q.get(Native.F64, 8L * i)));
        m.put("quad_sum", hex((double) Native.quad_sum.invoke(q)));

        MemorySegment b = (MemorySegment) Native.big.invoke((SegmentAllocator) a, -3000000000L);
        m.put("big.a", Long.toString(b.get(Native.I64, 0)));
        m.put("big.b", Long.toString(b.get(Native.I64, 8)));
        m.put("big.c", Long.toString(b.get(Native.I64, 16)));
        m.put("big_sum", Long.toString((long) Native.big_sum.invoke(b)));

        MemorySegment lay = a.allocate(Native.I64, 10);
        Native.layout.invoke(lay);
        String[] keys = {"sizeof_S", "off_a", "off_b", "off_c", "sizeof_Pair",
                "sizeof_Quad", "sizeof_Big", "align_S", "sizeof_ptr", "sizeof_long"};
        for (int i = 0; i < keys.length; i++) {
            m.put("layout." + keys[i], Long.toString(lay.get(Native.I64, 8L * i)));
        }

        MemorySegment cap = a.allocate(Native.ERRNO_STATE);
        int r = (int) Native.set_errno.invoke(cap, 42);
        m.put("errno_ret", Integer.toString(r));
        m.put("errno_val", Integer.toString((int) Native.ERRNO.get(cap, 0L)));
        return m;
    }

    private static String hex(double d) {
        return String.format("%016x", Double.doubleToRawLongBits(d));
    }

    /** Returns the list of disagreeing keys. */
    static List<String> compare(Map<String, String> oracle, Map<String, String> java) {
        List<String> bad = new ArrayList<>();
        for (Map.Entry<String, String> e : oracle.entrySet()) {
            String jv = java.get(e.getKey());
            if (jv == null || !jv.equals(e.getValue())) {
                bad.add(e.getKey() + "(c=" + e.getValue() + ",java=" + jv + ")");
            }
        }
        for (String k : java.keySet()) if (!oracle.containsKey(k)) bad.add(k + "(java-only)");
        return bad;
    }

    static void ffi001(Path oracleOut, String wrongLayoutOutcome) throws Throwable {
        Map<String, String> oracle = new LinkedHashMap<>();
        for (String line : Files.readAllLines(oracleOut)) {
            int i = line.indexOf('=');
            if (i > 0) oracle.put(line.substring(0, i), line.substring(i + 1));
        }
        Chk.note("FFI-001", "oracle_keys", oracle.size());

        List<String> bad;
        try (Arena a = Arena.ofConfined()) {
            bad = compare(oracle, javaObservations(a));
        }
        Chk.eq("FFI-001", "disagreeing_keys", "[]", bad.toString());
        Chk.note("FFI-001", "layout_source", "C offsetof/sizeof read back through spike_layout");

        // Structural sub-observations that make the agreement mean something.
        Chk.ok("FFI-001", "struct_has_c_padding", Native.S.byteSize() == 24
                && Native.S.byteOffset(PathElement.groupElement("b")) == 8);
        Chk.ok("FFI-001", "hfa_returned_by_value", Native.QUAD.byteSize() == 32);
        Chk.ok("FFI-001", "indirect_return_struct", Native.BIG.byteSize() == 24);

        // Negative control: a well formed but wrong layout must break agreement.
        Defects.wrongStructLayout = true;
        List<String> badCtl;
        String observed;
        try (Arena a = Arena.ofConfined()) {
            badCtl = compare(oracle, javaObservations(a));
            observed = badCtl.isEmpty() ? "no-disagreement" : badCtl.get(0);
        } catch (Throwable t) {
            badCtl = List.of("threw");
            observed = t.getClass().getSimpleName();
        }
        Defects.wrongStructLayout = false;
        // The wrong layout must show up as a DISAGREEMENT on the struct-sum key,
        // not merely as "the comparison stopped agreeing".
        Chk.control("FFI-001", "wrongStructLayout", badCtl.isEmpty(), observed, "sum_s(c=");
        Chk.control("FFI-001", "wrongAbiClass(out-of-process)",
                "REJECTED".equals(wrongLayoutOutcome), wrongLayoutOutcome,
                "DID-NOT-REJECT:");
        Chk.note("FFI-001", "FINDING",
                "FFM links a downcall against the layout the caller supplies and has no "
                + "access to the C declaration, so it cannot detect a wrong layout. The "
                + "same-size wrong-offset control returns a wrong value; the wrong-size "
                + "control changes the AAPCS64 argument class and was observed to kill the "
                + "JVM with SIGSEGV inside spike_sum_s. Layout correctness is therefore a "
                + "toolchain obligation on the compiler, not a property the platform "
                + "enforces. This is the same guarantee C itself gives, and it is not a "
                + "supported path, but it must be an explicit obligation of the goal that "
                + "generates layouts.");

        Chk.verdict("FFI-001", bad.isEmpty() ? "PASS" : "FAIL-IMPLEMENTATION",
                "required observation is stated in full by the matrix and contract: "
                + "agreement with a C oracle. No policy document is consulted.");
    }

    // ------------------------------------------------------------- FFI-002

    static final class Closure {
        final int n;
        Closure(int n) { this.n = n; }
    }

    static void ffi002() throws Throwable {
        Rt.Capability cap = new Rt.Capability("cap-0");
        Rt.Fiber f = Rt.newFiber("A");
        Rt.enter(f);
        cap.acquire(f);

        Closure closure = new Closure(32);
        long root = Rt.registerRoot(f, closure);

        final Object[] seenRoot = new Object[1];
        final Thread[] cbThread = new Thread[1];
        final Rt.Fiber[] cbFiber = new Rt.Fiber[1];
        final Throwable[] err = new Throwable[1];
        final boolean[] capHeldInUpcall = new boolean[1];

        int result;
        boolean aliveDuring;
        try (Arena owner = Arena.ofConfined()) {
            MemorySegment stub = Upcalls.stub(owner, x -> {
                try {
                    Rt.Fiber me = Rt.requireAttached();
                    cbFiber[0] = me;
                    cbThread[0] = Thread.currentThread();
                    capHeldInUpcall[0] = cap.ownedBy(me);
                    Object o = Rt.deRefRoot(root);
                    seenRoot[0] = o;
                    return x + ((Closure) o).n;
                } catch (Throwable t) {
                    err[0] = t;
                    return UPCALL_FAILED;
                }
            });
            aliveDuring = stub.scope().isAlive();
            if (Defects.dropRootBeforeDowncall) Rt.unregisterRoot(f, root);
            Rt.pushForeign(f, Rt.CallKind.UNSAFE, null);
            result = (int) Native.apply.invoke(stub, 10);
            Rt.popForeign(f);
            Chk.note("FFI-002", "stub_scope_alive_during_call", aliveDuring);
        }

        Chk.eq("FFI-002", "upcall_result", 42, result);
        Chk.ok("FFI-002", "upcall_reached_registered_root", seenRoot[0] == closure);
        Chk.ok("FFI-002", "upcall_ran_on_caller_fiber", cbFiber[0] == f);
        Chk.ok("FFI-002", "upcall_ran_on_caller_thread", cbThread[0] == Thread.currentThread());
        Chk.ok("FFI-002", "capability_held_across_upcall", capHeldInUpcall[0]);
        Chk.ok("FFI-002", "no_upcall_exception", err[0] == null);
        Chk.ok("FFI-002", "stub_alive_during_call", aliveDuring);

        // Root lifetime is runtime owned, not arena owned: closing the arena
        // that hosted the stub must not disturb the registered root.
        Chk.ok("FFI-002", "root_survives_owner_arena_close", Rt.deRefRoot(root) == closure);
        Rt.unregisterRoot(f, root);
        Chk.ok("FFI-002", "root_gone_after_unregister", Rt.deRefRoot(root) == null);

        cap.release(f);
        Rt.leave();

        Chk.verdict("FFI-002", "PASS",
                "operationalised from RTS-SEMANTICS.md sections 4 and 7 plus the goal's "
                + "'stable pointers and root/lifetime registration'. No silent document.");
    }

    /**
     * Control probe for FFI-002. Returns a SELF-DESCRIBING observation, not a
     * bare boolean: a control has to say WHY the assertion stopped holding, or
     * any mutation that merely breaks the probe reads as a firing.
     *
     * @return "result=&lt;int&gt;,rootDeRefd=&lt;bool&gt;,noCtlFailures=&lt;bool&gt;"
     */
    static String ffi002Holds() {
        int before = Chk.failed.getOrDefault("FFI-002-ctl", 0);
        Rt.Capability cap = new Rt.Capability("cap-ctl");
        Rt.Fiber f = Rt.newFiber("A-ctl");
        Rt.enter(f);
        cap.acquire(f);
        Closure closure = new Closure(32);
        long root = Rt.registerRoot(f, closure);
        final Object[] seen = new Object[1];
        int result;
        try (Arena owner = Arena.ofConfined()) {
            MemorySegment stub = Upcalls.stub(owner, x -> {
                try {
                    Object o = Rt.deRefRoot(root);
                    seen[0] = o;
                    return x + ((Closure) o).n;
                } catch (Throwable t) {
                    return UPCALL_FAILED;
                }
            });
            if (Defects.dropRootBeforeDowncall) Rt.unregisterRoot(f, root);
            Rt.pushForeign(f, Rt.CallKind.UNSAFE, null);
            result = (int) Native.apply.invoke(stub, 10);
            Rt.popForeign(f);
        } catch (Throwable t) {
            result = UPCALL_FAILED;
        }
        Rt.unregisterRoot(f, root);
        cap.release(f);
        Rt.leave();
        return "result=" + result + ",rootDeRefd=" + (seen[0] == closure)
                + ",noCtlFailures=" + (before == 0);
    }

    // ------------------------------------------------------------- FFI-003

    static void ffi003() throws Throwable {
        final String[] threadName = new String[1];
        final boolean[] daemon = new boolean[1];
        final boolean[] attachedFlag = new boolean[1];
        final boolean[] distinctFiber = new boolean[1];
        final boolean[] boundFlag = new boolean[1];
        final Throwable[] err = new Throwable[1];
        Rt.Fiber caller = Rt.newFiber("caller");
        Rt.enter(caller);

        int r;
        try (Arena shared = Arena.ofShared()) {
            MemorySegment stub = Upcalls.stub(shared, x -> {
                try {
                    if (!Defects.skipAttach) Rt.attachBound();
                    Rt.Fiber me = Rt.requireAttached();
                    attachedFlag[0] = true;
                    boundFlag[0] = me.bound && me.attachedFromForeignThread;
                    distinctFiber[0] = me != caller;
                    threadName[0] = Thread.currentThread().getName();
                    daemon[0] = Thread.currentThread().isDaemon();
                    return x * 2;
                } catch (Throwable t) {
                    err[0] = t;
                    return UPCALL_FAILED;
                } finally {
                    if (!Defects.skipAttach) Rt.detachBound();
                }
            });
            r = (int) Native.call_on_thread.invoke(stub, 21);
        }

        Chk.eq("FFI-003", "upcall_result", 42, r);
        Chk.ok("FFI-003", "attached_before_entering_haskell", attachedFlag[0]);
        Chk.ok("FFI-003", "attached_fiber_is_bound_and_foreign", boundFlag[0]);
        Chk.ok("FFI-003", "attached_fiber_distinct_from_caller", distinctFiber[0]);
        Chk.ok("FFI-003", "no_upcall_exception", err[0] == null);
        Chk.ok("FFI-003", "ran_off_the_caller_thread",
                threadName[0] != null && !threadName[0].equals(Thread.currentThread().getName()));
        Chk.measure("FFI-003", "foreign_thread_java_name", threadName[0]);
        Chk.measure("FFI-003", "foreign_thread_is_daemon", daemon[0]);

        // A confined stub called from the foreign thread must fail definitely,
        // not corrupt state: this is the negative half of "attach safely".
        String confinedOutcome;
        final Throwable[] cerr = new Throwable[1];
        try (Arena confined = Arena.ofConfined()) {
            MemorySegment cstub = Upcalls.stub(confined, x -> {
                try { return x; } catch (Throwable t) { cerr[0] = t; return UPCALL_FAILED; }
            });
            int cr = (int) Native.call_on_thread.invoke(cstub, 5);
            confinedOutcome = "returned:" + cr;
        } catch (Throwable t) {
            confinedOutcome = "threw:" + t.getClass().getSimpleName();
        }
        Chk.note("FFI-003", "confined_stub_from_foreign_thread", confinedOutcome);
        Chk.note("FFI-003", "FINDING",
                "an upcall stub created in a CONFINED arena was entered successfully from a "
                + "thread the JVM had never seen. Arena confinement constrains memory access, "
                + "not upcall entry, so a confined arena gives no protection at the callback "
                + "boundary. Combined with FFI-009's out-of-process result, the obligation is "
                + "that callback entry points must never be owner-scoped stubs.");

        Rt.leave();
        Chk.verdict("FFI-003", "PASS",
                "RTS-SEMANTICS.md section 4 states the rule verbatim: 'Bound callback "
                + "threads attach before entering Haskell.' Determined, not chosen.");
    }

    /**
     * Control probe for FFI-003. Self-describing for the same reason as
     * {@link #ffi002Holds}.
     *
     * @return "r=&lt;int&gt;,attached=&lt;bool&gt;,err=&lt;simple name|none&gt;"
     */
    static String ffi003Holds() {
        final boolean[] attached = new boolean[1];
        final Throwable[] err = new Throwable[1];
        int r;
        try (Arena shared = Arena.ofShared()) {
            MemorySegment stub = Upcalls.stub(shared, x -> {
                try {
                    if (!Defects.skipAttach) Rt.attachBound();
                    Rt.requireAttached();
                    attached[0] = true;
                    return x * 2;
                } catch (Throwable t) {
                    err[0] = t;
                    return UPCALL_FAILED;
                } finally {
                    if (!Defects.skipAttach) Rt.detachBound();
                }
            });
            r = (int) Native.call_on_thread.invoke(stub, 21);
        } catch (Throwable t) {
            return "r=threw,attached=" + attached[0] + ",err=" + t.getClass().getSimpleName();
        }
        return "r=" + r + ",attached=" + attached[0]
                + ",err=" + (err[0] == null ? "none" : err[0].getClass().getSimpleName());
    }

    // ------------------------------------------------------------- FFI-004

    static final int REENTRY_DEPTH = 8;

    /** One reentrant descent. Returns null on success, or a failure reason. */
    static String reentrantRun() throws Throwable {
        Rt.Capability cap = new Rt.Capability("cap-r");
        Rt.Fiber f = Rt.newFiber("R");
        Rt.enter(f);
        cap.acquire(f);
        int rootsBefore = Rt.liveRoots();
        final String[] problem = new String[1];
        final int[] maxDepthSeen = new int[1];

        try (Arena owner = Arena.ofConfined()) {
            MemorySegment[] self = new MemorySegment[1];
            self[0] = Upcalls.stub(owner, x -> {
                long myRoot = -1;
                try {
                    Rt.Fiber me = Rt.requireAttached();
                    if (Defects.upcallClobbersRoots) me.rootStack.clear();
                    if (Defects.nonReentrantCapability) {
                        if (!cap.acquireStrict(me, 250)) {
                            problem[0] = "deadlock: non-reentrant capability acquire timed out at depth " + x;
                            return UPCALL_FAILED;
                        }
                    } else if (!cap.ownedBy(me)) {
                        problem[0] = "root/capability loss: fiber does not own its capability at depth " + x;
                        return UPCALL_FAILED;
                    }
                    myRoot = Rt.registerRoot(me, "level-" + x);
                    maxDepthSeen[0] = Math.max(maxDepthSeen[0], REENTRY_DEPTH - x + 1);
                    int sub = 0;
                    if (x > 0) {
                        Rt.pushForeign(me, Rt.CallKind.UNSAFE, null);
                        sub = (int) Native.apply.invoke(self[0], x - 1);
                        Rt.popForeign(me);
                        if (sub == UPCALL_FAILED) return UPCALL_FAILED;
                    }
                    // Every level from here to the outermost must still be rooted.
                    int expected = REENTRY_DEPTH - x + 1;
                    if (me.rootStack.size() != expected) {
                        problem[0] = "root loss: depth " + x + " sees " + me.rootStack.size()
                                + " roots, expected " + expected;
                        return UPCALL_FAILED;
                    }
                    for (long t : me.rootStack) {
                        if (Rt.deRefRoot(t) == null) {
                            problem[0] = "root loss: dangling token at depth " + x;
                            return UPCALL_FAILED;
                        }
                    }
                    return sub + 1;
                } catch (Throwable t) {
                    problem[0] = "exception: " + t;
                    return UPCALL_FAILED;
                } finally {
                    if (myRoot >= 0) Rt.unregisterRoot(Rt.current(), myRoot);
                }
            });

            Rt.pushForeign(f, Rt.CallKind.UNSAFE, null);
            int r = (int) Native.apply.invoke(self[0], REENTRY_DEPTH);
            Rt.popForeign(f);
            if (problem[0] != null) { cap.release(f); Rt.leave(); return problem[0]; }
            if (r != REENTRY_DEPTH + 1) { cap.release(f); Rt.leave(); return "wrong result " + r; }
        }
        int rootsAfter = Rt.liveRoots();
        cap.release(f);
        Rt.leave();
        if (rootsAfter != rootsBefore) return "root leak: " + rootsBefore + " -> " + rootsAfter;
        if (maxDepthSeen[0] != REENTRY_DEPTH + 1) return "depth not reached: " + maxDepthSeen[0];
        return null;
    }

    static void ffi004(int n) throws Throwable {
        int bad = 0;
        String first = null;
        for (int i = 0; i < n; i++) {
            String p = reentrantRun();
            if (p != null) { bad++; if (first == null) first = p; }
        }
        Chk.note("FFI-004", "runs", n);
        Chk.note("FFI-004", "depth", REENTRY_DEPTH);
        Chk.eq("FFI-004", "failed_runs", 0, bad);
        if (first != null) Chk.note("FFI-004", "first_failure", first);
        Chk.note("FFI-004", "rate_bound_95pct", "no failure in N=" + n
                + " bounds the per-run failure rate at about 3/" + n + " = "
                + String.format("%.3f", 3.0 / n) + "; it does not establish zero");
        Chk.note("FFI-004", "structural_argument",
                "capability ownership is tested by fiber identity, so re-entry by the "
                + "current owner returns immediately and no wait can occur; the "
                + "nonReentrantCapability control shows the wait is real without it");

        Defects.nonReentrantCapability = true;
        String p1 = reentrantRun();
        Defects.nonReentrantCapability = false;
        Chk.control("FFI-004", "nonReentrantCapability", p1 == null, String.valueOf(p1),
                "deadlock: non-reentrant capability acquire timed out");

        Defects.upcallClobbersRoots = true;
        String p2 = reentrantRun();
        Defects.upcallClobbersRoots = false;
        Chk.control("FFI-004", "upcallClobbersRoots", p2 == null, String.valueOf(p2),
                "root loss:");

        Chk.verdict("FFI-004", bad == 0 ? "PASS" : "FAIL-IMPLEMENTATION",
                "required observation names no external policy: absence of deadlock and "
                + "absence of root loss are both directly observable.");
    }

    // ------------------------------------------------------------- FFI-005

    /**
     * Safe long-call probe.
     *
     * A enters the foreign frame and counts down a latch before B may run
     * (same pin as {@code Cases2.unsafeLongCall}). Without it, B can win
     * {@code ta.start(); tb.start()}, take the capability, write the flag
     * and leave before A pushes the frame. The native call then returns
     * immediately with {@code bRanWhileAInForeign=false}, and the
     * {@code safeCallKeepsCapability} control reports
     * {@code VACUOUS-assertion-still-held}.
     */
    static String safeLongCall(long budgetUs) throws Throwable {
        Rt.Capability cap = new Rt.Capability("cap-s");
        Rt.Fiber a = Rt.newFiber("A");
        Rt.Fiber b = Rt.newFiber("B");
        final int[] nativeResult = {-2};
        final boolean[] sawAInForeign = {false};
        final boolean[] capHeldByB = {false};
        final CountDownLatch aInCall = new CountDownLatch(1);

        try (Arena arena = Arena.ofShared()) {
            MemorySegment flag = arena.allocate(Native.I32);
            flag.set(Native.I32, 0, 0);

            Thread ta = new Thread(() -> {
                try {
                    Rt.enter(a);
                    cap.acquire(a);
                    Rt.pushForeign(a, Rt.CallKind.SAFE, null);
                    aInCall.countDown();
                    nativeResult[0] = (int) Native.block_until.invoke(flag, 1, budgetUs);
                    Rt.popForeign(a);
                    cap.release(a);
                    Rt.leave();
                } catch (Throwable t) {
                    nativeResult[0] = -3;
                    aInCall.countDown();
                }
            }, "fiber-A");

            Thread tb = new Thread(() -> {
                try {
                    if (!aInCall.await(5, TimeUnit.SECONDS)) {
                        return;
                    }
                    Rt.enter(b);
                    cap.acquire(b);
                    sawAInForeign[0] = !a.foreignFrames.isEmpty();
                    capHeldByB[0] = cap.ownedBy(b);
                    b.progress++;
                    flag.set(Native.I32, 0, 1);
                    cap.release(b);
                    Rt.leave();
                } catch (Throwable t) {
                    // recorded through progress staying zero
                }
            }, "fiber-B");

            ta.start();
            if (!aInCall.await(5, TimeUnit.SECONDS)) {
                nativeResult[0] = -4;
            }
            tb.start();
            ta.join();
            tb.join();
        }
        return "r=" + nativeResult[0] + ",progress=" + b.progress
                + ",bRanWhileAInForeign=" + sawAInForeign[0] + ",capHeldByB=" + capHeldByB[0];
    }

    static void ffi005() throws Throwable {
        String out = safeLongCall(5_000_000L);
        Chk.note("FFI-005", "observed", out);
        Chk.ok("FFI-005", "native_call_returned_because_other_fiber_ran", out.startsWith("r=1,"));
        Chk.ok("FFI-005", "other_fiber_progressed", out.contains("progress=1"));
        Chk.ok("FFI-005", "other_fiber_ran_while_caller_in_foreign_frame",
                out.contains("bRanWhileAInForeign=true"));
        Chk.ok("FFI-005", "capability_handed_to_other_fiber", out.contains("capHeldByB=true"));
        Chk.note("FFI-005", "determinism_basis",
                "A counts down a latch after pushForeign; B awaits it before acquiring. "
                + "B writing the flag is a causal precondition of r=1, not of "
                + "bRanWhileAInForeign. Without the rendezvous B can win the start race, "
                + "take the capability, write the flag and leave before A enters.");

        Defects.safeCallKeepsCapability = true;
        String ctl = safeLongCall(300_000L);
        Defects.safeCallKeepsCapability = false;
        // Keeping the capability means no other fiber can unblock the call, so it
        // must run its whole budget and report r=-1.
        Chk.control("FFI-005", "safeCallKeepsCapability", ctl.startsWith("r=1,"), ctl, "r=-1,");

        Chk.verdict("FFI-005", "PASS",
                "required observation is self contained: other fibers progress. The "
                + "capability model is RTS-SEMANTICS.md section 1's, not invented here.");
    }

    /** R16: nested attachBound/detachBound must not drop the outer attach. */
    static void ffiAttachNest() {
        Rt.leave();
        Rt.Fiber outer = Rt.attachBound();
        Rt.Fiber inner = Rt.attachBound();
        Chk.ok("FFI-ATTACH", "nested_same_fiber", outer == inner);
        Rt.detachBound();
        Chk.ok("FFI-ATTACH", "outer_present_after_inner_detach", Rt.current() == outer);
        Rt.detachBound();
        Chk.ok("FFI-ATTACH", "fully_detached", Rt.current() == null);
        Chk.verdict("FFI-ATTACH", "PASS",
                "attachBound is depth-counted; detachBound removes CURRENT only at depth 0");
    }
}
