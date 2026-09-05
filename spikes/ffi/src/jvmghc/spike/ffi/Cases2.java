// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

/** FFI-006 .. FFI-010. */
final class Cases2 {
    private Cases2() {}

    // ------------------------------------------------------------- FFI-006

    /**
     * Unsafe long-call probe.
     *
     * {@code rendezvous}: A enters the foreign frame and counts down a latch
     * before B or the observer may run (FFI-010-shaped pin). Without it, B
     * can complete before A acquires the capability — that is the 1-in-18
     * retention flip, a start-order race, not a cold JVM.
     */
    static String unsafeLongCall(long budgetUs, boolean rendezvous) throws Throwable {
        Rt.Capability cap = new Rt.Capability("cap-u");
        Rt.Fiber a = Rt.newFiber("A");
        Rt.Fiber b = Rt.newFiber("B");
        final int[] nativeResult = {-2};
        final long[] progressAtReturn = {-1};
        final int[] samples = {0};
        final boolean[] holderAlwaysA = {true};
        // holderAlwaysA starts true, so printing it after ZERO samples reports
        // an initial value as though it were an observation. Track whether the
        // holder was ever actually looked at, and say so when it was not.
        final boolean[] holderObserved = {false};
        final CountDownLatch aInCall = new CountDownLatch(1);
        // The observer must be known to have LOOKED before the window can
        // close, otherwise `samples=zero` is a scheduling accident rather than
        // a measurement. Ordering on this latch removes the race by
        // construction; 100 isolated draws could not reproduce it by rate.
        final CountDownLatch obsLooked = new CountDownLatch(1);

        try (Arena arena = Arena.ofShared()) {
            MemorySegment flag = arena.allocate(Native.I32);
            flag.set(Native.I32, 0, 0);

            Thread ta = new Thread(() -> {
                try {
                    Rt.enter(a);
                    cap.acquire(a);
                    Rt.pushForeign(a, Rt.CallKind.UNSAFE, null);
                    cap.enterCallWindow();
                    aInCall.countDown();
                    nativeResult[0] = (int) Native.block_until.invoke(flag, 1, budgetUs);
                    progressAtReturn[0] = b.progress;
                    // Close the observation window before pop/release so the
                    // observer cannot sample holder after teardown.
                    cap.leaveCallWindow();
                    Rt.popForeign(a);
                    cap.release(a);
                    Rt.leave();
                } catch (Throwable t) {
                    nativeResult[0] = -3;
                    cap.leaveCallWindow();
                    aInCall.countDown();
                }
            }, "fiber-A");

            Thread tb = new Thread(() -> {
                try {
                    if (rendezvous && !Defects.bCompletesBeforeAEntersCall) {
                        if (!aInCall.await(5, TimeUnit.SECONDS)) {
                            return;
                        }
                    }
                    Rt.enter(b);
                    cap.acquire(b);
                    b.progress++;
                    flag.set(Native.I32, 0, 1);
                    cap.release(b);
                    Rt.leave();
                } catch (Throwable t) {
                    // observable as progress staying zero
                }
            }, "fiber-B");

            Thread obs = new Thread(() -> {
                try {
                    if (rendezvous && !Defects.bCompletesBeforeAEntersCall) {
                        if (!aInCall.await(5, TimeUnit.SECONDS)) {
                            return;
                        }
                    }
                } catch (InterruptedException e) {
                    return;
                }
                try {
                    long deadline = System.nanoTime() + 5_000_000_000L;
                    boolean looked = false;
                    while (System.nanoTime() < deadline) {
                        int s = cap.sampleCallWindow(a);
                        if (!looked) {
                            looked = true;
                            obsLooked.countDown();
                        }
                        if (s == 0) {
                            break;
                        }
                        samples[0]++;
                        holderObserved[0] = true;
                        if (s < 0) {
                            holderAlwaysA[0] = false;
                        }
                    }
                } finally {
                    // Never leave a starter blocked: an early return or an
                    // unentered loop must still release the latch.
                    obsLooked.countDown();
                }
            }, "observer");

            if (Defects.bCompletesBeforeAEntersCall) {
                tb.start();
                tb.join();
                // Observer looks BEFORE A enters, so the window is provably
                // shut and samples=zero is forced rather than raced.
                obs.start();
                // The return was DISCARDED. On timeout the starter proceeded
                // as though the observer had looked, and the "by construction,
                // not by rate" claim silently did not hold for that run.
                // Record it in the artifact instead of assuming it away.
                if (!obsLooked.await(5, TimeUnit.SECONDS)) {
                    nativeResult[0] = -5;
                }
                ta.start();
                ta.join();
                obs.join();
            } else if (rendezvous) {
                ta.start();
                if (!aInCall.await(5, TimeUnit.SECONDS)) {
                    nativeResult[0] = -4;
                }
                obs.start();
                // A is parked in block_until and B has not started, so the
                // window cannot be closed when this first look happens --
                // PROVIDED the observer actually looked. A dropped timeout
                // would make that a hope rather than an ordering.
                if (!obsLooked.await(5, TimeUnit.SECONDS)) {
                    nativeResult[0] = -5;
                }
                tb.start();
                ta.join();
                tb.join();
                obs.join();
            } else {
                ta.start();
                obs.start();
                tb.start();
                ta.join();
                tb.join();
                obs.join();
            }
        }
        if (Defects.sampleHolderAfterTeardown) {
            // Reading the holder here IS an observation, just not through the
            // sampler, so it counts for the purpose of reporting a verdict.
            holderObserved[0] = true;
            if (cap.holder() != a) {
                holderAlwaysA[0] = false;
            }
        }
        return "r=" + nativeResult[0] + ",progressAtReturn=" + progressAtReturn[0]
                + ",samples=" + (samples[0] > 0 ? "nonzero" : "zero")
                + ",holderAlwaysA="
                + (holderObserved[0] ? String.valueOf(holderAlwaysA[0]) : "unobserved");
    }

    static String unsafeLongCall(long budgetUs) throws Throwable {
        return unsafeLongCall(budgetUs, true);
    }

    /**
     * No holder verdict may be reported over zero samples.
     *
     * <p>{@code holderAlwaysA} starts true, so an observer that never got to
     * look printed {@code samples=zero,holderAlwaysA=true} -- an initial value
     * presented as an observation. The emitter now prints {@code unobserved}
     * instead, and this makes that a graded property rather than a habit.
     */
    static boolean noVerdictWithoutSamples(String out) {
        return !(out.contains("samples=zero") && out.contains("holderAlwaysA=true"));
    }

    static boolean retentionHolds(String out) {
        return out.startsWith("r=-1,")
                && out.contains("progressAtReturn=0")
                && out.contains("holderAlwaysA=true")
                && out.contains("samples=nonzero");
    }

    static void ffi006() throws Throwable {
        String out = unsafeLongCall(400_000L);
        Chk.note("FFI-006", "observed", out);
        Chk.ok("FFI-006", "call_ran_its_full_budget_no_other_fiber_could_unblock_it",
                out.startsWith("r=-1,"));
        Chk.ok("FFI-006", "no_other_fiber_progressed_during_call",
                out.contains("progressAtReturn=0"));
        Chk.ok("FFI-006", "capability_never_left_the_calling_fiber",
                out.contains("holderAlwaysA=true"));
        Chk.ok("FFI-006", "observation_not_vacuous_samples_taken", out.contains("samples=nonzero"));

        // The same mechanism, driven the other way, so "controllable" is shown
        // rather than asserted.
        Defects.unsafeCallReleasesCapability = true;
        String rel = unsafeLongCall(400_000L);
        Defects.unsafeCallReleasesCapability = false;
        Chk.note("FFI-006", "release_variant_observed", rel);
        // The release variant's `samples` field flipped between runs and flaked
        // the tracked artifact. The observer is now ordered to look while the
        // window is provably open, so a zero-sample release run is a defect,
        // not weather. Graded, so it fails loudly instead of as an artifact
        // mismatch three stages later.
        Chk.ok("FFI-006", "release_variant_observation_not_vacuous",
                rel.contains("samples=nonzero"));
        Chk.ok("FFI-006", "retention_is_a_runtime_choice_both_ways",
                rel.startsWith("r=1,") && rel.contains("progressAtReturn=1"));
        // Falsifier is the CAUSALLY FORCED consequence, not the usual one: if the
        // unsafe call releases the capability, B takes it, increments progress
        // and sets the flag, so A's call returns early and reads progress=1.
        // holderAlwaysA=false additionally requires the sampling observer to
        // land inside B's brief hold, which is a race and not forced.
        Chk.control("FFI-006", "unsafeCallReleasesCapability", rel.startsWith("r=-1,"), rel,
                "progressAtReturn=1");

        Defects.bCompletesBeforeAEntersCall = true;
        String race = unsafeLongCall(400_000L);
        Defects.bCompletesBeforeAEntersCall = false;
        Chk.note("FFI-006", "b_first_start_order", race);
        // The defect runs B to completion BEFORE A starts, so the flag is already
        // set when A calls block_until: it returns at once and reads b.progress=1.
        // That is forced. `samples=zero` is only the USUAL side effect -- it needs
        // the observer to miss A's call window, and in 1 of 13 probe runs under
        // load the observer won that race and reported samples=nonzero. A control
        // must not go red because a race it does not grade came out the other way.
        Chk.control("FFI-006", "bCompletesBeforeAEntersCall", retentionHolds(race), race,
                "progressAtReturn=1");

        Defects.sampleHolderAfterTeardown = true;
        String torn = unsafeLongCall(400_000L);
        Defects.sampleHolderAfterTeardown = false;
        Chk.note("FFI-006", "sample_after_teardown", torn);
        Chk.control("FFI-006", "sampleHolderAfterTeardown", retentionHolds(torn), torn,
                "holderAlwaysA=false");

        // Applies to every observation above, not just the one that flaked.
        Chk.ok("FFI-006", "no_holder_verdict_over_zero_samples",
                noVerdictWithoutSamples(out) && noVerdictWithoutSamples(rel)
                        && noVerdictWithoutSamples(race)
                        && noVerdictWithoutSamples(torn));

        Chk.note("FFI-006", "S-5",
                "SELECTED-SEMANTICS.md S-5 for pure+ffm-darwin-aarch64: "
                + "unsafe RETAINS the capability; safe RELEASES it; "
                + "interruptible DEFERS cancellation to call return.");
        Chk.ok("FFI-006", "agrees_with_S-5_unsafe_retains", retentionHolds(out));
        Chk.verdict("FFI-006", "PASS",
                "S-5 declares unsafe RETAINS (other fibers on the capability do not progress). "
                + "Observed r=-1, progressAtReturn=0, holderAlwaysA=true after a pinned "
                + "rendezvous (A in the foreign frame before B may run). The start-order "
                + "race (B completing before A enters) is the established cause of the "
                + "1-in-18 flip; it is R7-controlled, not assumed to be a cold JVM. "
                + "The observer is ordered to take its first look while the window is "
                + "provably open, so samples=zero is not reachable here by scheduling; "
                + "holderAlwaysA reports 'unobserved' rather than its initial value "
                + "when nothing was sampled.");
    }

    /**
     * Does an FFM downcall delay a JVM safepoint?
     *
     * {@code Linker.Option.critical} suppresses the thread-state transition, so
     * the calling thread stays "in Java" for the whole call and a safepoint
     * request cannot be answered until the call returns. An ordinary downcall
     * transitions to native and the safepoint proceeds. That is the JVM-level
     * analogue of GHC's unsafe/safe distinction, and it is measured here rather
     * than assumed.
     */
    static long gcLatencyDuringCall(boolean critical, long budgetUs) throws Exception {
        final CountDownLatch entering = new CountDownLatch(1);
        Thread t = new Thread(() -> {
            try {
                entering.countDown();
                if (critical) Native.sleep_us_critical.invoke(budgetUs);
                else Native.sleep_us.invoke(budgetUs);
            } catch (Throwable ignored) {
            }
        }, "gc-probe-call");
        t.start();
        entering.await();
        Thread.sleep(30);
        long t0 = System.nanoTime();
        System.gc();
        long ms = (System.nanoTime() - t0) / 1_000_000L;
        t.join();
        return ms;
    }

    static void ffi006Safepoint(int n) throws Exception {
        long t0 = System.nanoTime();
        System.gc();
        long baseline = (System.nanoTime() - t0) / 1_000_000L;

        long worstCritical = 0;
        long bestOrdinary = Long.MAX_VALUE;
        for (int i = 0; i < n; i++) {
            worstCritical = Math.max(worstCritical, gcLatencyDuringCall(true, 400_000L));
            bestOrdinary = Math.min(bestOrdinary, gcLatencyDuringCall(false, 400_000L));
        }
        Chk.measure("FFI-006", "safepoint_probe_runs", n);
        Chk.measure("FFI-006", "gc_baseline_ms", baseline);
        Chk.measure("FFI-006", "gc_ms_worst_during_critical_call", worstCritical);
        Chk.measure("FFI-006", "gc_ms_best_during_ordinary_call", bestOrdinary);

        // Worst case for the blocking claim, best case for the non-blocking
        // claim: each statistic is the one that can refute its own claim.
        Chk.ok("FFI-006", "critical_call_blocks_a_jvm_safepoint", worstCritical >= 100);
        Chk.ok("FFI-006", "ordinary_downcall_does_not_block_a_jvm_safepoint", bestOrdinary < 100);
        // A/B control: the only difference between the two probes is the
        // critical linker option, so the pair controls each other.
        Chk.control("FFI-006", "criticalOptionOnALongCall", worstCritical < 100,
                worstCritical >= 100 ? "gc-blocked-at-least-100ms" : "gc-not-blocked",
                "gc-blocked-at-least-100ms");
        Chk.note("FFI-006", "FINDING",
                "an unsafe-style call modelled with Linker.Option.critical stalls every "
                + "other thread in the JVM for the duration of the call, because no "
                + "safepoint can be reached. An ordinary downcall does not. So the "
                + "safe/unsafe choice on the JVM is not only about the Haskell capability: "
                + "an unsafe long call stalls host GC process-wide. Threshold 100 ms is a "
                + "wide margin over the measured baseline, not a calibrated number.");
    }

    // ------------------------------------------------------------- FFI-007

    /**
     * These interruptible probes call {@code Rt.enter} without
     * {@code cap.acquire}, so {@code pushForeign} takes no lock. Spinning on
     * {@code ArrayDeque.isEmpty()} therefore has no happens-before edge.
     * A counts down after {@code pushForeign}; B awaits that latch before
     * {@code throwTo} / interrupt — the same pin as {@code unsafeLongCall}.
     * {@link Defects#bThrowToBeforeAPushes} skips the pin so B completes
     * throwTo before A pushes; that is the miss, observed as
     * {@code throwTo=not-in-foreign-call}.
     */
    static String interruptibleCooperative() throws Throwable {
        Rt.Fiber a = Rt.newFiber("A");
        final int[] r = {-2};
        final long[] elapsedUs = {-1};
        final String[] delivered = {"none"};
        final String[] throwResult = {"none"};
        final CountDownLatch aInCall = new CountDownLatch(1);

        try (Arena arena = Arena.ofShared()) {
            MemorySegment cancel = arena.allocate(Native.I32);
            cancel.set(Native.I32, 0, 0);
            Thread ta = new Thread(() -> {
                try {
                    Rt.enter(a);
                    Rt.pushForeign(a, Rt.CallKind.INTERRUPTIBLE, cancel);
                    aInCall.countDown();
                    long t0 = System.nanoTime();
                    r[0] = (int) Native.poll_cancel.invoke(cancel, 3_000_000L);
                    elapsedUs[0] = (System.nanoTime() - t0) / 1000L;
                    Rt.popForeign(a);
                    delivered[0] = String.valueOf(Rt.safePoint(a));
                    Rt.leave();
                } catch (Throwable t) {
                    r[0] = -3;
                    aInCall.countDown();
                }
            }, "fiber-A");
            Thread tb = new Thread(() -> {
                try {
                    if (!Defects.bThrowToBeforeAPushes) {
                        if (!aInCall.await(5, TimeUnit.SECONDS)) {
                            return;
                        }
                    }
                    throwResult[0] = Rt.throwToInForeignCall(a, "ThreadKilled");
                } catch (InterruptedException e) {
                    // leave throwResult as none
                }
            }, "fiber-B");
            startInterruptiblePair(ta, tb, aInCall, r);
        }
        Chk.measure("FFI-007", "cooperative_elapsed_us_of_3000000_budget", elapsedUs[0]);
        return "r=" + r[0] + ",throwTo=" + throwResult[0] + ",delivered=" + delivered[0]
                + ",shortened=" + (elapsedUs[0] >= 0 && elapsedUs[0] < 2_500_000L);
    }

    static String interruptibleNonCooperative() throws Throwable {
        Rt.Fiber a = Rt.newFiber("A");
        final int[] r = {-2};
        final String[] delivered = {"none"};
        final String[] throwResult = {"none"};
        final boolean[] pendingWhenCallReturned = {false};
        final CountDownLatch aInCall = new CountDownLatch(1);

        Thread ta = new Thread(() -> {
            try {
                Rt.enter(a);
                Rt.pushForeign(a, Rt.CallKind.INTERRUPTIBLE, null);
                aInCall.countDown();
                r[0] = (int) Native.sleep_us.invoke(250_000L);
                pendingWhenCallReturned[0] = a.pendingAsync != null;
                Rt.popForeign(a);
                delivered[0] = String.valueOf(Rt.safePoint(a));
                Rt.leave();
            } catch (Throwable t) {
                r[0] = -3;
                aInCall.countDown();
            }
        }, "fiber-A");
        Thread tb = new Thread(() -> {
            try {
                if (!Defects.bThrowToBeforeAPushes) {
                    if (!aInCall.await(5, TimeUnit.SECONDS)) {
                        return;
                    }
                }
                throwResult[0] = Rt.throwToInForeignCall(a, "ThreadKilled");
            } catch (InterruptedException e) {
                // leave throwResult as none
            }
        }, "fiber-B");
        startInterruptiblePair(ta, tb, aInCall, r);
        return "r=" + r[0] + ",throwTo=" + throwResult[0] + ",delivered=" + delivered[0]
                + ",stillPendingWhenCallReturned=" + pendingWhenCallReturned[0];
    }

    static String javaInterruptDuringDowncall() throws Throwable {
        final int[] r = {-2};
        final long[] ms = {-1};
        final boolean[] wasInterrupted = {false};
        final Rt.Fiber a = Rt.newFiber("A");
        final CountDownLatch aInCall = new CountDownLatch(1);
        Thread ta = new Thread(() -> {
            try {
                Rt.enter(a);
                Rt.pushForeign(a, Rt.CallKind.INTERRUPTIBLE, null);
                aInCall.countDown();
                long t0 = System.nanoTime();
                r[0] = (int) Native.sleep_us.invoke(250_000L);
                ms[0] = (System.nanoTime() - t0) / 1_000_000L;
                wasInterrupted[0] = Thread.interrupted();
                Rt.popForeign(a);
                Rt.leave();
            } catch (Throwable t) {
                r[0] = -3;
                aInCall.countDown();
            }
        }, "fiber-A");
        Thread tb = new Thread(() -> {
            try {
                if (!aInCall.await(5, TimeUnit.SECONDS)) {
                    return;
                }
                if (!Defects.skipJavaInterrupt) ta.interrupt();
            } catch (InterruptedException e) {
                // skip interrupt
            }
        }, "fiber-B");
        ta.start();
        if (!aInCall.await(5, TimeUnit.SECONDS)) {
            r[0] = -4;
        }
        tb.start();
        ta.join();
        tb.join();
        Chk.measure("FFI-007", "downcall_ms_under_java_interrupt_of_250ms_budget", ms[0]);
        return "r=" + r[0] + ",interruptObserved=" + wasInterrupted[0]
                + ",callRanToCompletion=" + (ms[0] >= 200);
    }

    /**
     * Graded path: A publishes the frame, then B runs. Defect path: B runs
     * throwTo to completion before A is started, so peek() is empty.
     */
    private static void startInterruptiblePair(Thread ta, Thread tb,
                                               CountDownLatch aInCall, int[] r)
            throws InterruptedException {
        if (Defects.bThrowToBeforeAPushes) {
            tb.start();
            tb.join();
            ta.start();
            ta.join();
            return;
        }
        ta.start();
        if (!aInCall.await(5, TimeUnit.SECONDS)) {
            r[0] = -4;
        }
        tb.start();
        ta.join();
        tb.join();
    }

    static void ffi007() throws Throwable {
        String coop = interruptibleCooperative();
        Chk.note("FFI-007", "cooperative", coop);
        Chk.ok("FFI-007", "cooperative_cancel_requested", coop.contains("throwTo=cancel-requested"));
        Chk.ok("FFI-007", "cooperative_native_reported_cancellation", coop.startsWith("r=1,"));
        Chk.ok("FFI-007", "cooperative_call_shortened", coop.contains("shortened=true"));
        Chk.ok("FFI-007", "cooperative_exception_delivered_at_safe_point",
                coop.contains("delivered=ThreadKilled"));

        String non = interruptibleNonCooperative();
        Chk.note("FFI-007", "non_cooperative", non);
        Chk.ok("FFI-007", "non_cooperative_result_is_explicit",
                non.contains("throwTo=deferred-no-cancellation-channel"));
        Chk.ok("FFI-007", "non_cooperative_call_completed_normally", non.startsWith("r=1,"));
        Chk.ok("FFI-007", "delivery_deferred_past_the_call",
                non.contains("stillPendingWhenCallReturned=true"));
        Chk.ok("FFI-007", "deferred_exception_delivered_after_the_call",
                non.contains("delivered=ThreadKilled"));

        String ji = javaInterruptDuringDowncall();
        Chk.note("FFI-007", "java_interrupt", ji);
        Chk.ok("FFI-007", "java_interrupt_actually_arrived", ji.contains("interruptObserved=true"));
        Chk.ok("FFI-007", "java_interrupt_did_not_abort_the_native_call",
                ji.contains("callRanToCompletion=true"));

        Defects.interruptibleIgnoresCancel = true;
        String c1 = interruptibleCooperative();
        Defects.interruptibleIgnoresCancel = false;
        Chk.control("FFI-007", "interruptibleIgnoresCancel", c1.startsWith("r=1,"), c1,
                "throwTo=defect-cancel-not-signalled");

        Defects.skipJavaInterrupt = true;
        String c2 = javaInterruptDuringDowncall();
        Defects.skipJavaInterrupt = false;
        Chk.control("FFI-007", "skipJavaInterrupt", c2.contains("interruptObserved=true"), c2,
                "interruptObserved=false");

        Defects.bThrowToBeforeAPushes = true;
        String miss = interruptibleCooperative();
        Defects.bThrowToBeforeAPushes = false;
        // The induced outcome is specific: B ran throwTo while A had not pushed a
        // foreign frame, so the cancellation had nowhere to land. Merely losing
        // "throwTo=cancel-requested" is NOT evidence of that -- never starting B
        // at all loses it too, and used to be recorded as a firing.
        Chk.control("FFI-007", "bThrowToBeforeAPushes",
                miss.contains("throwTo=cancel-requested"), miss,
                "throwTo=not-in-foreign-call");

        Chk.note("FFI-007", "BOUND",
                "an interruptible foreign call is cancellable only when the callee "
                + "cooperates through a channel the caller owns. For arbitrary native code "
                + "the only available result is deferral to call return, and a native call "
                + "that never returns wedges its fiber. No mechanism short of force-killing "
                + "native code changes that, and force-killing is exactly the falsifier.");
        Chk.note("FFI-007", "S-5",
                "SELECTED-SEMANTICS.md S-5: interruptible cancellation is DEFERRED TO CALL "
                + "RETURN; an in-flight call into arbitrary native code is not cancelled.");
        Chk.ok("FFI-007", "agrees_with_S-5_defer_to_call_return",
                non.contains("throwTo=deferred-no-cancellation-channel")
                        && non.contains("stillPendingWhenCallReturned=true")
                        && non.contains("delivered=ThreadKilled")
                        && ji.contains("callRanToCompletion=true"));
        Chk.verdict("FFI-007", "PASS-WITH-BOUND",
                "S-5 declares deferral-to-call-return for arbitrary native code; observed "
                + "(pending async until popForeign/safePoint; Java interrupt does not abort "
                + "the downcall). Bound: a never-returning native call wedges its fiber; "
                + "cooperative cancel exists only through a caller-owned channel. Goal 0015 "
                + "inherits the related process-wide GC stall of Linker.Option.critical.");
    }

    // ------------------------------------------------------------- FFI-008

    static void ffi008(String reinterpretOutcome) throws Throwable {
        // 1. use after close on a confined arena
        Arena a1 = Arena.ofConfined();
        MemorySegment s1 = a1.allocate(64);
        s1.set(Native.I32, 0, 7);
        if (!Defects.dontCloseArena) a1.close();
        String o1;
        try {
            int v = s1.get(Native.I32, 0);
            o1 = "READ-SUCCEEDED:" + v;
        } catch (IllegalStateException e) {
            o1 = "IllegalStateException";
        } catch (Throwable t) {
            o1 = "OTHER:" + t.getClass().getSimpleName();
        }
        if (Defects.dontCloseArena) { a1.close(); return; }
        Chk.eq("FFI-008", "use_after_close_read", "IllegalStateException", o1);

        // 2. a downcall must reject a closed segment before entering C
        Arena a2 = Arena.ofConfined();
        MemorySegment s2 = a2.allocate(Native.I32);
        Arena live = Arena.ofConfined();
        MemorySegment sLive = live.allocate(Native.I32);
        a2.close();
        long before = (long) Native.touch_calls.invoke();
        String o2;
        try {
            MemorySegment arg = Defects.useLiveSegmentInRejectedCall ? sLive : s2;
            int v = (int) Native.touch.invoke(arg, 3);
            o2 = "CALL-MADE:" + v;
        } catch (IllegalStateException e) {
            o2 = "IllegalStateException";
        } catch (Throwable t) {
            o2 = "OTHER:" + t.getClass().getSimpleName();
        }
        long after = (long) Native.touch_calls.invoke();
        live.close();
        Chk.eq("FFI-008", "closed_segment_downcall", "IllegalStateException", o2);
        Chk.eq("FFI-008", "native_side_never_entered", 0L, after - before);

        // 3. confined arena accessed from another thread
        Arena a3 = Arena.ofConfined();
        MemorySegment s3 = a3.allocate(Native.I32);
        final String[] o3 = new String[1];
        Thread t3 = new Thread(() -> {
            try {
                o3[0] = "READ-SUCCEEDED:" + s3.get(Native.I32, 0);
            } catch (Throwable t) {
                o3[0] = t.getClass().getSimpleName();
            }
        });
        t3.start();
        t3.join();
        a3.close();
        Chk.eq("FFI-008", "confined_cross_thread_access", "WrongThreadException", o3[0]);

        // 4. double close
        Arena a4 = Arena.ofConfined();
        a4.close();
        String o4;
        try { a4.close(); o4 = "SECOND-CLOSE-SUCCEEDED"; }
        catch (IllegalStateException e) { o4 = "IllegalStateException"; }
        Chk.eq("FFI-008", "double_close", "IllegalStateException", o4);

        // 5. out of bounds
        String o5;
        try (Arena a5 = Arena.ofConfined()) {
            MemorySegment s5 = a5.allocate(8);
            s5.get(Native.I64, 8);
            o5 = "OOB-SUCCEEDED";
        } catch (IndexOutOfBoundsException e) {
            o5 = "IndexOutOfBoundsException";
        }
        Chk.eq("FFI-008", "out_of_bounds", "IndexOutOfBoundsException", o5);

        // 6. shared arena closed under concurrent readers
        int rounds = 32, readers = 4;
        AtomicLong okCount = new AtomicLong();
        AtomicInteger iseCount = new AtomicInteger();
        AtomicInteger otherCount = new AtomicInteger();
        AtomicInteger tornCount = new AtomicInteger();
        for (int r = 0; r < rounds; r++) {
            Arena sh = Arena.ofShared();
            MemorySegment seg = sh.allocate(4096);
            seg.set(Native.I64, 0, 0x0123456789ABCDEFL);
            CountDownLatch go = new CountDownLatch(1);
            Thread[] ts = new Thread[readers];
            for (int i = 0; i < readers; i++) {
                ts[i] = new Thread(() -> {
                    long local = 0;
                    try { go.await(); } catch (InterruptedException ignored) { }
                    long deadline = System.nanoTime() + 500_000_000L;
                    try {
                        while (System.nanoTime() < deadline) {
                            long v = seg.get(Native.I64, 0);
                            if (v != 0x0123456789ABCDEFL) tornCount.incrementAndGet();
                            local++;
                        }
                        otherCount.incrementAndGet();   // never rejected: also a defect
                    } catch (IllegalStateException e) {
                        iseCount.incrementAndGet();
                    } catch (Throwable t) {
                        otherCount.incrementAndGet();
                    }
                    okCount.addAndGet(local);
                });
                ts[i].start();
            }
            go.countDown();
            // Let the readers get genuinely inside the segment before closing.
            Thread.sleep(5);
            sh.close();
            for (Thread t : ts) t.join();
        }
        Chk.note("FFI-008", "shared_close_rounds", rounds);
        Chk.note("FFI-008", "shared_close_readers_per_round", readers);
        Chk.ok("FFI-008", "shared_close_no_unexpected_or_missing_rejection", otherCount.get() == 0);
        Chk.ok("FFI-008", "shared_close_no_torn_read", tornCount.get() == 0);
        Chk.ok("FFI-008", "shared_close_every_reader_rejected",
                iseCount.get() == rounds * readers);
        Chk.measure("FFI-008", "shared_close_reads_before_rejection", okCount.get());
        Chk.note("FFI-008", "rate_bound_95pct",
                "no unsafe outcome in " + (rounds * readers) + " reader runs bounds the rate at "
                + "about 3/" + (rounds * readers) + " = "
                + String.format("%.5f", 3.0 / (rounds * readers)) + "; zero is not established. "
                + "The structural reason is that shared-arena close performs a JVM thread "
                + "handshake before unmapping, so a racing access is rejected, not served.");

        Chk.note("FFI-008", "unsupported_path_reinterpret", reinterpretOutcome);
        Chk.note("FFI-008", "FINDING",
                "the arena-scoped path is safe in every case above, but MemorySegment"
                + ".ofAddress(..).reinterpret(..) rebuilds a segment over freed memory with "
                + "no liveness check at all: out of process it READ and then WROTE freed "
                + "memory and exited 0, silently. Those two restricted calls must therefore "
                + "never appear on a path that handles guest-visible memory; `make forbidden` "
                + "enforces that by scanning the bytecode of every class except the "
                + "out-of-process probe.");

        Chk.verdict("FFI-008", "PASS",
                "required observation fully stated by the matrix and contract; no policy "
                + "document is consulted.");
    }

    /**
     * Control probe for FFI-008. Reports the VALUE a read after close returned,
     * so the control's falsifier is the stale value itself rather than the mere
     * absence of a rejection.
     *
     * @return "readRejected=IllegalStateException" or "readValue=&lt;int&gt;"
     */
    static String ffi008Holds() {
        try {
            Arena a = Arena.ofConfined();
            MemorySegment s = a.allocate(64);
            s.set(Native.I32, 0, 7);
            if (!Defects.dontCloseArena) a.close();
            String observed;
            try {
                observed = "readValue=" + s.get(Native.I32, 0);
            } catch (IllegalStateException e) {
                observed = "readRejected=IllegalStateException";
            }
            if (Defects.dontCloseArena) a.close();
            return observed;
        } catch (Throwable t) {
            return "threw=" + t.getClass().getSimpleName();
        }
    }

    /**
     * Control probe for FFI-008's call-rejection half. {@code touchDelta} counts
     * how many times the native function was actually ENTERED, so the control's
     * falsifier is "native code ran", not "the call did not throw".
     *
     * @return "rejected=&lt;IllegalStateException|none&gt;,touchDelta=&lt;long&gt;"
     */
    static String ffi008CallRejectionHolds() {
        try {
            Arena a = Arena.ofConfined();
            MemorySegment s = a.allocate(Native.I32);
            Arena live = Arena.ofConfined();
            MemorySegment sLive = live.allocate(Native.I32);
            a.close();
            long before = (long) Native.touch_calls.invoke();
            String rejected;
            try {
                MemorySegment arg = Defects.useLiveSegmentInRejectedCall ? sLive : s;
                Native.touch.invoke(arg, 3);
                rejected = "rejected=none";
            } catch (IllegalStateException e) {
                rejected = "rejected=IllegalStateException";
            }
            long after = (long) Native.touch_calls.invoke();
            live.close();
            return rejected + ",touchDelta=" + (after - before);
        } catch (Throwable t) {
            return "threw=" + t.getClass().getSimpleName();
        }
    }

    // ------------------------------------------------------------- FFI-009

    /** Returns "live=<int>,late=<int>,rejectedDelta=<int>,acceptedDelta=<int>,tokenLive=<bool>". */
    static String callbackAfterOwnerClose(int lateCalls) throws Throwable {
        int rej0 = Upcalls.rejectedCount;
        int acc0 = Upcalls.acceptedCount;
        long token = Upcalls.publish("owner-1", x -> x * 7);
        Arena owner = Arena.ofConfined();
        MemorySegment gate = Upcalls.gate();
        Native.store_tcb.invoke(gate, token);
        int live = (int) Native.call_stored_t.invoke(6);

        if (!Defects.skipRevokeOnClose) Upcalls.revoke(token);
        owner.close();

        int late = 0;
        for (int i = 0; i < lateCalls; i++) late = (int) Native.call_stored_t.invoke(6);
        return "live=" + live + ",late=" + late
                + ",rejectedDelta=" + (Upcalls.rejectedCount - rej0)
                + ",acceptedDelta=" + (Upcalls.acceptedCount - acc0)
                + ",tokenLive=" + Upcalls.isLive(token)
                + ",gateAlive=" + gate.scope().isAlive();
    }

    /** The context-free C signature: no token, one retained stub per callback. */
    static String contextFreeCallbackAfterClose(int lateCalls) throws Throwable {
        int rej0 = Upcalls.rejectedCount;
        int acc0 = Upcalls.acceptedCount;
        Upcalls.Revocable r = Upcalls.publishStandalone(x -> x * 7);
        Arena owner = Arena.ofConfined();
        Native.store_cb.invoke(r.stub);
        int live = (int) Native.call_stored.invoke(6);
        if (!Defects.skipRevokeOnClose) r.revoke();
        owner.close();
        int late = 0;
        for (int i = 0; i < lateCalls; i++) late = (int) Native.call_stored.invoke(6);
        return "live=" + live + ",late=" + late
                + ",rejectedDelta=" + (Upcalls.rejectedCount - rej0)
                + ",acceptedDelta=" + (Upcalls.acceptedCount - acc0)
                + ",stubStillMapped=" + r.stub.scope().isAlive();
    }

    static void ffi009(int lateCalls, String staleStubOutcome) throws Throwable {
        String out = callbackAfterOwnerClose(lateCalls);
        Chk.note("FFI-009", "observed", out);
        Chk.ok("FFI-009", "callback_worked_before_close", out.startsWith("live=42,"));
        Chk.ok("FFI-009", "late_callback_rejected_with_sentinel",
                out.contains("late=" + Upcalls.REJECTED));
        Chk.ok("FFI-009", "every_late_call_rejected",
                out.contains("rejectedDelta=" + lateCalls));
        Chk.ok("FFI-009", "no_late_call_entered_haskell", out.contains("acceptedDelta=1"));
        Chk.ok("FFI-009", "token_revoked", out.contains("tokenLive=false"));
        Chk.ok("FFI-009", "entry_point_still_mapped_no_freed_code_entered",
                out.contains("gateAlive=true"));
        Chk.note("FFI-009", "late_calls", lateCalls);
        Chk.note("FFI-009", "rate_bound_95pct",
                "all " + lateCalls + " late calls were rejected; that bounds a stale-entry "
                + "rate at about 3/" + lateCalls + " = " + String.format("%.4f", 3.0 / lateCalls)
                + " and does not establish zero. The structural reason it cannot happen is "
                + "that the address handed to native code is a stub in Arena.global(), which "
                + "is never unmapped, and authority is a token in a live map; there is no "
                + "moment at which the entry point refers to freed memory.");
        Chk.note("FFI-009", "unsupported_path_stale_stub", staleStubOutcome);

        String cf = contextFreeCallbackAfterClose(lateCalls);
        Chk.note("FFI-009", "context_free_signature", cf);
        Chk.ok("FFI-009", "context_free_callback_worked_before_close", cf.startsWith("live=42,"));
        Chk.ok("FFI-009", "context_free_late_callback_rejected",
                cf.contains("late=" + Upcalls.REJECTED));
        Chk.ok("FFI-009", "context_free_every_late_call_rejected",
                cf.contains("rejectedDelta=" + lateCalls));
        Chk.ok("FFI-009", "context_free_no_late_call_entered_haskell",
                cf.contains("acceptedDelta=1"));
        Chk.ok("FFI-009", "context_free_stub_never_unmapped", cf.contains("stubStillMapped=true"));
        Chk.note("FFI-009", "BOUND",
                "a C callback signature with no user-data word cannot carry a token, so the "
                + "only revocable shape is one stub per callback in Arena.global(), which is "
                + "never unmapped. Revocation then costs one permanently retained upcall stub "
                + "per distinct callback ever registered. A program that registers callbacks "
                + "dynamically and without bound accumulates stubs without bound. FFM offers "
                + "no way to unmap a stub that native code may still call, so this is a "
                + "platform limitation, not an implementation choice.");

        Defects.skipRevokeOnClose = true;
        String ctl = callbackAfterOwnerClose(1);
        String ctlCf = contextFreeCallbackAfterClose(1);
        Defects.skipRevokeOnClose = false;
        Chk.control("FFI-009", "skipRevokeOnClose(context-free)",
                ctlCf.contains("late=" + Upcalls.REJECTED), ctlCf, "rejectedDelta=0");
        Chk.control("FFI-009", "skipRevokeOnClose",
                ctl.contains("late=" + Upcalls.REJECTED), ctl, "rejectedDelta=0");
        // Any genuine non-refusal counts: a crashed child and a child that
        // returned a value are both "the platform did not refuse". A probe that
        // failed to produce evidence is NOT (see Main.classifyChild).
        Chk.control("FFI-009", "publishRawStub(out-of-process)",
                "REJECTED".equals(staleStubOutcome), staleStubOutcome,
                "DID-NOT-REJECT:");

        Chk.verdict("FFI-009", "PASS-WITH-BOUND",
                "required observation fully stated by the matrix and contract, and met: no "
                + "late callback entered, in either callback shape. Bounded by the "
                + "permanently retained stub that a context-free C signature forces, which "
                + "the FFI goal that builds real callback registration inherits.");
    }

    // ------------------------------------------------------------- FFI-010

    /**
     * Two fibers rendezvous so that the first is descheduled while the second
     * runs, then the first re-examines its native thread identity and native
     * thread-local state.
     */
    static String boundIdentityRun(boolean virtualArg) throws Exception {
        final boolean virtual = virtualArg || Defects.boundFiberOnVirtualThread;
        final long[] tid1 = {-1}, tid2 = {-1};
        final int[] tlsBack = {-1};
        final CountDownLatch first = new CountDownLatch(1);
        final CountDownLatch second = new CountDownLatch(1);
        final Throwable[] err = new Throwable[1];

        Runnable r1 = () -> {
            try {
                tid1[0] = (long) Native.thread_id.invoke();
                Native.tls_set.invoke(111);
                first.countDown();
                second.await(5, TimeUnit.SECONDS);
                tid2[0] = (long) Native.thread_id.invoke();
                tlsBack[0] = (int) Native.tls_get.invoke();
            } catch (Throwable t) {
                err[0] = t;
            }
        };
        Runnable r2 = () -> {
            try {
                first.await(5, TimeUnit.SECONDS);
                Native.tls_set.invoke(222);
                second.countDown();
            } catch (Throwable t) {
                err[0] = t;
            }
        };

        Thread t1, t2;
        if (virtual) {
            t1 = Thread.ofVirtual().name("vt-1").unstarted(r1);
            t2 = Thread.ofVirtual().name("vt-2").unstarted(r2);
        } else {
            t1 = Thread.ofPlatform().name("pt-1").unstarted(r1);
            t2 = Thread.ofPlatform().name("pt-2").unstarted(r2);
        }
        t1.start();
        t2.start();
        t1.join();
        t2.join();
        boolean tidStable = tid1[0] == tid2[0] && tid1[0] != -1;
        boolean tlsPreserved = tlsBack[0] == 111;
        return "tidStable=" + tidStable + ",tlsPreserved=" + tlsPreserved
                + ",err=" + (err[0] == null ? "none" : err[0].getClass().getSimpleName());
    }

    static void ffi010(int calls) throws Throwable {
        // Identity across many downcalls inside one bound fiber.
        Rt.Fiber f = Rt.newFiber("bound");
        f.bound = true;
        final AtomicLong distinct = new AtomicLong();
        final long[] firstTid = {-1};
        final boolean[] allSame = {true};
        final int[] tlsFinal = {-1};
        Thread t = Thread.ofPlatform().name("bound-fiber").unstarted(() -> {
            try {
                Rt.enter(f);
                Native.tls_set.invoke(4242);
                for (int i = 0; i < calls; i++) {
                    long tid = (long) Native.thread_id.invoke();
                    if (firstTid[0] == -1) { firstTid[0] = tid; distinct.set(1); }
                    else if (tid != firstTid[0]) { allSame[0] = false; distinct.incrementAndGet(); }
                    Thread.yield();
                }
                tlsFinal[0] = (int) Native.tls_get.invoke();
                Rt.leave();
            } catch (Throwable ignored) {
                allSame[0] = false;
            }
        });
        t.start();
        t.join();
        Chk.note("FFI-010", "downcalls_in_bound_scope", calls);
        Chk.ok("FFI-010", "native_thread_id_identical_across_all_downcalls", allSame[0]);
        Chk.ok("FFI-010", "native_thread_local_state_preserved", tlsFinal[0] == 4242);
        Chk.note("FFI-010", "scope_definition",
                "the scope graded here is the maximal one a runtime could promise: the whole "
                + "life of a bound fiber pinned to one dedicated platform thread. A smaller "
                + "scope would make the observation easier, so the choice cannot flatter the "
                + "result.");
        Chk.note("FFI-010", "rate_bound_95pct",
                "identity held across " + calls + " downcalls, bounding a per-call drift rate "
                + "at about 3/" + calls + " = " + String.format("%.4f", 3.0 / calls)
                + "; zero is not established by counting. The structural reason is that a "
                + "platform thread is one OS thread for its whole life.");

        String plat = boundIdentityRun(false);
        Chk.note("FFI-010", "platform_thread_rendezvous", plat);
        Chk.ok("FFI-010", "platform_identity_stable_across_deschedule",
                plat.contains("tidStable=true") && plat.contains("tlsPreserved=true"));

        String virt = boundIdentityRun(true);
        Chk.note("FFI-010", "virtual_thread_rendezvous", virt);
        Chk.ok("FFI-010", "virtual_threads_cannot_back_a_bound_fiber",
                virt.contains("tlsPreserved=false") || virt.contains("tidStable=false"));

        Defects.boundFiberOnVirtualThread = true;
        String ctl = boundIdentityRun(false);
        Defects.boundFiberOnVirtualThread = false;
        Chk.control("FFI-010", "boundFiberOnVirtualThread",
                ctl.contains("tidStable=true") && ctl.contains("tlsPreserved=true"), ctl,
                "tlsPreserved=false");

        Chk.verdict("FFI-010", "PASS",
                "falsifier is 'JVM/runtime cannot preserve identity'; identity is preserved "
                + "over the maximal scope. The finding that a virtual thread cannot carry a "
                + "bound fiber is recorded as a design constraint, not a failure.");
    }
}
