// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import jvmghc.spike.stack.Rt.Block;
import jvmghc.spike.stack.Rt.Closure;
import jvmghc.spike.stack.Rt.Fiber;
import jvmghc.spike.stack.Rt.FiberState;
import jvmghc.spike.stack.Rt.Frame;
import jvmghc.spike.stack.Rt.HsExc;
import jvmghc.spike.stack.Rt.Invariant;
import jvmghc.spike.stack.Rt.Kind;

/** STACK-001 .. STACK-006. */
public final class Cases {
    private Cases() {}

    /**
     * Source depths STACK-001 drives. The {@code unboundedAccel} negative
     * control below runs these with the fuel bounce removed and does NOT catch
     * StackOverflowError, so the largest of them is the graded suite's deepest
     * uncaught demand on the host Java stack. {@link HostEnv} measures against
     * this same table rather than against a number copied by hand.
     */
    public static final int[] DEEP_DEPTHS = { 200, 400, 800 };

    /** Unwrap a single-field WHNF constructor to the value it boxes. */
    public static Object valueOf(Object o) {
        if (o instanceof Closure c && c.kind == Kind.CON && c.fields != null && c.fields.length == 1) {
            return c.fields[0];
        }
        return o;
    }

    // ------------------------------------------------- native oracle helpers

    /** Frozen native-GHC stdout for an oracle program. Read-only. */
    public static String nativeStdout(String caseId) throws IOException {
        Path p = Thresholds.repoRoot().resolve("oracle/expected/0001/programs.json");
        String json = Files.readString(p);
        Matcher m = Pattern.compile(
            "\\{[^{}]*\"id\"\\s*:\\s*\"" + Pattern.quote(caseId) + "\"[^{}]*\\}", Pattern.DOTALL)
            .matcher(json);
        if (!m.find()) throw new IOException("no oracle case " + caseId + " in " + p);
        Matcher s = Pattern.compile("\"stdout\"\\s*:\\s*\"((?:[^\"\\\\]|\\\\.)*)\"").matcher(m.group());
        if (!s.find()) throw new IOException("no stdout for oracle case " + caseId);
        return s.group(1).replace("\\n", "\n").replace("\\\"", "\"").replace("\\\\", "\\");
    }

    // ------------------------------------------------------------ STACK-001

    public static Chk stack001() throws IOException {
        Chk c = new Chk("STACK-001");
        int[] depths = DEEP_DEPTHS;
        Map<Integer, Integer> accel = new LinkedHashMap<>();
        Map<Integer, Integer> logical = new LinkedHashMap<>();
        Object r200 = null;
        boolean hostOverflow = false;
        for (int d : depths) {
            Machine m = new Machine(new Machine.Config());
            Fiber f = m.newFiber(Progs.deep(m, d));
            try {
                m.run(f);
            } catch (StackOverflowError e) {
                hostOverflow = true;                    // recorded, never converted
                break;
            }
            accel.put(d, f.maxAccelDepth);
            logical.put(d, f.stack.maxDepth);
            if (d == 200) r200 = f.ret;
        }
        c.arch("no host StackOverflowError for deep self recursion", !hostOverflow);
        c.note("accelerator max Java frames by source depth: " + accel);
        c.note("explicit (logical) stack max depth by source depth: " + logical);

        String got = "(\"STACK-001\"," + r200 + ")\n";
        String want = nativeStdout("DeepRec");
        c.arch("spike output equals native GHC stdout " + want.strip()
               + " (got " + got.strip() + ")", got.equals(want));

        boolean flat = accel.size() == depths.length
                && accel.get(200).equals(accel.get(400))
                && accel.get(400).equals(accel.get(800));
        c.arch("Java accelerator depth does not grow with source depth", flat);
        c.ok("accelerator depth within frozen cap " + Thresholds.JAVA_ACCEL_MAX_FRAMES,
             accel.values().stream().allMatch(v -> v <= Thresholds.JAVA_ACCEL_MAX_FRAMES));
        c.ok("explicit stack does carry the recursion (depth grows with source depth)",
             logical.get(800) > logical.get(200));

        // Negative control: remove the bounce and the Java stack tracks source depth.
        Machine.Config bad = new Machine.Config();
        bad.unboundedAccel = true;
        Map<Integer, Integer> badAccel = new LinkedHashMap<>();
        for (int d : depths) {
            Machine m = new Machine(bad);
            Fiber f = m.newFiber(Progs.deep(m, d));
            m.run(f);
            badAccel.put(d, f.maxAccelDepth);
        }
        boolean grew = !badAccel.get(200).equals(badAccel.get(800));
        c.negControl("unboundedAccel: accelerator depth independence", grew,
                "with the fuel bounce removed the accelerator depth becomes " + badAccel
                + " (grows with source depth); with fuel=" + Thresholds.DIRECT_CALL_FUEL
                + " it is " + accel);
        return c;
    }

    // ------------------------------------------------------------ STACK-002

    public static Chk stack002() {
        Chk c = new Chk("STACK-002");
        int[] ns = { 500, 1000, 2000 };
        Map<Integer, Integer> accel = new LinkedHashMap<>();
        Map<Integer, Object> res = new LinkedHashMap<>();
        boolean hostOverflow = false;
        for (int n : ns) {
            Machine m = new Machine(new Machine.Config());
            Fiber f = m.newFiber(Progs.ping(m, n));
            try { m.run(f); } catch (StackOverflowError e) { hostOverflow = true; break; }
            accel.put(n, f.maxAccelDepth);
            res.put(n, f.ret);
        }
        c.arch("no host StackOverflowError for a mutually recursive SCC", !hostOverflow);
        c.ok("mutual recursion result correct at every n", res.entrySet().stream()
                .allMatch(e -> e.getValue().equals(e.getKey())));
        c.note("accelerator max Java frames by SCC depth: " + accel);
        boolean flat = accel.size() == ns.length
                && accel.get(500).equals(accel.get(1000))
                && accel.get(1000).equals(accel.get(2000));
        c.arch("direct calls in the SCC are bounded, not unbounded", flat);
        c.ok("accelerator depth within frozen cap", accel.values().stream()
                .allMatch(v -> v <= Thresholds.JAVA_ACCEL_MAX_FRAMES));

        Machine.Config bad = new Machine.Config();
        bad.unboundedAccel = true;
        String obs;
        boolean fired;
        Machine m1 = new Machine(bad); Fiber f1 = m1.newFiber(Progs.ping(m1, 500));
        m1.run(f1);
        try {
            Machine m2 = new Machine(bad); Fiber f2 = m2.newFiber(Progs.ping(m2, 2000));
            m2.run(f2);
            obs = "depth " + f1.maxAccelDepth + " at n=500 and " + f2.maxAccelDepth + " at n=2000";
            fired = f1.maxAccelDepth != f2.maxAccelDepth;
        } catch (StackOverflowError e) {
            obs = "depth " + f1.maxAccelDepth + " at n=500 and a host java.lang.StackOverflowError "
                + "at n=2000";
            fired = true;
        }
        c.negControl("unboundedAccel: bounded SCC direct-call depth", fired,
                "with the bounce removed the accelerator gives " + obs
                + "; bounded gives " + accel);
        return c;
    }

    // ------------------------------------------------------------ STACK-003

    private static List<Closure> unknownChain(Machine m) {
        List<Closure> fns = new ArrayList<>();
        Closure inc = m.heap.fun("inc", 1, f -> {
            f.ret = ((Integer) f.argBank[0]) + 1;
            return m.popBlock;
        });
        Closure add = m.heap.fun("add", 2, f -> {
            f.ret = ((Integer) f.argBank[0]) + ((Integer) f.argBank[1]);
            return m.popBlock;
        });
        Closure add5 = m.heap.pap("add5", add, Integer.valueOf(5));
        Closure indInc = m.heap.con("ind");
        indInc.kind = Kind.IND;
        indInc.ind = inc;
        Closure thunkInc = m.heap.thunk("thunkInc", f -> { f.ret = inc; return m.popBlock; }, false);
        for (int i = 0; i < 50; i++) {
            fns.add(inc); fns.add(add5); fns.add(indInc); fns.add(thunkInc);
        }
        return fns;
    }

    public static Chk stack003() {
        Chk c = new Chk("STACK-003");
        // 50 rounds of {+1, +5, +1, +1} == 50 * 8 == 400
        int expected = 50 * (1 + 5 + 1 + 1);

        Object plain, yieldy;
        int accelPlain;
        {
            Machine m = new Machine(new Machine.Config());
            Fiber f = m.newFiber(Progs.applyChain(m, unknownChain(m), 0, Integer.valueOf(0),
                    g -> Progs.done(g.ret)));
            m.run(f);
            plain = f.ret; accelPlain = f.maxAccelDepth;
        }
        {   // bounce after every single accelerator step: if the Java stack held
            // anything semantic, the answer would change.
            Machine.Config cfg = new Machine.Config();
            cfg.yieldEvery = 1;
            Machine m = new Machine(cfg);
            Fiber f = m.newFiber(Progs.applyChain(m, unknownChain(m), 0, Integer.valueOf(0),
                    g -> Progs.done(g.ret)));
            m.run(f);
            yieldy = f.ret;
        }
        c.ok("unknown higher-order chain result correct (" + expected + ")",
             Integer.valueOf(expected).equals(plain));
        c.arch("result unchanged when the accelerator bounces after every step "
               + "(host stack is not semantic)", plain != null && plain.equals(yieldy));
        c.note("tail-transfer chain uses accelerator depth " + accelPlain);

        // The same chain where every unknown call is a non-tail DIRECT CALL, so the
        // Java accelerator is genuinely in play.
        Object direct, directYield;
        int accelDirect;
        {
            Machine m = new Machine(new Machine.Config());
            Fiber f = m.newFiber(Progs.applyChainDirect(m, unknownChain(m), 0, Integer.valueOf(0),
                    g -> Progs.done(g.ret)));
            m.run(f);
            direct = f.ret; accelDirect = f.maxAccelDepth;
        }
        {
            Machine.Config cfg = new Machine.Config();
            cfg.yieldEvery = 1;
            Machine m = new Machine(cfg);
            Fiber f = m.newFiber(Progs.applyChainDirect(m, unknownChain(m), 0, Integer.valueOf(0),
                    g -> Progs.done(g.ret)));
            m.run(f);
            directYield = f.ret;
        }
        c.ok("direct-call unknown chain result correct (" + expected + ")",
             Integer.valueOf(expected).equals(direct));
        c.arch("direct-call unknown chain unchanged when the accelerator bounces after "
               + "every step", direct != null && direct.equals(directYield));
        c.ok("direct-call unknown chain accelerator depth " + accelDirect
             + " within frozen cap " + Thresholds.JAVA_ACCEL_MAX_FRAMES,
             accelDirect <= Thresholds.JAVA_ACCEL_MAX_FRAMES);

        // Oversaturated unknown application through an APPLY frame.
        {
            Machine m = new Machine(new Machine.Config());
            Closure mkAdder = m.heap.fun("mkAdder", 1, f -> {
                final int x = (Integer) f.argBank[0];
                f.ret = m.heap.fun("adder", 1, g -> {
                    g.ret = ((Integer) g.argBank[0]) + x;
                    return m.popBlock;
                });
                return m.popBlock;
            });
            Fiber f = m.newFiber(g -> {
                g.stack.push(Frame.retCase(h -> Progs.done(h.ret)));
                return Progs.enterApply(m, mkAdder,
                        new Object[] { Integer.valueOf(3), Integer.valueOf(4) });
            });
            m.run(f);
            c.ok("oversaturated unknown application via APPLY frame == 7",
                 Integer.valueOf(7).equals(f.ret));
        }

        // Negative control: put the continuation in a Java local instead of a frame.
        Machine.Config bad = new Machine.Config();
        bad.deferFrames = true;
        bad.yieldEvery = 1;
        bad.stepBudget = 200000;
        String observed;
        boolean neg;
        try {
            Machine m = new Machine(bad);
            Fiber f = m.newFiber(Progs.applyChainDirect(m, unknownChain(m), 0, Integer.valueOf(0),
                    g -> Progs.done(g.ret)));
            m.run(f);
            observed = "result=" + f.ret + " state=" + f.state;
            neg = !Integer.valueOf(expected).equals(f.ret);
        } catch (RuntimeException e) {
            observed = e.getClass().getSimpleName() + ": " + e.getMessage();
            neg = true;
        } catch (StackOverflowError e) {
            observed = "java.lang.StackOverflowError";
            neg = true;
        }
        c.negControl("deferFrames: host stack is not semantic", neg,
                "keeping the return continuation of an unknown call in a Java local gives "
                + observed + " instead of " + expected);
        return c;
    }

    // ------------------------------------------------------------ STACK-004

    public static Chk stack004(Path buildDir) {
        Chk c = new Chk("STACK-004");
        Path probes = buildDir.resolve("jvmghc/spike/stack/probe");
        record P(String cls, boolean mustReject) {}
        P[] ps = {
            new P("GoodBlock", false),
            new P("DeadLocalBlock", false),
            new P("HiddenLocalBlock", true),
            new P("HiddenStackBlock", true),
            new P("MergeBlock", true),
        };
        Map<String, Integer> findings = new LinkedHashMap<>();
        boolean allUnresolvedClean = true;
        for (P p : ps) {
            try {
                Verifier.Result r = Verifier.verify(probes.resolve(p.cls() + ".class"), true, true);
                findings.put(p.cls(), r.findings().size());
                if (!r.unresolved().isEmpty()) {
                    allUnresolvedClean = false;
                    c.unresolved(p.cls() + " not fully modelled: " + r.unresolved());
                }
                if (p.mustReject()) {
                    c.arch("verifier REJECTS " + p.cls() + " (hidden Java-local liveness "
                           + "at a semantic safe point)", r.rejected());
                    for (Verifier.Finding fd : r.findings()) c.note("      " + p.cls() + ": " + fd.detail());
                } else {
                    c.ok("verifier ACCEPTS compliant " + p.cls(), !r.rejected());
                }
            } catch (IOException e) {
                c.unresolved("could not read " + p.cls() + ".class: " + e);
                allUnresolvedClean = false;
            }
        }
        c.note("verifier findings per probe class: " + findings);

        // Fail-closed: unmodelled code must be UNRESOLVED, never accepted.
        try {
            Verifier.Result h = Verifier.verify(probes.resolve("HandlerBlock.class"), true, true);
            c.arch("unmodelled code (a method with a Java exception handler) is reported "
                   + "UNRESOLVED and not accepted", !h.unresolved().isEmpty() && !h.rejected());
            c.note("fail-closed report: " + h.unresolved());
        } catch (IOException e) {
            c.unresolved("fail-closed probe could not run: " + e);
        }
        c.note("probe classes are ordinary javac output analysed with the pinned "
               + "JDK 25 Class-File API; no Unsafe, JNI or host stack introspection");

        // R15, Goal 0021. The same hidden local as HiddenLocalBlock, laundered
        // through a helper returning Object. Return values were classified by
        // DECLARED descriptor, so identity(Object) yielded OTHER however
        // closure-shaped its argument was, and the erased local -- live across
        // the bounce exactly as in HiddenLocalBlock -- was silently ACCEPTED:
        // 0 findings, 0 unresolved. One cast apart from a probe that is
        // rejected. The contract says an unmodelled flow is UNRESOLVED, never
        // accepted; this path was neither.
        try {
            Verifier.Result er = Verifier.verify(probes.resolve("ErasedLocalBlock.class"), true, true);
            boolean silentlyAccepted = !er.rejected() && er.unresolved().isEmpty();
            c.arch("a closure erased through a helper's Object return is NOT silently "
                   + "accepted -- it is rejected, or reported UNRESOLVED (fail closed)",
                   !silentlyAccepted);
            c.note("ErasedLocalBlock findings=" + er.findings().size()
                   + " unresolved=" + er.unresolved());
        } catch (IOException e) {
            c.unresolved("erased-local probe could not run: " + e);
        }

        // Negative control: delete the rules and the same defects pass silently.
        try {
            Verifier.Result rl = Verifier.verify(probes.resolve("HiddenLocalBlock.class"), false, true);
            c.negControl("verifier local-liveness rule", !rl.rejected(),
                    "with enforceLocalLiveness=false HiddenLocalBlock is ACCEPTED "
                    + "(findings=" + rl.findings().size() + ")");
            Verifier.Result rs = Verifier.verify(probes.resolve("HiddenStackBlock.class"), true, false);
            c.negControl("verifier operand-stack rule", !rs.rejected(),
                    "with enforceOperandStack=false HiddenStackBlock is ACCEPTED "
                    + "(findings=" + rs.findings().size() + ")");
        } catch (IOException e) {
            c.unresolved("negative control could not run: " + e);
        }

        // Runtime backstop: an undeclared handle held to a dispatcher safe point.
        Machine.Config cfg = new Machine.Config();
        Machine m = new Machine(cfg);
        Block leaky = new Block() {
            @Override public Block exec(Fiber f) {
                if (f.issuedHandles.isEmpty()) f.issuedHandles.add(m.heap.con("hiddenLive"));
                return this;                       // spin until the fuel bounce
            }
        };
        boolean rejected = false;
        String detail = "";
        try {
            Fiber f = m.newFiber(leaky);
            cfg.stepBudget = 5000;
            m.run(f);
        } catch (Invariant e) {
            rejected = e.getMessage().contains("hidden Java-local liveness");
            detail = e.getMessage();
        }
        c.ok("runtime audit rejects an undeclared live handle at a safe point", rejected);
        c.note("runtime audit message: " + detail);

        Machine.Config nb = new Machine.Config();
        nb.hiddenLocalAudit = false;
        nb.stepBudget = 5000;
        Machine m2 = new Machine(nb);
        Block leaky2 = new Block() {
            @Override public Block exec(Fiber f) {
                if (f.issuedHandles.isEmpty()) f.issuedHandles.add(m2.heap.con("hiddenLive"));
                return this;
            }
        };
        boolean passedSilently = false;
        try {
            m2.run(m2.newFiber(leaky2));
        } catch (Invariant e) {
            passedSilently = !e.getMessage().contains("hidden Java-local liveness");
        }
        c.negControl("runtime hidden-local audit", passedSilently,
                "with hiddenLocalAudit=false the undeclared live handle is not reported");

        c.bound("the runtime audit only sees handles generated code DECLARES; a raw "
                + "reference kept in an undeclared Java local is invisible to it. The "
                + "load-bearing detector for STACK-004 is the static Class-File verifier, "
                + "which is demonstrated above on real javac output.");
        c.bound("the verifier models straight-line and branching code with no exception "
                + "handlers; a method with handlers is reported UNRESOLVED (fail closed) "
                + "rather than accepted. Probe coverage: " + findings.keySet());
        if (!allUnresolvedClean) c.note("some probe methods were not fully modelled; see above");
        return c;
    }

    // ------------------------------------------------------------ STACK-005

    /** A STACK-005 program: the shared thunk and the fiber entry block. */
    private record Prog005(Closure thunk, Block entry) {}

    /**
     * THE program STACK-005 exercises, built in exactly one place: a thunk with
     * one observable effect, forced under two NESTED catch frames, so an async
     * unwind is caught, the thunk re-forced, and caught again.
     *
     * <p>2026-09-05. This method exists because the step-count probe and the
     * sweep used to construct DIFFERENT programs. The probe measured a
     * single-catch, single-force program (13 dispatcher steps) while the sweep
     * injected into this one (17). The shipped claim "injected at EVERY one of
     * 14 state transitions ... exhaustive ... not a sample" was therefore false:
     * the sweep stopped at index 13 and never targeted the last transitions.
     * Probe and sweep now share this builder, so the measured bound and the
     * swept program cannot drift apart again.
     */
    private static Prog005 stack005Program(Machine m) {
        Closure t = m.heap.thunk("t", Progs.effectThunkBody(m, "E", 6, Integer.valueOf(42)), false);
        Block done = Progs.done("end");
        Block second = Progs.catchB(m,
                Progs.force(m, t, g -> done),
                g -> done);
        Block prog = Progs.catchB(m,
                Progs.force(m, t, g -> second),
                g -> second);
        return new Prog005(t, prog);
    }

    /**
     * The config every STACK-005 run uses. {@code bounceEveryStep} refines the
     * frozen fuel bound (bounce at or before {@link Thresholds#DIRECT_CALL_FUEL})
     * down to a bounce after every accelerator step, so every state transition
     * becomes a safe point and an injection can target each one. Shared so the
     * probe measures the step count under the same regime the sweep runs in.
     */
    private static Machine.Config stack005Config(boolean bounceEveryStep) {
        Machine.Config cfg = new Machine.Config();
        cfg.stepBudget = 200000;
        if (bounceEveryStep) cfg.yieldEvery = 1;
        return cfg;
    }

    /** One STACK-005 trial: inject an async exception at dispatcher step {@code at}. */
    private static String stack005Trial(long at, boolean resetThunkOnUnwind) {
        Machine.Config cfg = stack005Config(true);
        cfg.resetThunkOnUnwind = resetThunkOnUnwind;
        Machine m = new Machine(cfg);
        Prog005 p = stack005Program(m);

        Fiber f = m.newFiber(p.entry());
        if (at >= 0) { m.injectAtStep = at; m.injectExc = new HsExc("ThreadKilled"); }
        try {
            m.run(f);
        } catch (Invariant e) {
            return "INVARIANT " + e.getMessage();
        } catch (StackOverflowError e) {
            return "HOST-STACK-OVERFLOW";
        }
        // A row whose injection never arrived tests nothing. Report it as its own
        // outcome so it can never be counted as a pass.
        if (at >= 0 && m.deliveries == 0) return "NOT-DELIVERED";
        if (p.thunk().kind == Kind.BLACKHOLE) return "BLACKHOLE-LEFT";

        // Recovery: a fresh fiber forces the thunk again.
        Fiber r = m.newFiber(Progs.force(m, p.thunk(), g -> Progs.done(g.ret)));
        try {
            m.run(r);
        } catch (Invariant e) {
            return "RECOVERY-INVARIANT " + e.getMessage();
        }
        return "value=" + valueOf(r.ret) + " effects=" + m.effects;
    }

    /**
     * Did an injection at {@code at} actually get delivered under the frozen
     * fuel? Same program as the sweep, run under fuel = 64 with no extra
     * yielding, so the granularity note below describes that same program.
     */
    private static boolean stack005Delivered(long at) {
        Machine m = new Machine(stack005Config(false));   // fuel = 64
        Fiber f = m.newFiber(stack005Program(m).entry());
        m.injectAtStep = at;
        m.injectExc = new HsExc("ThreadKilled");
        m.run(f);
        return m.deliveries > 0;
    }

    public static Chk stack005() {
        Chk c = new Chk("STACK-005");
        // How many dispatcher steps does an undisturbed run take? Measured on the
        // SAME program, built by the SAME method, that the sweep injects into.
        Machine pm = new Machine(stack005Config(true));
        Fiber pf = pm.newFiber(stack005Program(pm).entry());
        pm.run(pf);
        // f.steps counts executed blocks, so the transitions are indices
        // 0 .. total-1. Index `total` is past the end: an injection there is
        // never delivered, and sweeping it would add a vacuous row.
        long total = pf.steps;

        int bad = 0;
        int vacuous = 0;
        List<String> badDetail = new ArrayList<>();
        for (long i = 0; i < total; i++) {
            String r = stack005Trial(i, true);
            if (r.equals("NOT-DELIVERED")) vacuous++;
            if (!r.equals("value=42 effects=[E]")) { bad++; if (badDetail.size() < 5) badDetail.add("step " + i + " -> " + r); }
        }
        c.arch("async exception injected at EVERY one of " + total
               + " state transitions of the swept program leaves the thunk recoverable "
               + "(value=42, effect performed exactly once)", bad == 0);
        c.arch("every one of those " + total + " indices actually delivered the injected "
               + "exception; no index passed vacuously", vacuous == 0);
        if (bad > 0) c.note("first divergences: " + badDetail);
        c.note("injection is exhaustive over the fiber's dispatcher steps for this "
               + "program, not a sample: an undisturbed run of the SWEPT program takes "
               + total + " dispatcher steps and every step index 0.." + (total - 1)
               + " was used. The step count is measured by running the program the sweep "
               + "injects into (stack005Program), not a smaller stand-in, so the bound and "
               + "the sweep cannot drift apart. Index " + total + " is past the last "
               + "transition, is never delivered, and is deliberately NOT swept.");

        // How coarse is delivery under the FROZEN fuel of 64, with no extra yielding?
        int firedAtFuel64 = 0;
        for (long i = 0; i < total; i++) if (stack005Delivered(i)) firedAtFuel64++;
        c.note("poll granularity: with the frozen direct-call fuel " + Thresholds.DIRECT_CALL_FUEL
               + " and no extra yielding, this " + total + "-step program has too few "
               + "bounces to receive an arrival at most step indices: only " + firedAtFuel64
               + " of " + total + " injection points are delivered at all. The sweep "
               + "above therefore bounces after EVERY step, which is a strict refinement of "
               + "the fuel bound (bounce at or before 64) and gives the strictest possible "
               + "preemption. Delivery latency under fuel=64 is measured in STACK-010.");

        String nc = stack005Trial(3, false);
        c.negControl("thunk state recovery on unwind",
                nc.startsWith("BLACKHOLE-LEFT") || nc.startsWith("RECOVERY-INVARIANT")
                        || nc.contains("NonTermination"),
                "with resetThunkOnUnwind=false the trial reports: " + nc);
        return c;
    }

    // ------------------------------------------------------------ STACK-006

    /** Single-fiber mirror of oracle/0001/src/NodupOnce.hs. */
    public static Chk stack006a() throws IOException {
        Chk c = new Chk("STACK-006");
        Machine m = new Machine(new Machine.Config());
        Closure t = m.heap.thunk("nodup",
                Progs.effectThenThrow(m, "n+1", new HsExc("userError STACK-006 before update")),
                true);
        List<Boolean> isLeft = new ArrayList<>();
        Block done = Progs.done("end");
        Block second = Progs.catchB(m,
                Progs.force(m, t, g -> { isLeft.add(false); return done; }),
                g -> { isLeft.add(true); return done; });
        Block prog = Progs.catchB(m,
                Progs.force(m, t, g -> { isLeft.add(false); return second; }),
                g -> { isLeft.add(true); return second; });
        Fiber f = m.newFiber(prog);
        m.run(f);

        long effects = m.effects.size();
        String got = "(\"STACK-006\"," + effects + ","
                + (isLeft.size() > 0 && isLeft.get(0) ? "True" : "False") + ","
                + (isLeft.size() > 1 && isLeft.get(1) ? "True" : "False") + ")\n";
        String want = nativeStdout("NodupOnce");
        c.arch("spike output equals native GHC stdout " + want.strip()
               + " (got " + got.strip() + ")", got.equals(want));
        c.arch("the effect ran exactly once across the failing force and the retry",
               effects == 1);
        c.note("mechanism: the synchronous unwind updates the thunk through its UPDATE "
               + "frame with a raise closure, so re-forcing re-raises rather than "
               + "re-running the body. This mirrors GHC raiseExceptionHelper/updateThunk.");
        c.note("N and bound: this is a deterministic single-fiber program with no "
               + "scheduling freedom; it is one run and it establishes the sequential "
               + "case only. The concurrent duplication question is STACK-006/concurrent below.");
        return c;
    }

    /**
     * Concurrent STACK-006. Two fibers race the same thunk. The search is
     * exhaustive over all preemption schedules with at most three preemptions,
     * with the accelerator bouncing after every single step (a strict refinement
     * of the fuel bound, so it explores a superset of the schedules fuel=64
     * permits).
     *
     * <p>2026-09-05, two corrections to what this case REPORTS (the space itself
     * is unchanged and is not shrunk):
     * <ul>
     *   <li>The candidate index range used to be derived from the UNPREEMPTED
     *       base run. Preempting can lengthen a run, so indices past the base
     *       run's length were never candidates and the tail of the longest
     *       schedules could not be targeted. The range is now a fixpoint over
     *       the longest run in the space.</li>
     *   <li>N was reported as if it were the coverage. It is not: preempting at
     *       an index where the target fiber is not RUNNABLE is a no-op, so many
     *       encodings denote the same execution. The DISTINCT fiber-execution
     *       trace count is now reported next to N, and it is the smaller,
     *       honest number.</li>
     * </ul>
     */
    public static Chk stack006b() {
        Chk c = new Chk("STACK-006/concurrent");

        // Candidate preemption indices must reach the end of the LONGEST run in
        // the space, not just the base run. Widen until the longest run observed
        // no longer exceeds the range that produced it.
        int basePoints = raceRun(List.of(), true, false).points();
        int points = basePoints;
        List<int[]> schedules = schedulesUpTo3(points);
        int rounds = 0;
        boolean converged = false;
        while (rounds++ < 8) {
            schedules = schedulesUpTo3(points);
            int longest = 0;
            for (int[] s : schedules) {
                List<Integer> at = intList(s);
                longest = Math.max(longest, raceRun(at, true, false).points());
                longest = Math.max(longest, raceRun(at, false, true).points());
            }
            if (longest <= points) { converged = true; break; }
            points = longest;
        }
        if (!converged) {
            // Keep the enumeration and the reported range consistent even when the
            // range is not known to be closed.
            schedules = schedulesUpTo3(points);
            c.unresolved("the preemption index range did not reach a fixpoint in "
                    + rounds + " rounds; the search space is not known to be closed");
        }

        int worst = 0;
        int[] worstSched = null;
        int longestClaim = 0;
        java.util.Set<String> traces = new java.util.LinkedHashSet<>();
        for (int[] s : schedules) {
            Race r = raceRun(intList(s), true, false);
            traces.add(r.trace());
            longestClaim = Math.max(longestClaim, r.points());
            if (r.effects() > worst) { worst = r.effects(); worstSched = s; }
        }
        c.arch("no duplicate effect under noDuplicate in any explored schedule "
               + "(max effect count " + worst + ")", worst <= 1);
        c.note("N = " + schedules.size() + " preemption schedules, exhaustive over ALL "
               + "schedules with <= 3 preemptions among the " + points + " candidate "
               + "indices 0.." + (points - 1) + ". N IS NOT THE COVERAGE: preempting at an "
               + "index where the target fiber is not RUNNABLE is a no-op, so those "
               + schedules.size() + " encodings collapse to " + traces.size()
               + " DISTINCT fiber-execution traces. " + traces.size() + " is the size of "
               + "the space actually searched; " + schedules.size() + " is only how it was "
               + "enumerated. This is a complete search of that space, not a sample, so no "
               + "3/N confidence bound applies to it; equally it says nothing about "
               + "schedules with 4 or more preemptions, about more than two fibers, or "
               + "about the real JVM memory model.");
        c.note("index range: the candidate indices are derived from the LONGEST run anywhere "
               + "in the space (" + points + " scheduling points), not from the " + basePoints
               + "-point unpreempted base run. Preemption lengthens a run, so a range taken "
               + "from the base run leaves the tail of the longest schedules untargetable. "
               + "The range is a fixpoint: re-enumerating over 0.." + (points - 1)
               + " produces no run longer than " + points + " points. The longest run under "
               + "the claim protocol itself is " + longestClaim + " points; the " + points
               + "-point runs occur in the defect (lazy black-holing, noDuplicate removed) "
               + "configuration used by the negative control below, and the two searches "
               + "share one index range so the control is never searched less widely than "
               + "the claim.");
        c.note("structural argument: the claim transition THUNK -> BLACKHOLE is a single "
               + "indivisible step of this model, so at most one fiber can observe kind "
               + "== THUNK. Whether a real JVM can make that transition indivisible at an "
               + "acceptable cost is Goal 0006's memory-order obligation, NOT established "
               + "here.");
        c.bound("duplication freedom is established only for the modelled atomic claim; "
                + "the real-JVM ordering obligation is deferred and unproven here");
        c.bound("coverage is " + traces.size() + " distinct two-fiber interleavings of this "
                + "one program, reached by <= 3 preemptions; it is not all interleavings");

        int dupWorst = 0;
        int[] dupSched = null;
        java.util.Set<String> dupTraces = new java.util.LinkedHashSet<>();
        for (int[] s : schedules) {
            Race r = raceRun(intList(s), false, true);
            dupTraces.add(r.trace());
            if (r.effects() > dupWorst) { dupWorst = r.effects(); dupSched = s; }
        }
        c.negControl("noDuplicate / atomic claim", dupWorst > 1,
                "with lazy black-holing and noDuplicate removed the effect count reaches "
                + dupWorst + " (schedule preempting at " + java.util.Arrays.toString(dupSched)
                + ", over " + dupTraces.size() + " distinct traces); with the claim protocol "
                + "it stays " + worst
                + " (worst schedule " + java.util.Arrays.toString(worstSched) + ")");
        return c;
    }

    /** All preemption schedules with at most three preemptions drawn from 0..t-1. */
    private static List<int[]> schedulesUpTo3(int t) {
        List<int[]> schedules = new ArrayList<>();
        schedules.add(new int[0]);
        for (int i = 0; i < t; i++) schedules.add(new int[] { i });
        for (int i = 0; i < t; i++) for (int j = i + 1; j < t; j++) schedules.add(new int[] { i, j });
        for (int i = 0; i < t; i++) for (int j = i + 1; j < t; j++)
            for (int k = j + 1; k < t; k++) schedules.add(new int[] { i, j, k });
        return schedules;
    }

    private static List<Integer> intList(int[] a) {
        List<Integer> l = new ArrayList<>();
        for (int x : a) l.add(x);
        return l;
    }

    /**
     * One race outcome: the effects observed, the number of scheduling points
     * the run consumed, and the fiber-execution trace -- which fiber was stepped
     * at each step. The trace is the run's identity: two preemption schedules
     * that yield the same trace explored the same execution, so distinct traces,
     * not schedule count, measure coverage.
     */
    private record Race(int effects, int points, String trace) {}

    /** Run two fibers forcing one thunk under a given preemption schedule. */
    private static Race raceRun(List<Integer> preemptAt, boolean noDup, boolean lazy) {
        Machine.Config cfg = new Machine.Config();
        cfg.yieldEvery = 1;
        cfg.lazyBlackhole = lazy;
        cfg.stepBudget = 100000;
        Machine m = new Machine(cfg);
        Closure t = m.heap.thunk("shared",
                Progs.effectThunkBody(m, "E", 4, Integer.valueOf(42)), noDup);
        Fiber a = m.newFiber(Progs.force(m, t, g -> Progs.done(g.ret)));
        Fiber b = m.newFiber(Progs.force(m, t, g -> Progs.done(g.ret)));
        List<Fiber> fs = List.of(a, b);

        StringBuilder trace = new StringBuilder();
        int cur = 0, t2 = 0, guard = 0;
        while (guard++ < 20000) {
            boolean any = fs.stream().anyMatch(x -> x.state == FiberState.RUNNABLE);
            if (!any) break;
            if (preemptAt.contains(t2)) cur = 1 - cur;
            if (fs.get(cur).state != FiberState.RUNNABLE) cur = 1 - cur;
            if (fs.get(cur).state != FiberState.RUNNABLE) break;
            m.step(fs.get(cur));
            trace.append((char) ('a' + cur));
            t2++;
        }
        return new Race(m.effects.size(), t2, trace.toString());
    }
}
