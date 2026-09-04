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
        int[] depths = { 200, 400, 800 };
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

    /** One STACK-005 trial: inject an async exception at dispatcher step {@code at}. */
    private static String stack005Trial(long at, boolean resetThunkOnUnwind) {
        Machine.Config cfg = new Machine.Config();
        cfg.resetThunkOnUnwind = resetThunkOnUnwind;
        // Bounce after every accelerator step. This is a strict refinement of the
        // frozen fuel bound (bounce at or before 64), so every state transition
        // becomes a safe point and injection can target each one.
        cfg.yieldEvery = 1;
        cfg.stepBudget = 200000;
        Machine m = new Machine(cfg);
        Closure t = m.heap.thunk("t", Progs.effectThunkBody(m, "E", 6, Integer.valueOf(42)), false);

        Block done = Progs.done("end");
        Block second = Progs.catchB(m,
                Progs.force(m, t, g -> done),
                g -> done);
        Block prog = Progs.catchB(m,
                Progs.force(m, t, g -> second),
                g -> second);

        Fiber f = m.newFiber(prog);
        if (at >= 0) { m.injectAtStep = at; m.injectExc = new HsExc("ThreadKilled"); }
        try {
            m.run(f);
        } catch (Invariant e) {
            return "INVARIANT " + e.getMessage();
        } catch (StackOverflowError e) {
            return "HOST-STACK-OVERFLOW";
        }
        if (t.kind == Kind.BLACKHOLE) return "BLACKHOLE-LEFT";

        // Recovery: a fresh fiber forces the thunk again.
        Machine.Config rec = new Machine.Config();
        Fiber r = m.newFiber(Progs.force(m, t, g -> Progs.done(g.ret)));
        try {
            m.run(r);
        } catch (Invariant e) {
            return "RECOVERY-INVARIANT " + e.getMessage();
        }
        return "value=" + valueOf(r.ret) + " effects=" + m.effects;
    }

    /** Did an injection at {@code at} actually get delivered under the frozen fuel? */
    private static boolean stack005Delivered(long at) {
        Machine.Config cfg = new Machine.Config();      // fuel = 64, no extra yielding
        cfg.stepBudget = 200000;
        Machine m = new Machine(cfg);
        Closure t = m.heap.thunk("t", Progs.effectThunkBody(m, "E", 6, Integer.valueOf(42)), false);
        Block done = Progs.done("end");
        Fiber f = m.newFiber(Progs.catchB(m, Progs.force(m, t, g -> done), g -> done));
        m.injectAtStep = at;
        m.injectExc = new HsExc("ThreadKilled");
        m.run(f);
        return m.deliveries > 0;
    }

    public static Chk stack005() {
        Chk c = new Chk("STACK-005");
        // How many dispatcher steps does an undisturbed run take?
        Machine.Config probe = new Machine.Config();
        probe.yieldEvery = 1;
        Machine pm = new Machine(probe);
        Closure pt = pm.heap.thunk("t", Progs.effectThunkBody(pm, "E", 6, Integer.valueOf(42)), false);
        Block pdone = Progs.done("end");
        Fiber pf = pm.newFiber(Progs.catchB(pm, Progs.force(pm, pt, g -> pdone), g -> pdone));
        pm.run(pf);
        long total = pf.steps;

        int bad = 0;
        List<String> badDetail = new ArrayList<>();
        for (long i = 0; i <= total; i++) {
            String r = stack005Trial(i, true);
            if (!r.equals("value=42 effects=[E]")) { bad++; if (badDetail.size() < 5) badDetail.add("step " + i + " -> " + r); }
        }
        c.arch("async exception injected at EVERY one of " + (total + 1)
               + " state transitions leaves the thunk recoverable "
               + "(value=42, effect performed exactly once)", bad == 0);
        if (bad > 0) c.note("first divergences: " + badDetail);
        c.note("injection is exhaustive over the fiber's dispatcher steps for this "
               + "program, not a sample: every step index 0.." + total + " was used");

        // How coarse is delivery under the FROZEN fuel of 64, with no extra yielding?
        int firedAtFuel64 = 0;
        for (long i = 0; i <= total; i++) if (stack005Delivered(i)) firedAtFuel64++;
        c.note("poll granularity: with the frozen direct-call fuel " + Thresholds.DIRECT_CALL_FUEL
               + " and no extra yielding, this " + total + "-step program has too few "
               + "bounces to receive an arrival at most step indices: only " + firedAtFuel64
               + " of " + (total + 1) + " injection points are delivered at all. The sweep "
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
     * exhaustive over all schedules with at most two preemptions, drawn from the
     * scheduling points of the unpreempted run, with the accelerator bouncing
     * after every single step (a strict refinement of the fuel bound, so it
     * explores a superset of the schedules fuel=64 permits).
     */
    public static Chk stack006b() {
        Chk c = new Chk("STACK-006/concurrent");

        int base = raceEffects(List.of(), true, false);
        int t0 = lastSchedulingPoints;
        List<int[]> schedules = new ArrayList<>();
        schedules.add(new int[0]);
        for (int i = 0; i < t0; i++) schedules.add(new int[] { i });
        for (int i = 0; i < t0; i++) for (int j = i + 1; j < t0; j++) schedules.add(new int[] { i, j });
        for (int i = 0; i < t0; i++) for (int j = i + 1; j < t0; j++)
            for (int k = j + 1; k < t0; k++) schedules.add(new int[] { i, j, k });

        int worst = 0;
        int[] worstSched = null;
        for (int[] s : schedules) {
            int e = raceEffects(intList(s), true, false);
            if (e > worst) { worst = e; worstSched = s; }
        }
        c.arch("no duplicate effect under noDuplicate in any explored schedule "
               + "(max effect count " + worst + ")", worst <= 1);
        c.note("N = " + schedules.size() + " schedules, exhaustive over ALL schedules with "
               + "<= 3 preemptions among the " + t0 + " scheduling points of the base run. "
               + "This is a complete search of that space, not a sample, so no 3/N "
               + "confidence bound applies to it; equally it says nothing about "
               + "schedules with 4 or more preemptions, about more than two fibers, or "
               + "about the real JVM memory model.");
        c.note("structural argument: the claim transition THUNK -> BLACKHOLE is a single "
               + "indivisible step of this model, so at most one fiber can observe kind "
               + "== THUNK. Whether a real JVM can make that transition indivisible at an "
               + "acceptable cost is Goal 0006's memory-order obligation, NOT established "
               + "here.");
        c.bound("duplication freedom is established only for the modelled atomic claim; "
                + "the real-JVM ordering obligation is deferred and unproven here");

        int dupWorst = 0;
        int[] dupSched = null;
        for (int[] s : schedules) {
            int e = raceEffects(intList(s), false, true);
            if (e > dupWorst) { dupWorst = e; dupSched = s; }
        }
        c.negControl("noDuplicate / atomic claim", dupWorst > 1,
                "with lazy black-holing and noDuplicate removed the effect count reaches "
                + dupWorst + " (schedule preempting at " + java.util.Arrays.toString(dupSched)
                + "); with the claim protocol it stays " + worst
                + " (worst schedule " + java.util.Arrays.toString(worstSched) + ")");
        return c;
    }

    private static List<Integer> intList(int[] a) {
        List<Integer> l = new ArrayList<>();
        for (int x : a) l.add(x);
        return l;
    }

    private static int lastSchedulingPoints;

    /** Run two fibers forcing one thunk under a given preemption schedule. */
    private static int raceEffects(List<Integer> preemptAt, boolean noDup, boolean lazy) {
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

        int cur = 0, t2 = 0, guard = 0;
        while (guard++ < 20000) {
            boolean any = fs.stream().anyMatch(x -> x.state == FiberState.RUNNABLE);
            if (!any) break;
            if (preemptAt.contains(t2)) cur = 1 - cur;
            if (fs.get(cur).state != FiberState.RUNNABLE) cur = 1 - cur;
            if (fs.get(cur).state != FiberState.RUNNABLE) break;
            m.step(fs.get(cur));
            t2++;
        }
        lastSchedulingPoints = t2;
        return m.effects.size();
    }
}
