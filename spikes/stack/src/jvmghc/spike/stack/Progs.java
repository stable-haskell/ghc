// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.util.Arrays;
import java.util.List;

import jvmghc.spike.stack.Rt.Block;
import jvmghc.spike.stack.Rt.Closure;
import jvmghc.spike.stack.Rt.Frame;
import jvmghc.spike.stack.Rt.FrameKind;
import jvmghc.spike.stack.Rt.HsExc;
import jvmghc.spike.stack.Rt.HsRaise;
import jvmghc.spike.stack.Rt.Kind;

/** Synthetic Haskell programs expressed as generated blocks. */
public final class Progs {
    private Progs() {}

    // --------------------------------------------------------------- control

    /** {@code catch body handler}: an explicit CATCH frame, never a Java try. */
    public static Block catchB(Machine m, Block body, Block handler) {
        return f -> {
            f.stack.push(Frame.catchF(handler, f.mask));
            return body;
        };
    }

    /** Force a closure to WHNF, then continue. */
    public static Block force(Machine m, Closure c, Block cont) {
        return f -> {
            f.stack.push(Frame.retCase(cont));
            return m.enterClosure(f, c);
        };
    }

    /** Terminate the fiber with {@code v}. */
    public static Block done(Object v) {
        return f -> {
            f.ret = v;
            f.state = Rt.FiberState.DONE;
            f.next = null;
            return null;
        };
    }

    /** A non-allocating, non-terminating loop: pure back-edge, no allocation. */
    public static Block spin(Machine m) {
        return new Block() {
            @Override public Block exec(Rt.Fiber f) { return this; }
        };
    }

    /** A non-allocating bounded loop. */
    public static Block spinN(Machine m, int n, Block after) {
        return new Block() {
            @Override public Block exec(Rt.Fiber f) {
                int i = (int) (f.ret instanceof Integer x ? x : 0);
                if (i >= n) { return after; }
                f.ret = i + 1;
                return this;
            }
        };
    }

    // ---------------------------------------------------- STACK-001 deep self

    /** {@code deep 0 = 0; deep n = 1 + deep (n-1)} using non-tail direct calls. */
    public static Block deep(Machine m, int n) {
        return f -> {
            if (n == 0) { f.ret = Integer.valueOf(0); return m.popBlock; }
            Block cont = g -> { g.ret = ((Integer) g.ret) + 1; return m.popBlock; };
            return m.directCall(f, deep(m, n - 1), cont);
        };
    }

    // ------------------------------------------------ STACK-002 mutual SCC

    /** {@code ping 0 = 0; ping n = 1 + pong (n-1)} and symmetrically. */
    public static Block ping(Machine m, int n) {
        return f -> {
            if (n == 0) { f.ret = Integer.valueOf(0); return m.popBlock; }
            Block cont = g -> { g.ret = ((Integer) g.ret) + 1; return m.popBlock; };
            return m.directCall(f, pong(m, n - 1), cont);
        };
    }

    public static Block pong(Machine m, int n) {
        return f -> {
            if (n == 0) { f.ret = Integer.valueOf(0); return m.popBlock; }
            Block cont = g -> { g.ret = ((Integer) g.ret) + 1; return m.popBlock; };
            return m.directCall(f, ping(m, n - 1), cont);
        };
    }

    // ------------------------------------- STACK-003 unknown higher-order calls

    /**
     * Generic apply over an unknown closure: evaluated value, FUN of any arity,
     * PAP, IND, thunk, black hole, AP_STACK and raise are all distinguished at
     * run time. Under- and over-saturation go through PAP and APPLY frames.
     */
    public static Block enterApply(Machine m, Closure fn0, Object[] args) {
        return f -> {
            Closure fn = fn0;
            while (fn.kind == Kind.IND) fn = fn.ind;
            switch (fn.kind) {
                case THUNK, BLACKHOLE, AP_STACK, RAISE -> {
                    final Closure ff = fn;
                    final Object[] aa = args;
                    f.stack.push(Frame.retCase(g -> enterApply(m, (Closure) g.ret, aa)));
                    return m.enterClosure(f, ff);
                }
                case PAP -> {
                    Object[] comb = new Object[fn.fields.length + args.length];
                    System.arraycopy(fn.fields, 0, comb, 0, fn.fields.length);
                    System.arraycopy(args, 0, comb, fn.fields.length, args.length);
                    return enterApply(m, fn.fun, comb);
                }
                case CON -> {
                    if (args.length == 0) { f.ret = fn; return m.popBlock; }
                    throw new Rt.Invariant("apply of a data constructor to arguments");
                }
                case FUN -> {
                    if (args.length == fn.arity) {
                        f.node = fn; f.argBank = args; return fn.code;
                    }
                    if (args.length < fn.arity) {
                        m.allocPoint(f);
                        f.ret = m.heap.pap("pap", fn, args);
                        return m.popBlock;
                    }
                    Object[] now = Arrays.copyOfRange(args, 0, fn.arity);
                    Object[] rest = Arrays.copyOfRange(args, fn.arity, args.length);
                    f.stack.push(new Frame(FrameKind.APPLY, 6,
                            g -> enterApply(m, (Closure) g.ret, rest), null, null));
                    f.node = fn; f.argBank = now; return fn.code;
                }
                default -> throw new Rt.Invariant("unknown closure kind " + fn.kind);
            }
        };
    }

    /** Fold an accumulator through a list of unknown closures. */
    public static Block applyChain(Machine m, List<Closure> fns, int idx, Object acc, Block done) {
        return f -> {
            if (idx == fns.size()) { f.ret = acc; return done; }
            f.stack.push(Frame.retCase(g -> applyChain(m, fns, idx + 1, g.ret, done)));
            return enterApply(m, fns.get(idx), new Object[] { acc });
        };
    }

    /**
     * The same fold, but each unknown call is a non-tail DIRECT CALL, so the
     * unknown-call chain actually uses the Java accelerator. This is the variant
     * that can distinguish "the host stack is only an accelerator" from "the host
     * stack is semantic".
     */
    public static Block applyChainDirect(Machine m, List<Closure> fns, int idx, Object acc,
                                         Block done) {
        return f -> {
            if (idx == fns.size()) { f.ret = acc; return done; }
            Block cont = g -> applyChainDirect(m, fns, idx + 1, g.ret, done);
            return m.directCall(f, enterApply(m, fns.get(idx), new Object[] { acc }), cont);
        };
    }

    // ---------------------------------------------------------- thunk bodies

    /**
     * A thunk body with an observable effect followed by {@code pureSteps}
     * further transitions, then the value. Every transition is a distinct
     * dispatcher step, so injection can target each one.
     */
    public static Block effectThunkBody(Machine m, String effect, int pureSteps, Object value) {
        return f -> {
            m.effects.add(effect);
            return countdown(m, pureSteps,
                    g -> { g.ret = m.heap.con("I#", value); return m.popBlock; });
        };
    }

    /** Like {@link #effectThunkBody} but raises synchronously after the effect. */
    public static Block effectThenThrow(Machine m, String effect, HsExc e) {
        return f -> {
            m.effects.add(effect);
            throw new HsRaise(e, false);
        };
    }

    public static Block countdown(Machine m, int n, Block after) {
        if (n <= 0) return after;
        return f -> countdown(m, n - 1, after);
    }
}
