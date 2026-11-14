// SPDX-License-Identifier: Apache-2.0
// W15-4 experimental GraalVM Truffle Bytecode-DSL guest prototype
// (TODO line 38, item 4).
//
// A clean, self-contained JSTG-subset guest AST/bytecode evaluator
// structured around Truffle Bytecode-DSL / partial-evaluation principles:
//
// - node-shaped AST (`Node.execute(Frame)`), not a data AST walked by one
//   generic loop: every call site is an `AppNode` with its own polymorphic
//   inline cache, every arithmetic site an `AddNode`/`MulNode` with
//   long-specialization state;
// - frame-virtualized values: `VirtualClosure` captures a flat `Frame`
//   (long[] words + Object[] refs, no maps); `PapVal` carries a captured
//   prefix and saturates without allocating intermediate carriers on the
//   fused path;
// - loop-counted OSR: `CountedLoopNode` counts iterations and tiers a hot
//   add-loop from the generic `AppNode` path to a guarded unboxed
//   accumulator after `OSR_THRESHOLD` iterations (same semantics; the
//   tier-up event is counted and reported, never silent).
//
// There is deliberately no real JIT control from Java, and no Truffle
// dependency: pure Java, zero downloads, so the prototype runs on Temurin
// 25 (C2) AND GraalVM 25 (partial escape analysis via
// `-XX:+UnlockExperimentalVMOptions
// -Djdk.graal.PartialEscapeAnalysis=true`). The benchmark reports exact
// allocation/throughput on whichever VM runs it.
//
// Subset limitation (fail-closed, documented): oversaturated application
// (more args than arity) throws; every benchmark program saturates exactly
// or curries exactly one prefix.
package jstg.guest;

import java.util.ArrayList;
import java.util.List;

/** JSTG-subset guest engine: values, virtual frames, and Truffle-shaped nodes. */
public final class JstgGuestEngine {
  private JstgGuestEngine() {}

  // ------------------------------------------------------------- values

  /** Guest value: unboxed word, closure, partial application, or list. */
  public sealed interface Val permits W, VirtualClosure, PapVal, ListVal {}

  /** Unboxed word (Int#/Word# lane). */
  public record W(long v) implements Val {}

  /**
   * Frame-virtualized closure: flat register arrays, never a map. The
   * arrays do not escape on the fused path, which is what partial-escape
   * analysis removes on GraalVM.
   */
  public static final class VirtualClosure implements Val {
    public final LamNode lam;
    public final Frame captured;

    public VirtualClosure(LamNode lam, Frame captured) {
      this.lam = lam;
      this.captured = captured;
    }
  }

  /** Partial application: captured prefix plus the unsaturated closure. */
  public static final class PapVal implements Val {
    public final VirtualClosure fun;
    public final Val[] prefix;

    public PapVal(VirtualClosure fun, Val[] prefix) {
      this.fun = fun;
      this.prefix = prefix;
    }
  }

  /** Strict spine of words (the `[1..n]` list); elements are `W`. */
  public static final class ListVal implements Val {
    public final List<Val> elems;

    public ListVal(List<Val> elems) {
      this.elems = elems;
    }
  }

  // ------------------------------------------------------------- frames

  /** Virtual frame: flat word/ref banks, parent-linked for nesting. */
  public static final class Frame {
    public final Frame parent;
    public final long[] w;
    public final Object[] r;

    public Frame(Frame parent, int words, int refs) {
      this.parent = parent;
      this.w = new long[words];
      this.r = new Object[refs];
    }
  }

  // ------------------------------------------------------------- nodes

  /** Truffle-shaped node: executable, with per-site specialization state. */
  public abstract static class Node {
    public abstract Object execute(Frame f);
  }

  /** Execution counters shared per engine run (allocation-free reads). */
  public static final class Stats {
    public long picMisses;
    public long specializations;
    public long osrTierUps;
    public long papAllocations;
  }

  /** The engine run: owns the stats and the top frame. */
  public static final class Engine {
    public final Stats stats = new Stats();
    public final Frame top = new Frame(null, 0, 0);
  }

  public static final class LitNode extends Node {
    private final long v;

    public LitNode(long v) {
      this.v = v;
    }

    @Override
    public Object execute(Frame f) {
      return new W(v);
    }
  }

  public static final class VarNode extends Node {
    private final int slot;
    private final boolean word;

    public VarNode(int slot, boolean word) {
      this.slot = slot;
      this.word = word;
    }

    @Override
    public Object execute(Frame f) {
      return word ? new W(f.w[slot]) : f.r[slot];
    }
  }

  /** Long-specializing addition (first execution records the long path). */
  public static final class AddNode extends Node {
    private final Node l;
    private final Node r;
    private final Stats stats;
    private boolean specialized;

    public AddNode(Node l, Node r, Stats stats) {
      this.l = l;
      this.r = r;
      this.stats = stats;
    }

    @Override
    public Object execute(Frame f) {
      long a = ((W) l.execute(f)).v();
      long b = ((W) r.execute(f)).v();
      if (!specialized) {
        specialized = true;
        stats.specializations++;
      }
      return new W(a + b);
    }
  }

  /** Long-specializing multiplication. */
  public static final class MulNode extends Node {
    private final Node l;
    private final Node r;
    private final Stats stats;
    private boolean specialized;

    public MulNode(Node l, Node r, Stats stats) {
      this.l = l;
      this.r = r;
      this.stats = stats;
    }

    @Override
    public Object execute(Frame f) {
      long a = ((W) l.execute(f)).v();
      long b = ((W) r.execute(f)).v();
      if (!specialized) {
        specialized = true;
        stats.specializations++;
      }
      return new W(a * b);
    }
  }

  public static final class SubNode extends Node {
    private final Node l;
    private final Node r;

    public SubNode(Node l, Node r) {
      this.l = l;
      this.r = r;
    }

    @Override
    public Object execute(Frame f) {
      return new W(((W) l.execute(f)).v() - ((W) r.execute(f)).v());
    }
  }

  /** Lambda: captures the current frame into a VirtualClosure. */
  public static final class LamNode extends Node {
    public final int arity;
    public final Node body;

    public LamNode(int arity, Node body) {
      this.arity = arity;
      this.body = body;
    }

    @Override
    public Object execute(Frame f) {
      return new VirtualClosure(this, f);
    }
  }

  /**
   * Higher-order call site with a polymorphic inline cache (up to 4 closure
   * shapes, then megamorphic). Undersaturated applications allocate one
   * `PapVal`; oversaturated applications throw (subset limitation).
   *
   * <p>Construct with {@link #callSite} for a pure apply helper, or with a
   * fun/args AST for a full call node.
   */
  public static final class AppNode extends Node {
    private final Node fun;
    private final Node[] args;
    private final Stats stats;
    private final VirtualClosure[] cache = new VirtualClosure[4];
    private int cached;
    private boolean megamorphic;

    public AppNode(Node fun, Node[] args, Stats stats) {
      this.fun = fun;
      this.args = args;
      this.stats = stats;
    }

    /** Pure apply helper: no AST, only the PIC dispatch. */
    public static AppNode callSite(Stats stats) {
      return new AppNode(null, null, stats);
    }

    /**
     * W18-2b unspecialized control: a site that starts megamorphic, so every
     * apply takes the generic {@code enter} path (the "unspecialized
     * megamorphic Closure apply" leg of the eff-kernel/PE comparison).
     */
    public static AppNode megaSite(Stats stats) {
      AppNode site = new AppNode(null, null, stats);
      site.megamorphic = true;
      return site;
    }

    @Override
    public Object execute(Frame f) {
      Object target = fun.execute(f);
      Val[] argv = new Val[args.length];
      for (int i = 0; i < argv.length; i++) {
        argv[i] = (Val) args[i].execute(f);
      }
      return apply(target, argv);
    }

    /** Apply a computed target to computed args (the PIC dispatch). */
    public Object apply(Object target, Val[] argv) {
      VirtualClosure clo;
      Val[] full;
      if (target instanceof PapVal pap) {
        Val[] joined = new Val[pap.prefix.length + argv.length];
        System.arraycopy(pap.prefix, 0, joined, 0, pap.prefix.length);
        System.arraycopy(argv, 0, joined, pap.prefix.length, argv.length);
        clo = pap.fun;
        full = joined;
      } else {
        clo = (VirtualClosure) target;
        full = argv;
      }
      if (full.length < clo.lam.arity) {
        stats.papAllocations++;
        return new PapVal(clo, full);
      }
      if (full.length > clo.lam.arity) {
        throw new UnsupportedOperationException(
            "oversaturated application is outside the JSTG subset");
      }
      if (!megamorphic) {
        // Manually unrolled 4-shape dispatch chain: the same bounded
        // constant dispatch tree an `@ExplodeLoop`-unrolled PIC compiles to
        // under Truffle PE (and what C2 unrolls on Temurin 25 from the
        // bounded loop). One comparison per cached shape, then the
        // extend-or-overflow tail.
        if (cached > 0 && cache[0] == clo) {
          return enter(clo, full);
        }
        if (cached > 1 && cache[1] == clo) {
          return enter(clo, full);
        }
        if (cached > 2 && cache[2] == clo) {
          return enter(clo, full);
        }
        if (cached > 3 && cache[3] == clo) {
          return enter(clo, full);
        }
        if (cached < cache.length) {
          cache[cached++] = clo;
          return enter(clo, full);
        }
        // Uncommon trap: megamorphic tier change. With real Graal Truffle
        // APIs on GRAALVM_HOME this is
        // `CompilerDirectives.transferToInterpreterAndInvalidate()`; the
        // reflective hook below forwards when Truffle is present and is a
        // no-op on stock Temurin 25 (zero compile-time dependency).
        TruffleHints.transferToInterpreterAndInvalidate();
        megamorphic = true;
        stats.picMisses++;
      }
      return enter(clo, full);
    }

    /**
     * Enter a saturated closure: fresh body frame over the captured env.
     * Slot 0 of a recursive frame holds `self`; word args shift by one
     * there, and `self` is reinstalled so the body sees it in-frame.
     */
    static Object enter(VirtualClosure clo, Val[] full) {
      boolean selfed = clo.captured.r.length > 0 && clo.captured.r[0] == clo;
      Frame body = new Frame(clo.captured, full.length + (selfed ? 1 : 0), selfed ? 1 : 0);
      int shift = 0;
      if (selfed) {
        body.r[0] = clo;
        shift = 1;
      }
      for (int i = 0; i < full.length; i++) {
        body.w[i + shift] = ((W) full[i]).v();
      }
      return clo.lam.body.execute(body);
    }
  }

  /** Zero-test branch (the `case` worker shape). */
  public static final class CaseZeroNode extends Node {
    private final Node scrut;
    private final Node zero;
    private final Node nonzero;

    public CaseZeroNode(Node scrut, Node zero, Node nonzero) {
      this.scrut = scrut;
      this.zero = zero;
      this.nonzero = nonzero;
    }

    @Override
    public Object execute(Frame f) {
      long v = ((W) scrut.execute(f)).v();
      return (v == 0 ? zero : nonzero).execute(f);
    }
  }

  /** Build the strict list `[1..n]`. */
  public static final class RangeNode extends Node {
    private final Node n;

    public RangeNode(Node n) {
      this.n = n;
    }

    @Override
    public Object execute(Frame f) {
      long bound = ((W) n.execute(f)).v();
      List<Val> elems = new ArrayList<>((int) Math.max(0, bound));
      for (long i = 1; i <= bound; i++) {
        elems.add(new W(i));
      }
      return new ListVal(elems);
    }
  }

  /**
   * Loop-counted OSR demo over `foldl' add acc [1..n]`: runs the generic
   * `AppNode` path until `OSR_THRESHOLD` iterations, then tiers to a
   * guarded unboxed accumulator (valid only because the step closure is
   * exactly the captured `add` closure; any other step stays generic).
   */
  public static final class CountedLoopNode extends Node {
    public static final long OSR_THRESHOLD = 50_000L;

    private final Node n;
    private final Node acc0;
    private final Val stepFun;
    private final Val tierTarget;
    private final AppNode step;
    private final Stats stats;

    public CountedLoopNode(Node n, Node acc0, Val stepFun, Val tierTarget,
        AppNode step, Stats stats) {
      this.n = n;
      this.acc0 = acc0;
      this.stepFun = stepFun;
      this.tierTarget = tierTarget;
      this.step = step;
      this.stats = stats;
    }

    @Override
    public Object execute(Frame f) {
      long bound = ((W) n.execute(f)).v();
      Val acc = (Val) acc0.execute(f);
      boolean tiered = false;
      for (long i = 1; i <= bound; i++) {
        if (tiered) {
          acc = new W(((W) acc).v() + i);
        } else {
          acc = (Val) step.apply(stepFun, new Val[] {acc, new W(i)});
          if (i == OSR_THRESHOLD && stepFun == tierTarget) {
            tiered = true;
            stats.osrTierUps++;
          }
        }
      }
      return acc;
    }
  }

  // ------------------------------------------ W18-2b opt-in Truffle PE tier
  //
  // Partial-evaluation specialization tier for the nofib `real/eff/*`
  // (`eff/S`, `eff/FS`, `eff/VS`, `eff/CS`, `eff/CSD`) effect-handler /
  // delimited-continuation + state-passing monadic bind (`>>=`) dispatch
  // loop. Zero-dependency Truffle-AST/Bytecode-DSL-shaped nodes: per-site
  // inline caches (`AppNode`), a monomorphic direct-call ideal
  // (`DirectCallNode`), and tiered handler loops, so the prototype
  // compiles and runs on both stock Temurin 25 (HotSpot C2) and GraalVM 25
  // (partial escape analysis / Truffle PE) with no Truffle jars.
  //
  // Truffle-API mapping (source-level; no compile-time dependency):
  // `DirectCallNode.target` is `final` exactly where a real Truffle node
  // would carry `@CompilationFinal`; the unrolled 4-shape PIC chain in
  // `AppNode.apply` is the shape an `@ExplodeLoop`-unrolled dispatch
  // compiles to; tier changes funnel through
  // `TruffleHints.transferToInterpreterAndInvalidate()`, which forwards to
  // `CompilerDirectives.transferToInterpreterAndInvalidate()` via
  // reflection when `GRAALVM_HOME` Truffle APIs are present and is a no-op
  // otherwise (see `TruffleHints.trufflePresent()`).

  /**
   * W18-2b: zero-dependency bridge to real Graal Truffle APIs. Every method
   * is reflective, so this class loads on stock Temurin 25 without Truffle
   * jars and lights up only when `com.oracle.truffle.api` is present.
   */
  public static final class TruffleHints {
    private TruffleHints() {}

    /** True when real Graal Truffle APIs are on the classpath. */
    public static boolean trufflePresent() {
      try {
        Class.forName("com.oracle.truffle.api.CompilerDirectives");
        return true;
      } catch (ClassNotFoundException | LinkageError e) {
        return false;
      }
    }

    /**
     * Uncommon-trap hook for PIC megamorphic tier changes. Forwards to
     * `CompilerDirectives.transferToInterpreterAndInvalidate()` when
     * Truffle is present; no-op on stock Temurin 25.
     */
    public static void transferToInterpreterAndInvalidate() {
      try {
        Class<?> directives = Class.forName("com.oracle.truffle.api.CompilerDirectives");
        directives.getMethod("transferToInterpreterAndInvalidate").invoke(null);
      } catch (ReflectiveOperationException | LinkageError e) {
        // Zero-dependency fallback: plain uncommon-trap shape for C2.
      }
    }

    /** One-line capability report for bench/check output. */
    public static String describe() {
      return "trufflePresent=" + trufflePresent();
    }
  }

  /**
   * W18-2b: monomorphic direct-call node (the Truffle `DirectCallNode` /
   * `@CompilationFinal` target ideal): the PE-tier shape for a handler
   * continuation that has settled to one shape. No PIC probe and no
   * megamorphic fallback; the fixed target lets PE/C2 inline straight
   * through `enter`. Only exact-arity calls are admitted (the eff subset
   * saturates exactly).
   */
  public static final class DirectCallNode extends Node {
    private final Val target; // VirtualClosure or PapVal; final ~ @CompilationFinal
    private final Stats stats;

    public DirectCallNode(Val target, Stats stats) {
      if (!(target instanceof VirtualClosure) && !(target instanceof PapVal)) {
        throw new IllegalArgumentException("DirectCallNode needs a closure target");
      }
      this.target = target;
      this.stats = stats;
      stats.specializations++;
    }

    /** Directly enter the cached target (exact arity only). */
    public Val call(Val[] argv) {
      VirtualClosure clo;
      Val[] full;
      if (target instanceof PapVal pap) {
        full = new Val[pap.prefix.length + argv.length];
        System.arraycopy(pap.prefix, 0, full, 0, pap.prefix.length);
        System.arraycopy(argv, 0, full, pap.prefix.length, argv.length);
        clo = pap.fun;
      } else {
        clo = (VirtualClosure) target;
        full = argv;
      }
      if (full.length != clo.lam.arity) {
        throw new UnsupportedOperationException(
            "DirectCallNode arity mismatch is outside the eff subset");
      }
      return (Val) AppNode.enter(clo, full);
    }

    @Override
    public Object execute(Frame f) {
      throw new UnsupportedOperationException(
          "DirectCallNode is an apply helper, not an AST node");
    }
  }

  /**
   * W18-2b: delimited-continuation handler frame for `eff/FS` and `eff/CS`
   * (`Continue k` steps). The word lane carries the op tag, the reference
   * lane the continuation. The specialized freer loop keeps the live frame
   * in JVM locals (what the PE tier scalarizes); the megamorphic control
   * reifies one frame object per step through a handler queue, modelling
   * the heap-allocated `Continue k` constructors of the unoptimized path.
   */
  public static final class HandlerFrame {
    public final long op;
    public final Val cont;

    public HandlerFrame(long op, Val cont) {
      this.op = op;
      this.cont = cont;
    }
  }

  // ------------------------------------------------------------- programs

  /** `inc = \x -> x + 1` (word slot 0). */
  public static VirtualClosure incClosure(Engine eng) {
    return new VirtualClosure(
        new LamNode(1, new AddNode(new VarNode(0, true), new LitNode(1), eng.stats)),
        eng.top);
  }

  /** `add = \a b -> a + b` (word slots 0, 1). */
  public static VirtualClosure addClosure(Engine eng) {
    return new VirtualClosure(
        new LamNode(2, new AddNode(new VarNode(0, true), new VarNode(1, true), eng.stats)),
        eng.top);
  }

  /**
   * `fib` as a recursive closure: slot 0 of the captured env holds `self`,
   * word slot 1 is `n`; `case n of 0 -> 0; 1 -> 1; _ -> fib (n-1) + fib (n-2)`.
   */
  public static VirtualClosure fibClosure(Engine eng) {
    Node n = new VarNode(1, true);
    Node self = new VarNode(0, false);
    Node fibN1 = new AppNode(self, new Node[] {new SubNode(n, new LitNode(1))}, eng.stats);
    Node fibN2 = new AppNode(self, new Node[] {new SubNode(n, new LitNode(2))}, eng.stats);
    Node body = new CaseZeroNode(n, new LitNode(0),
        new CaseZeroNode(new SubNode(n, new LitNode(1)), new LitNode(1),
            new AddNode(fibN1, fibN2, eng.stats)));
    Frame env = new Frame(eng.top, 0, 1);
    VirtualClosure real = new VirtualClosure(new LamNode(1, body), env);
    env.r[0] = real;
    return real;
  }

  // ----------------------------------------------- W18-2b eff/* programs
  //
  // Models of the nofib `real/eff/*` (`eff/S`, `eff/FS`, `eff/VS`,
  // `eff/CS`, `eff/CSD`) effect-handler / delimited-continuation +
  // state-passing monadic bind (`>>=`) dispatch loop. Each kernel has a
  // specialized leg (inline-cached PE-virtualized handler specialization:
  // one monomorphic call site, or a `DirectCallNode` ideal) and an
  // unspecialized leg (every step through an always-megamorphic site, plus
  // reified handler frames) with identical closed forms, so the bench and
  // the Wave 18 harness check exact numerical parity alongside ns/op and
  // allocation deltas.

  /** Reader environment baked into the `eff/CS` continuation. */
  public static final long EFF_READER_ENV = 3L;

  /** `addEnv = \x -> x + ENV`: reader continuation with env baked in. */
  public static VirtualClosure addEnvClosure(Engine eng) {
    return new VirtualClosure(
        new LamNode(1,
            new AddNode(new VarNode(0, true), new LitNode(EFF_READER_ENV), eng.stats)),
        eng.top);
  }

  /**
   * `eff/S` + `eff/VS` tight state loop: `n` bind steps of
   * `get >>= \s -> put (s + 1)` through one monomorphic call site (the
   * inline-cached PE-virtualized leg). Closed form: `n`.
   */
  public static long effStateLoop(Engine eng, long n) {
    VirtualClosure step = incClosure(eng);
    AppNode site = AppNode.callSite(eng.stats);
    long s = 0;
    for (long i = 0; i < n; i++) {
      s = ((W) site.apply(step, new Val[] {new W(s)})).v();
    }
    return s;
  }

  /**
   * Unspecialized `eff/S` control: identical bind steps through an
   * always-megamorphic site. Closed form: `n` (must equal
   * {@link #effStateLoop}).
   */
  public static long effStateLoopMega(Engine eng, long n) {
    VirtualClosure step = incClosure(eng);
    AppNode site = AppNode.megaSite(eng.stats);
    long s = 0;
    for (long i = 0; i < n; i++) {
      s = ((W) site.apply(step, new Val[] {new W(s)})).v();
    }
    return s;
  }

  /**
   * `eff/FS` + `eff/CS` freer/reader loop: `n` handled `Continue k` steps
   * where the handler applies the reader continuation through a monomorphic
   * `DirectCallNode`, so the handler frame stays virtual (locals only, no
   * per-step frame object). Closed form: `n * EFF_READER_ENV`.
   */
  public static long effFreerReader(Engine eng, long n) {
    DirectCallNode handler = new DirectCallNode(addEnvClosure(eng), eng.stats);
    long acc = 0;
    for (long i = 0; i < n; i++) {
      acc = ((W) handler.call(new Val[] {new W(acc)})).v();
    }
    return acc;
  }

  /**
   * Unspecialized `eff/FS` control: identical handler steps, but each step
   * reifies a `HandlerFrame` through a handler queue (heap-allocated
   * `Continue k`, as in the unoptimized freer monad) and dispatches through
   * an always-megamorphic site. Closed form: `n * EFF_READER_ENV` (must
   * equal {@link #effFreerReader}).
   */
  public static long effFreerReaderMega(Engine eng, long n) {
    VirtualClosure k = addEnvClosure(eng);
    AppNode handler = AppNode.megaSite(eng.stats);
    java.util.ArrayDeque<HandlerFrame> queue = new java.util.ArrayDeque<>();
    long acc = 0;
    for (long i = 0; i < n; i++) {
      queue.addLast(new HandlerFrame(1L, k));
      HandlerFrame frame = queue.removeFirst();
      acc = ((W) handler.apply(frame.cont, new Val[] {new W(acc)})).v();
    }
    return acc;
  }
}
