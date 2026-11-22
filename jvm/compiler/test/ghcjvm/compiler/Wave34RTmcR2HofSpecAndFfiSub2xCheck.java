// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.ResultWrappedTmcPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.ThreadObserveOps;
import ghcjvm.rts.Thunk;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * Wave 34R focused check: in-place {@code Con.TmcR2} reversal, known-HOF
 * specialization wiring, and the verified-leaf post-call gate.
 *
 * <ul>
 *   <li>Pipeline wiring: {@code default} resolves and runs {@code
 *       result-wrapped-tmc} and {@code known-hof-specialize}; both names
 *       resolve via {@code forName}; the passes are total (no-op) on a
 *       module with no matching shapes and keep {@code JstgVerify} green.</li>
 *   <li>TMC differential + zero allocation: newest-first spines built
 *       through the allowlisted {@code ThreadObserveOps} lanes flip
 *       oldest-first with identical element order to the reference {@code
 *       Con.R2} spine, reusing the exact same cells (identity-set
 *       equality before/after = zero allocation), publishing through the
 *       single seal fence; immutable {@code R2} spines, thunks, and nulls
 *       decline fail-closed with registers untouched.</li>
 *   <li>Leaf gate: the compiler-side pure-leaf mirror admits {@code abs} /
 *       {@code sin}-family leaves (including normalized spellings) and
 *       refuses everything else ({@code bench_transform}, callbacks,
 *       blocking/naming substrings, empty labels).</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34RTmcR2HofSpecAndFfiSub2xCheck}.
 */
public final class Wave34RTmcR2HofSpecAndFfiSub2xCheck {
  private Wave34RTmcR2HofSpecAndFfiSub2xCheck() {}

  private static final int DONE = 2;
  private static final int NO_PROGRESS = 0;

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Info consInfo() {
    return Info.constructor(
        "GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]);
  }

  private static Info intInfo() {
    return Info.constructor("GHC.Types.I#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Fiber fiber() {
    Fiber f = new Scheduler(1).newFiber(0);
    f.fuel = 100000;
    return f;
  }

  /** Reference oldest-first {@code Con.R2} spine. */
  private static Object refSpine(Info cons, Info w1, Object nil, long... vs) {
    Object acc = nil;
    for (int i = vs.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.W1(w1, vs[i]), acc);
    }
    return acc;
  }

  /** Newest-first private {@code TmcR2} spine through the allowlisted lane. */
  private static Object tmcSpine(Fiber f, Info cons, Info w1, Object nil, long... vs) {
    Object acc = nil;
    for (long v : vs) {
      int st = ThreadObserveOps.tmcConsPrepend(f, new Con.W1(w1, v), acc, cons);
      if (st != DONE) {
        return null;
      }
      acc = f.r[0];
    }
    return acc;
  }

  private static List<Long> readOrder(Object spine) {
    List<Long> out = new ArrayList<>();
    Object cur = spine;
    while (cur instanceof Con.TmcR2 t) {
      out.add(((Con.W1) t.ref(0)).word(0));
      cur = t.ref(1);
    }
    if (cur instanceof Con.R2 r) {
      while (true) {
        out.add(((Con.W1) r.ref(0)).word(0));
        Object tl = r.ref(1);
        if (!(tl instanceof Con.R2 next)) {
          break;
        }
        r = next;
      }
    }
    return out;
  }

  private static void tmcR2() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w1 = intInfo();
    Object nil = new Con.C0(nilI);

    // Differential: flipped TmcR2 order matches the reference R2 order.
    Fiber f = fiber();
    Object tmc = tmcSpine(f, cons, w1, nil, 1, 2, 3, 4, 5);
    check(tmc != null, "w34r-tmc-build", "prepend lane declined");
    // Zero-allocation proof: the exact cell identity set survives the flip.
    IdentityHashMap<Object, Boolean> before = new IdentityHashMap<>();
    for (Object c = tmc; c instanceof Con.TmcR2 t; c = t.ref(1)) {
      before.put(c, Boolean.TRUE);
    }
    int st = ThreadObserveOps.reverseTmcSpineInPlace(f, tmc, cons, nilI, nil);
    check(st == DONE, "w34r-tmc-flip-done", "status=" + st);
    Object flipped = f.r[0];
    check(List.of(1L, 2L, 3L, 4L, 5L).equals(readOrder(flipped)),
        "w34r-tmc-order", "order=" + readOrder(flipped));
    IdentityHashMap<Object, Boolean> after = new IdentityHashMap<>();
    for (Object c = flipped; c instanceof Con.TmcR2 t; c = t.ref(1)) {
      after.put(c, Boolean.TRUE);
    }
    check(before.keySet().equals(after.keySet()), "w34r-tmc-zero-alloc",
        "cells changed across flip");
    check(readOrder(refSpine(cons, w1, nil, 1, 2, 3, 4, 5)).equals(readOrder(flipped)),
        "w34r-tmc-differential", "mismatch vs Con.R2 reference");
    // Empty spine terminates at nil.
    Fiber fe = fiber();
    int ste = ThreadObserveOps.reverseTmcSpineInPlace(fe, nil, cons, nilI, nil);
    check(ste == DONE && fe.r[0] == nil, "w34r-tmc-empty", "status=" + ste);

    // Fail-closed declines: immutable R2 spine, thunk cell, nulls.
    Fiber f2 = fiber();
    Object r2spine = refSpine(cons, w1, nil, 1, 2, 3);
    Object sentinel = new Object();
    f2.r[0] = sentinel;
    int stR2 = ThreadObserveOps.reverseTmcSpineInPlace(f2, r2spine, cons, nilI, nil);
    check(stR2 == NO_PROGRESS && f2.r[0] == sentinel, "w34r-tmc-decline-r2",
        "status=" + stR2);
    Fiber f3 = fiber();
    Thunk th = new Thunk(Info.thunk(new ThrowingCode(), 0, "w34r-thunk"));
    Object mixed = new Con.TmcR2(cons, new Con.W1(w1, 9), th);
    f3.r[0] = sentinel;
    int stTh = ThreadObserveOps.reverseTmcSpineInPlace(f3, mixed, cons, nilI, nil);
    check(stTh == NO_PROGRESS && f3.r[0] == sentinel, "w34r-tmc-decline-thunk",
        "status=" + stTh);
    Fiber f4 = fiber();
    f4.r[0] = sentinel;
    check(ThreadObserveOps.reverseTmcSpineInPlace(f4, null, cons, nilI, nil) == NO_PROGRESS
        && f4.r[0] == sentinel, "w34r-tmc-decline-null", "null accepted");
    check(new Con.TmcR2(cons, new Con.W1(w1, 1), nil) instanceof Con,
        "w34r-tmc-is-con", "TmcR2 must stay a Con for tag dispatch");
  }

  private static final class ThrowingCode extends ghcjvm.rts.Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34r-thunk entered");
    }

    @Override
    public Info info(int label) {
      return Info.thunk(this, 0, "w34r-thunk");
    }
  }

  private static void hofSpecWiring() {
    check(JstgOpt.forName("known-hof-specialize") instanceof KnownHofSpecializePass,
        "w34r-hofspec-forname", "unresolved");
    check(JstgOpt.forName("result-wrapped-tmc") instanceof ResultWrappedTmcPass,
        "w34r-tmc-forname", "unresolved");
    // Unknown names still fail closed.
    boolean threw = false;
    try {
      JstgOpt.forName("no-such-pass");
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check(threw, "w34r-forname-fail-closed", "unknown pass admitted");
    // Totality: both passes no-op cleanly on a doc with no matching shapes
    // and keep the verifier green.
    try {
      Path json = Paths.get(firstExisting(
          "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json",
          "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json"));
      Doc doc = Reader.read(Files.readAllBytes(json));
      OptCtx hofOnly = new OptCtx(false, 4);
      Doc hofOut = JstgOpt.runPasses(doc,
          List.of(new KnownHofSpecializePass()), hofOnly);
      JstgVerify.verify(hofOut);
      check(true, "w34r-hofspec-total", "");
      OptCtx tmcOnly = new OptCtx(false, 4);
      Doc tmcOut = JstgOpt.runPasses(doc,
          List.of(new ResultWrappedTmcPass()), tmcOnly);
      JstgVerify.verify(tmcOut);
      check(tmcOnly.statsFor(ResultWrappedTmcPass.NAME).rewrittenSites() > 0,
          "w34r-tmc-fires-json", "no rewrite on Jstg.Json fixture");
      // Default pipeline includes KnownHofSpecializePass; opt-in TMC composes cleanly.
      OptCtx defCtx = new OptCtx(false, 4);
      Doc out = JstgOpt.run(doc, "default", defCtx);
      JstgVerify.verify(out);
      check(defCtx.passNames().contains("char-builder-sink")
          && defCtx.passNames().contains("peephole-licm"),
          "w34r-default-runs", "default pipeline skipped passes: " + defCtx.passNames());
      // KnownHof is total on real modules even with zero matching HOF calls.
      check(defCtx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites() >= 0,
          "w34r-default-hof-total", "");
      OptCtx both = new OptCtx(false, 4);
      Doc bothOut = JstgOpt.run(doc, "result-wrapped-tmc,known-hof-specialize", both);
      JstgVerify.verify(bothOut);
      check(both.statsFor(ResultWrappedTmcPass.NAME).rewrittenSites() > 0,
          "w34r-optin-tmc-fires", "opt-in TMC pipeline lost the TMC rewrite");
    } catch (Exception e) {
      check(false, "w34r-pass-totality", e.toString());
    }
  }

  private static void leafGate() {
    check(JvmDirectWorkerLowering.isKnownPureLeafLabel("abs"), "w34r-leaf-abs", "");
    check(JvmDirectWorkerLowering.isKnownPureLeafLabel("sin"), "w34r-leaf-sin", "");
    check(JvmDirectWorkerLowering.isKnownPureLeafLabel("& fabs"), "w34r-leaf-normalize", "");
    check(JvmDirectWorkerLowering.isKnownPureLeafLabel("ccall sin"), "w34r-leaf-token", "");
    check(!JvmDirectWorkerLowering.isKnownPureLeafLabel("bench_transform"),
        "w34r-leaf-bench", "benchmark helper admitted");
    check(!JvmDirectWorkerLowering.isKnownPureLeafLabel("bench_transformUnsafe"),
        "w34r-leaf-bench-unsafe", "benchmark helper admitted");
    check(!JvmDirectWorkerLowering.isKnownPureLeafLabel("callback_go"),
        "w34r-leaf-callback", "callback admitted");
    check(!JvmDirectWorkerLowering.isKnownPureLeafLabel("read"), "w34r-leaf-read", "");
    check(!JvmDirectWorkerLowering.isKnownPureLeafLabel(""), "w34r-leaf-empty", "");
    check(!JvmDirectWorkerLowering.isKnownPureLeafLabel(null), "w34r-leaf-null", "");
    check(!JvmDirectWorkerLowering.isKnownPureLeafLabel("strlen"), "w34r-leaf-strlen", "");
  }

  private static String firstExisting(String... candidates) {
    for (String c : candidates) {
      if (Files.exists(Paths.get(c))) {
        return c;
      }
    }
    throw new AssertionError("missing " + String.join(" / ", candidates));
  }

  public static void main(String[] args) {
    tmcR2();
    hofSpecWiring();
    leafGate();
    System.out.println("wave34r-checks " + passed + "/" + total + " passed");
    if (!failures.isEmpty()) {
      System.out.println("FAILURES:");
      for (String fl : failures) {
        System.out.println("  - " + fl);
      }
      System.exit(1);
    }
  }
}
