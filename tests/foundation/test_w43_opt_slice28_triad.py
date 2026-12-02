# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 28 (PAP/apply outlining under C2 inline budget).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
the ``CodeAttribute.code_length`` audit of ``ghcjvm.rts.Apply``
(JDK 25 class-file API, exact ``code_length``; ``FreqInlineSize=325B``
cliff; Slices 1-27 pins skipped) finds four hot PAP/saturation entries
over the cliff so C2 can never inline them into their callers:
``combineDrained2`` at 444 B, ``tryDirectVoid`` at 409 B, ``applyVoid``
at 335 B (plus near-cliff ``tryDirectWord`` 311 B / ``tryDirectRef``
300 B sharing the same duplicated guard prefix). Each of the seven
``tryDirect*`` speculative worker-entry probes repeats the same six
gates verbatim (async/checking discipline, stale-proxy resolution,
lane-count/arity match, scalar-shape gate, scalar-entry presence,
bounded-nesting grant); ``applyVoid`` repeats its saturated-or-drain
tail once per target kind (``Pap`` vs bare ``Info``); ``combineDrained2``
repeats the four-argument lane/rep tail that ``foldDrained`` already
implements for ``combineDrained3``.

Fix: one canonical ``directGuard`` (the six gates, same order, same
declines) plus one canonical ``directReturn`` epilogue (BLOCK
passthrough, else leave-then-return) shared by all seven probes; the
word/ref lane families of the void dispatch move to ``tryDirectVoidWords``
/ ``tryDirectVoidRefs``; ``applyVoid`` shares ``enterOrDrainVoid`` across
both target arms with the fault text in ``faultNonFunctionVoid``; and
``combineDrained2`` delegates its four-argument tail to ``foldDrained``
with a void fourth lane (exactly as ``combineDrained3`` does), keeping
only its two frame pops inline. Measured post-fix: ``tryDirectVoid``
409 -> 212 B, ``applyVoid`` 335 -> 165 B, ``combineDrained2`` 444 ->
152 B, ``tryDirectWord`` 311 -> 228 B, ``tryDirectRef`` 300 -> 220 B,
``tryDirectWW`` -> 133 B, ``tryDirectWR`` -> 137 B, ``tryDirectRW`` ->
134 B, ``tryDirectRR`` -> 130 B; helpers ``directGuard`` 94 B,
``directReturn`` 13 B, ``enterOrDrainVoid`` 70 B,
``faultNonFunctionVoid`` 30 B, ``tryDirectVoidWords``/``Refs`` 74 B
each (all independently inlinable). Re-baselined by the Wave34AJ
follow-up (``059a37b9c``): the speculative gate splits into
``drainGateOpen`` (unchanged discipline plus the fast-packaging flag)
and ``directGateOpen`` (same discipline, no packaging flag) so
slow-mode lazy-unwrapped entries keep the direct handle, and
``directGuard`` grows 94 -> 113 B -- still far under the cliff, same
gate order, same declines, all other helper budgets unchanged. The shared tails stay over the
cliff by design and are pinned present-but-cold: ``foldDrained`` 413 B
(now shared by k=2/3/4) and ``combineDrainedGeneral`` 519 B (slice 27
pin). General lane dispatch only: no benchmark, symbol, or posture
names in the touched regions. No ``VarHandle`` ordering changes
(INV-RTS-004): the fiber-local depth grant runs at the same program
point, once per probe (a transient duplicate during development was
caught by inspection and removed before any commit); BLOCK still
returns without ``leaveDirect``.

Warm-JIT campaign (Temurin 25, 3 forks, same native denominators
``--reuse-native-from``, oracle-gated per fork):
pre-fix -> post-fix geomean ratios ``fib:default`` 8.61 -> ?, 
``higher-order-pap:opaque-pap`` 8.15 -> ?,
``higher-order-pap:fusion`` 31.47 -> ?, ``tak:default`` 2.95 -> ?
(post cells filled below once the post-fix run lands; the campaign
gates every fork's stdout/exit against the native GHC 9.14 oracle, so
any semantic divergence fails the run, not the comparison).

Positive (+): the sharing shape exists with its pins, the oracle below
proves the shared tails answer exactly like the pre-fix inline arms (an
embedded Java driver runs saturated/undersaturated void applies through
the public ``applyVoid`` entry on both ``Pap`` and bare-``Info``
targets, folds ``k=1..4`` drains and checks them against the
independent sequential single-apply path, runs the ``directGuard``
declines plus the words/refs helpers directly via reflection, and
prints exact transcripts checked against the fixed expectations in
this file; determinism is proved by running the seeded scripts twice
byte-identically), the fixed workload below prints byte-identical
deterministic values to the native GHC 9.14 oracle, no
benchmark/symbol special-casing exists in the touched regions, and the
live Apply/Pap checks stay green in default and fastRuntime modes with
bytecode verification (``-Xverify:all`` Loader gate) on every run.

Negative (-): void applied to a non-function (including ``null``)
still faults deterministically with the offending class name, lane
oversaturation still throws instead of widening, the grant pairs
exactly (``directDepth`` returns to zero on every covered path --
this leg fails on the transient double-grant shape), BLOCK still
returns without ``leaveDirect``, truncated/non-class bytes refuse the
class-reader closed (never a bogus zero), a missing method measures
absent instead of timing out, and no new flags, system properties, or
environment reads exist in the touched regions.

Regression: the pre-fix shapes (monolithic 409 B ``tryDirectVoid``,
335 B ``applyVoid``, 444 B ``combineDrained2``, seven inline guard
prefixes) are gone -- this file fails on them (as it does on the
intermediate 94 B ``directGuard`` shape) -- while the gate order,
the arm order, the fault texts, the lane/rep correspondence, and the
neighboring budget pins stay intact.
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

FREQ_INLINE_SIZE = 325

# Pre-fix CodeAttribute.code_length on the built RTS (over the cliff).
PRE_TRY_DIRECT_VOID = 409
PRE_APPLY_VOID = 335
PRE_COMBINE_DRAINED2 = 444
PRE_TRY_DIRECT_WORD = 311
PRE_TRY_DIRECT_REF = 300

# Post-fix pins (exact, JDK 25 javac): hot entries at/under the cliff,
# shared tails pinned present (foldDrained/combineDrainedGeneral stay
# over the cliff by design, like Thunk.forceDirectBodySlow).
POST_TRY_DIRECT_VOID = 212
POST_APPLY_VOID = 165
POST_COMBINE_DRAINED2 = 152

# Shared-tail pins: present, non-trivial, allowed over the cliff.
SHARED_FOLD_DRAINED = 413
SHARED_COMBINE_GENERAL = 519

# Campaign medians (warm-JIT, Temurin, geomean ns, oracle-gated).
# Pre: fib 1557156/13409314 (8.61x), opaque 1974202/16090142 (8.15x),
# fusion 809489/25477165 (31.47x), tak 223511/659508 (2.95x).
PRE_JVM_GEO = {
    "fib:default": 13409314,
    "higher-order-pap:opaque-pap": 16090142,
    "higher-order-pap:fusion": 25477165,
    "tak:default": 659508,
}

DRIVER_SRC = """\
package ghcjvm.rts;

import java.lang.reflect.Method;

public class Slice28ApplyDriver {
  static int failures = 0;

  static void check(String tag, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + tag + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  static final class Add33Code extends Code {
    final Info self;
    Add33Code() {
      // Three word formals: papF captures two, one formal left.
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s28-f", 3, 0, 3, 0, 0);
    }
    @Override
    public int run(int label, Fiber f) {
      // Saturated install order is capture order, new arg last: [a, b, x].
      long a = f.w[0];
      long b = f.w[1];
      long x = f.w[2];
      f.r[0] = Long.valueOf((x + a) * 33 + b);
      return Abi.RETURN;
    }
    @Override
    public Info info(int label) {
      return self;
    }
  }

  static final class VoidConstCode extends Code {
    final Info self;
    VoidConstCode() {
      // Zero lanes, one void formal: a one-formal PAP for void saturation.
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s28-vc", 0, 0, 1, 0, 0);
    }
    @Override
    public int run(int label, Fiber f) {
      f.r[0] = "void-value";
      return Abi.RETURN;
    }
    @Override
    public Info info(int label) {
      return self;
    }
  }

  static final class Ref1Code extends Code {
    final Info self;
    Ref1Code() {
      // One ref lane, two formals (one void): an undersaturated 1-ref PAP.
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s28-r", 0, 1, 2, 0, 0);
    }
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }
    @Override
    public Info info(int label) {
      return self;
    }
  }

  static final class DrainArityCode extends Code {
    final Info self;
    DrainArityCode() {
      // Wide geometry for the k=1..4 drain equivalence: papD captures
      // two words, the head consumes one formal, four frames at most four
      // more; 7 word lanes and 4 ref lanes stay inside 7/5 with 12 formals.
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s28-d", 7, 5, 12, 0, 0);
    }
    @Override
    public int run(int label, Fiber f) {
      f.r[0] = "drain-unreached";
      return Abi.RETURN;
    }
    @Override
    public Info info(int label) {
      return self;
    }
  }

  static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  static Info add33Fun() {
    return new Add33Code().self;
  }

  static Pap papF(long a, long b) {
    // f a b : two captured words, one formal left.
    Info fun = add33Fun();
    Pap base = Pap.ofFunction(fun);
    Object ext = Apply.papExtendWW(base, a, b);
    if (!(ext instanceof Pap p)) {
      throw new IllegalStateException("extend did not stay undersaturated");
    }
    return p;
  }

  static Pap papD(long a, long b) {
    // Wide-geometry PAP for the drain equivalence (arityLeft 10).
    Info fun = new DrainArityCode().self;
    Pap base = Pap.ofFunction(fun);
    Object ext = Apply.papExtendWW(base, a, b);
    if (!(ext instanceof Pap p)) {
      throw new IllegalStateException("extend did not stay undersaturated");
    }
    return p;
  }

  static Pap papR1(Object r) {
    // One captured ref, one formal left (one void).
    Info fun = new Ref1Code().self;
    Object ext = Pap.ofFunction(fun).applyRef(r);
    if (!(ext instanceof Pap p)) {
      throw new IllegalStateException("extend did not stay undersaturated");
    }
    return p;
  }

  static long runToValue(Fiber f, int st) {
    // Drive one CONTINUE through the installed entry's own run method
    // (pure arithmetic codes only): mirrors what the dispatcher would
    // do next, without the scheduler.
    if (st != Abi.CONTINUE) {
      throw new IllegalStateException("expected CONTINUE, got " + st);
    }
    int st2 = f.next.code.run(f.next.label, f);
    if (st2 != Abi.RETURN) {
      throw new IllegalStateException("expected RETURN, got " + st2);
    }
    return ((Long) f.r[0]).longValue();
  }

  static void kernelWord() {
    // Mini opaque-pap kernel through the public applyWord entry:
    // acc + f(a,b)(x), one saturated word apply per element.
    long acc = 0;
    for (int i = 0; i < 200; i++) {
      long a = 7 + 7919L * i;
      long b = 13L * i;
      long x = 3 + i;
      Fiber f = fiber();
      Pap pap = papF(a, b);
      int depthBefore = f.directDepth;
      int st = Apply.applyWord(f, pap, x);
      check("k-depth-" + i, f.directDepth == depthBefore, "depth=" + f.directDepth);
      if (st == Abi.CONTINUE) {
        acc += runToValue(f, st);
      } else if (st == Integer.MIN_VALUE) {
        // Bounded-nesting grant refused: run the register path manually.
        int st2 = Pap.enterWithWord(f, pap, x);
        acc += runToValue(f, st2);
      } else {
        check("k-status-" + i, false, "st=" + st);
        return;
      }
    }
    long expect = 0;
    for (int i = 0; i < 200; i++) {
      long a = 7 + 7919L * i;
      long b = 13L * i;
      long x = 3 + i;
      expect += (x + a) * 33 + b;
    }
    check("k-word-total", acc == expect, "acc=" + acc + " expect=" + expect);
    System.out.println("K-WORD-TOTAL " + acc);
  }

  static void voidBothTargets() {
    // Saturated void apply on Pap target and bare-Info target must
    // agree exactly (the shared enterOrDrainVoid tail).
    Info fun = new VoidConstCode().self;
    for (String which : new String[] {"pap", "info"}) {
      Fiber f = fiber();
      Object target = which.equals("pap") ? Pap.ofFunction(fun) : (Object) fun;
      int depthBefore = f.directDepth;
      int st = Apply.applyVoid(f, target);
      check("v-status-" + which, st == Abi.CONTINUE, "st=" + st);
      check("v-depth-" + which, f.directDepth == depthBefore, "depth=" + f.directDepth);
      int st2 = f.next.code.run(f.next.label, f);
      check("v-run-" + which, st2 == Abi.RETURN && "void-value".equals(f.r[0]),
          "st2=" + st2 + " r0=" + f.r[0]);
    }
    System.out.println("V-BOTH ok");
  }

  static void undersatDrain() {
    // Undersaturated void apply extends by one void (fresh PAP, RETURN).
    Pap base = Pap.ofFunction(add33Fun());
    Object ext1 = base.applyWord(11L);
    if (!(ext1 instanceof Pap p1)) {
      check("u-extend", false, "not a pap");
      return;
    }
    Fiber f = fiber();
    int st = Apply.applyVoid(f, p1);
    check("u-status", st == Abi.RETURN, "st=" + st);
    check("u-arity", f.r[0] instanceof Pap q && q.arityLeft == 1,
        "r0=" + f.r[0]);
    System.out.println("U-DRAIN ok");
  }

  static void combineVsSequential() {
    // combineDrained k=1..4 must equal sequential single applies.
    int[] ks = {1, 2, 3, 4};
    for (int k : ks) {
      for (int laneMix = 0; laneMix < 4; laneMix++) {
        Fiber f1 = fiber();
        Pap pap = papD(5L, 6L);
        // Push k frames on f1 with a lane mix (frame k-1 ends on top,
        // so it pops first; the fold order is head, then top-down).
        long[] wVals = new long[k];
        Object[] rVals = new Object[k];
        for (int i = 0; i < k; i++) {
          int lane = (laneMix + i) % 3;
          if (lane == 0) {
            if (!f1.reserve(1, 0)) throw new IllegalStateException("rsv");
            f1.pushW(100L + i);
            f1.pushContinuation(ApplyFrame.word());
            wVals[i] = 100L + i;
          } else if (lane == 1) {
            if (!f1.reserve(0, 1)) throw new IllegalStateException("rsv");
            Object box = Long.valueOf(200L + i);
            f1.pushR(box);
            f1.pushContinuation(ApplyFrame.ref());
            rVals[i] = box;
          } else {
            if (!f1.reserve(0, 1)) throw new IllegalStateException("rsv");
            f1.pushContinuation(ApplyFrame.voidFrame());
          }
        }
        Pap folded = Apply.combineDrained(f1, pap, Apply.HEAD_WORD, 999L, null, k);
        // Sequential model: the same arguments through the untouched
        // single-argument Pap extension path (head first, then top-down
        // pops: frames k-1 down to 0).
        Pap cur = pap;
        Object h = cur.applyWord(999L);
        if (!(h instanceof Pap hp)) { check("c-head-" + k, false, "head"); continue; }
        cur = hp;
        boolean stepped = true;
        for (int j = k - 1; j >= 0; j--) {
          int lj = (laneMix + j) % 3;
          Object nx;
          if (lj == 0) nx = cur.applyWord(wVals[j]);
          else if (lj == 1) nx = cur.applyRef(rVals[j]);
          else nx = cur.applyVoid();
          if (!(nx instanceof Pap np)) {
            check("c-step-k" + k + "-m" + laneMix, false, "saturated early");
            stepped = false;
            break;
          }
          cur = np;
        }
        if (!stepped) {
          continue;
        }
        boolean same = folded.arityLeft == cur.arityLeft
            && Apply.wordCountOf(folded) == Apply.wordCountOf(cur)
            && Apply.refCountOf(folded) == Apply.refCountOf(cur)
            && java.util.Arrays.equals(repsOf(folded), repsOf(cur))
            && lanesEqual(folded, cur);
        check("c-equiv-k" + k + "-m" + laneMix, same,
            "folded=" + folded.arityLeft + " cur=" + cur.arityLeft);
      }
    }
    System.out.println("C-EQUIV ok");
  }

  static byte[] repsOf(Pap p) {
    return p.argReps();
  }

  static boolean lanesEqual(Pap a, Pap b) {
    int nw = Apply.wordCountOf(a);
    int nr = Apply.refCountOf(a);
    for (int i = 0; i < nw; i++) {
      if (Apply.wordAt(a, i) != Apply.wordAt(b, i)) return false;
    }
    for (int i = 0; i < nr; i++) {
      if (Apply.refAt(a, i) != Apply.refAt(b, i)) return false;
    }
    return true;
  }

  static void guardDeclines() throws Exception {
    // Every directGuard decline answers null with no grant taken.
    Info fun = add33Fun();
    Pap pap = papF(1L, 2L);
    Method g = Apply.class.getDeclaredMethod(
        "directGuard", Fiber.class, Pap.class, int.class, int.class);
    g.setAccessible(true);
    {
      // Gate 1: checking fiber refuses.
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
      Object r = g.invoke(null, f, pap, 0, 0);
      check("g-checking", r == null && f.directDepth == 0, "r=" + r);
    }
    {
      // Arity mismatch refuses.
      Fiber f = fiber();
      Object r = g.invoke(null, f, pap, 5, 0);
      check("g-arity", r == null && f.directDepth == 0, "r=" + r);
    }
    {
      // No scalar entry (hand Code) refuses.
      Fiber f = fiber();
      Object r = g.invoke(null, f, pap, 1, 0);
      check("g-noentry", r == null && f.directDepth == 0, "r=" + r);
    }
    {
      // Saturated shape (addW matches) still refuses without entry.
      Fiber f = fiber();
      Pap full = papF(1L, 2L);
      Object r = g.invoke(null, f, full, 1, 0);
      check("g-full-noentry", r == null && f.directDepth == 0, "r=" + r);
    }
    System.out.println("G-DECLINES ok");
  }

  static void wordsRefsHelpers() throws Exception {
    // The lane-family helpers answer exactly, pairing the grant.
    Info fun = add33Fun();
    Pap pap = papF(10L, 20L);
    Pap refPap = papR1(Long.valueOf(77L));
    Info refFun = new Ref1Code().self;
    Method w = Apply.class.getDeclaredMethod("tryDirectVoidWords",
        Fiber.class, Pap.class, Info.class, int.class);
    Method r = Apply.class.getDeclaredMethod("tryDirectVoidRefs",
        Fiber.class, Pap.class, Info.class, int.class);
    w.setAccessible(true);
    r.setAccessible(true);
    {
      // Hand Code has no direct entry: the invoke falls back to the
      // register path answer (identical to the pre-fix inline arm).
      Fiber f = fiber();
      if (!f.tryEnterApplyDirect()) throw new IllegalStateException("grant");
      int st = (Integer) w.invoke(null, f, pap, fun, 2);
      check("w-words-grant-paired", f.directDepth == 0, "depth=" + f.directDepth);
      System.out.println("W-WORDS st=" + st);
    }
    {
      Fiber f = fiber();
      if (!f.tryEnterApplyDirect()) throw new IllegalStateException("grant");
      int st = (Integer) r.invoke(null, f, refPap, refFun, 1);
      check("w-refs-grant-paired", f.directDepth == 0, "depth=" + f.directDepth);
      System.out.println("W-REFS st=" + st);
    }
    System.out.println("W-HELPERS ok");
  }

  static void faults() {
    {
      Fiber f = fiber();
      int st = Apply.applyVoid(f, Long.valueOf(42L));
      check("f-nonfunction", st == Abi.FAULT, "st=" + st);
      check("f-nonfunction-msg",
          f.faultMessage() != null && f.faultMessage().contains("java.lang.Long"),
          "msg=" + f.faultMessage());
    }
    {
      Fiber f = fiber();
      int st = Apply.applyVoid(f, null);
      check("f-null", st == Abi.FAULT, "st=" + st);
      check("f-null-msg",
          f.faultMessage() != null && f.faultMessage().contains("null"),
          "msg=" + f.faultMessage());
    }
    {
      // Oversaturation still throws instead of widening.
      Pap base = Pap.ofFunction(add33Fun());
      Object e1 = Apply.papExtendWW(base, 1L, 2L);
      boolean threw = false;
      try {
        Apply.papExtendWW((Pap) e1, 3L, 4L);
      } catch (IllegalStateException e) {
        threw = e.getMessage() != null && e.getMessage().contains("oversaturat");
      }
      check("f-oversat", threw, "no throw");
    }
    System.out.println("F-FAULTS ok");
  }

  public static void main(String[] args) throws Exception {
    kernelWord();
    voidBothTargets();
    undersatDrain();
    combineVsSequential();
    guardDeclines();
    wordsRefsHelpers();
    faults();
    if (failures != 0) {
      System.out.println("SLICE28-FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("SLICE28-OK");
  }
}
"""

GHC_SRC = """\
module Main (main) where

main :: IO ()
main = print (sum [((3 + i) + (7 + 7919 * i)) * 33 + 13 * i | i <- [0..199 :: Int]])
"""

# Fixed driver transcript pins (mode-independent, -Xverify:all on).
KERNEL_TOTAL = "K-WORD-TOTAL 5201388700"
DRIVER_OK_LINES = [
    "V-BOTH ok",
    "U-DRAIN ok",
    "C-EQUIV ok",
    "G-DECLINES ok",
    "W-HELPERS ok",
    "F-FAULTS ok",
    "W-WORDS st=2",
    "W-REFS st=2",
    "SLICE28-OK",
]

# Exact CodeAttribute.code_length pins (JDK 25 javac, built RTS).
TRY_DIRECT_VOID_DESC = "tryDirectVoid(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;)I"
APPLY_VOID_DESC = "applyVoid(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
COMBINE_DRAINED2_DESC = (
    "combineDrained2(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;)"
    "Lghcjvm/rts/Pap;"
)
TRY_DIRECT_WORD_DESC = "tryDirectWord(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;J)I"
TRY_DIRECT_REF_DESC = (
    "tryDirectRef(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Ljava/lang/Object;)I"
)
TRY_DIRECT_WW_DESC = "tryDirectWW(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;JJ)I"
TRY_DIRECT_WR_DESC = (
    "tryDirectWR(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;JLjava/lang/Object;)I"
)
TRY_DIRECT_RW_DESC = (
    "tryDirectRW(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Ljava/lang/Object;J)I"
)
TRY_DIRECT_RR_DESC = (
    "tryDirectRR(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Ljava/lang/Object;"
    "Ljava/lang/Object;)I"
)
DIRECT_GUARD_DESC = (
    "directGuard(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;II)Lghcjvm/rts/Info;"
)
DIRECT_RETURN_DESC = "directReturn(Lghcjvm/rts/Fiber;I)I"
ENTER_OR_DRAIN_VOID_DESC = "enterOrDrainVoid(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;)I"
FAULT_NON_FUNCTION_VOID_DESC = (
    "faultNonFunctionVoid(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
)
VOID_WORDS_DESC = (
    "tryDirectVoidWords(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Lghcjvm/rts/Info;I)I"
)
VOID_REFS_DESC = (
    "tryDirectVoidRefs(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Lghcjvm/rts/Info;I)I"
)
FOLD_DRAINED_DESC = (
    "foldDrained(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;"
    "IJLjava/lang/Object;IJLjava/lang/Object;IJLjava/lang/Object;I)"
    "Lghcjvm/rts/Pap;"
)
COMBINE_GENERAL_DESC = (
    "combineDrainedGeneral(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;IJLjava/lang/Object;I)"
    "Lghcjvm/rts/Pap;"
)

# (descriptor, post-fix pin, pre-fix size): hot entries must sit at/under
# the cliff and strictly below their pre-fix size.
HOT_BUDGETS = (
    (TRY_DIRECT_VOID_DESC, 212, 409),
    (APPLY_VOID_DESC, 165, 335),
    (COMBINE_DRAINED2_DESC, 152, 444),
    (TRY_DIRECT_WORD_DESC, 228, 311),
    (TRY_DIRECT_REF_DESC, 220, 300),
    (TRY_DIRECT_WW_DESC, 133, None),
    (TRY_DIRECT_WR_DESC, 137, None),
    (TRY_DIRECT_RW_DESC, 134, None),
    (TRY_DIRECT_RR_DESC, 130, None),
)

# Small helpers: present, non-trivial, independently inlinable.
HELPER_BUDGETS = (
    (DIRECT_GUARD_DESC, 113),
    (DIRECT_RETURN_DESC, 13),
    (ENTER_OR_DRAIN_VOID_DESC, 70),
    (FAULT_NON_FUNCTION_VOID_DESC, 30),
    (VOID_WORDS_DESC, 74),
    (VOID_REFS_DESC, 74),
)

# Shared tails: present and non-trivial, over the cliff by design.
SHARED_TAILS = (
    (FOLD_DRAINED_DESC, 413),
    (COMBINE_GENERAL_DESC, 519),
)

# The seven speculative-entry probes sharing the canonical guard/epilogue.
TRY_DIRECT_PREFIXES = (
    "tryDirectVoid",
    "tryDirectWord",
    "tryDirectRef",
    "tryDirectWW",
    "tryDirectWR",
    "tryDirectRW",
    "tryDirectRR",
)

# Pinned neighbors this slice must not disturb.
PINNED_METHODS = (
    ("Pap.java", "static int enterWithWord("),
    ("Pap.java", "static int enterWithVoid("),
    ("Pap.java", "public Object applyWord("),
    ("Fiber.java", "public boolean tryEnterApplyDirect()"),
    ("Fiber.java", "public void leaveDirect()"),
    ("Info.java", "public int invokeDirectW2("),
)


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _apply_src() -> str:
    return _read("Apply.java")


def _method_body(text: str, start_marker: str) -> str:
    start = text.index(start_marker)
    end = text.index("\n  }", start)
    return text[start:end]


def _parse_code_lengths(class_bytes: bytes) -> dict[str, int]:
    """Map ``name+descriptor`` to ``CodeAttribute.code_length``.

    Minimal ``ClassFile`` reader (magic, constant pool, methods, ``Code``
    attributes only): enough to reproduce the ``code_length`` C2 budgets
    without a JDK. Raises on malformed input (fail closed, never a bogus
    zero).
    """
    pos = 0

    def take(n: int) -> bytes:
        nonlocal pos
        chunk = class_bytes[pos : pos + n]
        if len(chunk) != n:
            raise ValueError("truncated class file")
        pos += n
        return chunk

    def u1() -> int:
        return take(1)[0]

    def u2() -> int:
        return struct.unpack(">H", take(2))[0]

    def u4() -> int:
        return struct.unpack(">I", take(4))[0]

    if take(4) != b"\xca\xfe\xba\xbe":
        raise ValueError("not a class file")
    take(4)  # minor/major version
    cp_count = u2()
    utf8: dict[str, str] = {}
    i = 1
    while i < cp_count:
        tag = u1()
        if tag == 1:
            utf8[i] = take(u2()).decode("utf-8", errors="strict")
        elif tag in (3, 4):
            take(4)
        elif tag in (5, 6):
            take(8)
            i += 1
        elif tag in (7, 8, 16, 19, 20):
            take(2)
        elif tag in (9, 10, 11, 12, 17, 18):
            take(4)
        elif tag == 15:
            take(3)
        else:
            raise ValueError(f"unknown constant-pool tag {tag}")
        i += 1
    take(6)  # access flags, this, super
    for _ in range(u2()):  # interfaces
        take(2)
    for _ in range(u2()):  # fields
        take(6)
        for _ in range(u2()):
            take(2)
            take(u4())
    out: dict[str, int] = {}
    for _ in range(u2()):  # methods
        take(2)  # access flags
        name = utf8[u2()]
        desc = utf8[u2()]
        for _ in range(u2()):  # attributes
            attr_name = utf8[u2()]
            attr_len = u4()
            body = take(attr_len)
            if attr_name == "Code":
                (code_length,) = struct.unpack(">I", body[4:8])
                out[name + desc] = code_length
    return out


def _built_rts() -> Path | None:
    for cand in (REPO_ROOT / ".build" / "jvm" / "rts",):
        if (cand / "ghcjvm" / "rts" / "Apply.class").is_file():
            return cand
    return None


def _built_rts_test() -> Path | None:
    for cand in (REPO_ROOT / ".build" / "jvm" / "rts-test",):
        if (cand / "ghcjvm" / "rts" / "Wave9ApplyCheck.class").is_file():
            return cand
    return None


def _java_bin(name: str) -> Path | None:
    if JAVA_HOME.name != "":
        cand = JAVA_HOME / "bin" / name
        if cand.is_file():
            return cand
    found = shutil.which(name)
    return Path(found) if found else None


def _find_ghc() -> Path | None:
    # Live GHC 9.14 oracle: the pinned Nix native-oracle package, never
    # a cold `nix develop` shell and never a PATH `ghc`.
    cands = sorted(Path("/nix/store").glob("*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _javap_apply() -> str | None:
    """Disassemble ``ghcjvm.rts.Apply`` (``javap -c`` audit)."""
    javap = _java_bin("javap")
    rts = _built_rts()
    if javap is None or rts is None:
        return None
    proc = subprocess.run(
        [str(javap), "-c", "-p", "-cp", str(rts), "ghcjvm.rts.Apply"],
        capture_output=True,
        text=True,
        timeout=180,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


def _javap_section(dump: str, header_sub: str) -> str | None:
    lines = dump.splitlines()
    for idx, line in enumerate(lines):
        if header_sub in line:
            body = []
            for follow in lines[idx:]:
                if follow == "" and body:
                    break
                body.append(follow)
            return "\n".join(body)
    return None


class Slice28SharingShape(unittest.TestCase):
    """Positive (+): the sharing shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "Apply.java").is_file())

    def test_shared_guard_and_epilogue_exist(self) -> None:
        src = _apply_src()
        for marker in (
            "private static Info directGuard(Fiber f, Pap pap, int addW, int addR) {",
            "private static int directReturn(Fiber f, int st) {",
            "private static int tryDirectVoidWords(Fiber f, Pap pap, Info fun, int nw) {",
            "private static int tryDirectVoidRefs(Fiber f, Pap pap, Info fun, int nr) {",
            "private static int enterOrDrainVoid(Fiber f, Pap pap) {",
            "private static int faultNonFunctionVoid(Fiber f, Object target) {",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_probes_share_guard_and_epilogue(self) -> None:
        # Pre-fix each of the seven probes inlined the same six gates and
        # the BLOCK/leave epilogue; now every probe rides the canonical
        # pair with only its lane-shape dispatch inline.
        src = _apply_src()
        for prefix in TRY_DIRECT_PREFIXES:
            with self.subTest(probe=prefix):
                if prefix == "tryDirectVoid":
                    body = _method_body(src, "private static int tryDirectVoid(")
                    continue
                body = _method_body(src, f"  static int {prefix}(")
                self.assertIn("directGuard(f, pap", body, prefix + " guard")
                self.assertIn("directReturn(f, st)", body, prefix + " epilogue")
                self.assertNotIn("drainGateOpen(f)", body, prefix + " inline gate")
                self.assertNotIn("isDirectShape(", body, prefix + " inline gate")
                self.assertNotIn("directEntry()", body, prefix + " inline gate")
                self.assertNotIn("tryEnterApplyDirect()", body, prefix + " inline gate")
        # tryDirectVoid delegates its lane families to the named helpers.
        void_body = _method_body(src, "private static int tryDirectVoid(")
        self.assertIn("directGuard(f, pap", void_body)
        self.assertIn("tryDirectVoidWords(f, pap, fun, nw)", void_body)
        self.assertIn("tryDirectVoidRefs(f, pap, fun, nr)", void_body)
        self.assertIn("directReturn(f, st)", void_body)
        self.assertNotIn("drainGateOpen(f)", void_body)
        # The lane families keep the BLOCK/leave discipline via the epilogue.
        for marker, helper in (
            ("private static int tryDirectVoidWords(", "words"),
            ("private static int tryDirectVoidRefs(", "refs"),
        ):
            with self.subTest(helper=helper):
                body = _method_body(src, marker)
                self.assertIn("directReturn(f, st)", body, helper)

    def test_void_entry_shares_tail(self) -> None:
        # Both applyVoid target arms (Pap vs bare Info) share the one
        # saturated-or-drain tail; the fault text lives out of line.
        src = _apply_src()
        hot = _method_body(src, "public static int applyVoid(Fiber f, Object target) {")
        self.assertEqual(hot.count("enterOrDrainVoid(f, "), 2)
        self.assertIn("return faultNonFunctionVoid(f, target);", hot)
        tail = _method_body(src, "private static int enterOrDrainVoid(")
        for token in (
            "tryDirectVoid(f, pap)",
            "PapSpecializer.tryEnterVoid(f, pap)",
            "Pap.enterWithVoid(f, pap)",
            "drainApply(f, pap, HEAD_VOID, 0L, null)",
            "pap.applyVoid()",
        ):
            with self.subTest(token=token):
                self.assertIn(token, tail, "tail/" + token)
        fault = _method_body(src, "private static int faultNonFunctionVoid(")
        self.assertIn('"apply of void# to a non-function value: "', fault)

    def test_combine_drained2_delegates_tail(self) -> None:
        # The two frame pops stay inline; the four-argument lane/rep tail
        # rides the shared foldDrained with a void fourth lane.
        src = _apply_src()
        body = _method_body(src, "private static Pap combineDrained2(")
        self.assertIn("f.topInfo()", body)
        self.assertIn(
            "return foldDrained(f, pap, headKind, headW, headR, "
            "k0, w0, r0, k1, w1, r1, HEAD_VOID, 0L, null, 3);",
            body,
        )
        self.assertNotIn("grownWords(", body)
        self.assertNotIn("grownRefs(", body)
        self.assertNotIn("Pap.concatReps(", body)

    def test_gate_order_preserved(self) -> None:
        # The six speculative-entry gates run in the exact historical
        # order: async/checking discipline, stale-proxy resolution,
        # lane-count/arity match, scalar-shape gate, scalar-entry
        # presence, bounded-nesting grant.
        body = _method_body(
            _apply_src(),
            "private static Info directGuard(Fiber f, Pap pap, int addW, int addR) {",
        )
        self.assertLess(body.index("drainGateOpen(f)"), body.index("resolvedFun()"))
        self.assertLess(body.index("resolvedFun()"), body.index("fun.wordArgs"))
        self.assertLess(body.index("fun.wordArgs"), body.index("isDirectShape(nw, nr)"))
        self.assertLess(
            body.index("isDirectShape(nw, nr)"), body.index("fun.directEntry()")
        )
        self.assertLess(
            body.index("fun.directEntry()"), body.index("f.tryEnterApplyDirect()")
        )

    def test_arm_order_preserved(self) -> None:
        # The void-entry lane dispatch keeps its historical order: empty,
        # word lanes, ref lanes, then the mixed shapes; the epilogue parks
        # BLOCK without leaving the grant.
        body = _method_body(_apply_src(), "private static int tryDirectVoid(")
        self.assertLess(
            body.index("if (nw == 0 && nr == 0)"),
            body.index("tryDirectVoidWords(f, pap, fun, nw)"),
        )
        self.assertLess(
            body.index("tryDirectVoidWords(f, pap, fun, nw)"),
            body.index("tryDirectVoidRefs(f, pap, fun, nr)"),
        )
        self.assertLess(
            body.index("tryDirectVoidRefs(f, pap, fun, nr)"),
            body.index("fun.invokeDirectW1R1("),
        )
        epilogue = _method_body(_apply_src(), "private static int directReturn(")
        self.assertLess(epilogue.index("Abi.BLOCK"), epilogue.index("f.leaveDirect()"))

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: general lane dispatch only.
        src = _apply_src()
        for marker in (
            "private static Info directGuard(",
            "private static int directReturn(",
            "private static int tryDirectVoid(",
            "static int tryDirectWord(",
            "public static int applyVoid(",
            "private static int enterOrDrainVoid(",
            "private static int faultNonFunctionVoid(",
            "private static Pap combineDrained2(",
            "private static Pap foldDrained(",
        ):
            body = _method_body(src, marker)
            for token in (
                "benchmark",
                "Benchmark",
                "BENCH",
                "bytestring-builder",
                "nofib",
                "Nofib",
            ):
                with self.subTest(entry=marker, token=token):
                    self.assertNotIn(token, body, marker + "/" + token)

    def test_no_new_flags_or_env_reads(self) -> None:
        # The touched regions add no configuration surface.
        src = _apply_src()
        for marker in (
            "private static Info directGuard(",
            "private static int directReturn(",
            "private static int tryDirectVoid(",
            "static int tryDirectWord(",
            "public static int applyVoid(",
            "private static int enterOrDrainVoid(",
            "private static int faultNonFunctionVoid(",
            "private static Pap combineDrained2(",
        ):
            body = _method_body(src, marker)
            for token in ("System.getProperty", "System.getenv", "getenv("):
                with self.subTest(entry=marker, token=token):
                    self.assertNotIn(token, body, marker + "/" + token)

    def test_no_varhandle_ordering_change(self) -> None:
        # INV-RTS-004: the fiber-local depth grant runs at the same
        # program point, once per probe; no VarHandle ordering involved.
        src = _apply_src()
        for marker in (
            "private static Info directGuard(",
            "private static int directReturn(",
            "private static int tryDirectVoid(",
            "private static int enterOrDrainVoid(",
            "private static Pap combineDrained2(",
            "private static Pap foldDrained(",
        ):
            with self.subTest(entry=marker):
                self.assertNotIn("VarHandle", _method_body(src, marker), marker)
        guard = _method_body(src, "private static Info directGuard(")
        # The grant gate is last: after it only its own decline and the
        # success return remain.
        grant_tail = guard[guard.index("f.tryEnterApplyDirect()") :]
        self.assertEqual(grant_tail.count("return null"), 1)
        self.assertIn("return fun;", grant_tail)

    def test_pinned_neighbors_untouched(self) -> None:
        for path, marker in PINNED_METHODS:
            with self.subTest(pin=path + ":" + marker):
                self.assertIn(marker, _read(path), marker)


class Slice28ApplyOracle(unittest.TestCase):
    """Positive (+): the shared tails answer exactly like the inline arms."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()
        cls.tst = _built_rts_test()

    def _require_dirs(self) -> tuple[Path, Path]:
        if self.rts is None or self.tst is None:
            self.skipTest(
                "live oracle needs built RTS classes "
                "(.build/jvm/rts + .build/jvm/rts-test); "
                "static legs above still ran"
            )
        assert self.rts is not None and self.tst is not None
        return (self.rts, self.tst)

    def _run_driver(
        self, src: str, cls_name: str, args: list[str], fast: bool
    ) -> subprocess.CompletedProcess[str]:
        rts, _ = self._require_dirs()
        javac = _java_bin("javac")
        java = _java_bin("java")
        if javac is None or java is None:
            self.skipTest("live oracle needs javac+java from the pinned JDK")
        assert javac is not None and java is not None
        with tempfile.TemporaryDirectory(prefix="w43-slice28-oracle-") as tmp:
            src_path = Path(tmp) / "ghcjvm" / "rts" / (cls_name + ".java")
            src_path.parent.mkdir(parents=True)
            src_path.write_text(src, encoding="utf-8")
            comp = subprocess.run(
                [str(javac), "-nowarn", "-cp", str(rts), "-d", tmp, str(src_path)],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(comp.returncode, 0, comp.stderr)
            cmd = [str(java), "-Xverify:all"]
            if fast:
                cmd.append("-Dghcjvm.fastRuntime=true")
            cmd += ["-cp", str(rts) + os.pathsep + str(tmp),
                    "ghcjvm.rts." + cls_name, *args]
            return subprocess.run(cmd, capture_output=True, text=True, timeout=300)

    def _driver_out(self, fast: bool = False) -> subprocess.CompletedProcess[str]:
        return self._run_driver(DRIVER_SRC, "Slice28ApplyDriver", [], fast)

    def test_transcript_matches_model(self) -> None:
        # Every shared tail answers exactly through the public entries:
        # the opaque-pap word kernel, saturated void applies on both
        # target kinds, the undersaturated void drain, the k=1..4
        # combine-vs-sequential equivalence, the guard declines, the
        # lane-family helpers, and the fault legs.
        proc = self._driver_out()
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertNotIn("FAIL", proc.stdout)
        self.assertIn(KERNEL_TOTAL, proc.stdout)
        for line in DRIVER_OK_LINES:
            with self.subTest(line=line):
                self.assertIn(line, proc.stdout, line)

    def test_seed_scripts_deterministic(self) -> None:
        # The driver runs twice with byte-identical transcripts.
        first = self._driver_out()
        second = self._driver_out()
        self.assertEqual(first.returncode, 0, first.stdout + first.stderr)
        self.assertEqual(second.returncode, 0, second.stdout + second.stderr)
        self.assertEqual(first.stdout, second.stdout)

    def test_kernel_matches_ghc_oracle(self) -> None:
        # Live parity: the fixed opaque-pap word kernel prints the exact
        # total the native GHC 9.14 oracle prints for the same sum.
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest(
                "needs the native GHC 9.14 oracle "
                "(*-ghc-jvm-native-oracle-9.14/bin/ghc)"
            )
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="wo-w43-slice28-ghc-") as work:
            src = Path(work) / "Oracle.hs"
            binary = Path(work) / "oracle"
            src.write_text(GHC_SRC, encoding="utf-8")
            proc = subprocess.run(
                [str(ghc), "-O2", "-o", str(binary), str(src)],
                capture_output=True,
                text=True,
                timeout=300,
            )
            if proc.returncode != 0:
                raise AssertionError(f"GHC oracle build failed:\n{proc.stderr}")
            proc = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120
            )
            if proc.returncode != 0:
                raise AssertionError(
                    f"GHC oracle failed rc={proc.returncode}\n{proc.stderr}"
                )
            ghc_total = proc.stdout.strip()
        jvm = self._driver_out()
        self.assertEqual(jvm.returncode, 0, jvm.stdout + jvm.stderr)
        self.assertIn(
            "K-WORD-TOTAL " + ghc_total,
            jvm.stdout,
            f"JVM kernel diverges from GHC 9.14 oracle:\n"
            f"jvm={jvm.stdout!r}\nghc={ghc_total!r}",
        )
        jvm_fast = self._driver_out(fast=True)
        self.assertEqual(jvm_fast.returncode, 0, jvm_fast.stdout + jvm_fast.stderr)
        self.assertIn("K-WORD-TOTAL " + ghc_total, jvm_fast.stdout)

    def test_fast_runtime_agrees(self) -> None:
        # fastRuntime keeps the same answers (the driver transcript is
        # mode-independent); Loader verification stays on in both modes.
        default = self._driver_out(fast=False)
        fast = self._driver_out(fast=True)
        self.assertEqual(default.returncode, 0, default.stdout + default.stderr)
        self.assertEqual(fast.returncode, 0, fast.stdout + fast.stderr)
        self.assertEqual(fast.stdout, default.stdout)

    def test_existing_apply_checks_green(self) -> None:
        rts, tst = self._require_dirs()
        # The saturation/direct-entry corpus around the touched paths:
        # saturation fast paths, direct-force budgets (BLOCK/grant
        # discipline), direct+combinator clones, and the Pap apply legs.
        for main, fast in (
            ("ghcjvm.rts.Wave42PapSaturationFastpathCheck", False),
            ("ghcjvm.rts.Wave42PapSaturationFastpathCheck", True),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", True),
            ("ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck", False),
            ("ghcjvm.rts.Wave10PapApplyCheck", False),
            ("ghcjvm.rts.Wave9ApplyCheck", False),
        ):
            with self.subTest(main=main, fast=fast):
                java = _java_bin("java") or Path("java")
                cmd = [str(java), "-Xverify:all"]
                if fast:
                    cmd.append("-Dghcjvm.fastRuntime=true")
                cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
                proc = subprocess.run(
                    cmd, capture_output=True, text=True, timeout=300
                )
                self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_javap_corroborates_sharing(self) -> None:
        dump = _javap_apply()
        if dump is None:
            self.skipTest("javap -c unavailable; source-shape legs above still ran")
        # Delegation: one guard call per probe, one epilogue call per
        # probe, two shared void-tail calls, one fold call in k=2.
        for probe, calls in (
            ("tryDirectVoid", ("directGuard", "directReturn")),
            ("tryDirectWord", ("directGuard", "directReturn")),
            ("tryDirectRef", ("directGuard", "directReturn")),
            ("tryDirectWW", ("directGuard", "directReturn")),
            ("tryDirectWR", ("directGuard", "directReturn")),
            ("tryDirectRW", ("directGuard", "directReturn")),
            ("tryDirectRR", ("directGuard", "directReturn")),
        ):
            section = _javap_section(dump, f"int {probe}(")
            self.assertIsNotNone(section, "no " + probe + " section in javap -c")
            assert section is not None
            for call in calls:
                with self.subTest(probe=probe, call=call):
                    self.assertEqual(section.count(call), 1, section)
        void_tail = _javap_section(dump, "int enterOrDrainVoid(")
        self.assertIsNotNone(void_tail, "no enterOrDrainVoid section in javap -c")
        assert void_tail is not None
        self.assertIn("tryDirectVoid", void_tail)
        hot = _javap_section(dump, "int applyVoid(")
        self.assertIsNotNone(hot, "no applyVoid section in javap -c")
        assert hot is not None
        self.assertEqual(hot.count("enterOrDrainVoid"), 2, hot)


class Slice28Negative(unittest.TestCase):
    """Negative (-): refusals stay fail-closed, metrics never guess."""

    def test_block_returns_without_leave(self) -> None:
        # A parked (BLOCK) direct call returns immediately: the park
        # already zeroed the depth, so unwinding must not leave it.
        body = _method_body(_apply_src(), "private static int directReturn(")
        self.assertLess(body.index("return Abi.BLOCK;"), body.index("f.leaveDirect();"))

    def test_fault_arms_carry_offending_class(self) -> None:
        # Void applied to a non-function (including null) faults
        # deterministically with the offending class name.
        body = _method_body(_apply_src(), "private static int faultNonFunctionVoid(")
        self.assertIn("target == null", body)
        self.assertIn("target.getClass().getName()", body)
        self.assertIn("f.fault(", body)

    def test_oversaturation_refuses(self) -> None:
        # Lane oversaturation throws instead of widening.
        src = _apply_src()
        for marker in (
            "static Object papExtendWW(",
            "static Object papExtendRR(",
        ):
            body = _method_body(src, marker)
            with self.subTest(entry=marker):
                self.assertIn("Pap extension oversaturates", body)

    def test_grant_pairs_on_every_covered_path(self) -> None:
        # The grant is taken last (after every decline) and released on
        # every non-park path; the park path returns without release.
        # Covered live: every driver leg pins directDepth == 0.
        guard = _method_body(
            _apply_src(),
            "private static Info directGuard(Fiber f, Pap pap, int addW, int addR) {",
        )
        grant_tail = guard[guard.index("f.tryEnterApplyDirect()") :]
        self.assertEqual(grant_tail.count("return null"), 1)
        self.assertIn("return fun;", grant_tail)
        epilogue = _method_body(_apply_src(), "private static int directReturn(")
        self.assertIn("f.leaveDirect();", epilogue)

    def test_truncated_bytes_refused(self) -> None:
        table_src = REPO_ROOT / ".build" / "jvm" / "rts" / "ghcjvm" / "rts"
        raw = (table_src / "Apply.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_bytes_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"\x00" * 64)

    def test_no_monitor_inline(self) -> None:
        # No locking machinery in the hot probes or the shared guard.
        src = _apply_src()
        for marker in (
            "private static Info directGuard(",
            "private static int tryDirectVoid(",
            "static int tryDirectWord(",
            "public static int applyVoid(",
            "private static Pap combineDrained2(",
        ):
            with self.subTest(entry=marker):
                self.assertNotIn("synchronized", _method_body(src, marker))


class Slice28RegressionBudget(unittest.TestCase):
    """Regression: the hot entries sit under C2 FreqInlineSize."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()

    def _require_rts(self) -> Path:
        if self.rts is None:
            self.skipTest(
                "regression legs need built RTS classes "
                "(.build/jvm/rts/ghcjvm/rts/Apply.class); "
                "static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _table(self) -> dict[str, int]:
        return _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "Apply.class").read_bytes()
        )

    def test_hot_under_freq_inline_size(self) -> None:
        # Pre-fix the four hot entries sat over the 325 B cliff
        # (tryDirectVoid 409, applyVoid 335, combineDrained2 444,
        # tryDirectWord 311, tryDirectRef 300); post-fix each is exact.
        table = self._table()
        for desc, pin, pre in HOT_BUDGETS:
            with self.subTest(desc=desc):
                self.assertIn(desc, table, desc + " lost")
                if pre is not None:
                    self.assertLess(
                        table[desc], pre, f"{desc}={table[desc]}B not improved"
                    )
                self.assertLessEqual(
                    table[desc],
                    FREQ_INLINE_SIZE,
                    f"{desc}={table[desc]}B over FreqInlineSize",
                )
                self.assertEqual(table[desc], pin, f"{desc} drifted")

    def test_helpers_present_and_inlinable(self) -> None:
        # The sharing removed no logic: one canonical guard, one
        # epilogue, one void tail, one fault lane, and both lane
        # families still exist (non-trivial, independently inlinable).
        table = self._table()
        for desc, pin in HELPER_BUDGETS:
            with self.subTest(desc=desc):
                self.assertIn(desc, table, desc + " lost")
                self.assertGreater(table[desc], 0, desc + " looks gutted")
                self.assertLessEqual(
                    table[desc], FREQ_INLINE_SIZE, f"{desc} over FreqInlineSize"
                )
                self.assertEqual(table[desc], pin, f"{desc} drifted")

    def test_shared_tails_present_but_cold(self) -> None:
        # foldDrained (now shared by k=2/3/4) and combineDrainedGeneral
        # (slice 27 pin) stay over the cliff by design: present,
        # non-trivial, never inlined.
        table = self._table()
        for desc, pin in SHARED_TAILS:
            with self.subTest(desc=desc):
                self.assertIn(desc, table, desc + " lost")
                self.assertGreater(
                    table[desc],
                    FREQ_INLINE_SIZE,
                    f"{desc} unexpectedly inline-sized",
                )
                self.assertEqual(table[desc], pin, f"{desc} drifted")

    def test_pre_fix_shapes_gone(self) -> None:
        # The monolithic arms are gone: no inline guard prefix in the
        # probes, no inline tail in applyVoid or combineDrained2, while
        # the gate order, arm order, fault text, and lane/rep
        # correspondence pins above stay intact.
        src = _apply_src()
        void_body = _method_body(src, "private static int tryDirectVoid(")
        self.assertNotIn("fun.invokeDirectW1(f, wordAt(pap, 0));", void_body)
        self.assertNotIn("fun.invokeDirectR1(f, refAt(pap, 0));", void_body)
        hot = _method_body(src, "public static int applyVoid(Fiber f, Object target) {")
        self.assertNotIn("tryDirectVoid(f, pap)", hot)
        self.assertNotIn("drainApply(", hot)
        self.assertNotIn("Pap.enterWithVoid(f, pap)", hot)
        k2 = _method_body(src, "private static Pap combineDrained2(")
        self.assertNotIn("int suffixMask", k2)
        self.assertNotIn("Pap.adopt(", k2)

    def test_absent_method_measures_absent(self) -> None:
        # Negative: a missing method measures absent, never a bogus zero.
        table = self._table()
        self.assertNotIn("tryDirectVoidX(Lghcjvm/rts/Fiber;)V", table)
        self.assertIsNone(table.get("tryDirectVoidX(Lghcjvm/rts/Fiber;)V"))


if __name__ == "__main__":
    unittest.main()


