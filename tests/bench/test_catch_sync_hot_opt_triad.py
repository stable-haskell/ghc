# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane catch-sync-hot-methods-opt (P0 JFR).

JFR ``exception-catch-unwind-sync`` (``hot-methods.csv``) shows the synchronous
``catch#`` dispatcher direct leg spending its samples in handler-``Pap``
materialization and the saturating-apply cascade: ``Pap.enterWithRef``,
``Pap.enterFromStack``, ``ApplyFrame.run``, ``Apply.applyRef``,
``Pap.installCaptures`` under ``Dispatcher.runInner``. The covered shapes
provably converge on the immediate scalar entry (the frame already carries the
captures in partitioned order and the entry's ``b<label>$direct`` worker
exists), so ``CatchFrame`` short-circuits exactly those shapes with a Pap-free
immediate transfer (``tryDirectLazyTransferNarrow`` / ``tryDirectLazyTransferWide``,
see Note [Pap-free sync catch transfer]): zero ``Pap``, zero ``ApplyFrame``,
zero trampoline hop. 100% general-purpose: identity-based ``Info`` +
slot-count geometry, zero benchmark, symbol, or constant special-casing
(INV-QUAL-006), preserving INV-STACK-001..005 (explicit-stack accounting, no
Java-stack-carried Haskell state beyond the bounded direct grant) and
INV-RTS-002 (throwTo delivery, masking, async-exception safety: masking,
delivery, and tag gates are untouched).

What changed (``jvm/rts/src/ghcjvm/rts/CatchFrame.java`` only, purely
additive vs the pre-change parent):

* ``tryDirectLazyTransferNarrow``: Pap-free immediate transfer for the
  ``unwindLazy`` direct leg over narrow ``0..2`` captures (``invokeDirectR1``
  / ``R2`` / ``R3`` with ``(captures..., exception)``).
* ``tryDirectLazyTransferWide``: same over the ``0..4``-reference /
  ``0..2``-word envelope for scalar-covered lane shapes
  (``(words, refs+1)`` in ``(0,1..3), (1,1..2), (2,1)``).
* Both run the exact ``directHandlerTransfer`` prefix (mask transition,
  register clearing, delivery clearing, one fuel unit) plus the bounded-nesting
  grant (the second fuel unit, matching the old ``tryDirectRef`` path unit for
  unit) and the exact ``Apply.directReturn`` epilogue (BLOCK short-circuit,
  ``leaveDirect``, bounced-handler poll skip). Any doubt (tag gates,
  closed drain gate, non-FUNCTION entry, unresolved/proxy entry without a
  compiled scalar worker, uncovered shape, refused grant) returns
  ``Integer.MIN_VALUE`` and the exact previous materialize + transfer path
  runs bit-for-bit unchanged.

INV-QUAL-007 triad mapping (all legs live in this module plus the probe):

* regression: the Note + ``See Note`` pins, the narrow/wide call sites ahead
  of ``materializeLazyPap`` / ``materializeLazyWidePap``, the gate/accounting
  tokens, the purely-additive proof vs the pre-change parent resolved by
  pickaxe (``git log --reverse --format=%P -S <marker>``, never bare HEAD),
  the five-file scope freeze, the no-benchmark-literal scan, the no-new-flag
  scan, and the bytecode proofs (fast methods allocate nothing; the unwind
  legs call the fast methods).
* positive (+): live probe -- the fast path engages end-to-end on N0/N1/N2
  narrow and V1/V2/V4 wide geometries (compiled-style handler with a real
  ``$direct`` worker: direct hit, register path untouched, captures +
  exception identity, exact fiber image, two fuel units, zero ``syncPapFallback``
  on wide); the exact previous install image is preserved on the fallback
  legs (narrow synthetic handler; wide V3 uncovered control still
  materializes exactly one Pap); slow-leg timing is reported.
* negative (-): direct calls with STM_RETRY / STACK_OVERFLOW / null tags,
  null or non-FUNCTION entries, out-of-range counts, uncovered shapes, closed
  drain gates (checking / delivering / drained-fuel fibers) all decline with
  ``Integer.MIN_VALUE`` and zero fiber mutation; the probe rejects CLI misuse.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
CATCH_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

MARKER = "Pap-free sync catch transfer"

# Files in the lane work order: only CatchFrame.java may change.
SCOPE_FILES = (
    "CatchFrame.java",
    "RaiseOps.java",
    "RaiseResume.java",
    "Dispatcher.java",
    "AsyncUnwind.java",
)

PROBE = r"""
// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Live probe for the catch-sync-hot-methods Pap-free transfer triad (embedded
 * in {@code test_catch_sync_hot_opt_triad.py}; compiled fresh against the
 * worktree RTS sources on every run, never committed as a Java file).
 *
 * <p>Drives the fuel-rich ``unwindLazy`` / ``unwindLazyWide`` direct legs
 * with compiled-style handlers (real scalar {@code $direct} workers, so the
 * Pap-free transfer engages) and synthetic handlers (no worker, so the exact
 * previous materialize + transfer path runs), plus direct adversarial calls
 * into the transfer guards.
 */
public final class CatchSyncHotOptProbe {
  private CatchSyncHotOptProbe() {}

  /** Synthetic handler: no {@code $direct} worker, always falls back. */
  public static final class SynthHandler extends Code {
    final Info self;

    SynthHandler(String name, int wordArgs, int refArgs) {
      self = Info.blockWithFormal(this, 1, Abi.FUNCTION, name, wordArgs, refArgs,
          wordArgs + refArgs, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Compiled-style handler: scalar {@code $direct} workers (labels 40..45). */
  public static final class DirectCode extends Code {
    final Info self;
    int directHits;
    int registerRuns;
    long seenW0;
    long seenW1;
    Object seenR0;
    Object seenR1;
    Object seenR2;

    DirectCode(String name, int label, int wordArgs, int refArgs) {
      self = Info.blockWithFormal(this, label, Abi.FUNCTION, name, wordArgs, refArgs,
          wordArgs + refArgs, 0, 0);
    }

    private int note(long w0, long w1, Object r0, Object r1, Object r2) {
      directHits++;
      seenW0 = w0;
      seenW1 = w1;
      seenR0 = r0;
      seenR1 = r1;
      seenR2 = r2;
      return Abi.CONTINUE;
    }

    public int b40$direct(Fiber f, Object r0) {
      return note(0L, 0L, r0, null, null);
    }

    public int b41$direct(Fiber f, Object r0, Object r1) {
      return note(0L, 0L, r0, r1, null);
    }

    public int b42$direct(Fiber f, Object r0, Object r1, Object r2) {
      return note(0L, 0L, r0, r1, r2);
    }

    public int b43$direct(Fiber f, Object r0, Object r1) {
      return note(0L, 0L, r0, r1, null);
    }

    public int b44$direct(Fiber f, long w0, Object r0) {
      return note(w0, 0L, r0, null, null);
    }

    public int b45$direct(Fiber f, long w0, Object r0, Object r1) {
      return note(w0, 0L, r0, r1, null);
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      if (label == 40) {
        return b40$direct(f, r0);
      }
      return super.runDirectR1(label, f, r0);
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 41) {
        return b41$direct(f, r0, r1);
      }
      if (label == 43) {
        return b43$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int runDirectR3(int label, Fiber f, Object r0, Object r1, Object r2) {
      if (label == 42) {
        return b42$direct(f, r0, r1, r2);
      }
      return super.runDirectR3(label, f, r0, r1, r2);
    }

    @Override
    public int runDirectW1R1(int label, Fiber f, long w0, Object r0) {
      if (label == 44) {
        return b44$direct(f, w0, r0);
      }
      return super.runDirectW1R1(label, f, w0, r0);
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w0, Object r0, Object r1) {
      if (label == 45) {
        return b45$direct(f, w0, r0, r1);
      }
      return super.runDirectW1R2(label, f, w0, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      registerRuns++;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Pop extends Code {
    final Info self;

    Pop(String name) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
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

  private static void fail(String why) {
    System.out.println("FAIL " + why);
    System.exit(1);
  }

  private static void check(boolean ok, String detail) {
    if (!ok) {
      fail(detail);
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  private static long counterOf(String key) {
    String json = RtsCounters.reportJson();
    String needle = "\"" + key + "\":";
    int at = json.indexOf(needle);
    if (at < 0) {
      throw new AssertionError("missing counter " + key + " in " + json);
    }
    int s = at + needle.length();
    int e = s;
    while (e < json.length() && Character.isDigit(json.charAt(e))) {
      e++;
    }
    return Long.parseLong(json.substring(s, e));
  }

  private static boolean pushNarrow(Fiber f, Info entry, Object c0, Object c1,
      int freeCount, int mask, Info pop) {
    int savedMask = (mask & 0xFF) | (freeCount << 8);
    return CatchFrame.pushCompiledLazy2WithPop(f, entry, c0, c1, savedMask, pop);
  }

  private static boolean pushWide(Fiber f, int refs, int words, int laneMask,
      Object[] caps, long[] wordLanes, Info entry, Info pop) {
    int packed = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (refs << 8) | (words << 16)
        | ((laneMask & 0x3F) << 24);
    Object c0 = refs >= 1 ? caps[0] : null;
    Object c1 = refs >= 2 ? caps[1] : null;
    Object c2 = refs >= 3 ? caps[2] : null;
    Object c3 = refs >= 4 ? caps[3] : null;
    long w0 = words >= 1 ? wordLanes[0] : 0L;
    long w1 = words >= 2 ? wordLanes[1] : 0L;
    return CatchFrame.pushCompiledLazyWideWithPop(f, entry, c0, c1, c2, c3, w0, w1,
        packed, pop);
  }

  /** Fast narrow leg: compiled-style handler, fuel-rich, USER raise. */
  private static void fastNarrowLeg(int fc, boolean unmasked) {
    int mask = unmasked ? Abi.UNMASKED : Abi.MASKED_INTERRUPTIBLE;
    Fiber f = fiber();
    f.mask = mask;
    DirectCode h = new DirectCode("probe-fast-n" + fc, 40 + fc, 0, fc + 1);
    Pop pop = new Pop("probe-fast-npop" + fc);
    Object c0 = fc >= 1 ? new Object() : null;
    Object c1 = fc >= 2 ? new Object() : null;
    Object payload = new Object();
    check(pushNarrow(f, h.self, c0, c1, fc, mask, pop.self), "push refused");
    // Raise-time dispatcher parity: consume the pop-catch return point first.
    f.popR();
    long fuel0 = f.fuel;
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyFrame().code.unwind(f);
    check(st == Abi.CONTINUE, "status=" + st + " fault=" + f.faultMessage());
    check(h.directHits == 1, "directHits=" + h.directHits);
    check(h.registerRuns == 0, "registerRuns=" + h.registerRuns);
    if (fc >= 1) {
      check(h.seenR0 == c0, "capture lane moved");
    }
    if (fc >= 2) {
      check(h.seenR1 == c1, "capture lane moved");
    }
    Object seenExc = fc == 0 ? h.seenR0 : (fc == 1 ? h.seenR1 : h.seenR2);
    check(seenExc == payload, "exception lane moved");
    check(f.raised == null, "raised not cleared");
    check(!f.deliveringAsync, "delivery not cleared");
    check(f.r[0] == null && f.r[1] == null, "registers not cleared");
    check(f.next == null, "next touched");
    check(f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check(f.fuel == fuel0 - 2, "fuel moved by " + (fuel0 - f.fuel));
    System.out.println("metric fast-narrow-st=" + st);
    System.out.println("metric fast-narrow-fuel-delta=" + (fuel0 - f.fuel));
    System.out.println("metric fast-narrow-direct-hits=" + h.directHits);
    System.out.println("ok probe-fast-narrow-" + fc + (unmasked ? "-unmasked" : ""));
  }

  private record Geom(String name, int refs, int words, int mask, int label) {}

  private static Geom geom(String name) {
    return switch (name) {
      case "V1" -> new Geom("V1", 1, 0, 0b1, 43);
      case "V2" -> new Geom("V2", 0, 1, 0b0, 44);
      case "V4" -> new Geom("V4", 1, 1, 0b10, 45);
      case "V3" -> new Geom("V3", 2, 2, 0b0011, -1);
      default -> null;
    };
  }

  /** Fast wide leg: compiled-style handler on a scalar-covered geometry. */
  private static void fastWideLeg(Geom g) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    DirectCode h = new DirectCode("probe-fast-" + g.name().toLowerCase(), g.label(),
        g.words(), g.refs() + 1);
    Pop pop = new Pop("probe-fast-pop-" + g.name().toLowerCase());
    Object[] caps = new Object[] {new Object(), new Object()};
    long[] wordLanes = new long[] {0x1111111111111111L, 0x2222222222222222L};
    Object payload = new Object();
    check(pushWide(f, g.refs(), g.words(), g.mask(), caps, wordLanes, h.self, pop.self),
        "push refused admissible " + g.name());
    // Raise-time dispatcher parity: consume the pop-catch return point first.
    f.popR();
    long fuel0 = f.fuel;
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    long dPap = counterOf("syncPapFallback") - p0;
    check(st == Abi.CONTINUE, "status=" + st + " fault=" + f.faultMessage());
    check(h.directHits == 1, "directHits=" + h.directHits);
    check(h.registerRuns == 0, "registerRuns=" + h.registerRuns);
    if (g.words() >= 1) {
      check(h.seenW0 == wordLanes[0], "word lane moved");
    }
    if (g.refs() >= 1) {
      check(h.seenR0 == caps[0], "capture lane moved");
    }
    Object seenExc = g.name().equals("V2") ? h.seenR0 : h.seenR1;
    check(seenExc == payload, "exception lane moved");
    check(f.raised == null, "raised not cleared");
    check(!f.deliveringAsync, "delivery not cleared");
    check(f.r[0] == null && f.r[1] == null, "registers not cleared");
    check(f.next == null, "next touched");
    check(f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check(f.fuel == fuel0 - 2, "fuel moved by " + (fuel0 - f.fuel));
    check(dPap == 0, "wide fast path materialized a Pap, dPap=" + dPap);
    System.out.println("metric fast-wide-st=" + st);
    System.out.println("metric fast-wide-fuel-delta=" + (fuel0 - f.fuel));
    System.out.println("metric fast-wide-pap-delta=" + dPap);
    System.out.println("ok probe-fast-wide-" + g.name());
  }

  /** Fallback narrow leg: synthetic handler keeps the exact previous image. */
  private static void fallbackNarrowLeg(int fc) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    SynthHandler h = new SynthHandler("probe-fb-n" + fc, 0, fc + 1);
    Pop pop = new Pop("probe-fb-npop" + fc);
    Object c0 = fc >= 1 ? new Object() : null;
    Object c1 = fc >= 2 ? new Object() : null;
    Object payload = new Object();
    check(pushNarrow(f, h.self, c0, c1, fc, Abi.MASKED_INTERRUPTIBLE, pop.self),
        "push refused");
    f.popR();
    long fuel0 = f.fuel;
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyFrame().code.unwind(f);
    check(st == Abi.CONTINUE, "status=" + st + " fault=" + f.faultMessage());
    check(f.next == h.self, "next is not the handler entry");
    if (fc >= 1) {
      check(f.r[0] == c0, "capture lane moved");
    }
    if (fc >= 2) {
      check(f.r[1] == c1, "capture lane moved");
    }
    check(f.r[fc] == payload, "exception lane mismatch");
    check(f.raised == null, "raised not cleared");
    check(f.fuel == fuel0 - 2, "fuel moved by " + (fuel0 - f.fuel));
    System.out.println("metric fallback-narrow-st=" + st);
    System.out.println("metric fallback-narrow-fuel-delta=" + (fuel0 - f.fuel));
    System.out.println("metric fallback-narrow-next-ok=1");
    System.out.println("ok probe-fallback-narrow-" + fc);
  }

  /** Fallback wide control: uncovered V3 still materializes exactly one Pap. */
  private static void fallbackWideLeg() {
    Geom g = geom("V3");
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    SynthHandler h = new SynthHandler("probe-fb-v3", 0, 6);
    Pop pop = new Pop("probe-fb-v3pop");
    Object[] caps = new Object[] {new Object(), new Object()};
    long[] wordLanes = new long[] {0x3333333333333333L, 0x4444444444444444L};
    Object payload = new Object();
    check(pushWide(f, g.refs(), g.words(), g.mask(), caps, wordLanes, h.self, pop.self),
        "push refused V3");
    f.popR();
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    long dPap = counterOf("syncPapFallback") - p0;
    check(st == Abi.CONTINUE, "status=" + st + " fault=" + f.faultMessage());
    // The exact previous direct-leg image (enterWithRef contract): captured
    // lanes partitioned, exception at r[refCount], next = the handler entry.
    check(f.next == h.self, "next is not the handler entry");
    check(f.r[0] == caps[0] && f.r[1] == caps[1], "capture lanes moved");
    check(f.r[2] == payload, "exception lane mismatch");
    check(f.w[0] == wordLanes[0] && f.w[1] == wordLanes[1], "word lanes moved");
    check(dPap == 1, "uncovered V3 pap delta=" + dPap);
    System.out.println("metric fallback-wide-st=" + st);
    System.out.println("metric fallback-wide-pap-delta=" + dPap);
    System.out.println("metric fallback-wide-lanes-ok=1");
    System.out.println("ok probe-fallback-wide-V3");
  }

  /** Decline legs: synthetic handlers refuse the transfer without mutation. */
  private static void declineNarrowLeg(int fc) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    SynthHandler h = new SynthHandler("probe-decline-n" + fc, 0, fc + 1);
    Object c0 = fc >= 1 ? new Object() : null;
    Object c1 = fc >= 2 ? new Object() : null;
    Object payload = new Object();
    HsException raised = new HsException(HsException.USER, payload);
    long fuel0 = f.fuel;
    int depth0 = f.directDepth;
    int mask0 = f.mask;
    int refs0 = f.stackDepthRefs();
    int words0 = f.stackDepthWords();
    int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, c0, c1, fc, payload,
        raised, HsException.USER);
    check(st == Integer.MIN_VALUE, "synthetic handler engaged, st=" + st);
    check(f.fuel == fuel0 && f.directDepth == depth0 && f.mask == mask0
        && f.stackDepthRefs() == refs0 && f.stackDepthWords() == words0,
        "decline mutated the fiber");
    System.out.println("metric decline-narrow-st=" + st);
    System.out.println("ok probe-decline-narrow-" + fc);
  }

  private static void declineWideLeg(Geom g) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    SynthHandler h = new SynthHandler("probe-decline-" + g.name().toLowerCase(), g.words(),
        g.refs() + 1);
    Object[] caps = new Object[] {new Object(), new Object()};
    long[] wordLanes = new long[] {0x5555555555555555L, 0x6666666666666666L};
    Object payload = new Object();
    HsException raised = new HsException(HsException.USER, payload);
    Object c0 = g.refs() >= 1 ? caps[0] : null;
    Object c1 = g.refs() >= 2 ? caps[1] : null;
    long fuel0 = f.fuel;
    int depth0 = f.directDepth;
    int mask0 = f.mask;
    int refs0 = f.stackDepthRefs();
    int words0 = f.stackDepthWords();
    int st = CatchFrame.tryDirectLazyTransferWide(f, h.self, c0, c1, null, null,
        wordLanes[0], wordLanes[1], g.refs(), g.words(), g.mask(), payload, raised,
        HsException.USER);
    check(st == Integer.MIN_VALUE, "synthetic handler engaged, st=" + st);
    check(f.fuel == fuel0 && f.directDepth == depth0 && f.mask == mask0
        && f.stackDepthRefs() == refs0 && f.stackDepthWords() == words0,
        "decline mutated the fiber");
    System.out.println("metric decline-wide-st=" + st);
    System.out.println("ok probe-decline-wide-" + g.name());
  }

  /** Reports one adversarial direct-call verdict (status + fiber deltas). */
  private static void negCase(String name, int st, Fiber f, long fuel0, int depth0,
      int mask0, int refs0, int words0) {
    long dfuel = f.fuel - fuel0;
    System.out.println("metric neg-" + name + "-st=" + st);
    System.out.println("metric neg-" + name + "-fuel-delta=" + dfuel);
    System.out.println("metric neg-" + name + "-depth-delta=" + (f.directDepth - depth0));
    System.out.println("metric neg-" + name + "-mask-eq=" + (f.mask == mask0 ? 1 : 0));
    System.out.println("metric neg-" + name + "-refs-delta="
        + (f.stackDepthRefs() - refs0));
    System.out.println("metric neg-" + name + "-words-delta="
        + (f.stackDepthWords() - words0));
  }

  private static Fiber negFiber(boolean checking, boolean delivering, long fuel) {
    Fiber f = checking ? new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true) : fiber();
    if (checking) {
      f.pushInfo(Stop.frame(0, 0));
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.deliveringAsync = delivering;
    f.fuel = fuel;
    return f;
  }

  /** Negative narrow matrix: every guard declines without mutation. */
  private static void negNarrowLeg() {
    Object payload = new Object();
    // 1: STM_RETRY tag.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      SynthHandler h = new SynthHandler("probe-negn-retry", 0, 2);
      HsException raised = new HsException(HsException.STM_RETRY, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, new Object(), null, 1,
          payload, raised, HsException.STM_RETRY);
      negCase("narrow-retry", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "retry engaged");
    }
    // 2: STACK_OVERFLOW tag.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      SynthHandler h = new SynthHandler("probe-negn-overflow", 0, 2);
      HsException raised = new HsException(HsException.STACK_OVERFLOW, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, new Object(), null, 1,
          payload, raised, HsException.STACK_OVERFLOW);
      negCase("narrow-overflow", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "overflow engaged");
    }
    // 3: null raised.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      SynthHandler h = new SynthHandler("probe-negn-nullraised", 0, 1);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0, payload,
          null, null);
      negCase("narrow-nullraised", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "null raised engaged");
    }
    // 4: null handler entry.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, null, null, null, 0, payload,
          raised, HsException.USER);
      negCase("narrow-nullentry", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "null entry engaged");
    }
    // 5: non-FUNCTION entry.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      Pop pop = new Pop("probe-negn-popkind");
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, pop.self, null, null, 0,
          payload, raised, HsException.USER);
      negCase("narrow-badkind", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "bad kind engaged");
    }
    // 6: out-of-range free count.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      DirectCode h = new DirectCode("probe-negn-badcount", 42, 0, 3);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, new Object(),
          new Object(), 3, payload, raised, HsException.USER);
      negCase("narrow-badcount", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "bad count engaged");
    }
    // 7: checking fiber (drain gate closed).
    {
      Fiber f = negFiber(true, false, Abi.DEFAULT_FUEL);
      DirectCode h = new DirectCode("probe-negn-checking", 40, 0, 1);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0,
          payload, raised, HsException.USER);
      negCase("narrow-checking", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE, refs0,
          words0);
      check(st == Integer.MIN_VALUE, "checking engaged");
      check(f.fuel == fuel0, "checking leg moved fuel");
    }
    // 8: armed async delivery (drain gate closed).
    {
      Fiber f = negFiber(false, true, Abi.DEFAULT_FUEL);
      DirectCode h = new DirectCode("probe-negn-delivering", 40, 0, 1);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0,
          payload, raised, HsException.USER);
      negCase("narrow-delivering", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE, refs0,
          words0);
      check(st == Integer.MIN_VALUE, "delivering engaged");
      check(f.fuel == fuel0, "delivering leg moved fuel");
    }
    // 9: drained fuel (bounded-nesting grant refused, fuel already zero).
    {
      Fiber f = negFiber(false, false, 0L);
      DirectCode h = new DirectCode("probe-negn-drained", 40, 0, 1);
      HsException raised = new HsException(HsException.USER, payload);
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0,
          payload, raised, HsException.USER);
      negCase("narrow-drained", st, f, 0L, 0, Abi.MASKED_INTERRUPTIBLE, refs0,
          words0);
      check(st == Integer.MIN_VALUE, "drained engaged");
      check(f.fuel == 0L, "drained leg moved fuel");
    }
    System.out.println("ok probe-neg-narrow");
  }

  /** Negative wide matrix: every guard declines without mutation. */
  private static void negWideLeg() {
    Object payload = new Object();
    // 1: STACK_OVERFLOW tag on a covered geometry.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      DirectCode h = new DirectCode("probe-negw-overflow", 44, 1, 1);
      HsException raised = new HsException(HsException.STACK_OVERFLOW, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null,
          7L, 0L, 0, 1, 0b0, payload, raised, HsException.STACK_OVERFLOW);
      negCase("wide-overflow", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "overflow engaged");
    }
    // 2: null handler entry.
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferWide(f, null, null, null, null, null,
          0L, 0L, 1, 0, 0b1, payload, raised, HsException.USER);
      negCase("wide-nullentry", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "null entry engaged");
    }
    // 3: uncovered envelope-exceeding shape (4r+2w with all lanes set).
    {
      Fiber f = negFiber(false, false, Abi.DEFAULT_FUEL);
      DirectCode h = new DirectCode("probe-negw-uncovered", 45, 1, 2);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(),
          new Object(), null, null, 1L, 2L, 4, 2, 0b001111, payload, raised,
          HsException.USER);
      negCase("wide-uncovered", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE,
          refs0, words0);
      check(st == Integer.MIN_VALUE, "uncovered shape engaged");
    }
    // 4: checking fiber on a covered geometry.
    {
      Fiber f = negFiber(true, false, Abi.DEFAULT_FUEL);
      DirectCode h = new DirectCode("probe-negw-checking", 44, 1, 1);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null,
          7L, 0L, 0, 1, 0b0, payload, raised, HsException.USER);
      negCase("wide-checking", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE, refs0,
          words0);
      check(st == Integer.MIN_VALUE, "checking engaged");
      check(f.fuel == fuel0, "checking leg moved fuel");
    }
    // 5: delivering fiber on a covered geometry.
    {
      Fiber f = negFiber(false, true, Abi.DEFAULT_FUEL);
      DirectCode h = new DirectCode("probe-negw-delivering", 43, 0, 2);
      HsException raised = new HsException(HsException.USER, payload);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int st = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), null,
          null, null, 0L, 0L, 1, 0, 0b1, payload, raised, HsException.USER);
      negCase("wide-delivering", st, f, fuel0, 0, Abi.MASKED_INTERRUPTIBLE, refs0,
          words0);
      check(st == Integer.MIN_VALUE, "delivering engaged");
      check(f.fuel == fuel0, "delivering leg moved fuel");
    }
    System.out.println("ok probe-neg-wide");
  }

  /** Timing: push + fuel-rich unwind per op, min of 3 rounds (report only). */
  private static void timeNarrowLeg(int fc) {
    final int warmup = 15_000;
    final int rounds = 3;
    final int perRound = 20_000;
    DirectCode h = new DirectCode("probe-time-n" + fc, 40 + fc, 0, fc + 1);
    Pop pop = new Pop("probe-time-npop" + fc);
    Object c0 = fc >= 1 ? new Object() : null;
    Object c1 = fc >= 2 ? new Object() : null;
    Object payload = new Object();
    HsException raised = new HsException(HsException.USER, payload);
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Runnable op = () -> {
      check(pushNarrow(f, h.self, c0, c1, fc, Abi.MASKED_INTERRUPTIBLE, pop.self),
          "timed push refused");
      f.popR();
      f.raised = raised;
      int st = CatchFrame.compiledLazyFrame().code.unwind(f);
      if (st != Abi.CONTINUE) {
        fail("timed status=" + st);
      }
    };
    for (int i = 0; i < warmup; i++) {
      op.run();
    }
    long best = Long.MAX_VALUE;
    for (int r = 0; r < rounds; r++) {
      long start = System.nanoTime();
      for (int i = 0; i < perRound; i++) {
        op.run();
      }
      long elapsed = System.nanoTime() - start;
      if (elapsed < best) {
        best = elapsed;
      }
    }
    double perOp = (double) best / (double) perRound;
    System.out.println("metric time-narrow-ns-per-op-" + fc + "=" + perOp);
    System.out.println("ok probe-time-narrow-" + fc);
  }

  private static void timeWideLeg(Geom g) {
    final int warmup = 15_000;
    final int rounds = 3;
    final int perRound = 20_000;
    DirectCode h = new DirectCode("probe-time-" + g.name().toLowerCase(), g.label(),
        g.words(), g.refs() + 1);
    Pop pop = new Pop("probe-time-pop-" + g.name().toLowerCase());
    Object[] caps = new Object[] {new Object(), new Object()};
    long[] wordLanes = new long[] {0x7777777777777777L, 0x8888888888888888L};
    Object payload = new Object();
    HsException raised = new HsException(HsException.USER, payload);
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Runnable op = () -> {
      check(pushWide(f, g.refs(), g.words(), g.mask(), caps, wordLanes, h.self,
          pop.self), "timed push refused");
      f.popR();
      f.raised = raised;
      int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
      if (st != Abi.CONTINUE) {
        fail("timed status=" + st);
      }
    };
    for (int i = 0; i < warmup; i++) {
      op.run();
    }
    long p0 = counterOf("syncPapFallback");
    long best = Long.MAX_VALUE;
    int total = 0;
    for (int r = 0; r < rounds; r++) {
      long start = System.nanoTime();
      for (int i = 0; i < perRound; i++) {
        op.run();
      }
      long elapsed = System.nanoTime() - start;
      if (elapsed < best) {
        best = elapsed;
      }
      total += perRound;
    }
    double perOp = (double) best / (double) perRound;
    double papPerOp = (double) (counterOf("syncPapFallback") - p0) / (double) total;
    System.out.println("metric time-wide-ns-per-op-" + g.name() + "=" + perOp);
    System.out.println("metric time-wide-pap-per-op-" + g.name() + "=" + papPerOp);
    System.out.println("ok probe-time-wide-" + g.name());
  }

  public static void main(String[] args) {
    if (args.length < 1) {
      System.out.println("usage: CatchSyncHotOptProbe <leg> ...");
      System.exit(2);
    }
    switch (args[0]) {
      case "fast-narrow" -> {
        if (args.length < 2 || args.length > 3) {
          System.out.println("usage: fast-narrow <0|1|2> [unmasked]");
          System.exit(2);
        }
        fastNarrowLeg(Integer.parseInt(args[1]),
            args.length == 3 && args[2].equals("unmasked"));
      }
      case "fast-wide" -> {
        if (args.length != 2) {
          System.out.println("usage: fast-wide <V1|V2|V4>");
          System.exit(2);
        }
        Geom g = geom(args[1]);
        if (g == null || g.label() < 0) {
          System.out.println("unknown geom " + args[1]);
          System.exit(2);
        }
        fastWideLeg(g);
      }
      case "fallback-narrow" -> {
        if (args.length != 2) {
          System.out.println("usage: fallback-narrow <0|1|2>");
          System.exit(2);
        }
        fallbackNarrowLeg(Integer.parseInt(args[1]));
      }
      case "fallback-wide-v3" -> {
        if (args.length != 1) {
          System.out.println("usage: fallback-wide-v3");
          System.exit(2);
        }
        fallbackWideLeg();
      }
      case "decline-narrow" -> {
        if (args.length != 2) {
          System.out.println("usage: decline-narrow <0|1|2>");
          System.exit(2);
        }
        declineNarrowLeg(Integer.parseInt(args[1]));
      }
      case "decline-wide" -> {
        if (args.length != 2) {
          System.out.println("usage: decline-wide <V1|V2|V4>");
          System.exit(2);
        }
        Geom g = geom(args[1]);
        if (g == null || g.label() < 0) {
          System.out.println("unknown geom " + args[1]);
          System.exit(2);
        }
        declineWideLeg(g);
      }
      case "neg-narrow" -> {
        if (args.length != 1) {
          System.out.println("usage: neg-narrow");
          System.exit(2);
        }
        negNarrowLeg();
      }
      case "neg-wide" -> {
        if (args.length != 1) {
          System.out.println("usage: neg-wide");
          System.exit(2);
        }
        negWideLeg();
      }
      case "time-narrow" -> {
        if (args.length != 2) {
          System.out.println("usage: time-narrow <0|1|2>");
          System.exit(2);
        }
        timeNarrowLeg(Integer.parseInt(args[1]));
      }
      case "time-wide" -> {
        if (args.length != 2) {
          System.out.println("usage: time-wide <V1|V2|V4>");
          System.exit(2);
        }
        Geom g = geom(args[1]);
        if (g == null || g.label() < 0) {
          System.out.println("unknown geom " + args[1]);
          System.exit(2);
        }
        timeWideLeg(g);
      }
      default -> {
        System.out.println("unknown leg " + args[0]);
        System.exit(2);
      }
    }
  }
}
"""


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; CI has PATH)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _java_runs() -> bool:
    java = _resolve_tool("java")
    javac = _resolve_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_probe(tmp: Path) -> Path:
    """Strict-javac the embedded probe against the worktree RTS sources."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    probe_src = tmp / "CatchSyncHotOptProbe.java"
    probe_src.write_text(PROBE)
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC) + os.pathsep + str(RTS_TEST),
         str(probe_src)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, args: list[str]) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders", "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true",
           "-cp", str(classes), "ghcjvm.rts.CatchSyncHotOptProbe"]
    cmd += args
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float]:
    vals: dict[str, float] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S+)", line.strip())
        if m:
            vals[m.group(1)] = float(m.group(2).split("/")[0])
    return vals


def _method_region(src: str, start: str, end: str) -> str:
    i = src.index(start)
    j = src.index(end, i)
    return src[i:j]


def _pre_change_parent() -> str | None:
    """Oldest commit introducing MARKER, and its first parent (never HEAD)."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", "jvm/rts/src/ghcjvm/rts/CatchFrame.java"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        return None
    for line in (proc.stdout or "").splitlines():
        parents = line.strip().split()
        if parents:
            return parents[0]
    return None


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required")
        java = _resolve_tool("java")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        version = (proc.stderr or proc.stdout).strip().splitlines()[0]
        print("toolchain java: " + version[:200])
        self.assertIn("25", version, msg="expected JDK 25 series")
        self.assertTrue(CATCH_FRAME.is_file(), msg="missing CatchFrame.java")
        digest = hashlib.sha256(CATCH_FRAME.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("catchframe sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the Pap-free sync catch transfer sites are present."""

    def test_note_present_and_linked(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("Note [Pap-free sync catch transfer]", src)
        self.assertGreaterEqual(
            src.count("See Note [Pap-free sync catch transfer]"), 4,
            msg="Note must be linked from both transfers and both call sites")

    def test_call_sites_and_order(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("static int tryDirectLazyTransferNarrow(", src)
        self.assertIn("static int tryDirectLazyTransferWide(", src)
        narrow = _method_region(src, "private static int unwindLazy(Fiber f)",
                                "private static int unwindLazyWideRetryCold")
        self.assertIn("tryDirectLazyTransferNarrow(", narrow)
        self.assertIn("materializeLazyPap(", narrow,
                      msg="narrow fallback must keep materializing")
        self.assertIn("directHandlerTransfer(", narrow,
                      msg="narrow fallback must keep the direct transfer")
        self.assertLess(narrow.index("tryDirectLazyTransferNarrow("),
                        narrow.index("materializeLazyPap("),
                        msg="fast path must precede the Pap fallback")
        wide = _method_region(src, "private static int unwindLazyWide(Fiber f)",
                              "private static Object materializeLazyWidePap")
        self.assertIn("tryDirectLazyTransferWide(", wide)
        self.assertIn("materializeLazyWidePap(", wide,
                      msg="wide fallback must keep materializing")
        self.assertLess(wide.index("tryDirectLazyTransferWide("),
                        wide.index("materializeLazyWidePap("),
                        msg="fast path must precede the Pap fallback")

    def test_gate_and_accounting_tokens(self) -> None:
        src = CATCH_FRAME.read_text()
        narrow = _method_region(src, "static int tryDirectLazyTransferNarrow(",
                                "static int tryDirectLazyTransferWide(")
        wide = _method_region(src, "static int tryDirectLazyTransferWide(",
                              "Wave 29BA: builds the handler")
        for region, name in ((narrow, "narrow"), (wide, "wide")):
            for token in ("Apply.drainGateOpen", "resolvedImportTarget",
                          "directEntry()", "tryEnterApplyDirect()", "f.fuel--",
                          "leaveDirect()", "armBouncedHandlerPollSkip",
                          "Integer.MIN_VALUE", "STM_RETRY", "STACK_OVERFLOW"):
                self.assertIn(token, region, msg=f"{name} missing {token}")
            self.assertIn("pushMaskRestoreIfUnmasked", region,
                          msg=f"{name} must keep the mask prefix")
        self.assertIn("freeCount > 2", narrow)
        self.assertIn("refCount + wordCount == 0", wide)

    def test_additive_vs_pre_change_parent(self) -> None:
        parent = _pre_change_parent()
        if parent is None:
            self.skipTest("marker not yet in git history (change uncommitted)")
        proc = subprocess.run(["git", "cat-file", "-t", parent],
                              cwd=str(ROOT), capture_output=True, text=True,
                              timeout=60)
        self.assertEqual(proc.stdout.strip(), "commit",
                         msg=f"parent {parent} is not a commit")
        diff = subprocess.run(
            ["git", "diff", "-U0", parent, "--",
             "jvm/rts/src/ghcjvm/rts/CatchFrame.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(diff.returncode, 0, msg="git diff failed")
        removed = [ln for ln in (diff.stdout or "").splitlines()
                   if ln.startswith("-") and not ln.startswith("---")]
        self.assertEqual(removed, [],
                         msg=f"non-additive change vs {parent}: {removed[:5]}")
        print(f"additive vs pre-change parent {parent}")

    def test_scope_frozen(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        for line in touched:
            for name in SCOPE_FILES:
                if line.strip().endswith(name) and name != "CatchFrame.java":
                    self.fail(f"lane touched out-of-scope file: {line}")
        java_touched = [ln for ln in touched if ln.strip().endswith(".java")]
        self.assertLessEqual(len(java_touched), 1, msg=f"touched: {touched}")
        for line in java_touched:
            self.assertTrue(line.strip().endswith("CatchFrame.java"),
                            msg=f"unexpected RTS edit: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        src = CATCH_FRAME.read_text()
        src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
        code = "\n".join(
            line.split("//")[0] for line in src.splitlines()).lower()
        for token in ("nofib", "criterion", "benchmark suite",
                      "exception-catch-unwind", "bracket_nev", "modifymvar_nev",
                      "microbenchmark", "catch-sync", "hot-methods",
                      "directhandlertransfer-opt", "jfr-driven"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")

    def test_no_new_flags(self) -> None:
        src = CATCH_FRAME.read_text()
        for token in ("ghcjvm." + "catchSync", "ghcjvm." + "syncPapFree",
                      "ghcjvm." + "hotOpt", "wave-5b", "wave5b"):
            self.assertNotIn(token.lower(), src.lower(), msg=f"new flag: {token}")
        if FLAG_REGISTRY.is_file():
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("catch-sync", registry.lower())
            self.assertNotIn("pap-free", registry.lower())

    def test_bytecode_fast_methods_alloc_free(self) -> None:
        javap = _resolve_tool("javap")
        self.assertIsNotNone(javap, msg="javap is required")
        tmpdir = tempfile.TemporaryDirectory(prefix="catch-sync-hot-opt-")
        self.addCleanup(tmpdir.cleanup)
        classes = _build_probe(Path(tmpdir.name))
        proc = subprocess.run(
            [javap, "-c", "-p", "-cp", str(classes), "ghcjvm.rts.CatchFrame"],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, msg="javap CatchFrame")
        out = proc.stdout or ""
        found = 0
        for name in ("tryDirectLazyTransferNarrow(", "tryDirectLazyTransferWide("):
            # Definition site only (call sites read "Method <name>:...").
            m = re.search(r"^  static int " + re.escape(name) + r".*?(\n\n|\Z)",
                          out, re.DOTALL | re.MULTILINE)
            self.assertIsNotNone(m, msg=f"definition of {name} not found")
            assert m is not None
            found += 1
            self.assertIsNone(
                re.search(r": new\s+#\d+", m.group(0)),
                msg=f"CatchFrame {name} allocates")
        self.assertEqual(found, 2)
        print("bytecode: tryDirectLazyTransfer* allocate nothing")

    def test_bytecode_unwind_calls_fast(self) -> None:
        javap = _resolve_tool("javap")
        self.assertIsNotNone(javap, msg="javap is required")
        tmpdir = tempfile.TemporaryDirectory(prefix="catch-sync-hot-opt-")
        self.addCleanup(tmpdir.cleanup)
        classes = _build_probe(Path(tmpdir.name))
        proc = subprocess.run(
            [javap, "-c", "-p", "-cp", str(classes),
             "ghcjvm.rts.CatchFrame$Compiled"],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, msg="javap Compiled")
        out = proc.stdout or ""
        self.assertIn("tryDirectLazyTransferNarrow", out,
                      msg="unwindLazy must call the fast transfer")
        self.assertIn("tryDirectLazyTransferWide", out,
                      msg="unwindLazyWide must call the fast transfer")
        print("bytecode: unwind legs call the fast transfers")


class ProbeCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    outs: dict[str, subprocess.CompletedProcess] = {}

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="catch-sync-hot-opt-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_probe(Path(tmpdir.name))
        cls.classes = classes
        legs: list[list[str]] = []
        for fc in ("0", "1", "2"):
            legs.append(["fast-narrow", fc])
            legs.append(["fallback-narrow", fc])
            legs.append(["decline-narrow", fc])
            legs.append(["time-narrow", fc])
        legs.append(["fast-narrow", "1", "unmasked"])
        for geom in ("V1", "V2", "V4"):
            legs.append(["fast-wide", geom])
            legs.append(["decline-wide", geom])
            legs.append(["time-wide", geom])
        legs.append(["fallback-wide-v3"])
        legs.append(["neg-narrow"])
        legs.append(["neg-wide"])
        for leg in legs:
            proc = _run(classes, leg)
            key = "-".join(leg)
            assert proc.returncode == 0, (f"probe {key} failed:\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            cls.outs[key] = proc
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): the fast path engages; the fallback image is preserved."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_fast_narrow_engaged(self) -> None:
        for fc in ("0", "1", "2"):
            proc = ProbeCache.outs[f"fast-narrow-{fc}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-fast-narrow-{fc}", proc.stdout or "")
            self.assertEqual(vals.get("fast-narrow-st"), 0.0,
                             msg=f"N{fc} status")
            self.assertEqual(vals.get("fast-narrow-fuel-delta"), 2.0,
                             msg=f"N{fc} fuel")
            self.assertEqual(vals.get("fast-narrow-direct-hits"), 1.0,
                             msg=f"N{fc} engagement")
            print(f"N{fc}: fast transfer engaged, fuel -2")
        proc = ProbeCache.outs["fast-narrow-1-unmasked"]
        vals = _metrics(proc.stdout or "")
        self.assertIn("ok probe-fast-narrow-1-unmasked", proc.stdout or "")
        self.assertEqual(vals.get("fast-narrow-st"), 0.0)
        self.assertEqual(vals.get("fast-narrow-fuel-delta"), 2.0)
        print("N1-unmasked: mask transition + fast transfer, fuel -2")

    def test_fast_wide_zero_pap(self) -> None:
        for geom in ("V1", "V2", "V4"):
            proc = ProbeCache.outs[f"fast-wide-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-fast-wide-{geom}", proc.stdout or "")
            self.assertEqual(vals.get("fast-wide-st"), 0.0,
                             msg=f"{geom} status")
            self.assertEqual(vals.get("fast-wide-fuel-delta"), 2.0,
                             msg=f"{geom} fuel")
            self.assertEqual(vals.get("fast-wide-pap-delta"), 0.0,
                             msg=f"{geom} allocated on the fast leg")
        print("V1/V2/V4: fast transfer engaged with 0 Pap allocations")

    def test_fallback_narrow_preserved(self) -> None:
        for fc in ("0", "1", "2"):
            proc = ProbeCache.outs[f"fallback-narrow-{fc}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-fallback-narrow-{fc}", proc.stdout or "")
            self.assertEqual(vals.get("fallback-narrow-st"), 0.0,
                             msg=f"N{fc} fallback status")
            self.assertEqual(vals.get("fallback-narrow-fuel-delta"), 2.0,
                             msg=f"N{fc} fallback fuel")
            self.assertEqual(vals.get("fallback-narrow-next-ok"), 1.0,
                             msg=f"N{fc} fallback next")
        print("fallback narrow: previous install image preserved on N0/N1/N2")

    def test_fallback_wide_control(self) -> None:
        proc = ProbeCache.outs["fallback-wide-v3"]
        vals = _metrics(proc.stdout or "")
        self.assertIn("ok probe-fallback-wide-V3", proc.stdout or "")
        self.assertIn("metric fallback-wide-lanes-ok=1", proc.stdout or "",
                      msg="V3 must install the exact previous lane image")
        self.assertEqual(vals.get("fallback-wide-st"), 0.0)
        self.assertEqual(vals.get("fallback-wide-pap-delta"), 1.0,
                         msg="uncovered V3 must still materialize one Pap")
        print("fallback wide V3: Pap + trampoline install preserved")

    def test_timing_reported(self) -> None:
        for fc in ("0", "1", "2"):
            proc = ProbeCache.outs[f"time-narrow-{fc}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-time-narrow-{fc}", proc.stdout or "")
            ns = vals.get(f"time-narrow-ns-per-op-{fc}", 0.0)
            self.assertGreater(ns, 0.0, msg=f"N{fc} non-positive timing")
            print(f"N{fc}: fast leg {ns:.1f} ns/op")
        for geom in ("V1", "V2", "V4"):
            proc = ProbeCache.outs[f"time-wide-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-time-wide-{geom}", proc.stdout or "")
            ns = vals.get(f"time-wide-ns-per-op-{geom}", 0.0)
            self.assertGreater(ns, 0.0, msg=f"{geom} non-positive timing")
            self.assertEqual(vals.get(f"time-wide-pap-per-op-{geom}"), 0.0,
                             msg=f"{geom} Pap rate nonzero")
            print(f"{geom}: fast leg {ns:.1f} ns/op at 0.0 Pap/op")


class NegativeTests(unittest.TestCase):
    """Negative (-): every guard declines closed; misuse is refused."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_decline_no_mutation(self) -> None:
        for fc in ("0", "1", "2"):
            proc = ProbeCache.outs[f"decline-narrow-{fc}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-decline-narrow-{fc}", proc.stdout or "")
            self.assertEqual(vals.get("decline-narrow-st"),
                             float(-2**31), msg=f"N{fc} decline")
        for geom in ("V1", "V2", "V4"):
            proc = ProbeCache.outs[f"decline-wide-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-decline-wide-{geom}", proc.stdout or "")
            self.assertEqual(vals.get("decline-wide-st"),
                             float(-2**31), msg=f"{geom} decline")
        print("decline: synthetic handlers refuse without fiber mutation")

    def test_neg_gates_refuse(self) -> None:
        for leg, cases in (("neg-narrow",
                            ("narrow-retry", "narrow-overflow",
                             "narrow-nullraised", "narrow-nullentry",
                             "narrow-badkind", "narrow-badcount",
                             "narrow-checking", "narrow-delivering",
                             "narrow-drained")),
                           ("neg-wide",
                            ("wide-overflow", "wide-nullentry",
                             "wide-uncovered", "wide-checking",
                             "wide-delivering"))):
            proc = ProbeCache.outs[leg]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-{leg}", proc.stdout or "")
            for case in cases:
                self.assertEqual(vals.get(f"neg-{case}-st"), float(-2**31),
                                 msg=f"{case} engaged")
                self.assertEqual(vals.get(f"neg-{case}-fuel-delta"), 0.0,
                                 msg=f"{case} moved fuel")
                self.assertEqual(vals.get(f"neg-{case}-depth-delta"), 0.0,
                                 msg=f"{case} moved depth")
                self.assertEqual(vals.get(f"neg-{case}-refs-delta"), 0.0,
                                 msg=f"{case} moved refs")
                self.assertEqual(vals.get(f"neg-{case}-words-delta"), 0.0,
                                 msg=f"{case} moved words")
                self.assertEqual(vals.get(f"neg-{case}-mask-eq"), 1.0,
                                 msg=f"{case} moved mask")
        print("neg: 14 adversarial guards decline with zero fiber mutation")

    def test_probe_rejects_misuse(self) -> None:
        assert ProbeCache.classes is not None
        for argv in (["bogus"], ["fast-narrow"], ["fast-narrow", "9"],
                     ["fast-wide", "V9"], ["fast-wide", "V3"],
                     ["fallback-narrow"], ["decline-wide", "V3"],
                     ["time-narrow", "0", "extra"], ["neg-narrow", "x"],
                     ["fallback-wide-v3", "x"]):
            proc = _run(ProbeCache.classes, argv)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"probe accepted {argv}")


if __name__ == "__main__":
    unittest.main()

