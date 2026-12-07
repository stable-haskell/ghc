# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the BCO interpreter hardening slice (w192-01).

``ghci/should_run``, ``bytecode/should_run``, and TH/BCO execution lower
``newBCO#``/``mkApUpd0#`` through ``BcoFamily`` and run the two-op carrier
(``Bco``/``BcoOps``). The w186 slice already refused null operands and
recheck-then-read races; this slice closes the remaining audit gaps:

* ``Bco``: a synthesized negative ``Int#`` arity (ghci/TH can hand-build one)
  fell into the generic ``arity N (need arity 0)`` refusal. It now fails
  closed with a naming ``negative arity`` diagnostic, ahead of the generic
  nonzero arm, so ``bytecode/should_run`` logs attribute the shape.
* ``BcoOps``: the ``newBCO#`` entry names a negative arity early, in the
  same gate order as ``Bco.dialectRefusal`` (arity before bitmap), instead
  of reporting a downstream bitmap/shape refusal for an arity fault.
* ``BcoFamily``: a hand-built lane carrying ``Local(-1, ...)`` passed the
  ref/word lane gates and died later as a raw classfile
  ``IllegalArgumentException``/``NullPointerException`` (or a ``VerifyError``
  at load). Resolved slots are now range-checked: a negative slot fails
  closed with a naming ``Codegen.Failure`` per lane.

JMM/thread safety is unchanged and re-pinned: the carrier keeps final-field
safe publication with a privately cloned bitmap (fresh copy per
``bitmap()``), the aliased instr/literal/ptr arrays stay mutable by GHC
aliasing semantics with live-shape rechecks at every entry, and the shared
``AP0_INFO``/``Ap0`` code objects publish through class initialization.

Triad map (INV-QUAL-007):

* regression: the exact failing-first reproducers -- negative arity through
  the constructor and ``newBCO#`` now names ``negative arity`` (before the
  fix both reported the generic arity refusal with no ``negative``
  attribution), and a negative local slot on every ``newBCO#`` lane and the
  ``mkApUpd0#`` lane now refuses with ``has a negative local slot`` (before
  the fix each escaped past the lane gates to a raw ``NullPointerException``);
* positive (``+``): valid shapes still run end to end (``newBCO#``
  ``RETURN`` with aliasing/bitmap-copy contracts intact, ``mkApUpd0#``
  wraps, the ``Ap0`` link ``ENTER``s the pushed closure, ``select0`` reads
  back, ``ap0Info`` identity is stable) and the maintained BCO checks stay
  green (``BcoCheck``/``BcoFamilyCheck``/``PerfRtsBco*`` floors intact);
* negative (``-``): corrupt shapes still refuse fail-closed -- bad instr
  lengths/bytes, non-empty literals, ptr-table length/arity drift, null
  ``ptrs[0]``, out-of-range bitmap lengths/words, wrong-type and null
  ``newBCO#`` operands, non-BCO and drifted ``mkApUpd0#``/``Ap0`` inputs,
  and wrong-arity/wrong-lane handler inputs.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003) and no
test name is special-cased (INV-QUAL-006). The probes are generated into a
temp dir at test time (the owned-paths rule forbids adding JVM test
sources), compiled with the repo's strict ``-Xlint:all -Werror`` flags, and
run with the pinned Temurin ``java``. No Haskell is compiled, so no
OpenSSL/libcrypto linkage is needed on any platform.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BCO_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
              / "compiler" / "BcoFamily.java")
BCO_OPS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "BcoOps.java"
BCO = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Bco.java"

# Fix markers the pre-change tree lacks: one entry per owned file.
FAMILY_MARKERS = (
    "failBcoSlot",
    "has a negative local slot",
    "checkedSlot",
)
OPS_MARKERS = (
    "refuseNegativeArity",
    "with negative arity",
    "same gate order as Bco.dialectRefusal",
)
BCO_MARKERS = (
    "refuseNegativeArity",
    "negative arity",
    "must not synthesize a negative BCO arity",
)

# Floor of passing legs per maintained check (post-fix counts; growth ok).
CHECK_FLOORS = {
    "ghcjvm.rts.BcoCheck": ("bco-cases ", 385),
    "ghcjvm.compiler.BcoFamilyCheck": ("bco-emit-checks ", 43),
    "ghcjvm.rts.PerfRtsBcoBoundB3Check": ("perf-rts-bco-bound-b3-triad (", 153),
    "ghcjvm.rts.PerfRtsBcoCstrB3Check": ("perf-rts-bco-cstr-b3-triad (", 138),
    "ghcjvm.rts.PerfBcoDecodeB3Check": ("perf-bco-decode-b3-triad (", 121),
}

RTS_PROBE = r"""// W192 BCO interpreter hardening probe (generated at test time, not a repo file).
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Fresh-JVM legs for the w192 BCO interpreter shapes. */
public final class W192BcoProbe {
  private W192BcoProbe() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w192-bco: " + name);
    } else {
      System.out.println("FAIL w192-bco: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  private static ByteArray instrs(int... bytes) {
    ByteArray b = new ByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      b.writeInt8(i, (byte) bytes[i]);
    }
    return b;
  }

  private static ByteArray goodInstrs() {
    return instrs(11, 0, 0, 0, 58, 0);
  }

  private static HsArray ptrs(Object... vs) {
    HsArray h = new HsArray(vs.length);
    for (int i = 0; i < vs.length; i++) {
      h.write(i, vs[i]);
    }
    return h;
  }

  private static Fiber fiber() {
    return new Fiber(1L << 16, 64_000_000, false);
  }

  private interface Leg {
    void run();
  }

  private static String iaeOf(Leg r) {
    try {
      r.run();
      return "no-throw";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private static String iseOf(Leg r) {
    try {
      r.run();
      return "no-throw";
    } catch (IllegalStateException expected) {
      return "ISE:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private static Bco validBco(Object ptr) {
    return new Bco(goodInstrs(), new ByteArray(0), ptrs(ptr), 0L, new long[] {0L});
  }

  private static void regressionBattery() {
    String v;
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), -1L,
        new long[] {0L}));
    check(v.contains("negative arity"), "regression ctor negative arity names it", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), Long.MIN_VALUE,
        new long[] {0L}));
    check(v.contains("negative arity"), "regression ctor min arity names it", v);
    Fiber f = fiber();
    int st = BcoOps.newBCO(f, goodInstrs(), new ByteArray(0), ptrs("K"), -1L,
        new ByteArray(8));
    String fault = String.valueOf(f.faultMessage());
    check(st == Abi.FAULT && fault.contains("negative arity"),
        "regression newBCO negative arity names it",
        "status=" + st + " fault=" + fault);
  }

  private static void positiveBattery() {
    Fiber f = fiber();
    int st = BcoOps.newBCO(f, goodInstrs(), new ByteArray(0), ptrs("K"), 0L,
        new ByteArray(8));
    check(st == Abi.RETURN && f.r[0] instanceof Bco && f.faultMessage() == null,
        "positive newBCO returns BCO", "status=" + st + " fault=" + f.faultMessage());
    Bco admitted = (Bco) f.r[0];
    check(admitted.recheck() == null && admitted.arity() == 0L
        && admitted.bitmap()[0] == 0L,
        "positive admitted BCO keeps the dialect", admitted.recheck());
    long[] w = admitted.bitmap();
    w[0] = 42L;
    check(admitted.recheck() == null && admitted.bitmap()[0] == 0L,
        "positive bitmap copy isolates", admitted.recheck());
    Fiber g = fiber();
    g.r[1] = "junk";
    int st2 = BcoOps.newBCO(g, goodInstrs(), new ByteArray(0), ptrs("K"), 0L,
        new ByteArray(8));
    check(st2 == Abi.RETURN && g.r[1] == null, "positive newBCO clears stale refs",
        "status=" + st2 + " r1=" + g.r[1]);
    Fiber h = fiber();
    Bco b = validBco("K");
    int st3 = BcoOps.mkApUpd0(h, b);
    check(st3 == Abi.RETURN && h.r[0] instanceof Thunk && h.faultMessage() == null,
        "positive mkApUpd0 wraps", "status=" + st3 + " fault=" + h.faultMessage());
    check(BcoOps.ap0Info() == BcoOps.ap0Info(),
        "positive ap0Info identity stable", String.valueOf(BcoOps.ap0Info()));
    String k = "w192-k";
    Bco link = validBco(k);
    Fiber e = fiber();
    e.r[0] = link;
    int st4 = BcoOps.ap0Info().code.run(0, e);
    check(st4 == Abi.ENTER && e.r[0] == k, "positive ap0 link delivers closure",
        "status=" + st4 + " r0=" + e.r[0]);
    Bco s = validBco(k);
    check(s.select0() == k, "positive select0 returns closure",
        String.valueOf(s.select0()));
  }

  private static void expectNewBcoRefused(
      String name, Object instr, Object lits, Object ptr, long arity, Object bitmap,
      String want) {
    Fiber f = fiber();
    int st = BcoOps.newBCO(f, instr, lits, ptr, arity, bitmap);
    String fault = String.valueOf(f.faultMessage());
    check(st == Abi.FAULT && fault.startsWith("REFUSED: newBCO#") && fault.contains(want),
        name, "status=" + st + " fault=" + fault);
  }

  private static void negativeBattery() {
    String v;
    v = iaeOf(() -> new Bco(null, new ByteArray(0), ptrs("c"), 0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor null instrs", v);
    v = iaeOf(() -> new Bco(instrs(), new ByteArray(0), ptrs("c"), 0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor empty instrs", v);
    v = iaeOf(() -> new Bco(instrs(11, 0, 0, 0, 58), new ByteArray(0), ptrs("c"),
        0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor short instrs", v);
    v = iaeOf(() -> new Bco(instrs(11, 0, 0, 0, 58, 0, 0), new ByteArray(0), ptrs("c"),
        0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor long instrs", v);
    v = iaeOf(() -> new Bco(instrs(11, 0, 0, 0, 59, 0), new ByteArray(0), ptrs("c"),
        0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor bad instr byte", v);
    v = iaeOf(() -> new Bco(goodInstrs(), null, ptrs("c"), 0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor null literals", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(1), ptrs("c"), 0L,
        new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor non-empty literals", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), null, 0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor null ptrs", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs(), 0L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor empty ptrs", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("a", "b"), 0L,
        new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor two ptrs", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs((Object) null), 0L,
        new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor null ptr0", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 1L,
        new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect") && v.contains("arity 1"),
        "negative ctor bad arity", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L, null));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor null bitmap", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L, new long[0]));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor empty bitmap", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L,
        new long[] {0L, 0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor long bitmap", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L,
        new long[] {1L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor nonzero bitmap", v);
    expectNewBcoRefused("negative newBCO null operands", null, null, null, 0L, null,
        "non-ByteArray# instrs");
    expectNewBcoRefused("negative newBCO wrong types", "s", "s", "s", 0L, "s",
        "non-ByteArray# instrs");
    expectNewBcoRefused("negative newBCO short bitmap", goodInstrs(), new ByteArray(0),
        ptrs("K"), 0L, new ByteArray(7), "bitmap length 7");
    ByteArray oneWord = new ByteArray(8);
    oneWord.writeInt8(0, (byte) 1);
    expectNewBcoRefused("negative newBCO nonzero bitmap", goodInstrs(), new ByteArray(0),
        ptrs("K"), 0L, oneWord, "nonzero bitmap word 1");
    expectNewBcoRefused("negative newBCO bad instr byte", instrs(11, 0, 0, 0, 59, 0),
        new ByteArray(0), ptrs("K"), 0L, new ByteArray(8), "instrs byte 4");
    expectNewBcoRefused("negative newBCO non-empty literals", goodInstrs(),
        new ByteArray(1), ptrs("K"), 0L, new ByteArray(8), "literals length 1");
    expectNewBcoRefused("negative newBCO empty ptrs", goodInstrs(), new ByteArray(0),
        ptrs(), 0L, new ByteArray(8), "ptrs length 0");
    expectNewBcoRefused("negative newBCO null ptr0", goodInstrs(), new ByteArray(0),
        ptrs((Object) null), 0L, new ByteArray(8), "ptrs[0] is null");
    expectNewBcoRefused("negative newBCO bad arity", goodInstrs(), new ByteArray(0),
        ptrs("K"), 1L, new ByteArray(8), "arity 1");
    Fiber mkNull = fiber();
    int mkSt = BcoOps.mkApUpd0(mkNull, null);
    check(mkSt == Abi.FAULT && String.valueOf(mkNull.faultMessage()).contains("non-BCO"),
        "negative mkApUpd0 null", "status=" + mkSt);
    Fiber mkDrift = fiber();
    HsArray holder = ptrs("K");
    Bco drift = new Bco(goodInstrs(), new ByteArray(0), holder, 0L, new long[] {0L});
    holder.write(0, null);
    int mkSt2 = BcoOps.mkApUpd0(mkDrift, drift);
    check(mkSt2 == Abi.FAULT
        && String.valueOf(mkDrift.faultMessage()).contains("ptrs[0] is null"),
        "negative mkApUpd0 drifted ptr0", "status=" + mkSt2);
    Fiber apNull = fiber();
    apNull.r[0] = null;
    int apSt = BcoOps.ap0Info().code.run(0, apNull);
    check(apSt == Abi.FAULT
        && String.valueOf(apNull.faultMessage()).contains("without a BCO env"),
        "negative ap0 null env", "status=" + apSt);
    HsArray h1 = ptrs("K");
    Bco d1 = new Bco(goodInstrs(), new ByteArray(0), h1, 0L, new long[] {0L});
    h1.write(0, null);
    Fiber apDrift = fiber();
    apDrift.r[0] = d1;
    int apSt2 = BcoOps.ap0Info().code.run(0, apDrift);
    check(apSt2 == Abi.FAULT
        && String.valueOf(apDrift.faultMessage()).contains("ptrs[0] is null"),
        "negative ap0 drifted ptr0", "status=" + apSt2);
    ByteArray hi = goodInstrs();
    HsArray h2 = ptrs("K");
    Bco d2 = new Bco(hi, new ByteArray(0), h2, 0L, new long[] {0L});
    hi.shrink(0);
    Fiber apShrunk = fiber();
    apShrunk.r[0] = d2;
    int apSt3 = BcoOps.ap0Info().code.run(0, apShrunk);
    check(apSt3 == Abi.FAULT
        && String.valueOf(apShrunk.faultMessage()).contains("instrs length 0"),
        "negative ap0 shrunk instrs", "status=" + apSt3);
    HsArray h3 = ptrs("K");
    Bco d3 = new Bco(goodInstrs(), new ByteArray(0), h3, 0L, new long[] {0L});
    h3.shrink(0);
    String v3 = iseOf(d3::select0);
    check(v3.startsWith("ISE:bco partial dialect"), "negative select0 shrunk ptrs", v3);
  }

  public static void main(String[] args) {
    regressionBattery();
    positiveBattery();
    negativeBattery();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""

FAM_PROBE = r"""// W192 BCO family probe (generated at test time, not a repo file).
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import java.lang.classfile.CodeBuilder;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.function.Consumer;

/** Fresh-JVM legs for the w192 BcoFamily slot shapes. */
public final class W192BcoFamProbe {
  private W192BcoFamProbe() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w192-bcofam: " + name);
    } else {
      System.out.println("FAIL w192-bcofam: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  /** Stub lane context with canned lane values (null entries stay null). */
  static final class ValsCtx implements CodegenCtx {
    private final Codegen.Val[] vals;
    private int at;

    ValsCtx(Codegen.Val... vals) {
      this.vals = vals;
    }

    @Override
    public Codegen.Val argVal(Arg arg, Codegen.Method m) {
      if (at < vals.length) {
        return vals[at++];
      }
      return vals.length == 0 ? null : vals[vals.length - 1];
    }

    @Override
    public void pushReturnFrameIfNeeded(Codegen.Cont k, Codegen.Method m) {}

    @Override
    public void enterNullary(int targetSlot, Codegen.Method m) {}

    @Override
    public Consumer<CodeBuilder> infoLoad(int label) {
      return cb -> {};
    }

    @Override
    public int catchHandlerTrampoline() {
      return 0;
    }

    @Override
    public int catchPopFrame(List<Jstg.Rep> incoming) {
      return 0;
    }

    @Override
    public void deliver(List<Codegen.Val> vals, Codegen.Cont k, Codegen.Method m) {}

    @Override
    public String ownerPretty(String fallback) {
      return fallback;
    }

    @Override
    public Set<Jstg.Ident> freeCont(Codegen.Cont k, Codegen.Method m) {
      return Set.of();
    }

    @Override
    public int[] laneCountsOfIdents(List<Jstg.Ident> ids, Codegen.Method m) {
      return new int[0];
    }

    @Override
    public void load(Codegen.Val v, CodeBuilder cb) {}

    @Override
    public int dataToTagReturnBlock(
        String name, Codegen.Cont k, List<Jstg.Ident> saved, Codegen.Method m) {
      return 0;
    }

    @Override
    public void emitTagToEnum(Jstg.OpE op, Codegen.Cont k, Codegen.Method m) {}
  }

  private static Codegen.Val refVal() {
    return new Codegen.Val(new Codegen.Local(5, true), null);
  }

  private static Codegen.Val negRefVal() {
    return new Codegen.Val(new Codegen.Local(-1, true), null);
  }

  private static Codegen.Val wordVal() {
    return new Codegen.Val(new Codegen.Local(5, false), Long.valueOf(7L));
  }

  private static Codegen.Val negWordVal() {
    return new Codegen.Val(new Codegen.Local(-1, false), null);
  }

  private static String lowerOf(String op, Jstg.OpE e, CodegenCtx ctx) {
    Handler h = new BcoFamily().handlers().get(op);
    if (h == null) {
      return "missing-handler";
    }
    try {
      h.lower(e, new Codegen.Tail(), null, ctx);
      return "no-throw";
    } catch (Codegen.Failure expected) {
      return "Failure:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private static List<Arg> argsOf(Arg... elems) {
    List<Arg> out = new ArrayList<>();
    for (Arg a : elems) {
      out.add(a);
    }
    return out;
  }

  private static Jstg.VarArg var() {
    return new Jstg.VarArg(null);
  }

  private static Jstg.OpE opOf(List<Arg> args) {
    return new Jstg.OpE(null, args, null, null);
  }

  private static void regressionBattery() {
    String v;
    List<Arg> sixVars = argsOf(var(), var(), var(), var(), var(), var());
    v = lowerOf("newBCO#", opOf(sixVars),
        new ValsCtx(negRefVal(), refVal(), refVal(), wordVal(), refVal()));
    check(v.equals("Failure:newBCO# instrs has a negative local slot"),
        "regression negative slot newBCO instrs", v);
    v = lowerOf("newBCO#", opOf(sixVars),
        new ValsCtx(refVal(), negRefVal(), refVal(), wordVal(), refVal()));
    check(v.equals("Failure:newBCO# literals has a negative local slot"),
        "regression negative slot newBCO literals", v);
    v = lowerOf("newBCO#", opOf(sixVars),
        new ValsCtx(refVal(), refVal(), negRefVal(), wordVal(), refVal()));
    check(v.equals("Failure:newBCO# ptrs has a negative local slot"),
        "regression negative slot newBCO ptrs", v);
    v = lowerOf("newBCO#", opOf(sixVars),
        new ValsCtx(refVal(), refVal(), refVal(), negWordVal(), refVal()));
    check(v.equals("Failure:newBCO# arity has a negative local slot"),
        "regression negative slot newBCO arity", v);
    v = lowerOf("newBCO#", opOf(sixVars),
        new ValsCtx(refVal(), refVal(), refVal(), wordVal(), negRefVal()));
    check(v.equals("Failure:newBCO# bitmap has a negative local slot"),
        "regression negative slot newBCO bitmap", v);
    v = lowerOf("mkApUpd0#", opOf(argsOf(var())), new ValsCtx(negRefVal()));
    check(v.equals("Failure:mkApUpd0# bco has a negative local slot"),
        "regression negative slot mkApUpd0 bco", v);
  }

  private static void negativeBattery() {
    String v;
    List<Arg> fiveVars = argsOf(var(), var(), var(), var(), var());
    v = lowerOf("newBCO#", opOf(fiveVars), new ValsCtx());
    check(v.contains("expects instrs, literals, ptrs, arity, bitmap and State#"),
        "negative arity newBCO", v);
    v = lowerOf("mkApUpd0#", opOf(argsOf()), new ValsCtx());
    check(v.contains("expects one argument"), "negative empty args mkApUpd0", v);
    v = lowerOf("mkApUpd0#", opOf(argsOf(var(), var())), new ValsCtx());
    check(v.contains("expects one argument"), "negative two args mkApUpd0", v);
    List<Arg> sixVars = argsOf(var(), var(), var(), var(), var(), var());
    v = lowerOf("newBCO#", opOf(sixVars), new ValsCtx(wordVal()));
    check(v.equals("Failure:newBCO# instrs expects a reference local"),
        "negative word lane instrs", v);
    v = lowerOf("newBCO#", opOf(sixVars),
        new ValsCtx(refVal(), refVal(), refVal(), refVal()));
    check(v.equals("Failure:newBCO# arity expects a word local"),
        "negative ref lane arity", v);
    v = lowerOf("mkApUpd0#", opOf(argsOf(var())), new ValsCtx(wordVal()));
    check(v.equals("Failure:mkApUpd0# bco expects a reference local"),
        "negative word lane bco", v);
    v = lowerOf("newBCO#", null, new ValsCtx(refVal()));
    check(v.equals("Failure:newBCO# has a null operand"),
        "negative null op newBCO", v);
    v = lowerOf("mkApUpd0#", null, new ValsCtx(refVal()));
    check(v.equals("Failure:mkApUpd0# has a null operand"),
        "negative null op mkApUpd0", v);
  }

  private static String emitterOf(String op) {
    Primops.Emitter e = new BcoFamily().emitters().get(op);
    if (e == null) {
      return "missing-emitter";
    }
    try {
      e.emit(null, null, null);
      return "no-throw";
    } catch (IllegalStateException expected) {
      return "ISE:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private static void registryBattery() {
    BcoFamily fam = new BcoFamily();
    check(fam.handlers().containsKey("newBCO#") && fam.handlers().containsKey("mkApUpd0#"),
        "positive handlers registered", fam.handlers().keySet().toString());
    check(fam.codegenOwned().equals(fam.handlers().keySet()),
        "positive codegenOwned matches", fam.codegenOwned().toString());
    String v = emitterOf("newBCO#");
    check(v.contains("must be emitted by Codegen"), "positive emitter defers newBCO", v);
    String w = emitterOf("mkApUpd0#");
    check(w.contains("must be emitted by Codegen"), "positive emitter defers mkApUpd0", w);
  }

  public static void main(String[] args) {
    regressionBattery();
    negativeBattery();
    registryBattery();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Rebuild rts+compiler, compile both scratch probes, run them."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    build_root = ROOT / ".build"
    for mod in ("rts", "validator", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    for mod in ("rts", "compiler"):
        proc = subprocess.run(
            ["python3", "scripts/jvm_module_build_fast.py", mod],
            cwd=ROOT, env=env, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=600, check=False)
        if proc.returncode != 0:
            raise AssertionError(
                "jvm_module_build_fast.py %s rc=%d stderr=%s"
                % (mod, proc.returncode,
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w192-bco-"))
    (tmp / "W192BcoProbe.java").write_text(RTS_PROBE, encoding="utf-8")
    (tmp / "W192BcoFamProbe.java").write_text(FAM_PROBE, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m)
                  for m in ("rts", "validator", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W192BcoProbe.java"),
         str(tmp / "W192BcoFamProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    outs = []
    for cls in ("ghcjvm.rts.W192BcoProbe",
                "ghcjvm.compiler.W192BcoFamProbe"):
        proc = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-cp", cp + ":" + str(classes), cls],
            cwd=ROOT, env=env, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=300, check=False)
        if proc.returncode != 0:
            raise AssertionError(
                "probe %s rc=%d stdout=%s stderr=%s"
                % (cls, proc.returncode,
                   proc.stdout.decode("utf-8", "replace")[-4000:],
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
        outs.append(proc.stdout.decode("utf-8", "replace"))
    out = "\n".join(outs)
    _HARNESS_OUT["out"] = out
    return out


def _check_count(cls: str) -> tuple[str, int]:
    """Run one repo maintained check; return (stdout, trailing count)."""
    java = _java()
    mods = ("rts", "rts-test", "validator", "compiler", "compiler-test")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in mods)
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    out = proc.stdout.decode("utf-8", "replace")
    err = proc.stderr.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stdout=%s stderr=%s"
            % (cls, proc.returncode, out[-4000:], err[-2000:]))
    needle, _floor = CHECK_FLOORS[cls]
    count = -1
    for line in out.splitlines():
        idx = line.find(needle)
        if idx >= 0:
            tail = line[idx + len(needle):]
            num = re.match(r"\d+", tail)
            if num is not None:
                count = max(count, int(num.group(0)))
    return out, count


class BcoFiles(unittest.TestCase):
    def test_fix_markers_present(self) -> None:
        """The fail-closed guards land in exactly the three owned files."""
        family = BCO_FAMILY.read_text(encoding="utf-8")
        for marker in FAMILY_MARKERS:
            self.assertIn(marker, family, "BcoFamily lacks: " + marker)
        self.assertGreaterEqual(family.count("checkedSlot"), 3)
        ops = BCO_OPS.read_text(encoding="utf-8")
        for marker in OPS_MARKERS:
            self.assertIn(marker, ops, "BcoOps lacks: " + marker)
        bco = BCO.read_text(encoding="utf-8")
        for marker in BCO_MARKERS:
            self.assertIn(marker, bco, "Bco lacks: " + marker)
        # Registry and arity gates keep their exact shapes.
        for op in ('"newBCO#"', '"mkApUpd0#"'):
            self.assertIn(op, family, "BcoFamily lost row: " + op)
        self.assertIn("args.size() != 6", family)
        self.assertIn("args.size() != 1", family)


class BcoRegression(unittest.TestCase):
    def test_negative_shapes_name_themselves(self) -> None:
        """Regression: negative arity/slots refuse naming the shape."""
        out = _harness_out()
        for leg in ("regression ctor negative arity names it",
                    "regression ctor min arity names it",
                    "regression newBCO negative arity names it",
                    "regression negative slot newBCO instrs",
                    "regression negative slot newBCO literals",
                    "regression negative slot newBCO ptrs",
                    "regression negative slot newBCO arity",
                    "regression negative slot newBCO bitmap",
                    "regression negative slot mkApUpd0 bco"):
            prefix = ("ok w192-bcofam: " if "slot" in leg else "ok w192-bco: ")
            self.assertIn(prefix + leg, out,
                          "regression leg failed: " + leg + "\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class BcoPositive(unittest.TestCase):
    def test_valid_construction_and_link(self) -> None:
        """Positive (+): valid shapes run end to end with exact contracts."""
        out = _harness_out()
        for leg in ("positive newBCO returns BCO",
                    "positive admitted BCO keeps the dialect",
                    "positive bitmap copy isolates",
                    "positive newBCO clears stale refs",
                    "positive mkApUpd0 wraps",
                    "positive ap0Info identity stable",
                    "positive ap0 link delivers closure",
                    "positive select0 returns closure",
                    "positive handlers registered",
                    "positive codegenOwned matches",
                    "positive emitter defers newBCO",
                    "positive emitter defers mkApUpd0"):
            prefix = ("ok w192-bcofam: " if leg.startswith("positive handlers")
                      or leg.startswith("positive codegenOwned")
                      or leg.startswith("positive emitter")
                      else "ok w192-bco: ")
            self.assertIn(prefix + leg, out,
                          "positive leg missing: " + leg + "\n"
                          + out[-3000:])
        # The maintained BCO checks for the touched rows stay green.
        for cls, (needle, floor) in CHECK_FLOORS.items():
            _out, count = _check_count(cls)
            fails = [line for line in _out.splitlines() if "FAIL" in line]
            self.assertGreaterEqual(
                count, floor,
                "%s floor missed: %s%d; failures=%r"
                % (cls, needle, floor, fails))


class BcoNegative(unittest.TestCase):
    def test_corrupt_shapes_refuse(self) -> None:
        """Negative (-): invalid lengths, arities, and operands refuse."""
        out = _harness_out()
        rts_legs = (
            "negative ctor null instrs",
            "negative ctor empty instrs",
            "negative ctor short instrs",
            "negative ctor long instrs",
            "negative ctor bad instr byte",
            "negative ctor null literals",
            "negative ctor non-empty literals",
            "negative ctor null ptrs",
            "negative ctor empty ptrs",
            "negative ctor two ptrs",
            "negative ctor null ptr0",
            "negative ctor bad arity",
            "negative ctor null bitmap",
            "negative ctor empty bitmap",
            "negative ctor long bitmap",
            "negative ctor nonzero bitmap",
            "negative newBCO null operands",
            "negative newBCO wrong types",
            "negative newBCO short bitmap",
            "negative newBCO nonzero bitmap",
            "negative newBCO bad instr byte",
            "negative newBCO non-empty literals",
            "negative newBCO empty ptrs",
            "negative newBCO null ptr0",
            "negative newBCO bad arity",
            "negative mkApUpd0 null",
            "negative mkApUpd0 drifted ptr0",
            "negative ap0 null env",
            "negative ap0 drifted ptr0",
            "negative ap0 shrunk instrs",
            "negative select0 shrunk ptrs",
        )
        for leg in rts_legs:
            self.assertIn("ok w192-bco: " + leg, out,
                          "negative leg missing: " + leg + "\n"
                          + out[-3000:])
        fam_legs = (
            "negative arity newBCO",
            "negative empty args mkApUpd0",
            "negative two args mkApUpd0",
            "negative word lane instrs",
            "negative ref lane arity",
            "negative word lane bco",
            "negative null op newBCO",
            "negative null op mkApUpd0",
        )
        for leg in fam_legs:
            self.assertIn("ok w192-bcofam: " + leg, out,
                          "negative leg missing: " + leg + "\n"
                          + out[-3000:])


if __name__ == "__main__":
    unittest.main()
