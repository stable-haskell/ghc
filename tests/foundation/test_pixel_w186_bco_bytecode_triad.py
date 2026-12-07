# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel BCO construction/link slice (w186-05).

``BcoFamily`` (ghc-api codegen) lowered ``newBCO#``/``mkApUpd0#`` with no
null-operand guards while its siblings fail malformed inputs closed, so a
null ``OpE``, arg list, arg element, or lane value surfaced as the JVM's
own ``NullPointerException`` with no primop attribution. The RTS carrier
and entries (``Bco``/``BcoOps``) already refused every deterministic
corrupt shape, but the recheck-then-read link windows (aliased arrays can
shrink or null between the length check and the read) could escape as a
raw ``IndexOutOfBoundsException`` or hand the dispatcher a null ``ENTER``
link instead of a naming refusal. The fix:

* ``BcoFamily``: null ``OpE``/arg-list/element/lane failures close with a
  naming ``Codegen.Failure`` (one outlined cold ``failBcoNull`` builder);
* ``Bco``: the instr-byte loop, the ptr-table read, and ``select0`` name
  the shrink/null race instead of escaping;
* ``BcoOps``: the bitmap assembly loop and the ``Ap0`` interpreter link
  re-observe the live shapes (``relinkDrift``) and fault closed.

Triad map (INV-QUAL-007):

* regression: the exact failing-first reproducers -- null ``OpE``, null
  arg lists, null arg elements, and null lane values on both primops now
  refuse with ``Codegen.Failure`` naming the op (before the fix all nine
  threw raw ``NullPointerException``);
* positive (``+``): valid construction runs end to end (``newBCO#``
  ``RETURN`` with the ``Bco`` in ``r[0]`` and stale refs cleared,
  ``mkApUpd0#`` ``RETURN`` with the ``Thunk``, the ``Ap0`` link
  ``ENTER`` delivering the pushed closure, aliasing/bitmap-copy
  semantics intact) and the maintained BCO checks stay green
  (``BcoCheck``/``BcoFamilyCheck``/``PerfRtsBco*`` floors intact);
* negative (``-``): corrupt shapes refuse fail-closed -- bad instr
  lengths/bytes, non-empty literals, ptr-table length/arity drift,
  null ``ptrs[0]``, out-of-range bitmap lengths/words, wrong-type and
  null ``newBCO#`` operands, non-BCO and drifted ``mkApUpd0#``/``Ap0``
  inputs, and wrong-arity/wrong-lane handler inputs.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003) and
no test name is special-cased (INV-QUAL-006). The probes are generated
into a temp dir at test time (the owned-paths rule forbids adding JVM
test sources), compiled with the repo's strict
``-Xlint:all -Werror`` flags, and run with the pinned Temurin ``java``.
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
    "failBcoNull",
    "has a null operand",
    "op == null || op.args() == null",
)
OPS_MARKERS = (
    "relinkDrift",
    "bco ptr table drifted at entry",
    "refuseApDrift(f, relinkDrift(dialect))",
)
BCO_MARKERS = (
    "catch (IndexOutOfBoundsException shrunk)",
    "refusePtrsLength(ptrs.length())",
    "never a raw",
)

# Floor of passing legs per maintained check (post-fix counts; growth ok).
CHECK_FLOORS = {
    "ghcjvm.rts.BcoCheck": ("bco-cases ", 385),
    "ghcjvm.compiler.BcoFamilyCheck": ("bco-emit-checks ", 43),
    "ghcjvm.rts.PerfRtsBcoBoundB3Check": ("perf-rts-bco-bound-b3-triad (", 153),
    "ghcjvm.rts.PerfRtsBcoCstrB3Check": ("perf-rts-bco-cstr-b3-triad (", 138),
    "ghcjvm.rts.PerfBcoDecodeB3Check": ("perf-bco-decode-b3-triad (", 121),
}

RTS_PROBE = r"""// W186 BCO construction/link probe (generated at test time, not a repo file).
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Fresh-JVM legs for the w186 BCO construction/link shapes. */
public final class W186BcoProbe {
  private W186BcoProbe() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w186-bco: " + name);
    } else {
      System.out.println("FAIL w186-bco: " + name + " :: " + detail);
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

  private static void ctorBattery() {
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
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(1), ptrs("c"), 0L, new long[] {0L}));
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
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 1L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor bad arity", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), -1L, new long[] {0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor negative arity", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L, null));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor null bitmap", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L, new long[0]));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor empty bitmap", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L, new long[] {0L, 0L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor long bitmap", v);
    v = iaeOf(() -> new Bco(goodInstrs(), new ByteArray(0), ptrs("c"), 0L, new long[] {1L}));
    check(v.startsWith("IAE:bco partial dialect"), "negative ctor nonzero bitmap", v);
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

  private static void newBcoBattery() {
    Fiber f = fiber();
    int st = BcoOps.newBCO(f, goodInstrs(), new ByteArray(0), ptrs("K"), 0L, new ByteArray(8));
    check(st == Abi.RETURN && f.r[0] instanceof Bco && f.faultMessage() == null,
        "positive newBCO returns BCO", "status=" + st + " fault=" + f.faultMessage());
    Fiber g = fiber();
    g.r[1] = "junk";
    int st2 = BcoOps.newBCO(g, goodInstrs(), new ByteArray(0), ptrs("K"), 0L, new ByteArray(8));
    check(st2 == Abi.RETURN && g.r[1] == null, "positive newBCO clears stale refs",
        "status=" + st2 + " r1=" + g.r[1]);
    expectNewBcoRefused("negative newBCO null operands", null, null, null, 0L, null,
        "non-ByteArray# instrs");
    expectNewBcoRefused("negative newBCO wrong types", "s", "s", "s", 0L, "s",
        "non-ByteArray# instrs");
    expectNewBcoRefused("negative newBCO wrong bitmap type", goodInstrs(), new ByteArray(0),
        ptrs("K"), 0L, ptrs("K"), "non-ByteArray# bitmap");
    expectNewBcoRefused("negative newBCO short bitmap", goodInstrs(), new ByteArray(0),
        ptrs("K"), 0L, new ByteArray(7), "bitmap length 7");
    ByteArray oneWord = new ByteArray(8);
    oneWord.writeInt8(0, (byte) 1);
    expectNewBcoRefused("negative newBCO nonzero bitmap", goodInstrs(), new ByteArray(0),
        ptrs("K"), 0L, oneWord, "nonzero bitmap word 1");
    expectNewBcoRefused("negative newBCO bad instr byte", instrs(11, 0, 0, 0, 59, 0),
        new ByteArray(0), ptrs("K"), 0L, new ByteArray(8), "instrs byte 4");
    expectNewBcoRefused("negative newBCO non-empty literals", goodInstrs(), new ByteArray(1),
        ptrs("K"), 0L, new ByteArray(8), "literals length 1");
    expectNewBcoRefused("negative newBCO empty ptrs", goodInstrs(), new ByteArray(0),
        ptrs(), 0L, new ByteArray(8), "ptrs length 0");
    expectNewBcoRefused("negative newBCO two ptrs", goodInstrs(), new ByteArray(0),
        ptrs("a", "b"), 0L, new ByteArray(8), "ptrs length 2");
    expectNewBcoRefused("negative newBCO null ptr0", goodInstrs(), new ByteArray(0),
        ptrs((Object) null), 0L, new ByteArray(8), "ptrs[0] is null");
    expectNewBcoRefused("negative newBCO bad arity", goodInstrs(), new ByteArray(0),
        ptrs("K"), 1L, new ByteArray(8), "arity 1");
  }

  private static void expectMkRefused(String name, Object bco, String want) {
    Fiber f = fiber();
    int st = BcoOps.mkApUpd0(f, bco);
    String fault = String.valueOf(f.faultMessage());
    check(st == Abi.FAULT && fault.startsWith("REFUSED: mkApUpd0#") && fault.contains(want),
        name, "status=" + st + " fault=" + fault);
  }

  private static void mkApUpd0Battery() {
    Fiber f = fiber();
    Bco b = validBco("K");
    int st = BcoOps.mkApUpd0(f, b);
    check(st == Abi.RETURN && f.r[0] instanceof Thunk && f.faultMessage() == null,
        "positive mkApUpd0 wraps", "status=" + st + " fault=" + f.faultMessage());
    expectMkRefused("negative mkApUpd0 null", null, "non-BCO");
    expectMkRefused("negative mkApUpd0 non-BCO", "x", "non-BCO");
    HsArray holder = ptrs("K");
    Bco drift = new Bco(goodInstrs(), new ByteArray(0), holder, 0L, new long[] {0L});
    holder.write(0, null);
    expectMkRefused("negative mkApUpd0 drifted ptr0", drift, "ptrs[0] is null");
  }

  private static void expectApRefused(String name, Object env, String want) {
    Fiber f = fiber();
    f.r[0] = env;
    int st = BcoOps.ap0Info().code.run(0, f);
    String fault = String.valueOf(f.faultMessage());
    check(st == Abi.FAULT && fault.contains("bco AP_UPD entry") && fault.contains(want),
        name, "status=" + st + " fault=" + fault);
  }

  private static void ap0Battery() {
    String k = "w186-k";
    Bco b = validBco(k);
    Fiber f = fiber();
    f.r[0] = b;
    int st = BcoOps.ap0Info().code.run(0, f);
    check(st == Abi.ENTER && f.r[0] == k, "positive ap0 link delivers closure",
        "status=" + st + " r0=" + f.r[0]);
    expectApRefused("negative ap0 null env", null, "without a BCO env");
    expectApRefused("negative ap0 non-BCO env", "x", "without a BCO env");
    HsArray h1 = ptrs("K");
    Bco d1 = new Bco(goodInstrs(), new ByteArray(0), h1, 0L, new long[] {0L});
    h1.write(0, null);
    expectApRefused("negative ap0 drifted ptr0", d1, "ptrs[0] is null");
    ByteArray hi = goodInstrs();
    HsArray h2 = ptrs("K");
    Bco d2 = new Bco(hi, new ByteArray(0), h2, 0L, new long[] {0L});
    hi.shrink(0);
    expectApRefused("negative ap0 shrunk instrs", d2, "instrs length 0");
    HsArray h3 = ptrs("K");
    Bco d3 = new Bco(goodInstrs(), new ByteArray(0), h3, 0L, new long[] {0L});
    h3.shrink(0);
    expectApRefused("negative ap0 shrunk ptrs", d3, "ptrs length 0");
  }

  private static void select0Battery() {
    String k = "w186-select";
    Bco b = validBco(k);
    check(b.select0() == k, "positive select0 returns closure",
        String.valueOf(b.select0()));
    check(b.instrs().length() == 6 && b.literals().length() == 0 && b.ptrs().length() == 1
        && b.arity() == 0L && b.bitmap()[0] == 0L, "positive accessors expose dialect",
        "recheck=" + b.recheck());
    long[] w = b.bitmap();
    w[0] = 42L;
    check(b.recheck() == null, "positive bitmap copy isolates",
        "recheck=" + b.recheck());
    HsArray h1 = ptrs("K");
    Bco d1 = new Bco(goodInstrs(), new ByteArray(0), h1, 0L, new long[] {0L});
    h1.write(0, null);
    String v = iseOf(d1::select0);
    check(v.startsWith("ISE:bco partial dialect"), "negative select0 nulled ptr0", v);
    HsArray h2 = ptrs("K");
    Bco d2 = new Bco(goodInstrs(), new ByteArray(0), h2, 0L, new long[] {0L});
    h2.shrink(0);
    String v2 = iseOf(d2::select0);
    check(v2.startsWith("ISE:bco partial dialect"), "negative select0 shrunk ptrs", v2);
  }

  public static void main(String[] args) {
    ctorBattery();
    newBcoBattery();
    mkApUpd0Battery();
    ap0Battery();
    select0Battery();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""

FAM_PROBE = r"""// W186 BCO family probe (generated at test time, not a repo file).
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import java.lang.classfile.CodeBuilder;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.function.Consumer;

/** Fresh-JVM legs for the w186 BcoFamily null-operand shapes. */
public final class W186BcoFamProbe {
  private W186BcoFamProbe() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w186-bcofam: " + name);
    } else {
      System.out.println("FAIL w186-bcofam: " + name + " :: " + detail);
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

  private static Codegen.Val wordVal() {
    return new Codegen.Val(new Codegen.Local(5, false), Long.valueOf(7L));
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
    ValsCtx canned = new ValsCtx(refVal());
    v = lowerOf("newBCO#", null, canned);
    check(v.equals("Failure:newBCO# has a null operand"), "regression null op newBCO", v);
    v = lowerOf("newBCO#", new Jstg.OpE(null, null, null, null), canned);
    check(v.equals("Failure:newBCO# has a null operand"), "regression null args newBCO", v);
    v = lowerOf("mkApUpd0#", null, canned);
    check(v.equals("Failure:mkApUpd0# has a null operand"), "regression null op mkApUpd0", v);
    v = lowerOf("mkApUpd0#", new Jstg.OpE(null, null, null, null), canned);
    check(v.equals("Failure:mkApUpd0# has a null operand"), "regression null args mkApUpd0",
        v);
    List<Arg> nullFirst = argsOf(null, var(), var(), var(), var(), var());
    v = lowerOf("newBCO#", opOf(nullFirst), canned);
    check(v.equals("Failure:newBCO# instrs has a null operand"),
        "regression null element newBCO", v);
    List<Arg> oneNull = new ArrayList<>();
    oneNull.add(null);
    v = lowerOf("mkApUpd0#", opOf(oneNull), canned);
    check(v.equals("Failure:mkApUpd0# bco has a null operand"),
        "regression null element mkApUpd0", v);
    List<Arg> sixVars = argsOf(var(), var(), var(), var(), var(), var());
    v = lowerOf("newBCO#", opOf(sixVars), new ValsCtx(new Codegen.Val[] {null}));
    check(v.equals("Failure:newBCO# instrs has a null operand"),
        "regression null lane newBCO", v);
    v = lowerOf("newBCO#", opOf(sixVars), new ValsCtx(refVal(), refVal(), refVal(), null));
    check(v.equals("Failure:newBCO# arity has a null operand"),
        "regression null arity lane newBCO", v);
    v = lowerOf("mkApUpd0#", opOf(argsOf(var())), new ValsCtx(new Codegen.Val[] {null}));
    check(v.equals("Failure:mkApUpd0# bco has a null operand"),
        "regression null lane mkApUpd0", v);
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
    tmp = Path(tempfile.mkdtemp(prefix="w186-bco-"))
    (tmp / "W186BcoProbe.java").write_text(RTS_PROBE, encoding="utf-8")
    (tmp / "W186BcoFamProbe.java").write_text(FAM_PROBE, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m)
                  for m in ("rts", "validator", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W186BcoProbe.java"),
         str(tmp / "W186BcoFamProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    outs = []
    for cls in ("ghcjvm.rts.W186BcoProbe",
                "ghcjvm.compiler.W186BcoFamProbe"):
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
        # Surface both streams: the failing legs print to stdout, so a
        # stderr-only error (job-1601) hides the cause.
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
        self.assertGreaterEqual(family.count("op == null || op.args() == null"), 2)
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
    def test_null_operands_fail_closed(self) -> None:
        """Regression: null operands refused naming the op (was raw NPE)."""
        out = _harness_out()
        for leg in ("regression null op newBCO",
                    "regression null args newBCO",
                    "regression null op mkApUpd0",
                    "regression null args mkApUpd0",
                    "regression null element newBCO",
                    "regression null element mkApUpd0",
                    "regression null lane newBCO",
                    "regression null arity lane newBCO",
                    "regression null lane mkApUpd0"):
            self.assertIn("ok w186-bcofam: " + leg, out,
                          "regression leg failed: " + leg + "\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class BcoPositive(unittest.TestCase):
    def test_valid_construction_and_link(self) -> None:
        """Positive (+): valid shapes run end to end with exact contracts."""
        out = _harness_out()
        for leg in ("positive newBCO returns BCO",
                    "positive newBCO clears stale refs",
                    "positive mkApUpd0 wraps",
                    "positive ap0 link delivers closure",
                    "positive select0 returns closure",
                    "positive accessors expose dialect",
                    "positive bitmap copy isolates",
                    "positive handlers registered",
                    "positive codegenOwned matches",
                    "positive emitter defers newBCO",
                    "positive emitter defers mkApUpd0"):
            prefix = ("ok w186-bcofam: " if "handlers" in leg
                      or "codegenOwned" in leg or "emitter" in leg
                      else "ok w186-bco: ")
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
            "negative ctor negative arity",
            "negative ctor null bitmap",
            "negative ctor empty bitmap",
            "negative ctor long bitmap",
            "negative ctor nonzero bitmap",
            "negative newBCO null operands",
            "negative newBCO wrong types",
            "negative newBCO wrong bitmap type",
            "negative newBCO short bitmap",
            "negative newBCO nonzero bitmap",
            "negative newBCO bad instr byte",
            "negative newBCO non-empty literals",
            "negative newBCO empty ptrs",
            "negative newBCO two ptrs",
            "negative newBCO null ptr0",
            "negative newBCO bad arity",
            "negative mkApUpd0 null",
            "negative mkApUpd0 non-BCO",
            "negative mkApUpd0 drifted ptr0",
            "negative ap0 null env",
            "negative ap0 non-BCO env",
            "negative ap0 drifted ptr0",
            "negative ap0 shrunk instrs",
            "negative ap0 shrunk ptrs",
            "negative select0 nulled ptr0",
            "negative select0 shrunk ptrs",
        )
        for leg in rts_legs:
            self.assertIn("ok w186-bco: " + leg, out,
                          "negative leg missing: " + leg + "\n"
                          + out[-3000:])
        fam_legs = (
            "negative arity newBCO",
            "negative empty args mkApUpd0",
            "negative two args mkApUpd0",
            "negative word lane instrs",
            "negative ref lane arity",
            "negative word lane bco",
        )
        for leg in fam_legs:
            self.assertIn("ok w186-bcofam: " + leg, out,
                          "negative leg missing: " + leg + "\n"
                          + out[-3000:])


if __name__ == "__main__":
    unittest.main()
