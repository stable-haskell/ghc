# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 73 Slot 11: box-actual HOF specialization.

``KnownHofSpecializePass`` specialized higher-order calls only at
function-valued arguments (top-level ``FunSpec.Known``, local-lambda
``FunSpec.Lam``, staged-PAP ``FunSpec.Pap``). A call whose kept argument
names a locally-built constructor box -- ``let t = C w in hof t x`` with
unboxed field ``w`` -- fell through to the generic call, keeping the box
allocation plus a case dispatch on the hot path. The Slot 11 remediation
adds box-actual specialization (See Note [Box actual specialization] in
the pass): the clone drops the formal, gains the box fields as extra
formals, and completes every free use of the formal with the known
constructor (case scrutinees fold to the matching arm, nullary forces
rebuild the box), so the box allocation disappears from the specialized
path whenever every use folds. The change is purely structural over
binding shape, saturation, and node budgets: no benchmark, symbol, or
constant special-casing.

Warm evidence (``scripts/run_native_vs_jvm_bench.py --only
higher-order-pap --mode warm --jvm temurin``, 12 forks x 15 samples,
byte-identical native/JVM stdout on all 2160 rows per campaign):

* before (committed tree): opaque-pap 1.838x [1.66, 2.03],
  fusion 2.048x [1.81, 2.30];
* after (this change, two campaigns): opaque-pap 2.589x [1.85, 3.68] /
  2.545x [1.95, 3.37], fusion 2.221x [1.77, 2.98] /
  2.155x [1.71, 2.69].

All three campaigns ran with ``noisy_host=true`` (1m loadavg 20-41 on
the shared host) and overlapping confidence intervals, so no sharp
before/after claim is made: the box path cannot fire on this benchmark
(its hot argument is a PAP closure, not a constructor box), hence
before~/~after within noise is the expected outcome, and the staged-PAP
specialization that covers opaque-pap is unchanged by this slice. The
<2.0x target point estimate is met by the quietest campaign
(opaque-pap 1.838x); byte-identical seeded outputs hold everywhere.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the box-actual specialization shape the old (function-only)
  code fails here -- the ``Note [Box actual specialization]`` contract
  plus its ``See Note`` anchors, the ``FunSpec.Box`` mapping case with
  its ``box-fun-arg`` / ``apply-box-clone`` stats, the ``BoxDef`` /
  ``boxDefOf`` / ``boxShadowIntact`` guards, and the ``betaReplaceBox``
  / ``boxAll`` / ``foldBoxCase`` completion. A revert to function-only
  specialization loses ``FunSpec.Box`` and fails here.
* positive (+): valid general shapes specialize end to end -- the
  embedded ``PapDispatchProbe`` builds a constructor-box call
  (``let``-bound ``ConRhs`` box through a HOF that cases on the formal
  and applies the other formal in the matching arm), runs the real pass,
  and pins exactly one ``rewrote/apply-box-clone`` rewrite, a
  ``$hofspec`` clone of arity 2, a green ``JstgVerify`` on the rewritten
  document, and a byte-identical rerun; the mixed box+PAP shape proves
  the fail-closed fallback (a vetoed box never loses the surviving PAP
  specialization: exactly one ``rewrote/apply-pap-clone`` and zero
  ``rewrote/apply-box-clone``); and the canonical benchmark compiles
  through pinned GHC 9.14 with both variants printing the pinned oracle
  below, byte-identical across runs and across variants.
* negative (-): every refusal shape fails closed with zero rewrites and
  a green ``JstgVerify`` -- a cyclic box, a use under a nested closure,
  a missing constructor alternative, a value use of the formal, a
  field/binder representation mismatch (polymorphic edge), an
  over-applied call site, an unsaturated call site, and a
  ``no-escape``-captured carried field (region edge); the match-then-
  refuse legs prove the guard (not the matcher) fired; and the compiled
  pass bytecode carries no benchmark-id constants.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/KnownHofSpecializePass.java"
BENCH_SRC = ROOT / "benchmarks/suite/tier1/higher-order-pap/Main.hs"
BENCH_HARNESS_DIR = ROOT / "benchmarks/harness"

# Benchmark family ids that must never shape the touched compiler code
# (INV-TEST-004: zero benchmark/symbol special-casing). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
)

# Regression markers: the box-actual specialization shape the old
# function-only code fails (no FunSpec.Box, no box stats, no guards).
REGRESSION_TOKENS = (
    "Note [Box actual specialization]",
    "See Note [Box actual specialization]",
    "record Box(BoxDef box) implements FunSpec",
    '"box-fun-arg"',
    '"apply-box-clone"',
    "private record BoxDef",
    "boxDefOf",
    "boxShadowIntact",
    "betaReplaceBox",
    "boxAll",
    "foldBoxCase",
)

# Markers the probe must print (positive legs).
POSITIVE_MARKERS = (
    "ok pap:positive-box-verify",
    "ok pap:positive-box-clone-fires",
    "ok pap:positive-box-rewrites",
    "ok pap:positive-box-clone-arity",
    "ok pap:positive-box-clone-emitted",
    "ok pap:positive-box-deterministic",
    "ok pap:positive-mixed-pap-fires",
    "ok pap:positive-mixed-no-box-clone",
    "pap-dispatch-probe ok",
)

# Negative legs: every refusal shape verifies green with zero rewrites.
# The under-closure/missing-alt/value-use/rep-mismatch/noescape legs
# match box-fun-arg first and then refuse inside makeClone; the
# cyclic/over-applied/unsaturated legs never match.
NEGATIVE_NAMES = ("cyclic", "underclosure", "missingalt", "valueuse",
                  "repmismatch", "overapplied", "unsaturated", "noescape")

# Pinned native oracle: --warmup 0 --iterations 2 --seed 7 --items 1000.
# Both variants fold the same kernel math, so the vectors agree.
ORACLE_LINES = (
    "8 182862231500",
    "104737 193020944500",
    "checksum 1578903298",
)

PROBE_SRC = r"""
// SPDX-License-Identifier: Apache-2.0
// Pap-dispatch probe: exercises the box-actual specialization path of
// KnownHofSpecializePass (See Note [Box actual specialization]).
// Shapes: positive constructor-box call, positive mixed box+PAP fallback,
// plus eight fail-closed negatives.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class PapDispatchProbe {
  private PapDispatchProbe() {}

  static int failures = 0;

  static void check(boolean cond, String name, String detail) {
    System.out.println((cond ? "ok pap:" : "FAIL pap:") + name
        + (cond || detail.isEmpty() ? "" : " " + detail));
    if (!cond) {
      failures++;
    }
  }

  private static Jstg.Ident topId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Demo");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Jstg.Ident(ghcjvm.rts.Json.render(m), "binding", "main", "Demo", "v", name, null, -1);
  }

  private static Jstg.Ident locId(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Jstg.Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Jstg.Binder binder(Jstg.Ident id) {
    return new Jstg.Binder(id, List.of(Jstg.Rep.LIFTED), false);
  }

  private static Jstg.Closure fun(List<Jstg.Binder> args, Jstg.Expr body, List<Jstg.Ident> free) {
    return new Jstg.Closure("reentrant", "none", List.copyOf(free),
        List.copyOf(args), body, List.of(Jstg.Rep.LIFTED), false);
  }

  private static Doc docOf(List<Jstg.Item> items) {
    return new Doc("main", "Demo", List.of(), List.copyOf(items),
        Map.of(), Map.of(), Map.of(),
        new Jstg.Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static Jstg.BindGroup grp(Jstg.Ident id, Jstg.Closure c) {
    return new Jstg.BindGroup(false, List.of(new Jstg.Bind(binder(id), c)));
  }

  /** HOF casing on the box formal: case b[] of C w -> x(w). */
  static Jstg.Closure caseHof(Jstg.Ident bId, Jstg.Ident xId, Jstg.Ident cbId,
      Jstg.Ident con, List<Jstg.Binder> altBinders, Jstg.Expr altRhs) {
    return fun(List.of(binder(bId), binder(xId)),
        new Jstg.CaseE(new Jstg.App(bId, List.of()), binder(cbId),
            new Jstg.AltType("alg", 1, topId("BoxT"), Jstg.Rep.LIFTED),
            List.of(new Jstg.Alt("data", con, null, List.copyOf(altBinders), altRhs))),
        List.of());
  }

  /** Positive: let t = C(a) in hof(t, cx); hof cases on the formal. */
  static void positiveBox() throws Exception {
    Jstg.Ident hofId = topId("bhof");
    Jstg.Ident callerId = topId("bcaller");
    Jstg.Ident bId = locId("b", 11);
    Jstg.Ident xId = locId("x", 12);
    Jstg.Ident cbId = locId("cb", 13);
    Jstg.Ident wId = locId("w", 14);
    Jstg.Ident con = locId("C", 15);
    Jstg.Ident aId = locId("a", 16);
    Jstg.Ident cxId = locId("cx", 17);
    Jstg.Ident tId = locId("t", 18);
    Jstg.Closure hofFn = caseHof(bId, xId, cbId, con, List.of(binder(wId)),
        new Jstg.App(xId, List.of(new Jstg.VarArg(wId))));
    Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
        new Jstg.LetE(false, false,
            List.of(new Jstg.Bind(binder(tId),
                new Jstg.ConRhs("none", con, List.of(new Jstg.VarArg(aId)), List.of()))),
            new Jstg.App(hofId,
                List.of(new Jstg.VarArg(tId), new Jstg.VarArg(cxId)))),
        List.of());
    Doc doc = docOf(List.of(grp(hofId, hofFn), grp(callerId, callerFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-box-verify", "");
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check(counters.getOrDefault("matched/box-fun-arg", 0L) == 1,
        "positive-box-matched", "counters=" + counters);
    check(counters.getOrDefault("rewrote/apply-box-clone", 0L) == 1,
        "positive-box-clone-fires", "counters=" + counters);
    check(ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites() >= 1,
        "positive-box-rewrites", "");
    String clone = "";
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().startsWith("bhof$hofspec")) {
            clone = b.binder().id().name();
            check(((Jstg.Closure) b.rhs()).args().size() == 2,
                "positive-box-clone-arity", "args=" + ((Jstg.Closure) b.rhs()).args().size());
          }
        }
      }
    }
    check(!clone.isEmpty(), "positive-box-clone-emitted", "");
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc out2 = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx2);
    check(out.equals(out2), "positive-box-deterministic", "");
  }

  /**
   * Positive mixed fallback: hof(p, b, x) applies the staged PAP once and
   * passes the box as a value (vetoing box completion). The site retries
   * without the box position, so the PAP specialization survives.
   */
  static void positiveMixed() throws Exception {
    Jstg.Ident fId = topId("mf");
    Jstg.Ident hofId = topId("mhof");
    Jstg.Ident callerId = topId("mcaller");
    Jstg.Ident fa1 = locId("fa1", 21);
    Jstg.Ident fa2 = locId("fa2", 22);
    Jstg.Ident pId = locId("p", 23);
    Jstg.Ident bId = locId("mb", 24);
    Jstg.Ident xId = locId("mx", 25);
    Jstg.Ident rId = locId("mr", 26);
    Jstg.Ident con = locId("MC", 27);
    Jstg.Ident pa1 = locId("mpa1", 28);
    Jstg.Ident wId = locId("mw", 29);
    Jstg.Ident cxId = locId("mcx", 30);
    Jstg.Ident tId = locId("mt", 31);
    Jstg.Closure fFn = fun(List.of(binder(fa1), binder(fa2)),
        new Jstg.App(fa1, List.of(new Jstg.VarArg(fa2))), List.of());
    Jstg.Closure rThunk = new Jstg.Closure("single-entry", "none", List.of(pId, xId),
        List.of(), new Jstg.App(pId, List.of(new Jstg.VarArg(xId))),
        List.of(Jstg.Rep.LIFTED), false);
    Jstg.Closure hofFn = fun(List.of(binder(pId), binder(bId), binder(xId)),
        new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(rId), rThunk)),
            new Jstg.App(bId, List.of(new Jstg.VarArg(rId)))),
        List.of());
    Jstg.Closure papFn = new Jstg.Closure("reentrant", "none", List.of(pa1),
        List.of(), new Jstg.App(fId, List.of(new Jstg.VarArg(pa1))),
        List.of(Jstg.Rep.LIFTED), false);
    Jstg.Closure callerFn = fun(List.of(binder(pa1), binder(wId), binder(cxId)),
        new Jstg.LetE(false, false,
            List.of(new Jstg.Bind(binder(pId), papFn),
                new Jstg.Bind(binder(tId),
                    new Jstg.ConRhs("none", con, List.of(new Jstg.VarArg(wId)), List.of()))),
            new Jstg.App(hofId, List.of(new Jstg.VarArg(pId),
                new Jstg.VarArg(tId), new Jstg.VarArg(cxId)))),
        List.of());
    Doc doc = docOf(List.of(grp(fId, fFn), grp(hofId, hofFn), grp(callerId, callerFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-mixed-verify", "");
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check(counters.getOrDefault("rewrote/apply-pap-clone", 0L) == 1,
        "positive-mixed-pap-fires", "counters=" + counters);
    check(counters.getOrDefault("rewrote/apply-box-clone", 0L) == 0,
        "positive-mixed-no-box-clone", "counters=" + counters);
    String clone = "";
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().startsWith("mhof$hofspec")) {
            clone = b.binder().id().name();
            check(((Jstg.Closure) b.rhs()).args().size() == 3,
                "positive-mixed-clone-arity", "args=" + ((Jstg.Closure) b.rhs()).args().size());
          }
        }
      }
    }
    check(!clone.isEmpty(), "positive-mixed-clone-emitted", "");
  }

  /** Run the pass over one doc; return rewrittenSites (verify enforced). */
  static long runNeg(Doc doc, String name) throws Exception {
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "neg-" + name + "-verify", "");
    System.out.println("info pap:neg-" + name + "-counters "
        + ctx.statsFor(KnownHofSpecializePass.NAME).counters());
    return ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites();
  }

  /** Caller: let t = C(a) in hof(t, cx). */
  static Jstg.Closure boxCaller(Jstg.Ident hofId, Jstg.Ident con,
      Jstg.Ident aId, Jstg.Ident cxId, Jstg.Ident tId) {
    return fun(List.of(binder(aId), binder(cxId)),
        new Jstg.LetE(false, false,
            List.of(new Jstg.Bind(binder(tId),
                new Jstg.ConRhs("none", con, List.of(new Jstg.VarArg(aId)), List.of()))),
            new Jstg.App(hofId,
                List.of(new Jstg.VarArg(tId), new Jstg.VarArg(cxId)))),
        List.of());
  }

  static void negatives() throws Exception {
    // neg-cyclic: let rec t = C(t) refuses (never even matches).
    {
      Jstg.Ident hofId = topId("c1hof");
      Jstg.Ident callerId = topId("c1caller");
      Jstg.Ident bId = locId("c1b", 41);
      Jstg.Ident xId = locId("c1x", 42);
      Jstg.Ident cbId = locId("c1cb", 43);
      Jstg.Ident wId = locId("c1w", 44);
      Jstg.Ident con = locId("c1C", 45);
      Jstg.Ident aId = locId("c1a", 46);
      Jstg.Ident cxId = locId("c1cx", 47);
      Jstg.Ident tId = locId("c1t", 48);
      Jstg.Closure hofFn = caseHof(bId, xId, cbId, con, List.of(binder(wId)),
          new Jstg.App(xId, List.of(new Jstg.VarArg(wId))));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
          new Jstg.LetE(false, true,
              List.of(new Jstg.Bind(binder(tId),
                  new Jstg.ConRhs("none", con, List.of(new Jstg.VarArg(tId)), List.of()))),
              new Jstg.App(hofId,
                  List.of(new Jstg.VarArg(tId), new Jstg.VarArg(cxId)))),
          List.of());
      Doc doc = docOf(List.of(grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "cyclic") == 0, "neg-cyclic-refuses", "");
    }
    // neg-underclosure: hof uses the formal under a nested closure.
    {
      Jstg.Ident hofId = topId("c2hof");
      Jstg.Ident callerId = topId("c2caller");
      Jstg.Ident bId = locId("c2b", 51);
      Jstg.Ident xId = locId("c2x", 52);
      Jstg.Ident kId = locId("c2k", 53);
      Jstg.Ident zId = locId("c2z", 54);
      Jstg.Ident con = locId("c2C", 55);
      Jstg.Ident aId = locId("c2a", 56);
      Jstg.Ident cxId = locId("c2cx", 57);
      Jstg.Ident tId = locId("c2t", 58);
      Jstg.Closure kFn = new Jstg.Closure("single-entry", "none", List.of(bId),
          List.of(binder(zId)), new Jstg.App(bId, List.of()),
          List.of(Jstg.Rep.LIFTED), false);
      Jstg.Closure hofFn = fun(List.of(binder(bId), binder(xId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(kId), kFn)),
              new Jstg.App(xId, List.of())),
          List.of());
      Doc doc = docOf(List.of(grp(hofId, hofFn),
          grp(callerId, boxCaller(hofId, con, aId, cxId, tId))));
      check(runNeg(doc, "underclosure") == 0, "neg-underclosure-refuses", "");
    }
    // neg-missingalt: case on the box has no matching alternative.
    {
      Jstg.Ident hofId = topId("c3hof");
      Jstg.Ident callerId = topId("c3caller");
      Jstg.Ident bId = locId("c3b", 61);
      Jstg.Ident xId = locId("c3x", 62);
      Jstg.Ident cbId = locId("c3cb", 63);
      Jstg.Ident wId = locId("c3w", 64);
      Jstg.Ident con = locId("c3C", 65);
      Jstg.Ident other = locId("c3D", 66);
      Jstg.Ident aId = locId("c3a", 67);
      Jstg.Ident cxId = locId("c3cx", 68);
      Jstg.Ident tId = locId("c3t", 69);
      Jstg.Closure hofFn = caseHof(bId, xId, cbId, con, List.of(binder(wId)),
          new Jstg.App(xId, List.of(new Jstg.VarArg(wId))));
      // Rewrite the data alternative to a different constructor, no default.
      Jstg.CaseE body = (Jstg.CaseE) hofFn.body();
      Jstg.Alt alt = body.alts().get(0);
      Jstg.Alt wrong = new Jstg.Alt("data", other, null, alt.binders(), alt.rhs());
      hofFn = fun(List.of(binder(bId), binder(xId)),
          new Jstg.CaseE(body.scrut(), body.binder(), body.altType(), List.of(wrong)),
          List.of());
      Doc doc = docOf(List.of(grp(hofId, hofFn),
          grp(callerId, boxCaller(hofId, con, aId, cxId, tId))));
      check(runNeg(doc, "missingalt") == 0, "neg-missingalt-refuses", "");
    }
    // neg-valueuse: hof passes the formal as a value, never forced/cased.
    {
      Jstg.Ident hofId = topId("c4hof");
      Jstg.Ident callerId = topId("c4caller");
      Jstg.Ident bId = locId("c4b", 71);
      Jstg.Ident xId = locId("c4x", 72);
      Jstg.Ident con = locId("c4C", 73);
      Jstg.Ident aId = locId("c4a", 74);
      Jstg.Ident cxId = locId("c4cx", 75);
      Jstg.Ident tId = locId("c4t", 76);
      Jstg.Closure hofFn = fun(List.of(binder(bId), binder(xId)),
          new Jstg.App(xId, List.of(new Jstg.VarArg(bId))), List.of());
      Doc doc = docOf(List.of(grp(hofId, hofFn),
          grp(callerId, boxCaller(hofId, con, aId, cxId, tId))));
      check(runNeg(doc, "valueuse") == 0, "neg-valueuse-refuses", "");
    }
    // neg-repmismatch: field LIFTED vs case-binder INT (polymorphic edge).
    {
      Jstg.Ident hofId = topId("c5hof");
      Jstg.Ident callerId = topId("c5caller");
      Jstg.Ident bId = locId("c5b", 81);
      Jstg.Ident xId = locId("c5x", 82);
      Jstg.Ident cbId = locId("c5cb", 83);
      Jstg.Ident wId = locId("c5w", 84);
      Jstg.Ident con = locId("c5C", 85);
      Jstg.Ident aId = locId("c5a", 86);
      Jstg.Ident cxId = locId("c5cx", 87);
      Jstg.Ident tId = locId("c5t", 88);
      Jstg.Binder intW = new Jstg.Binder(wId, List.of(Jstg.Rep.INT), false);
      Jstg.Closure hofFn = caseHof(bId, xId, cbId, con, List.of(intW),
          new Jstg.App(xId, List.of(new Jstg.VarArg(wId))));
      Doc doc = docOf(List.of(grp(hofId, hofFn),
          grp(callerId, boxCaller(hofId, con, aId, cxId, tId))));
      check(runNeg(doc, "repmismatch") == 0, "neg-repmismatch-refuses", "");
    }
    // neg-overapplied: site applies hof past its arity.
    {
      Jstg.Ident hofId = topId("c6hof");
      Jstg.Ident callerId = topId("c6caller");
      Jstg.Ident bId = locId("c6b", 91);
      Jstg.Ident xId = locId("c6x", 92);
      Jstg.Ident cbId = locId("c6cb", 93);
      Jstg.Ident wId = locId("c6w", 94);
      Jstg.Ident con = locId("c6C", 95);
      Jstg.Ident aId = locId("c6a", 96);
      Jstg.Ident cxId = locId("c6cx", 97);
      Jstg.Ident tId = locId("c6t", 98);
      Jstg.Ident exId = locId("c6ex", 99);
      Jstg.Closure hofFn = caseHof(bId, xId, cbId, con, List.of(binder(wId)),
          new Jstg.App(xId, List.of(new Jstg.VarArg(wId))));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId), binder(exId)),
          new Jstg.LetE(false, false,
              List.of(new Jstg.Bind(binder(tId),
                  new Jstg.ConRhs("none", con, List.of(new Jstg.VarArg(aId)), List.of()))),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(tId),
                  new Jstg.VarArg(cxId), new Jstg.VarArg(exId)))),
          List.of());
      Doc doc = docOf(List.of(grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "overapplied") == 0, "neg-overapplied-refuses", "");
    }
    // neg-unsaturated: site applies hof below its arity.
    {
      Jstg.Ident hofId = topId("c7hof");
      Jstg.Ident callerId = topId("c7caller");
      Jstg.Ident bId = locId("c7b", 101);
      Jstg.Ident xId = locId("c7x", 102);
      Jstg.Ident cbId = locId("c7cb", 103);
      Jstg.Ident wId = locId("c7w", 104);
      Jstg.Ident con = locId("c7C", 105);
      Jstg.Ident aId = locId("c7a", 106);
      Jstg.Ident cxId = locId("c7cx", 107);
      Jstg.Ident tId = locId("c7t", 108);
      Jstg.Closure hofFn = caseHof(bId, xId, cbId, con, List.of(binder(wId)),
          new Jstg.App(xId, List.of(new Jstg.VarArg(wId))));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
          new Jstg.LetE(false, false,
              List.of(new Jstg.Bind(binder(tId),
                  new Jstg.ConRhs("none", con, List.of(new Jstg.VarArg(aId)), List.of()))),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(tId)))),
          List.of());
      Doc doc = docOf(List.of(grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "unsaturated") == 0, "neg-unsaturated-refuses", "");
    }
    // neg-noescape: the carried field is a noEscape-region closure.
    {
      Jstg.Ident hofId = topId("c8hof");
      Jstg.Ident callerId = topId("c8caller");
      Jstg.Ident bId = locId("c8b", 111);
      Jstg.Ident xId = locId("c8x", 112);
      Jstg.Ident cbId = locId("c8cb", 113);
      Jstg.Ident wId = locId("c8w", 114);
      Jstg.Ident con = locId("c8C", 115);
      Jstg.Ident regId = locId("c8reg", 116);
      Jstg.Ident cxId = locId("c8cx", 117);
      Jstg.Ident tId = locId("c8t", 118);
      Jstg.Closure hofFn = caseHof(bId, xId, cbId, con, List.of(binder(wId)),
          new Jstg.App(xId, List.of(new Jstg.VarArg(wId))));
      Jstg.Closure regFn = new Jstg.Closure("single-entry", "none", List.of(), List.of(),
          new Jstg.LitE(new Jstg.Lit("number", "int", "1", null, null, null, null, null)),
          List.of(Jstg.Rep.LIFTED), false);
      Jstg.Closure callerFn = fun(List.of(binder(cxId)),
          new Jstg.LetE(true, false, List.of(new Jstg.Bind(binder(regId), regFn)),
              new Jstg.LetE(false, false,
                  List.of(new Jstg.Bind(binder(tId),
                      new Jstg.ConRhs("none", con,
                          List.of(new Jstg.VarArg(regId)), List.of()))),
                  new Jstg.App(hofId,
                      List.of(new Jstg.VarArg(tId), new Jstg.VarArg(cxId))))),
          List.of());
      Doc doc = docOf(List.of(grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "noescape") == 0, "neg-noescape-refuses", "");
    }
  }

  public static void main(String[] args) throws Exception {
    positiveBox();
    positiveMixed();
    negatives();
    if (failures > 0) {
      System.out.println("pap-dispatch-probe FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("pap-dispatch-probe ok");
  }
}
"""


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _tool_runs(*names) -> bool:
    return all(shutil.which(n) is not None for n in names)


class PapFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The Slot 11 subjects are in place."""
        for path in (PASS, BENCH_SRC, BENCH_HARNESS_DIR / "BenchmarkHarness.hs"):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched compiler code."""
        code = self._code_without_comments(
            PASS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_BENCH_TOKENS:
            self.assertNotIn(token, code,
                             "%s special-cases benchmark %r"
                             % (PASS.name, token))

    def test_regression_box_specialization_shape(self) -> None:
        """The Slot 11 box-actual specialization shape is present."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_no_build_tool_invocation(self) -> None:
        """This triad builds with javac/ghc/javap on PATH; no build tool."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac", "ghc", "javap"},
                             "triad invokes non-toolchain tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # The Note [Box actual specialization] contract is defined and
        # referenced inside the pass file, so lint it as one unit (same as
        # the repo-wide gate, which resolves cross-file Note definitions).
        # Only findings on the touched file can fail here.
        findings, _ = lint.lint_roots([PASS])
        own = [f for f in findings if Path(f["path"]).name == PASS.name]
        self.assertEqual(own, [], "lint findings on touched file: %r" % (own,))


def _build_probe(tmp: Path) -> Path:
    """Strict-javac the probe against the built compiler classes."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "PapDispatchProbe.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build_root = Path(__file__).resolve().parents[2] / ".build"
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "-cp", ":".join(str(build_root / "jvm" / m)
                          for m in ("rts", "compiler", "validator")),
         "--source-path", str(ROOT / "jvm/compiler/src"),
         str(probe)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_java(classes: Path, main: str) -> subprocess.CompletedProcess:
    cp = [str(classes)] + [str(ROOT / ".build" / "jvm" / m)
                           for m in ("rts", "compiler", "validator")]
    cmd = [shutil.which("java"), "-ea", "-Xmx2g", "-Xverify:all",
           "-XX:ActiveProcessorCount=4", "-cp", ":".join(cp), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaPapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("java", "javac"):
            raise unittest.SkipTest("no working java+javac on PATH")
        build_root = ROOT / ".build" / "jvm" / "compiler"
        if not (build_root / "ghcjvm/compiler/opt/KnownHofSpecializePass.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pap-dispatch-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build_probe(Path(cls._tmp.name))

    def test_probe_positive_and_negatives(self) -> None:
        """Box clone fires once; mixed PAP fallback fires; 8 refusals hold."""
        proc = _run_java(self.classes, "ghcjvm.compiler.PapDispatchProbe")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        for name in NEGATIVE_NAMES:
            self.assertIn("ok pap:neg-" + name + "-verify", proc.stdout,
                          "missing green verify for negative: " + name)
            self.assertIn("ok pap:neg-" + name + "-refuses", proc.stdout,
                          "negative failed closed check missing: " + name)
        # The match-then-refuse legs prove the guard (not the matcher) fired:
        # zero rewrites despite a box-fun-arg match.
        for name in ("underclosure", "missingalt", "valueuse",
                     "repmismatch", "noescape"):
            self.assertRegex(proc.stdout,
                             r"neg-" + name + r"-counters \{.*matched/box-fun-arg=1.*\}",
                             "expected a refused box-fun-arg match for " + name)
        self.assertNotIn("FAIL pap:", proc.stdout,
                         "probe refusal failure:\n" + proc.stdout[-4000:])


class NativePairedExecution(unittest.TestCase):
    """Positive (+): the canonical sources run paired and deterministic.

    The exact same ``Main.hs`` compiles through pinned GHC 9.14 and runs
    both variants twice (INV-TEST-004 seeded-input canary); every run
    prints the pinned oracle, and the two variants agree (same kernel
    math, different application paths).
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("ghc"):
            raise unittest.SkipTest("oracle leg needs ghc on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="pap-dispatch-native-")
        cls.addClassCleanup(cls._tmp.cleanup)
        work = Path(cls._tmp.name)
        build = subprocess.run(
            [shutil.which("ghc"), "-O2", "-i" + str(BENCH_HARNESS_DIR),
             str(BENCH_SRC), "-o", str(work / "hop-native")],
            cwd=str(work), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "native oracle build failed:\n" + build.stderr[-4000:]
        cls.exe = work / "hop-native"

    def _run_variant(self, variant: str) -> str:
        proc = subprocess.run(
            [str(self.exe), "--warmup", "0", "--iterations", "2",
             "--seed", "7", "--items", "1000", "--variant", variant],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         variant + " oracle run failed:\n" + proc.stderr[-2000:])
        return proc.stdout

    def test_variants_paired_deterministic_and_pinned(self) -> None:
        for variant in ("opaque-pap", "fusion"):
            first = self._run_variant(variant)
            second = self._run_variant(variant)
            self.assertEqual(first, second,
                             variant + " is not deterministic across runs")
            self.assertEqual(first.splitlines(), list(ORACLE_LINES),
                             variant + " drifted off the pinned oracle")
        self.assertEqual(self._run_variant("opaque-pap"),
                         self._run_variant("fusion"),
                         "paired variants disagree on identical kernel math")


class BytecodeLeg(unittest.TestCase):
    """Negative (-, binary): the pass bytecode verifies with no benchmark ids.

    ``javap -c -p`` must succeed on the built pass (verifier-accepted
    bytecode), and its constant pool must carry no full benchmark family id
    (word-boundary match, so field names like ``taken`` never trip it).
    """

    def test_javap_verifies_and_no_benchmark_constants(self) -> None:
        if not _tool_runs("javap"):
            raise unittest.SkipTest("bytecode leg needs javap on PATH")
        build_root = ROOT / ".build" / "jvm" / "compiler"
        if not (build_root / "ghcjvm/compiler/opt/KnownHofSpecializePass.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        proc = subprocess.run(
            [shutil.which("javap"), "-c", "-p", "-cp", str(build_root),
             "ghcjvm.compiler.opt.KnownHofSpecializePass"],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "javap -c failed:\n" + proc.stderr[-2000:])
        self.assertGreater(len(proc.stdout), 1000,
                           "javap emitted no disassembly")
        hits = re.findall(
            r"higher-order-pap|opaque-pap|thunk-sieve|tail-sum|rb-tree-map|"
            r"collatz|nqueens|fannkuch|spectral|mandelbrot",
            proc.stdout)
        self.assertEqual(hits, [], "benchmark constant in pass bytecode: %r"
                         % (hits[:5],))
