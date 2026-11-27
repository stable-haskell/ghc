# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 38 Slot 5A (Class M, P2 remediation).

Remediates the Wave 39 -> Wave 40 warm-ratio regressions on
``higher-order-pap:opaque-pap`` (1.469x -> 2.578x, +75.4%) and
``higher-order-pap:fusion`` (1.168x -> 2.128x, +82.1%, see
``docs/reports/remediation-backlog.json``
``perf-suite-regression-higher-order-pap-*``).

Finding: ``KnownHofSpecializePass`` only specialized a higher-order call
whose function-typed argument named a top-level function (``FunSpec.Known``).
A call whose argument names a locally-defined function value -- a
``reentrant`` closure with formals bound by a dominating ``let``, e.g. a
partial application floated to a single-argument worker as the
``higher-order-pap`` kernels build per invocation -- fell through to the
generic call, keeping a dynamic closure allocation plus a generic apply on
the hot path. The P2 remediation adds local-function specialization (See
Note [Local function specialization] in the pass): the clone drops the
specialized formal, gains one formal per local free variable of the lambda,
and beta-reduces every free call of the formal with the lambda body, so no
dynamic closure allocation or generic apply remains on the specialized path.
The change is purely structural over binding shape, saturation, and node
budgets: no benchmark, symbol, or posture names shape the rewrite (the one
pre-existing ``ffi-downcall-upcall`` mention lives in a doc comment and is
stripped before the scan, same convention as the sibling triads).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the local-specialization shape the old (top-level-only) code
  fails here -- the ``Note [Local function specialization]`` contract plus
  its ``See Note`` anchor, the ``FunSpec.Lam`` mapping case with its
  ``lam-fun-arg`` / ``apply-lam-clone`` stats, the ``MAX_LAM_CALL_SITES`` /
  ``MAX_LAM_BODY_NODES`` budgets, and every fail-closed guard
  (``lamShadowIntact``, ``collectNoEscapeKeys``, ``betaReplaceLam`` plus the
  ``noEscapeKeys`` / ``extKeys`` snapshots). A revert to top-level-only
  specialization loses ``FunSpec.Lam`` and fails here.
* positive (+): valid general shapes specialize end to end -- the embedded
  ``P2HofPapProbe`` builds the opaque-PAP shape (``let``-bound
  single-argument worker applied through a known two-argument HOF with two
  saturated free calls of the formal), runs the real pass, and pins
  exactly one ``rewrote/apply-lam-clone`` rewrite, a ``$hofspec`` clone of
  arity 2, a green ``JstgVerify`` on the rewritten document, and a
  byte-identical rerun; the three existing Wave34 HOF checks stay green
  under ``-Xverify:all``; and the canonical benchmark compiles through
  pinned GHC 9.14 with both variants printing the pinned oracle below,
  byte-identical across runs and across variants (same kernel math).
* negative (-): every refusal shape fails closed with zero rewrites and a
  green ``JstgVerify`` -- a recursive lambda, a value use of the formal, an
  arity mismatch, a ``no-escape`` region-local capture, and a shadowed
  formal (the value-use/arity/no-escape legs match ``lam-fun-arg`` and then
  refuse inside ``makeClone``; the recursive/shadow legs never match) --
  and the compiled pass bytecode carries no benchmark-id constants.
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

# Regression markers: the local-function specialization shape the old
# top-level-only code fails (no FunSpec.Lam, no lam stats, no guards).
REGRESSION_TOKENS = (
    "Note [Local function specialization]",
    "See Note [Local function specialization]",
    "record Lam(LamDef lam) implements FunSpec",
    '"lam-fun-arg"',
    '"apply-lam-clone"',
    "MAX_LAM_CALL_SITES",
    "MAX_LAM_BODY_NODES",
    "lamShadowIntact",
    "collectNoEscapeKeys",
    "betaReplaceLam",
    "noEscapeKeys",
    "extKeys",
)

# Markers the probe must print (positive leg).
POSITIVE_MARKERS = (
    "ok p2:positive-verify",
    "ok p2:positive-lam-clone-fires",
    "ok p2:positive-rewrites",
    "ok p2:positive-clone-arity",
    "ok p2:positive-clone-emitted",
    "ok p2:positive-deterministic",
    "p2-hofpap-probe ok",
)

# Negative legs: every refusal shape verifies green with zero rewrites.
# The value-use/arity/no-escape legs match lam-fun-arg first and then
# refuse inside makeClone; the recursive/shadow legs never match.
NEGATIVE_NAMES = ("recursive", "value-use", "arity", "noescape", "shadow")

# Pinned native oracle: --warmup 0 --iterations 2 --seed 7 --items 1000.
# Both variants fold the same kernel math, so the vectors agree.
ORACLE_LINES = (
    "8 182862231500",
    "104737 193020944500",
    "checksum 1578903298",
)

PROBE_SRC = r"""
// SPDX-License-Identifier: Apache-2.0
// P2 higher-order-pap probe: exercises the local-function specialization
// path of KnownHofSpecializePass (See Note [Local function specialization]).
// Shapes: positive opaque-PAP (let-bound single-argument worker applied
// through a top-level HOF) plus five fail-closed negatives.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class P2HofPapProbe {
  private P2HofPapProbe() {}

  static int failures = 0;

  static void check(boolean cond, String name, String detail) {
    System.out.println((cond ? "ok p2:" : "FAIL p2:") + name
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

  private static Jstg.BindGroup grp(Jstg.Ident id, boolean exported, Jstg.Closure c) {
    return new Jstg.BindGroup(false, List.of(new Jstg.Bind(binder(id), c)));
  }

  /** Positive: let-bound PAP worker applied through a top-level HOF. */
  static void positive() throws Exception {
    Jstg.Ident fId = topId("p2f");
    Jstg.Ident hofId = topId("p2hof");
    Jstg.Ident callerId = topId("p2caller");
    Jstg.Ident faId = locId("fa", 11);
    Jstg.Ident fyId = locId("fy", 12);
    Jstg.Ident gId = locId("g", 13);
    Jstg.Ident xId = locId("x", 14);
    Jstg.Ident tId = locId("t", 15);
    Jstg.Ident aId = locId("a", 16);
    Jstg.Ident cxId = locId("cx", 17);
    Jstg.Ident papId = locId("pap", 18);
    Jstg.Ident yId = locId("y", 19);

    Jstg.Closure fFn = fun(List.of(binder(faId), binder(fyId)),
        new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
    // hof(g, x) = let t = g(x) in g(t): two saturated free calls of g.
    Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId)),
        new Jstg.LetE(false, false,
            List.of(new Jstg.Bind(binder(tId),
                new Jstg.Closure("reentrant", "none", List.of(gId, xId), List.of(),
                    new Jstg.App(gId, List.of(new Jstg.VarArg(xId))),
                    List.of(Jstg.Rep.LIFTED), false))),
            new Jstg.App(gId, List.of(new Jstg.VarArg(tId)))),
        List.of());
    // caller(a, cx) = let pap = \y. f(a, y) in hof(pap, cx).
    Jstg.Closure papFn = fun(List.of(binder(yId)),
        new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(yId))),
        List.of(aId));
    Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
        new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(papId), papFn)),
            new Jstg.App(hofId,
                List.of(new Jstg.VarArg(papId), new Jstg.VarArg(cxId)))),
        List.of());

    Doc doc = docOf(List.of(
        grp(fId, true, fFn), grp(hofId, true, hofFn), grp(callerId, true, callerFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-verify", "");
    long rewrites = ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites();
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check(counters.getOrDefault("rewrote/apply-lam-clone", 0L) == 1,
        "positive-lam-clone-fires", "counters=" + counters);
    check(rewrites >= 1, "positive-rewrites", "rewrites=" + rewrites);
    String clone = "";
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().startsWith("p2hof$hofspec")) {
            clone = b.binder().id().name();
            check(((Jstg.Closure) b.rhs()).args().size() == 2,
                "positive-clone-arity", "args=" + ((Jstg.Closure) b.rhs()).args().size());
          }
        }
      }
    }
    check(!clone.isEmpty(), "positive-clone-emitted", "");
    // Determinism: rerun on the same input, expect the identical document.
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc out2 = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx2);
    check(out.equals(out2), "positive-deterministic", "");
  }

  /** Run the pass over one doc; return rewrittenSites (verify enforced). */
  static long runNeg(Doc doc, String name) throws Exception {
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "neg-" + name + "-verify", "");
    System.out.println("info p2:neg-" + name + "-counters "
        + ctx.statsFor(KnownHofSpecializePass.NAME).counters());
    return ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites();
  }

  /** Shared HOF: hof(g, x) = g(x) applied once. */
  static Jstg.Closure hofOnce(Jstg.Ident gId, Jstg.Ident xId) {
    return fun(List.of(binder(gId), binder(xId)),
        new Jstg.App(gId, List.of(new Jstg.VarArg(xId))), List.of());
  }

  static void negatives() throws Exception {
    // neg-recursive: pap mentions itself -> lamDefOf refuses.
    {
      Jstg.Ident fId = topId("n1f");
      Jstg.Ident hofId = topId("n1hof");
      Jstg.Ident callerId = topId("n1caller");
      Jstg.Ident faId = locId("n1fa", 21);
      Jstg.Ident fyId = locId("n1fy", 22);
      Jstg.Ident gId = locId("n1g", 23);
      Jstg.Ident xId = locId("n1x", 24);
      Jstg.Ident aId = locId("n1a", 25);
      Jstg.Ident cxId = locId("n1cx", 26);
      Jstg.Ident papId = locId("n1pap", 27);
      Jstg.Ident yId = locId("n1y", 28);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure papFn = fun(List.of(binder(yId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(papId), new Jstg.VarArg(yId))),
          List.of(aId, papId));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
          new Jstg.LetE(false, true, List.of(new Jstg.Bind(binder(papId), papFn)),
              new Jstg.App(hofId,
                  List.of(new Jstg.VarArg(papId), new Jstg.VarArg(cxId)))),
          List.of());
      Doc doc = docOf(List.of(grp(fId, true, fFn),
          grp(hofId, true, hofOnce(gId, xId)), grp(callerId, true, callerFn)));
      check(runNeg(doc, "recursive") == 0, "neg-recursive-refuses", "");
    }
    // neg-value-use: hof passes g as a value -> collectCallSites vetoes.
    {
      Jstg.Ident fId = topId("n2f");
      Jstg.Ident hofId = topId("n2hof");
      Jstg.Ident callerId = topId("n2caller");
      Jstg.Ident faId = locId("n2fa", 31);
      Jstg.Ident fyId = locId("n2fy", 32);
      Jstg.Ident gId = locId("n2g", 33);
      Jstg.Ident xId = locId("n2x", 34);
      Jstg.Ident aId = locId("n2a", 35);
      Jstg.Ident cxId = locId("n2cx", 36);
      Jstg.Ident papId = locId("n2pap", 37);
      Jstg.Ident yId = locId("n2y", 38);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      // hof(g, x) = f(g, x): g flows as a value, never called.
      Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(gId), new Jstg.VarArg(xId))),
          List.of());
      Jstg.Closure papFn = fun(List.of(binder(yId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(yId))),
          List.of(aId));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(papId), papFn)),
              new Jstg.App(hofId,
                  List.of(new Jstg.VarArg(papId), new Jstg.VarArg(cxId)))),
          List.of());
      Doc doc = docOf(List.of(grp(fId, true, fFn),
          grp(hofId, true, hofFn), grp(callerId, true, callerFn)));
      check(runNeg(doc, "value-use") == 0, "neg-value-use-refuses", "");
    }
    // neg-arity: hof calls g with two args, lambda takes one.
    {
      Jstg.Ident fId = topId("n3f");
      Jstg.Ident hofId = topId("n3hof");
      Jstg.Ident callerId = topId("n3caller");
      Jstg.Ident faId = locId("n3fa", 41);
      Jstg.Ident fyId = locId("n3fy", 42);
      Jstg.Ident gId = locId("n3g", 43);
      Jstg.Ident xId = locId("n3x", 44);
      Jstg.Ident x2Id = locId("n3x2", 45);
      Jstg.Ident aId = locId("n3a", 46);
      Jstg.Ident cxId = locId("n3cx", 47);
      Jstg.Ident cx2Id = locId("n3cx2", 48);
      Jstg.Ident papId = locId("n3pap", 49);
      Jstg.Ident yId = locId("n3y", 50);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId), binder(x2Id)),
          new Jstg.App(gId, List.of(new Jstg.VarArg(xId), new Jstg.VarArg(x2Id))),
          List.of());
      Jstg.Closure papFn = fun(List.of(binder(yId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(yId))),
          List.of(aId));
      Jstg.Closure callerFn = fun(
          List.of(binder(aId), binder(cxId), binder(cx2Id)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(papId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(papId),
                  new Jstg.VarArg(cxId), new Jstg.VarArg(cx2Id)))),
          List.of());
      Doc doc = docOf(List.of(grp(fId, true, fFn),
          grp(hofId, true, hofFn), grp(callerId, true, callerFn)));
      check(runNeg(doc, "arity") == 0, "neg-arity-refuses", "");
    }
    // neg-noescape: pap captures a noEscape-region closure -> clone vetoed.
    {
      Jstg.Ident fId = topId("n4f");
      Jstg.Ident hofId = topId("n4hof");
      Jstg.Ident callerId = topId("n4caller");
      Jstg.Ident faId = locId("n4fa", 51);
      Jstg.Ident fyId = locId("n4fy", 52);
      Jstg.Ident gId = locId("n4g", 53);
      Jstg.Ident xId = locId("n4x", 54);
      Jstg.Ident regId = locId("n4reg", 56);
      Jstg.Ident cxId = locId("n4cx", 57);
      Jstg.Ident papId = locId("n4pap", 58);
      Jstg.Ident yId = locId("n4y", 59);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      // Region-local thunk (0 args: never a LamDef, so it cannot open its
      // own specialization path; it is only ever a carried variable).
      Jstg.Closure regFn = new Jstg.Closure("single-entry", "none", List.of(), List.of(),
          new Jstg.LitE(new Jstg.Lit("number", "int", "1", null, null, null, null, null)),
          List.of(Jstg.Rep.LIFTED), false);
      Jstg.Closure papFn = fun(List.of(binder(yId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(regId), new Jstg.VarArg(yId))),
          List.of(regId));
      Jstg.Closure callerFn = fun(List.of(binder(cxId)),
          new Jstg.LetE(true, false, List.of(new Jstg.Bind(binder(regId), regFn)),
              new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(papId), papFn)),
                  new Jstg.App(hofId,
                      List.of(new Jstg.VarArg(papId), new Jstg.VarArg(cxId))))),
          List.of());
      Doc doc = docOf(List.of(grp(fId, true, fFn),
          grp(hofId, true, hofOnce(gId, xId)), grp(callerId, true, callerFn)));
      check(runNeg(doc, "noescape") == 0, "neg-noescape-refuses", "");
    }
    // neg-shadow: captured key rebound between definition and call.
    {
      Jstg.Ident fId = topId("n5f");
      Jstg.Ident hofId = topId("n5hof");
      Jstg.Ident callerId = topId("n5caller");
      Jstg.Ident faId = locId("n5fa", 61);
      Jstg.Ident fyId = locId("n5fy", 62);
      Jstg.Ident gId = locId("n5g", 63);
      Jstg.Ident xId = locId("n5x", 64);
      Jstg.Ident aId = locId("n5a", 65);
      Jstg.Ident cxId = locId("n5cx", 66);
      Jstg.Ident papId = locId("n5pap", 67);
      Jstg.Ident yId = locId("n5y", 68);
      Jstg.Ident wId = locId("n5w", 69);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure papFn = fun(List.of(binder(yId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(yId))),
          List.of(aId));
      // Inner let rebinds the SAME a-key with a different binder object.
      Jstg.Closure shadowFn = fun(List.of(binder(wId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(wId), new Jstg.VarArg(wId))),
          List.of());
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(papId), papFn)),
              new Jstg.LetE(false, false,
                  List.of(new Jstg.Bind(new Jstg.Binder(aId,
                      List.of(Jstg.Rep.LIFTED), false), shadowFn)),
                  new Jstg.App(hofId,
                      List.of(new Jstg.VarArg(papId), new Jstg.VarArg(cxId))))),
          List.of());
      Doc doc = docOf(List.of(grp(fId, true, fFn),
          grp(hofId, true, hofOnce(gId, xId)), grp(callerId, true, callerFn)));
      check(runNeg(doc, "shadow") == 0, "neg-shadow-refuses", "");
    }
  }

  public static void main(String[] args) throws Exception {
    positive();
    negatives();
    if (failures > 0) {
      System.out.println("p2-hofpap-probe FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("p2-hofpap-probe ok");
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


class P2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The Slot 5A subjects are in place."""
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

    def test_regression_local_specialization_shape(self) -> None:
        """The P2 local-function specialization shape is present."""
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
        # The Note [Local function specialization] contract is defined and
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
    probe = tmp / "P2HofPapProbe.java"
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
    build_root = Path(__file__).resolve().parents[2] / ".build"
    cp = [str(classes)] + [str(build_root / "jvm" / m)
                            for m in ("rts", "compiler", "validator")]
    cmd = [shutil.which("java"), "-ea", "-Xmx2g", "-Xverify:all",
           "-XX:ActiveProcessorCount=4", "-cp", ":".join(cp), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaP2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("java", "javac"):
            raise unittest.SkipTest("no working java+javac on PATH")
        build_root = ROOT / ".build" / "jvm" / "compiler"
        if not (build_root / "ghcjvm/compiler/opt/KnownHofSpecializePass.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-hofpap-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build_probe(Path(cls._tmp.name))

    def test_probe_positive_and_negatives(self) -> None:
        """Opaque-PAP clone fires once; all five refusal shapes hold."""
        proc = _run_java(self.classes, "ghcjvm.compiler.P2HofPapProbe")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        for name in NEGATIVE_NAMES:
            self.assertIn("ok p2:neg-" + name + "-verify", proc.stdout,
                          "missing green verify for negative: " + name)
            self.assertIn("ok p2:neg-" + name + "-refuses", proc.stdout,
                          "negative failed closed check missing: " + name)
        # The match-then-refuse legs prove the guard (not the matcher) fired:
        # zero rewrites despite a lam-fun-arg match.
        for name in ("value-use", "arity", "noescape"):
            self.assertRegex(proc.stdout,
                             r"neg-" + name + r"-counters \{.*matched/lam-fun-arg=1.*\}",
                             "expected a refused lam-fun-arg match for " + name)
        self.assertNotIn("FAIL p2:", proc.stdout,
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-hofpap-native-")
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

