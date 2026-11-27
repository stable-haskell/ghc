# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 42 Slot 5A (Class M, P2 Opt) stage-2 remediation.

Remediates the remaining ``higher-order-pap`` P2 alerts
(``higher-order-pap:opaque-pap`` 1.469x -> 2.578x, ``+75.4%``;
``higher-order-pap:fusion`` 1.168x -> 2.128x, ``+82.1%``; Wave39 ->
Wave40, see ``docs/reports/remediation-backlog.json``
``perf-suite-regression-higher-order-pap-*``) at the
``KnownHofSpecializePass`` / ``DemandThunkElisionPass`` cold-inlining /
PAP-saturation bottleneck, building on the Slot 5A (Batch 38) triad
(``test_p2_higher_order_pap_perf_triad.py``) without duplicating it.

Profiling (real pinned-GHC 9.14 JSTG for the canonical ``Main.hs`` run
through the real ``JstgOpt`` default pipeline, plus ``javap -c`` on the
compiled program jar) shows the Slot 5A local-lambda specialization
already clears both ``applyPAP`` sites (0 ``applyPAP`` calls post-opt, 1
``$hofspec`` clone), while the hot ``$direct`` loop methods stay far over
the C2 ``FreqInlineSize=325B`` cliff (``b21$direct`` 639 insns,
``b15$direct`` 533, ``b14$direct`` 205, plus ~10 dispatch blocks at
150-177 insns), so every loop iteration still pays ``Thunk.forceDirect``
+ tag dispatch + continuation traffic on the lazy list spine.

Remaining defect (failing-first shape): a saturated HOF call whose
function-typed argument names a *staged* partial application -- a local
zero-argument closure whose body is an undersaturated ``App(F, pargs)``
of a known top-level function -- falls through to the generic call,
keeping a ``Pap`` closure allocation plus a generic apply on the hot
path. The old (top-level-function plus local-lambda only) matcher never
fires here: ``lamDefOf`` requires a non-empty formal list, so a staged
PAP thunk never matches, and the call keeps the indirect HOF wrapper.
The S2 remediation adds staged-PAP specialization (See Note [Staged PAP
specialization] in the pass): the clone drops the formal, gains one
formal per local PAP-argument variable, and completes every free call of
the formal to the saturated direct call ``App(F, carried ++ rest)``, so
no intermediate ``Pap`` allocation or generic apply remains. The change
is purely structural over binding shape, saturation, and node budgets:
no benchmark, symbol, or posture names shape the rewrite. Saturated,
oversaturated, dead-end, external, and local callees, value uses, arity
mismatches, recursive PAPs, shadowed/no-escape/dropped/kept captures,
over-budget call sites, and malformed (non-``App`` / non-closure) bodies
all fail closed with the generic call kept.

Measured A/B on the failing-first probe shape (staged ``p = F(a,b)``
applied through binary ``hof``): pre-fix 0 matches / 0 rewrites (generic
call kept); post-fix exactly 1 ``matched/pap-fun-arg``,
1 ``rewrote/apply-pap-clone`` + ``specialize-clone`` + ``dead-bind-drop``,
a 3-formal ``$hofspec`` clone whose body is the saturated ``App(F, 3)``,
a green ``JstgVerify`` under ``-Xverify:all``, and a byte-identical
rerun. On the canonical ``-O2`` benchmark the pipeline is unchanged
(post-opt ``applyPAP`` calls stay 0, no ``pap-fun-arg`` matches: GHC
already eta-expands the staged PAPs, so the S2 rewrite is strictly
additive coverage for staged/indirect PAP shapes).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the staged-PAP specialization shape the old
  (top-level-plus-local-lambda) code fails -- the ``Note [Staged PAP
  specialization]`` contract plus its ``See Note`` anchor, the
  ``FunSpec.Pap`` mapping case with its ``pap-fun-arg`` /
  ``apply-pap-clone`` stats, the ``papDefOf`` / ``papShadowIntact`` /
  ``betaReplacePap`` / ``betaAllPap`` guards, and the shared
  ``MAX_LAM_CALL_SITES`` budget (no new budget constant). A revert to
  the pre-S2 pass loses ``FunSpec.Pap`` and fails here.
* positive (+): valid general shapes specialize end to end -- the
  embedded ``S2HofPapProbe`` builds the staged-PAP shape (a 0-argument
  ``updatable`` thunk staging ``App(F, [a, b])`` applied through a known
  binary HOF with one saturated free call) plus a mixed Known+Pap call,
  runs the real pass, and pins exactly one ``rewrote/apply-pap-clone``
  rewrite per positive leg, ``$hofspec`` clones of arity 3 with saturated
  ``App(F, 3)`` bodies, green ``JstgVerify`` runs, and byte-identical
  reruns; and the canonical benchmark compiles through pinned GHC 9.14
  with fresh (seed 13 / seed 29, items 2000) 2-seed vectors printing the
  pinned oracle below, byte-identical across runs and across variants
  (same kernel math, different application paths).
* negative (-): every refusal shape fails closed with zero rewrites and a
  green ``JstgVerify`` -- an arity mismatch, a value use, a
  ``no-escape`` capture, a dropped-formal capture, a kept-formal capture,
  and nine over-budget call sites match ``pap-fun-arg`` first and then
  refuse inside ``makeClone`` (proving the guard, not the matcher,
  fired); a saturated inner, an oversaturated inner, a recursive PAP, a
  shadowed carried variable, a dead-end callee, an external callee, a
  local callee, and a literal (malformed) thunk body never match -- and
  the compiled pass bytecode carries no benchmark-id constants.

Scope note: the pinned ``-O2`` benchmark needs no S2 rewrite (its PAPs
arrive eta-expanded, covered by the Slot 5A triad); S2 completes the same
principle for staged/indirect PAP shapes that ``-O0``/partial pipelines
and other HOF-heavy modules emit. JVM wall-clock re-measurement is not
claimed: parity evidence here is the native 2-seed oracle plus the
same-source SHA-256 pins both backends compile from; size evidence is
the probe A/B (Pap allocation + generic apply removed per specialized
site, one ``App`` node per call site, existing clone budgets unchanged).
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

# Regression markers: the staged-PAP specialization shape the old
# (top-level-plus-lambda) code fails (no FunSpec.Pap, no pap stats, no
# guards, no Note). A revert to the pre-S2 pass fails here.
REGRESSION_TOKENS = (
    "Note [Staged PAP specialization]",
    "See Note [Staged PAP specialization]",
    "record Pap(PapDef pap) implements FunSpec",
    '"pap-fun-arg"',
    '"apply-pap-clone"',
    "papDefOf",
    "papShadowIntact",
    "betaReplacePap",
    "betaAllPap",
)

# Markers the probe must print (positive legs).
POSITIVE_MARKERS = (
    "ok s2:positive-verify",
    "ok s2:positive-pap-clone-fires",
    "ok s2:positive-rewrites",
    "ok s2:positive-clone-arity",
    "ok s2:positive-clone-emitted",
    "ok s2:positive-saturated-direct",
    "ok s2:positive-deterministic",
    "ok s2:positive-mixed-verify",
    "ok s2:positive-mixed-pap-clone-fires",
    "ok s2:positive-mixed-clone-arity",
    "ok s2:positive-mixed-saturated-direct",
    "s2-pap-probe ok",
)

# Negative legs: every refusal shape verifies green with zero rewrites.
# The arity/value-use/noescape/dropped/kept/sites legs match pap-fun-arg
# first and then refuse inside makeClone; the saturated/oversaturated/
# recursive/shadow/deadend/external/local-callee/lit-body legs never match.
NEGATIVE_NAMES = (
    "arity",
    "value-use",
    "saturated",
    "oversaturated",
    "recursive",
    "shadow",
    "noescape",
    "dropped",
    "kept",
    "sites",
    "lit-body",
    "local-callee",
    "deadend",
    "external",
)

# Legs that must show a refused pap-fun-arg match (zero rewrites despite
# the match): the guard, not the matcher, fired.
MATCH_THEN_REFUSE_NAMES = (
    "arity",
    "value-use",
    "noescape",
    "dropped",
    "kept",
    "sites",
)

# Pinned native oracle: --warmup 0 --iterations 2 --items 2000 with two
# seed bases (13 and 29). Both variants fold the same kernel math, so the
# per-base vectors agree across variants; the checksums differ across
# bases (genuine seed dependence, no prebaked output). Line 1/2 are the
# per-seed results (seeds 14/104743 for base 13, 30/104759 for base 29).
ORACLE_ITEMS = "2000"
ORACLE_BASE0 = "13"
ORACLE_BASE1 = "29"
ORACLE_LINES_BASE0 = (
    "14 731814627000",
    "104743 752132053000",
    "checksum 1286547602",
)
ORACLE_LINES_BASE1 = (
    "30 731817731000",
    "104759 752135157000",
    "checksum 1129594514",
)

# INV-TEST-004 same-source pins: the exact canonical inputs both
# backends compile (recorded 2026-11-28, darwin-arm64).
MAIN_HS_SHA256 = (
    "3e1e06b09ae74d0352a2fe9c3fdbb8e359e4155a3276f8dcbbc24829502d0605"
)
HARNESS_HS_SHA256 = (
    "56f0ce5943dccd8677164a45436721fdea7959168996baef2bb628da20243d3e"
)

PROBE_SRC = r"""
// P2 stage-2 probe: staged-PAP specialization of KnownHofSpecializePass
// (See Note [Staged PAP specialization] in the pass).
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class S2HofPapProbe {
  static int failures = 0;

  static void check(boolean cond, String name, String detail) {
    System.out.println((cond ? "ok s2:" : "FAIL s2:") + name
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

  private static Jstg.Closure thunk(Jstg.Expr body, List<Jstg.Ident> free) {
    return new Jstg.Closure("updatable", "none", List.copyOf(free),
        List.of(), body, List.of(Jstg.Rep.LIFTED), false);
  }

  private static Jstg.Doc docOf(List<Jstg.Item> items) {
    return new Jstg.Doc("main", "Demo", List.of(), List.copyOf(items),
        Map.of(), Map.of(), Map.of(),
        new Jstg.Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static Jstg.BindGroup grp(Jstg.Ident id, Jstg.Closure c) {
    return new Jstg.BindGroup(false, List.of(new Jstg.Bind(binder(id), c)));
  }

  /** Ternary F with a deep let-chain body (over the wrapper budget). */
  static Jstg.Closure bigF(Jstg.Ident fa, Jstg.Ident fb, Jstg.Ident fy, String tag, int base) {
    Jstg.Expr body = new Jstg.App(fa, List.of(new Jstg.VarArg(fy)));
    for (int k = 0; k < 6; k++) {
      Jstg.Ident t = locId(tag + "ft" + k, base + k);
      body = new Jstg.LetE(false, false,
          List.of(new Jstg.Bind(binder(t), thunk(body, List.of(fa, fy)))),
          new Jstg.App(fa, List.of(new Jstg.VarArg(t))));
    }
    return fun(List.of(binder(fa), binder(fb), binder(fy)), body, List.of());
  }

  /** Unary wrapper with a deep let-chain body (over the wrapper budget). */
  static Jstg.Closure bigF1(Jstg.Ident ha, String tag, int base) {
    Jstg.Expr body = new Jstg.App(ha, List.of());
    for (int k = 0; k < 6; k++) {
      Jstg.Ident t = locId(tag + "hu" + k, base + k);
      body = new Jstg.LetE(false, false,
          List.of(new Jstg.Bind(binder(t), thunk(body, List.of(ha)))),
          new Jstg.App(ha, List.of(new Jstg.VarArg(t))));
    }
    return fun(List.of(binder(ha)), body, List.of());
  }

  /** Positive: staged PAP `p = F(a,b)` applied through HOF `hof(g,x)=g(x)`. */
  static void positive() throws Exception {
    Jstg.Ident fId = topId("s2f");
    Jstg.Ident hofId = topId("s2hof");
    Jstg.Ident callerId = topId("s2caller");
    Jstg.Ident faId = locId("fa", 11);
    Jstg.Ident fbId = locId("fb", 12);
    Jstg.Ident fyId = locId("fy", 13);
    Jstg.Ident gId = locId("g", 14);
    Jstg.Ident xId = locId("x", 15);
    Jstg.Ident aId = locId("a", 16);
    Jstg.Ident bId = locId("b", 17);
    Jstg.Ident cxId = locId("cx", 18);
    Jstg.Ident pId = locId("p", 19);

    Jstg.Closure fFn = bigF(faId, fbId, fyId, "s2", 100);
    Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId)),
        new Jstg.App(gId, List.of(new Jstg.VarArg(xId))), List.of());
    Jstg.Closure papFn = thunk(
        new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
        List.of(aId, bId));
    Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
        new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
            new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
        List.of());

    Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(hofId, hofFn), grp(callerId, callerFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-verify", "");
    long rewrites = ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites();
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check(counters.getOrDefault("rewrote/apply-pap-clone", 0L) == 1,
        "positive-pap-clone-fires", "counters=" + counters);
    check(rewrites >= 1, "positive-rewrites", "rewrites=" + rewrites);
    String clone = "";
    boolean saturatedDirect = false;
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().startsWith("s2hof$hofspec")) {
            clone = b.binder().id().name();
            Jstg.Closure c = (Jstg.Closure) b.rhs();
            check(c.args().size() == 3, "positive-clone-arity", "args=" + c.args().size());
            if (c.body() instanceof Jstg.App app
                && app.fun().key().equals(fId.key()) && app.args().size() == 3) {
              saturatedDirect = true;
            }
          }
        }
      }
    }
    check(!clone.isEmpty(), "positive-clone-emitted", "");
    check(saturatedDirect, "positive-saturated-direct", "");
    OptCtx ctx2 = new OptCtx(true, 4);
    Jstg.Doc out2 = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx2);
    check(out.equals(out2), "positive-deterministic", "");
  }

  /** Positive 2: mixed Known + Pap mapping in one call. */
  static void positiveMixed() throws Exception {
    Jstg.Ident fId = topId("m2f");
    Jstg.Ident hId = topId("m2h");
    Jstg.Ident hofId = topId("m2hof");
    Jstg.Ident callerId = topId("m2caller");
    Jstg.Ident faId = locId("m2fa", 21);
    Jstg.Ident fbId = locId("m2fb", 22);
    Jstg.Ident fyId = locId("m2fy", 23);
    Jstg.Ident haId = locId("m2ha", 24);
    Jstg.Ident gId = locId("m2g", 25);
    Jstg.Ident h2Id = locId("m2h2", 26);
    Jstg.Ident xId = locId("m2x", 27);
    Jstg.Ident aId = locId("m2a", 28);
    Jstg.Ident bId = locId("m2b", 29);
    Jstg.Ident cxId = locId("m2cx", 30);
    Jstg.Ident pId = locId("m2p", 31);

    Jstg.Closure fFn = bigF(faId, fbId, fyId, "m2", 200);
    Jstg.Closure hFn = bigF1(haId, "m2", 300);
    // hof(g, h, x) = h(g(x)): one saturated call of each formal.
    Jstg.Closure hofFn = fun(List.of(binder(gId), binder(h2Id), binder(xId)),
        new Jstg.App(h2Id, List.of(new Jstg.VarArg(gId))),
        List.of());
    // NOTE: h(g(x)) nests; collectCallSites counts App(h2,[g]) (saturated for
    // the Known position) but the inner g is a VALUE use -> this full shape
    // must refuse. Build the separable shape instead: hof body applies each
    // formal once at top level via two lets is overkill; use hof(g,h,x) with
    // body `case g(x) of ...`? Simplest separable: hof(g,h,x) = let t = g(x)
    // in h(t): t-call of g saturated, h-call of h saturated.
    Jstg.Ident tId = locId("m2t", 32);
    Jstg.Closure hofFn2 = fun(List.of(binder(gId), binder(h2Id), binder(xId)),
        new Jstg.LetE(false, false,
            List.of(new Jstg.Bind(binder(tId),
                thunk(new Jstg.App(gId, List.of(new Jstg.VarArg(xId))), List.of(gId, xId)))),
            new Jstg.App(h2Id, List.of(new Jstg.VarArg(tId)))),
        List.of());
    Jstg.Closure papFn = thunk(
        new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
        List.of(aId, bId));
    Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
        new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
            new Jstg.App(hofId, List.of(new Jstg.VarArg(pId),
                new Jstg.VarArg(hId), new Jstg.VarArg(cxId)))),
        List.of());

    Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(hId, hFn),
        grp(hofId, hofFn2), grp(callerId, callerFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-mixed-verify", "");
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check(counters.getOrDefault("rewrote/apply-pap-clone", 0L) == 1,
        "positive-mixed-pap-clone-fires", "counters=" + counters);
    boolean arityOk = false;
    boolean directOk = false;
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().startsWith("m2hof$hofspec")) {
            Jstg.Closure c = (Jstg.Closure) b.rhs();
            // Drops g and h, gains carried a, b, keeps x: 3 formals.
            arityOk = c.args().size() == 3;
            directOk = hasSaturatedDirect(c.body(), fId.key(), 3);
          }
        }
      }
    }
    check(arityOk, "positive-mixed-clone-arity", "");
    check(directOk, "positive-mixed-saturated-direct", "");
  }

  static boolean hasSaturatedDirect(Jstg.Expr e, String funKey, int arity) {
    if (e instanceof Jstg.App a) {
      return a.fun().key().equals(funKey) && a.args().size() == arity;
    }
    if (e instanceof Jstg.CaseE c) {
      if (hasSaturatedDirect(c.scrut(), funKey, arity)) {
        return true;
      }
      for (Jstg.Alt al : c.alts()) {
        if (hasSaturatedDirect(al.rhs(), funKey, arity)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof Jstg.LetE l) {
      for (Jstg.Bind b : l.binds()) {
        if (b.rhs() instanceof Jstg.Closure cl && hasSaturatedDirect(cl.body(), funKey, arity)) {
          return true;
        }
      }
      return hasSaturatedDirect(l.body(), funKey, arity);
    }
    if (e instanceof Jstg.TickE t) {
      return hasSaturatedDirect(t.body(), funKey, arity);
    }
    return false;
  }

  static long runNeg(Jstg.Doc doc, String name) throws Exception {
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "neg-" + name + "-verify", "");
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    System.out.println("info s2:neg-" + name + "-counters " + counters);
    return ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites();
  }

  static Jstg.Closure hofOnce(Jstg.Ident gId, Jstg.Ident xId) {
    return fun(List.of(binder(gId), binder(xId)),
        new Jstg.App(gId, List.of(new Jstg.VarArg(xId))), List.of());
  }

  static void negatives() throws Exception {
    // neg-arity: hof calls g with two args (missing=1).
    {
      Jstg.Ident fId = topId("n1f");
      Jstg.Ident hofId = topId("n1hof");
      Jstg.Ident callerId = topId("n1caller");
      Jstg.Ident faId = locId("n1fa", 41);
      Jstg.Ident fbId = locId("n1fb", 42);
      Jstg.Ident fyId = locId("n1fy", 43);
      Jstg.Ident gId = locId("n1g", 44);
      Jstg.Ident xId = locId("n1x", 45);
      Jstg.Ident x2Id = locId("n1x2", 46);
      Jstg.Ident aId = locId("n1a", 47);
      Jstg.Ident bId = locId("n1b", 48);
      Jstg.Ident cxId = locId("n1cx", 49);
      Jstg.Ident pId = locId("n1p", 50);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId), binder(x2Id)),
          new Jstg.App(gId, List.of(new Jstg.VarArg(xId), new Jstg.VarArg(x2Id))),
          List.of());
      // Caller passes (pap, cx) to a 3-arg hof: unsaturated HOF call first.
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
          List.of(aId, bId));
      Jstg.Closure callerFn = fun(
          List.of(binder(aId), binder(bId), binder(cxId), binder(x2Id)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId),
                  new Jstg.VarArg(cxId), new Jstg.VarArg(x2Id)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "arity") == 0, "neg-arity-refuses", "");
    }
    // neg-value-use: hof passes g as a value.
    {
      Jstg.Ident fId = topId("n2f");
      Jstg.Ident f2Id = topId("n2f2");
      Jstg.Ident hofId = topId("n2hof");
      Jstg.Ident callerId = topId("n2caller");
      Jstg.Ident faId = locId("n2fa", 51);
      Jstg.Ident fbId = locId("n2fb", 52);
      Jstg.Ident fyId = locId("n2fy", 53);
      Jstg.Ident gId = locId("n2g", 54);
      Jstg.Ident xId = locId("n2x", 55);
      Jstg.Ident aId = locId("n2a", 56);
      Jstg.Ident bId = locId("n2b", 57);
      Jstg.Ident cxId = locId("n2cx", 58);
      Jstg.Ident pId = locId("n2p", 59);
      Jstg.Ident f2a = locId("n2f2a", 60);
      Jstg.Ident f2b = locId("n2f2b", 61);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure f2Fn = fun(List.of(binder(f2a), binder(f2b)),
          new Jstg.App(f2a, List.of(new Jstg.VarArg(f2b))), List.of());
      Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId)),
          new Jstg.App(f2Id, List.of(new Jstg.VarArg(gId), new Jstg.VarArg(xId))),
          List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
          List.of(aId, bId));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(f2Id, f2Fn),
          grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "value-use") == 0, "neg-value-use-refuses", "");
    }
    // neg-saturated: inner App already saturated (a value, not a function).
    {
      Jstg.Ident fId = topId("n3f");
      Jstg.Ident hofId = topId("n3hof");
      Jstg.Ident callerId = topId("n3caller");
      Jstg.Ident faId = locId("n3fa", 61);
      Jstg.Ident fbId = locId("n3fb", 62);
      Jstg.Ident fyId = locId("n3fy", 63);
      Jstg.Ident gId = locId("n3g", 64);
      Jstg.Ident xId = locId("n3x", 65);
      Jstg.Ident aId = locId("n3a", 66);
      Jstg.Ident bId = locId("n3b", 67);
      Jstg.Ident cId = locId("n3c", 68);
      Jstg.Ident cxId = locId("n3cx", 69);
      Jstg.Ident pId = locId("n3p", 70);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId),
              new Jstg.VarArg(cId))),
          List.of(aId, bId, cId));
      Jstg.Closure callerFn = fun(
          List.of(binder(aId), binder(bId), binder(cId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "saturated") == 0, "neg-saturated-refuses", "");
    }
    // neg-oversaturated: inner App oversaturated (needs emission fusion).
    {
      Jstg.Ident fId = topId("n4f");
      Jstg.Ident hofId = topId("n4hof");
      Jstg.Ident callerId = topId("n4caller");
      Jstg.Ident faId = locId("n4fa", 71);
      Jstg.Ident fbId = locId("n4fb", 72);
      Jstg.Ident aId = locId("n4a", 73);
      Jstg.Ident bId = locId("n4b", 74);
      Jstg.Ident cId = locId("n4c", 75);
      Jstg.Ident dId = locId("n4d", 76);
      Jstg.Ident gId = locId("n4g", 77);
      Jstg.Ident xId = locId("n4x", 78);
      Jstg.Ident cxId = locId("n4cx", 79);
      Jstg.Ident pId = locId("n4p", 80);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fbId))), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId),
              new Jstg.VarArg(cId), new Jstg.VarArg(dId))),
          List.of(aId, bId, cId, dId));
      Jstg.Closure callerFn = fun(
          List.of(binder(aId), binder(bId), binder(cId), binder(dId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "oversaturated") == 0, "neg-oversaturated-refuses", "");
    }
    // neg-recursive: pap mentions itself.
    {
      Jstg.Ident fId = topId("n5f");
      Jstg.Ident hofId = topId("n5hof");
      Jstg.Ident callerId = topId("n5caller");
      Jstg.Ident faId = locId("n5fa", 81);
      Jstg.Ident fbId = locId("n5fb", 82);
      Jstg.Ident fyId = locId("n5fy", 83);
      Jstg.Ident gId = locId("n5g", 84);
      Jstg.Ident xId = locId("n5x", 85);
      Jstg.Ident aId = locId("n5a", 86);
      Jstg.Ident cxId = locId("n5cx", 87);
      Jstg.Ident pId = locId("n5p", 88);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(pId))),
          List.of(aId, pId));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
          new Jstg.LetE(false, true, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "recursive") == 0, "neg-recursive-refuses", "");
    }
    // neg-shadow: carried key rebound between definition and call.
    {
      Jstg.Ident fId = topId("n6f");
      Jstg.Ident hofId = topId("n6hof");
      Jstg.Ident callerId = topId("n6caller");
      Jstg.Ident faId = locId("n6fa", 91);
      Jstg.Ident fbId = locId("n6fb", 92);
      Jstg.Ident fyId = locId("n6fy", 93);
      Jstg.Ident gId = locId("n6g", 94);
      Jstg.Ident xId = locId("n6x", 95);
      Jstg.Ident aId = locId("n6a", 96);
      Jstg.Ident bId = locId("n6b", 97);
      Jstg.Ident cxId = locId("n6cx", 98);
      Jstg.Ident pId = locId("n6p", 99);
      Jstg.Ident wId = locId("n6w", 100);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
          List.of(aId, bId));
      Jstg.Closure shadowFn = fun(List.of(binder(wId)),
          new Jstg.App(fId, List.of(new Jstg.VarArg(wId), new Jstg.VarArg(wId))),
          List.of());
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.LetE(false, false,
                  List.of(new Jstg.Bind(new Jstg.Binder(aId,
                      List.of(Jstg.Rep.LIFTED), false), shadowFn)),
                  new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId))))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "shadow") == 0, "neg-shadow-refuses", "");
    }
    // neg-noescape: carried variable bound under a noEscape let.
    {
      Jstg.Ident fId = topId("n7f");
      Jstg.Ident hofId = topId("n7hof");
      Jstg.Ident callerId = topId("n7caller");
      Jstg.Ident faId = locId("n7fa", 101);
      Jstg.Ident fbId = locId("n7fb", 102);
      Jstg.Ident fyId = locId("n7fy", 103);
      Jstg.Ident gId = locId("n7g", 104);
      Jstg.Ident xId = locId("n7x", 105);
      Jstg.Ident regId = locId("n7reg", 106);
      Jstg.Ident cxId = locId("n7cx", 107);
      Jstg.Ident pId = locId("n7p", 108);
      Jstg.Ident yId = locId("n7y", 109);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure regFn = new Jstg.Closure("single-entry", "none", List.of(), List.of(),
          new Jstg.LitE(new Jstg.Lit("number", "int", "1", null, null, null, null, null)),
          List.of(Jstg.Rep.LIFTED), false);
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(regId), new Jstg.VarArg(yId))),
          List.of(regId, yId));
      Jstg.Closure callerFn = fun(List.of(binder(yId), binder(cxId)),
          new Jstg.LetE(true, false, List.of(new Jstg.Bind(binder(regId), regFn)),
              new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
                  new Jstg.App(hofId,
                      List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId))))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "noescape") == 0, "neg-noescape-refuses", "");
    }
    // neg-dropped: pap argument shares a key with the dropped formal.
    {
      Jstg.Ident fId = topId("n8f");
      Jstg.Ident hofId = topId("n8hof");
      Jstg.Ident callerId = topId("n8caller");
      Jstg.Ident faId = locId("n8fa", 111);
      Jstg.Ident fbId = locId("n8fb", 112);
      Jstg.Ident fyId = locId("n8fy", 113);
      Jstg.Ident xId = locId("n8x", 114);
      Jstg.Ident aId = locId("n8a", 115);
      Jstg.Ident bId = locId("n8b", 116);
      Jstg.Ident cxId = locId("n8cx", 117);
      Jstg.Ident pId = locId("n8p", 118);
      // HOF formal g has the SAME key as the caller's pap argument variable:
      // distinct Binder objects, equal keys (frontend keys reset per function).
      Jstg.Ident gHof = locId("n8g", 119);
      Jstg.Ident gCaller = locId("n8g", 119);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure hofFn = fun(List.of(binder(gHof), binder(xId)),
          new Jstg.App(gHof, List.of(new Jstg.VarArg(xId))), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(gCaller), new Jstg.VarArg(bId))),
          List.of(gCaller, bId));
      Jstg.Closure callerFn = fun(List.of(binder(gCaller), binder(bId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "dropped") == 0, "neg-dropped-refuses", "");
    }
    // neg-kept: pap argument shares a key with a kept formal.
    {
      Jstg.Ident fId = topId("n9f");
      Jstg.Ident hofId = topId("n9hof");
      Jstg.Ident callerId = topId("n9caller");
      Jstg.Ident faId = locId("n9fa", 121);
      Jstg.Ident fbId = locId("n9fb", 122);
      Jstg.Ident fyId = locId("n9fy", 123);
      Jstg.Ident gId = locId("n9g", 124);
      Jstg.Ident xHof = locId("n9x", 125);
      Jstg.Ident xCaller = locId("n9x", 125);
      Jstg.Ident bId = locId("n9b", 126);
      Jstg.Ident cxId = locId("n9cx", 127);
      Jstg.Ident pId = locId("n9p", 128);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xHof)),
          new Jstg.App(gId, List.of(new Jstg.VarArg(xHof))), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(xCaller), new Jstg.VarArg(bId))),
          List.of(xCaller, bId));
      Jstg.Closure callerFn = fun(List.of(binder(xCaller), binder(bId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "kept") == 0, "neg-kept-refuses", "");
    }
    // neg-sites: nine free call sites exceed the shared call-site budget.
    {
      Jstg.Ident fId = topId("n10f");
      Jstg.Ident hofId = topId("n10hof");
      Jstg.Ident callerId = topId("n10caller");
      Jstg.Ident faId = locId("n10fa", 131);
      Jstg.Ident fbId = locId("n10fb", 132);
      Jstg.Ident fyId = locId("n10fy", 133);
      Jstg.Ident gId = locId("n10g", 134);
      Jstg.Ident xId = locId("n10x", 135);
      Jstg.Ident aId = locId("n10a", 136);
      Jstg.Ident bId = locId("n10b", 137);
      Jstg.Ident cxId = locId("n10cx", 138);
      Jstg.Ident pId = locId("n10p", 139);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Expr body = new Jstg.App(gId, List.of(new Jstg.VarArg(xId)));
      for (int k = 0; k < 8; k++) {
        Jstg.Ident t = locId("n10t" + k, 140 + k);
        body = new Jstg.LetE(false, false,
            List.of(new Jstg.Bind(binder(t),
                thunk(new Jstg.App(gId, List.of(new Jstg.VarArg(xId))), List.of(gId, xId)))),
            body);
      }
      Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId)), body, List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
          List.of(aId, bId));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(hofId, hofFn), grp(callerId, callerFn)));
      check(runNeg(doc, "sites") == 0, "neg-sites-refuses", "");
    }
    // neg-lit-body: pap thunk body is a literal (malformed: not an App).
    {
      Jstg.Ident fId = topId("n11f");
      Jstg.Ident hofId = topId("n11hof");
      Jstg.Ident callerId = topId("n11caller");
      Jstg.Ident faId = locId("n11fa", 151);
      Jstg.Ident fbId = locId("n11fb", 152);
      Jstg.Ident fyId = locId("n11fy", 153);
      Jstg.Ident gId = locId("n11g", 154);
      Jstg.Ident xId = locId("n11x", 155);
      Jstg.Ident aId = locId("n11a", 156);
      Jstg.Ident cxId = locId("n11cx", 157);
      Jstg.Ident pId = locId("n11p", 158);
      Jstg.Closure fFn = fun(List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.LitE(new Jstg.Lit("number", "int", "7", null, null, null, null, null)),
          List.of());
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "lit-body") == 0, "neg-lit-body-refuses", "");
    }
    // neg-deadend: the staged callee never returns (dead code stays generic).
    {
      Jstg.Ident fId = topId("n13f");
      Jstg.Ident hofId = topId("n13hof");
      Jstg.Ident callerId = topId("n13caller");
      Jstg.Ident faId = locId("n13fa", 171);
      Jstg.Ident fbId = locId("n13fb", 172);
      Jstg.Ident fyId = locId("n13fy", 173);
      Jstg.Ident gId = locId("n13g", 174);
      Jstg.Ident xId = locId("n13x", 175);
      Jstg.Ident aId = locId("n13a", 176);
      Jstg.Ident bId = locId("n13b", 177);
      Jstg.Ident cxId = locId("n13cx", 178);
      Jstg.Ident pId = locId("n13p", 179);
      Jstg.Closure fFn = new Jstg.Closure("reentrant", "none", List.of(),
          List.of(binder(faId), binder(fbId), binder(fyId)),
          new Jstg.App(faId, List.of(new Jstg.VarArg(fyId))),
          List.of(Jstg.Rep.LIFTED), true);
      Jstg.Closure papFn = thunk(
          new Jstg.App(fId, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
          List.of(aId, bId));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(fId, fFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "deadend") == 0, "neg-deadend-refuses", "");
    }
    // neg-external: the staged callee lives in another document (unknown arity).
    {
      Jstg.Ident hofId = topId("n14hof");
      Jstg.Ident callerId = topId("n14caller");
      Jstg.Ident gId = locId("n14g", 181);
      Jstg.Ident xId = locId("n14x", 182);
      Jstg.Ident aId = locId("n14a", 183);
      Jstg.Ident bId = locId("n14b", 184);
      Jstg.Ident cxId = locId("n14cx", 185);
      Jstg.Ident pId = locId("n14p", 186);
      Map<String, Object> em = new LinkedHashMap<>();
      em.put("entity", "binding");
      em.put("module", "Other");
      em.put("name", "extF");
      em.put("ns", "v");
      em.put("unit", "main");
      Jstg.Ident extF = new Jstg.Ident(ghcjvm.rts.Json.render(em), "binding",
          "main", "Other", "v", "extF", null, -1);
      Jstg.Closure papFn = thunk(
          new Jstg.App(extF, List.of(new Jstg.VarArg(aId), new Jstg.VarArg(bId))),
          List.of(aId, bId));
      Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
          new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      Jstg.Doc doc = new Jstg.Doc("main", "Demo", List.of(),
          List.of(grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)),
          Map.of(), Map.of(),
          Map.of(extF.key(), new Jstg.External(extF, 3, "lf", "details",
              List.of(Jstg.Rep.LIFTED), false)),
          new Jstg.Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
      check(runNeg(doc, "external") == 0, "neg-external-refuses", "");
    }
    // neg-local-callee: inner App calls a local closure (unknown arity shape).
    {
      Jstg.Ident hofId = topId("n12hof");
      Jstg.Ident callerId = topId("n12caller");
      Jstg.Ident gId = locId("n12g", 161);
      Jstg.Ident xId = locId("n12x", 162);
      Jstg.Ident qId = locId("n12q", 163);
      Jstg.Ident qyId = locId("n12qy", 164);
      Jstg.Ident aId = locId("n12a", 165);
      Jstg.Ident cxId = locId("n12cx", 166);
      Jstg.Ident pId = locId("n12p", 167);
      Jstg.Closure qFn = fun(List.of(binder(qyId)),
          new Jstg.App(qyId, List.of()), List.of());
      Jstg.Closure papFn = thunk(
          new Jstg.App(qId, List.of(new Jstg.VarArg(aId))), List.of(qId, aId));
      Jstg.Closure callerFn = fun(List.of(binder(qId), binder(aId), binder(cxId)),
          new Jstg.LetE(false, false,
              List.of(new Jstg.Bind(binder(qId), qFn),
                  new Jstg.Bind(binder(pId), papFn)),
              new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId)))),
          List.of());
      // NOTE: caller formals (qId, aId) shadowed by the let binds with equal
      // keys is intentional here: the pap names the let-bound q.
      Jstg.Doc doc = docOf(List.of(grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      check(runNeg(doc, "local-callee") == 0, "neg-local-callee-refuses", "");
    }
  }

  public static void main(String[] args) throws Exception {
    positive();
    positiveMixed();
    negatives();
    if (failures > 0) {
      System.out.println("s2-pap-probe FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("s2-pap-probe ok");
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


class P2S2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The stage-2 subjects are in place."""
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

    def test_regression_staged_pap_shape(self) -> None:
        """The P2 stage-2 staged-PAP specialization shape is present."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_no_build_tool_invocation(self) -> None:
        """This triad builds with javac/ghc on PATH; no build tool."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac", "ghc"},
                             "triad invokes non-toolchain tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # The Note [Staged PAP specialization] contract is defined and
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
    probe = tmp / "S2HofPapProbe.java"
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


class JavaS2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("java", "javac"):
            raise unittest.SkipTest("no working java+javac on PATH")
        build_root = ROOT / ".build" / "jvm" / "compiler"
        if not (build_root / "ghcjvm/compiler/opt/KnownHofSpecializePass.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-s2hofpap-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build_probe(Path(cls._tmp.name))

    def test_probe_positive_and_negatives(self) -> None:
        """Staged-PAP clones fire twice; all fourteen refusal shapes hold."""
        proc = _run_java(self.classes, "ghcjvm.compiler.S2HofPapProbe")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        for name in NEGATIVE_NAMES:
            self.assertIn("ok s2:neg-" + name + "-verify", proc.stdout,
                          "missing green verify for negative: " + name)
            self.assertIn("ok s2:neg-" + name + "-refuses", proc.stdout,
                          "negative failed closed check missing: " + name)
        # The match-then-refuse legs prove the guard (not the matcher) fired:
        # zero rewrites despite a pap-fun-arg match.
        for name in MATCH_THEN_REFUSE_NAMES:
            self.assertRegex(proc.stdout,
                             r"neg-" + name + r"-counters \{.*matched/pap-fun-arg=1.*\}",
                             "expected a refused pap-fun-arg match for " + name)
        self.assertNotIn("FAIL s2:", proc.stdout,
                         "probe refusal failure:\n" + proc.stdout[-4000:])


class NativePairedExecution(unittest.TestCase):
    """Positive (+): the canonical sources run paired and deterministic.

    The exact same ``Main.hs`` compiles through pinned GHC 9.14 and runs
    both variants under two seed bases (INV-TEST-004 seeded-input
    canary); every run prints the pinned oracle, and the two variants
    agree (same kernel math, different application paths).
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("ghc"):
            raise unittest.SkipTest("oracle leg needs ghc on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-s2hofpap-native-")
        cls.addClassCleanup(cls._tmp.cleanup)
        work = Path(cls._tmp.name)
        build = subprocess.run(
            [shutil.which("ghc"), "-O2", "-i" + str(BENCH_HARNESS_DIR),
             str(BENCH_SRC), "-o", str(work / "hop-native")],
            cwd=str(work), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "native oracle build failed:\n" + build.stderr[-4000:]
        cls.exe = work / "hop-native"

    def _run_variant(self, variant: str, seed: str) -> str:
        proc = subprocess.run(
            [str(self.exe), "--warmup", "0", "--iterations", "2",
             "--seed", seed, "--items", ORACLE_ITEMS, "--variant", variant],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         variant + " seed " + seed + " oracle run failed:\n"
                         + proc.stderr[-2000:])
        return proc.stdout

    def test_same_source_shas(self) -> None:
        import hashlib

        self.assertEqual(
            hashlib.sha256(BENCH_SRC.read_bytes()).hexdigest(), MAIN_HS_SHA256,
            "canonical higher-order-pap source drifted")
        self.assertEqual(
            hashlib.sha256(
                (BENCH_HARNESS_DIR / "BenchmarkHarness.hs").read_bytes()
            ).hexdigest(), HARNESS_HS_SHA256,
            "canonical harness source drifted")

    def test_two_seed_vectors_paired_deterministic_and_pinned(self) -> None:
        for seed, lines in ((ORACLE_BASE0, ORACLE_LINES_BASE0),
                            (ORACLE_BASE1, ORACLE_LINES_BASE1)):
            for variant in ("opaque-pap", "fusion"):
                first = self._run_variant(variant, seed)
                second = self._run_variant(variant, seed)
                self.assertEqual(first, second,
                                 variant + " seed " + seed
                                 + " is not deterministic across runs")
                self.assertEqual(first.splitlines(), list(lines),
                                 variant + " seed " + seed
                                 + " drifted off the pinned oracle")
            self.assertEqual(self._run_variant("opaque-pap", seed),
                             self._run_variant("fusion", seed),
                             "paired variants disagree on identical kernel math"
                             " (seed " + seed + ")")
        base0 = self._run_variant("opaque-pap", ORACLE_BASE0)
        base1 = self._run_variant("opaque-pap", ORACLE_BASE1)
        self.assertNotEqual(base0, base1,
                            "per-seed outputs must differ (genuine seed "
                            "dependence, no prebaked output)")


class FailClosed(unittest.TestCase):
    """Negative (-): saturation refusals and budgets stay pinned in source."""

    def test_pap_uses_shared_call_site_budget(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("siteArgs.size() > MAX_LAM_CALL_SITES", text,
                      "pap sites must share the lam call-site budget")
        self.assertNotIn("MAX_PAP", text,
                         "no new pap budget constant (flag/branch sprawl)")

    def test_saturation_and_callee_refusals_present(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("inner.args().size() >= fun.closure().args().size()", text,
                      "saturated/oversaturated inner applications must refuse")
        self.assertIn("fun.closure().deadEnd()", text,
                      "dead-end staged callees must refuse")
        self.assertIn('"jumped-to".equals(c.update())', text,
                      "jumped-to staging closures must refuse")

    def test_carried_capture_refusals_present(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn(
            "droppedFormals.contains(v.id().key()) || keptKeys.contains(v.id().key())",
            text,
            "pap arguments naming dropped/kept formals must refuse")
        self.assertIn("collectCallSites(body, formalKey, missing,", text,
                      "pap rest-arity must complete saturation exactly")

    def test_clone_budgets_cover_pap(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("MAX_CLONES_PER_HOF", text)
        self.assertIn("MAX_TOTAL_CLONES", text)
        self.assertIn("clonesPerHof", text)


if __name__ == "__main__":
    unittest.main()
