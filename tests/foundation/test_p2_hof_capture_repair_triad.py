# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the 45-5A (``jvm-performance``, P2) capture-repair finish.

Finishes the uncommitted ``KnownHofSpecializePass.java`` WIP left behind by
the previous run (44-5B hit its timeout with the edit in the working tree):
a capture-list repair sweep (``repairLocalCapture`` / ``recaptureBind`` /
``recaptureExpr`` / ``collectUsedKeys``) that runs after every round that
rewrote something (or landed clones the previous round) and recomputes
every nested closure ``free`` list exactly.

Remaining defect (failing-first shape): a ``Lam`` / ``Pap`` call-site
rewrite swaps the specialized function argument for the lambda's carried
variables, so any local closure enclosing the rewritten call may reference
newly captured locals (carried variables, including a mutually-recursive
sibling of the specialized lambda) while its recorded ``free`` list still
names the old argument. Without the sweep the pass emits a document whose
nested ``free`` lists disagree with the rewritten bodies: a missing entry
fails ``JstgVerify`` Rule 3 ("referenced in ... closure body but missing
from free=") and -- with lint off -- silently miscompiles the closure
layout, while a stale entry pointlessly retains a dead variable and its
wrapper allocation. The old (pre-WIP) code fails exactly this way on the
probe below: the stale wrapper (``free=[x]``, body referencing ``c``) is
rejected by the verifier.

The remediation recomputes each closure's ``free`` as exactly the set of
referenced outer locals: entries still referenced keep their order and
identity, newly referenced locals are appended in first-use order, and
unreferenced entries are dropped. The walk is purely structural (binding
shape and saturation only, never benchmark names, labels, or modules),
runs to a fixpoint-free single pass because capture sets compose, returns
the input list unchanged when every list is already exact (unaffected
documents stay byte-identical), and fails closed -- it never invents an
identity (an unresolvable key keeps the old list so a later lint still
flags the underlying rewrite exactly as before).

Measured A/B on the failing-first probe shape (unary local lambda applied
through a binary HOF inside a wrapper closure): pre-fix the stale document
(``free=[x]`` with the body referencing ``c``) fails ``JstgVerify``;
post-fix the pass reports exactly 1 ``matched/capture-repair`` +
``rewrote/capture-repair``, the wrapper ``free`` is repaired ``[lam, x]``
-> ``[x, c]`` (order-preserving), the ``$hofspec`` clone keeps arity 2
with a saturated direct body, ``JstgVerify`` is green, and a rerun is
byte-identical.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the stale-capture shape the pre-WIP code emits -- the
  hand-built stale document (45-5A reproducer) is rejected by
  ``JstgVerify`` with "missing from free", proving the defect is real and
  verification catches it; plus the ``repairLocalCapture`` /
  ``capture-repair`` / ``recaptureBind`` / ``recaptureExpr`` /
  ``collectUsedKeys`` source markers. A revert to the pre-WIP pass loses
  the sweep and fails here.
* positive (+): valid general shapes specialize end to end -- the
  embedded ``HofCaptureProbe`` builds a local-lambda call inside a wrapper
  plus a staged-PAP call inside a wrapper, runs the real pass, and pins
  exactly one ``rewrote/capture-repair`` rewrite per positive leg,
  order-preserving repaired ``free`` lists (``[x, c]`` and ``[cx, a]``),
  ``$hofspec`` clones of arity 2 with saturated direct bodies, green
  ``JstgVerify`` runs, and byte-identical reruns.
* negative (-): every refusal shape holds with zero repairs and a green
  ``JstgVerify`` -- a clean top-level Known-function specialization fires
  its clone but records no ``capture-repair`` (no spurious churn on exact
  documents), a document with no specializable sites comes back
  byte-identical with zero rewrites, and a self-recursive lambda refuses
  (``lamDefOf`` occurs-check) with zero rewrites. Corrupt/stale inputs
  fail closed deterministically: the stale wrapper never verifies.

Scope note: this triad is a compiler-correctness triad, not a benchmark
perf triad -- no benchmark sources, no native oracles, and no wall-clock
claims. JVM execution evidence is the probe A/B (stale RED vs repaired
GREEN) plus the repaired-document verify runs.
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

# Regression markers: the capture-repair sweep the pre-WIP code lacks.
# A revert removing the sweep fails here (no repairLocalCapture, no
# capture-repair stats, no recapture helpers, no fail-closed identity).
REGRESSION_TOKENS = (
    "repairLocalCapture",
    '"capture-repair"',
    "recaptureBind",
    "recaptureExpr",
    "collectUsedKeys",
)

# Markers the probe must print (positive legs).
POSITIVE_MARKERS = (
    "ok cap:positive-lam-verify",
    "ok cap:positive-lam-capture-repair-fires",
    "ok cap:positive-lam-rewrites",
    "ok cap:positive-lam-clone-arity",
    "ok cap:positive-lam-clone-emitted",
    "ok cap:positive-lam-saturated-direct",
    "ok cap:positive-lam-wrap-free-exact",
    "ok cap:positive-lam-deterministic",
    "ok cap:positive-pap-verify",
    "ok cap:positive-pap-capture-repair-fires",
    "ok cap:positive-pap-clone-arity",
    "ok cap:positive-pap-saturated-direct",
    "ok cap:positive-pap-wrap-free-exact",
    "ok cap:positive-pap-deterministic",
    "ok cap:regression-stale-refused",
    "cap-capture-probe ok",
)

# Negative legs: green verify plus a pinned no-repair outcome each.
NEGATIVE_CHECKS = (
    ("clean-toponly", "no-repair"),
    ("no-spec", "untouched"),
    ("recursive-lam", "refuses"),
)

# This correctness triad names no benchmark family; still, benchmark ids
# must never shape the touched compiler code (INV-TEST-004). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_BENCH_TOKENS = (
    "rb-tree-map",
    "rb_tree_map",
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
)

PROBE_SRC = r"""
// 45-5A probe: capture-list repair (repairLocalCapture) in KnownHofSpecializePass.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.JstgVerifyException;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class HofCaptureProbe {
  static int failures = 0;

  static void check(boolean cond, String name, String detail) {
    System.out.println((cond ? "ok cap:" : "FAIL cap:") + name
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

  /** Binary F with a deep let-chain body (over the wrapper budget). */
  static Jstg.Closure bigF2(Jstg.Ident fa, Jstg.Ident fb, String tag, int base) {
    Jstg.Expr body = new Jstg.App(fa, List.of(new Jstg.VarArg(fb)));
    for (int k = 0; k < 6; k++) {
      Jstg.Ident t = locId(tag + "ft" + k, base + k);
      body = new Jstg.LetE(false, false,
          List.of(new Jstg.Bind(binder(t), thunk(body, List.of(fa, fb)))),
          new Jstg.App(fa, List.of(new Jstg.VarArg(t))));
    }
    return fun(List.of(binder(fa), binder(fb)), body, List.of());
  }

  static List<String> freeKeys(Jstg.Closure c) {
    List<String> out = new ArrayList<>();
    for (Jstg.Ident f : c.free()) {
      out.add(f.key());
    }
    return out;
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

  /** Positive: local lambda applied through HOF inside a wrapper closure. */
  static void positiveLam() throws Exception {
    Jstg.Ident kId = topId("ck");
    Jstg.Ident hofId = topId("chof");
    Jstg.Ident callerId = topId("ccaller");
    Jstg.Ident faId = locId("cfa", 501);
    Jstg.Ident fbId = locId("cfb", 502);
    Jstg.Ident fId = locId("cf", 503);
    Jstg.Ident xhId = locId("cxh", 504);
    Jstg.Ident yId = locId("cy", 505);
    Jstg.Ident cId = locId("cc", 506);
    Jstg.Ident xId = locId("cx", 507);
    Jstg.Ident lamId = locId("clam", 508);
    Jstg.Ident wrapId = locId("cwrap", 509);

    Jstg.Closure kFn = bigF2(faId, fbId, "ck", 600);
    Jstg.Closure hofFn = fun(List.of(binder(fId), binder(xhId)),
        new Jstg.App(fId, List.of(new Jstg.VarArg(xhId))), List.of());
    // lam =\y. ck(y, c), free=[c].
    Jstg.Closure lamFn = fun(List.of(binder(yId)),
        new Jstg.App(kId, List.of(new Jstg.VarArg(yId), new Jstg.VarArg(cId))),
        List.of(cId));
    // wrap = hof(lam, x), free=[lam, x]; nested under lam (sequential lets nest).
    Jstg.Closure wrapFn = fun(List.of(),
        new Jstg.App(hofId, List.of(new Jstg.VarArg(lamId), new Jstg.VarArg(xId))),
        List.of(lamId, xId));
    Jstg.Closure callerFn = fun(List.of(binder(cId), binder(xId)),
        new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(lamId), lamFn)),
            new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(wrapId), wrapFn)),
                new Jstg.App(wrapId, List.of()))),
        List.of());

    Jstg.Doc doc = docOf(List.of(grp(kId, kFn), grp(hofId, hofFn), grp(callerId, callerFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-lam-verify", "");
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check(counters.getOrDefault("matched/capture-repair", 0L) == 1
        && counters.getOrDefault("rewrote/capture-repair", 0L) == 1,
        "positive-lam-capture-repair-fires", "counters=" + counters);
    check(ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites() >= 1,
        "positive-lam-rewrites",
        "rewrites=" + ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites());
    boolean arityOk = false;
    boolean directOk = false;
    boolean freeOk = false;
    boolean emitted = false;
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().startsWith("chof$hofspec")) {
            emitted = true;
            Jstg.Closure c = (Jstg.Closure) b.rhs();
            arityOk = c.args().size() == 2;
            directOk = hasSaturatedDirect(c.body(), kId.key(), 2);
          }
          if (b.binder().id().name().equals("ccaller") && b.rhs() instanceof Jstg.Closure cc
              && cc.body() instanceof Jstg.LetE outer && outer.body() instanceof Jstg.LetE inner
              && inner.binds().size() == 1
              && inner.binds().get(0).rhs() instanceof Jstg.Closure wc) {
            // Order-preserving repair: [lam, x] -> [x, c].
            freeOk = freeKeys(wc).equals(List.of(xId.key(), cId.key()));
          }
        }
      }
    }
    check(emitted, "positive-lam-clone-emitted", "");
    check(arityOk, "positive-lam-clone-arity", "");
    check(directOk, "positive-lam-saturated-direct", "");
    check(freeOk, "positive-lam-wrap-free-exact", "");
    OptCtx ctx2 = new OptCtx(true, 4);
    Jstg.Doc out2 = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx2);
    check(out.equals(out2), "positive-lam-deterministic", "");
  }

  /** Positive: staged PAP applied through HOF inside a wrapper closure. */
  static void positivePap() throws Exception {
    Jstg.Ident fId = topId("ppf");
    Jstg.Ident hofId = topId("pphof");
    Jstg.Ident callerId = topId("ppcaller");
    Jstg.Ident faId = locId("pfa", 521);
    Jstg.Ident fbId = locId("pfb", 522);
    Jstg.Ident gId = locId("pg", 523);
    Jstg.Ident xId = locId("px", 524);
    Jstg.Ident aId = locId("pa", 525);
    Jstg.Ident bId = locId("pb", 526);
    Jstg.Ident cxId = locId("pcx", 527);
    Jstg.Ident pId = locId("pp", 528);
    Jstg.Ident wrapId = locId("pwrap", 529);

    Jstg.Closure fFn = bigF2(faId, fbId, "pk", 700);
    Jstg.Closure hofFn = fun(List.of(binder(gId), binder(xId)),
        new Jstg.App(gId, List.of(new Jstg.VarArg(xId))), List.of());
    // p = F(a) staged PAP (strictly undersaturated: binary F), free=[a].
    Jstg.Closure papFn = thunk(
        new Jstg.App(fId, List.of(new Jstg.VarArg(aId))),
        List.of(aId));
    // wrap = hof(p, cx), free=[p, cx]; nested under p.
    Jstg.Closure wrapFn = fun(List.of(),
        new Jstg.App(hofId, List.of(new Jstg.VarArg(pId), new Jstg.VarArg(cxId))),
        List.of(pId, cxId));
    Jstg.Closure callerFn = fun(List.of(binder(aId), binder(bId), binder(cxId)),
        new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(pId), papFn)),
            new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(wrapId), wrapFn)),
                new Jstg.App(wrapId, List.of()))),
        List.of());

    Jstg.Doc doc = docOf(List.of(grp(fId, fFn), grp(hofId, hofFn), grp(callerId, callerFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-pap-verify", "");
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    check(counters.getOrDefault("matched/capture-repair", 0L) == 1
        && counters.getOrDefault("rewrote/capture-repair", 0L) == 1,
        "positive-pap-capture-repair-fires", "counters=" + counters);
    boolean arityOk = false;
    boolean directOk = false;
    boolean freeOk = false;
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().startsWith("pphof$hofspec")) {
            Jstg.Closure c = (Jstg.Closure) b.rhs();
            // Drops g, gains carried a, keeps x: 2 formals.
            arityOk = c.args().size() == 2;
            directOk = hasSaturatedDirect(c.body(), fId.key(), 2);
          }
          if (b.binder().id().name().equals("ppcaller") && b.rhs() instanceof Jstg.Closure cc
              && cc.body() instanceof Jstg.LetE outer && outer.body() instanceof Jstg.LetE inner
              && inner.binds().size() == 1
              && inner.binds().get(0).rhs() instanceof Jstg.Closure wc) {
            // Order-preserving repair: [p, cx] -> [cx, a].
            freeOk = freeKeys(wc).equals(List.of(cxId.key(), aId.key()));
          }
        }
      }
    }
    check(arityOk, "positive-pap-clone-arity", "");
    check(directOk, "positive-pap-saturated-direct", "");
    check(freeOk, "positive-pap-wrap-free-exact", "");
    OptCtx ctx2 = new OptCtx(true, 4);
    Jstg.Doc out2 = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx2);
    check(out.equals(out2), "positive-pap-deterministic", "");
  }

  /**
   * Regression: the stale document the pre-WIP code emits (rewritten call
   * but the old free list) is rejected by the verifier -- the defect is
   * real and verification catches it.
   */
  static void regressionStale() throws Exception {
    Jstg.Ident kId = topId("sk");
    Jstg.Ident cloneId = topId("skclone");
    Jstg.Ident callerId = topId("scaller");
    Jstg.Ident faId = locId("sfa", 541);
    Jstg.Ident fbId = locId("sfb", 542);
    Jstg.Ident cId = locId("sc", 543);
    Jstg.Ident xId = locId("sx", 544);
    Jstg.Ident wrapId = locId("swrap", 545);

    Jstg.Closure kFn = bigF2(faId, fbId, "sk", 800);
    Jstg.Closure cloneFn = fun(List.of(binder(cId), binder(xId)),
        new Jstg.App(kId, List.of(new Jstg.VarArg(xId), new Jstg.VarArg(cId))), List.of());
    // Stale: body references c, but free still names only x.
    Jstg.Closure staleWrap = fun(List.of(),
        new Jstg.App(cloneId, List.of(new Jstg.VarArg(cId), new Jstg.VarArg(xId))),
        List.of(xId));
    Jstg.Closure staleCaller = fun(List.of(binder(cId), binder(xId)),
        new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(wrapId), staleWrap)),
            new Jstg.App(wrapId, List.of())),
        List.of());
    Jstg.Doc stale = docOf(List.of(grp(kId, kFn), grp(cloneId, cloneFn), grp(callerId, staleCaller)));
    boolean refused = false;
    String detail = "";
    try {
      JstgVerify.verify(stale);
    } catch (JstgVerifyException e) {
      refused = e.getMessage() != null && e.getMessage().contains("missing from free");
      detail = String.valueOf(e.getMessage());
    }
    check(refused, "regression-stale-refused", detail);
  }

  static OptCtx runNeg(Jstg.Doc doc, String name) throws Exception {
    OptCtx ctx = new OptCtx(true, 4);
    Jstg.Doc out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    JstgVerify.verify(out);
    check(true, "neg-" + name + "-verify", "");
    Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
    System.out.println("info cap:neg-" + name + "-counters " + new java.util.TreeMap<>(counters));
    return ctx;
  }

  static Jstg.Closure hofOnce(Jstg.Ident gId, Jstg.Ident xId) {
    return fun(List.of(binder(gId), binder(xId)),
        new Jstg.App(gId, List.of(new Jstg.VarArg(xId))), List.of());
  }

  static void negatives() throws Exception {
    // neg-clean-toponly: Known-function specialization at the top level (no
    // enclosing local closure). The clone fires, but no capture repair may
    // fire: exact documents stay untouched by the sweep.
    {
      Jstg.Ident kfId = topId("tkf");
      Jstg.Ident hofId = topId("tkhof");
      Jstg.Ident callerId = topId("tkcaller");
      Jstg.Ident uId = locId("tku", 551);
      Jstg.Ident gId = locId("tkg", 552);
      Jstg.Ident xId = locId("tkx", 553);
      Jstg.Ident cxId = locId("tkcx", 554);
      Jstg.Closure kfFn = fun(List.of(binder(uId)),
          new Jstg.App(uId, List.of()), List.of());
      Jstg.Closure callerFn = fun(List.of(binder(cxId)),
          new Jstg.App(hofId, List.of(new Jstg.VarArg(kfId), new Jstg.VarArg(cxId))),
          List.of());
      Jstg.Doc doc = docOf(List.of(grp(kfId, kfFn),
          grp(hofId, hofOnce(gId, xId)), grp(callerId, callerFn)));
      OptCtx ctx = runNeg(doc, "clean-toponly");
      Map<String, Long> counters = ctx.statsFor(KnownHofSpecializePass.NAME).counters();
      check(counters.getOrDefault("rewrote/apply-clone", 0L) == 1,
          "neg-clean-toponly-clone-fires", "counters=" + counters);
      check(!counters.containsKey("matched/capture-repair")
          && !counters.containsKey("rewrote/capture-repair"),
          "neg-clean-toponly-no-repair", "counters=" + counters);
    }
    // neg-no-spec: no specializable sites at all. The document comes back
    // byte-identical with zero rewrites.
    {
      Jstg.Ident hofId = topId("tnhof");
      Jstg.Ident callerId = topId("tncaller");
      Jstg.Ident gId = locId("tng", 561);
      Jstg.Ident xId = locId("tnx", 562);
      Jstg.Ident fId = locId("tnf", 563);
      Jstg.Ident xhId = locId("tnxh", 564);
      Jstg.Closure callerFn = fun(List.of(binder(gId), binder(xId)),
          new Jstg.App(hofId, List.of(new Jstg.VarArg(gId), new Jstg.VarArg(xId))),
          List.of());
      Jstg.Doc doc = docOf(List.of(
          grp(hofId, hofOnce(fId, xhId)), grp(callerId, callerFn)));
      OptCtx ctx = runNeg(doc, "no-spec");
      check(ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites() == 0,
          "neg-no-spec-untouched", "");
    }
    // neg-recursive-lam: a self-recursive lambda is not a function value
    // (lamDefOf occurs-check). Zero rewrites, green verify.
    {
      Jstg.Ident hofId = topId("trhof");
      Jstg.Ident callerId = topId("trcaller");
      Jstg.Ident gId = locId("trg", 571);
      Jstg.Ident xId = locId("trx", 572);
      Jstg.Ident fId = locId("trf", 573);
      Jstg.Ident xhId = locId("trxh", 574);
      Jstg.Ident yId = locId("try", 575);
      Jstg.Ident lamId = locId("trlam", 576);
      Jstg.Ident wrapId = locId("trwrap", 577);
      Jstg.Ident cId = locId("trc", 578);
      // Self-recursive: body names its own binder; free lists its own key
      // (rec-group Rule 3), so the input verifies green.
      Jstg.Closure lamFn = fun(List.of(binder(yId)),
          new Jstg.App(lamId, List.of(new Jstg.VarArg(yId))), List.of(lamId));
      Jstg.Closure wrapFn = fun(List.of(),
          new Jstg.App(hofId, List.of(new Jstg.VarArg(lamId), new Jstg.VarArg(xId))),
          List.of(lamId, xId));
      Jstg.Closure callerFn = fun(List.of(binder(cId), binder(xId)),
          new Jstg.LetE(false, true, List.of(new Jstg.Bind(binder(lamId), lamFn)),
              new Jstg.LetE(false, false, List.of(new Jstg.Bind(binder(wrapId), wrapFn)),
                  new Jstg.App(wrapId, List.of()))),
          List.of());
      Jstg.Doc doc = docOf(List.of(
          grp(hofId, hofOnce(fId, xhId)), grp(callerId, callerFn)));
      OptCtx ctx = runNeg(doc, "recursive-lam");
      check(ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites() == 0,
          "neg-recursive-lam-refuses", "");
    }
  }

  public static void main(String[] args) throws Exception {
    positiveLam();
    positivePap();
    regressionStale();
    negatives();
    if (failures > 0) {
      System.out.println("cap-capture-probe FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("cap-capture-probe ok");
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


class HofCaptureFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The capture-repair subject is in place."""
        self.assertTrue(PASS.is_file(), "missing subject: " + str(PASS))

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

    def test_regression_capture_repair_shape(self) -> None:
        """The 45-5A capture-repair sweep is present in the pass."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_no_build_tool_invocation(self) -> None:
        """This triad builds with javac on PATH; no build tool."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-toolchain tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # The repair sweep contract is defined and referenced inside the
        # pass file, so lint it as one unit (same as the repo-wide gate,
        # which resolves cross-file Note definitions).
        # Only findings on the touched file can fail here.
        findings, _ = lint.lint_roots([PASS])
        own = [f for f in findings if Path(f["path"]).name == PASS.name]
        self.assertEqual(own, [], "lint findings on touched file: %r" % (own,))


def _build_probe(tmp: Path) -> Path:
    """Strict-javac the probe against the built compiler classes."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "HofCaptureProbe.java"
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


class JavaHofCaptureTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("java", "javac"):
            raise unittest.SkipTest("no working java+javac on PATH")
        build_root = ROOT / ".build" / "jvm" / "compiler"
        if not (build_root / "ghcjvm/compiler/opt/KnownHofSpecializePass.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-hofcap-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build_probe(Path(cls._tmp.name))

    def test_probe_positive_regression_and_negatives(self) -> None:
        """Capture repair fires twice; stale RED; all refusals hold."""
        proc = _run_java(self.classes, "ghcjvm.compiler.HofCaptureProbe")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        for name, outcome in NEGATIVE_CHECKS:
            self.assertIn("ok cap:neg-" + name + "-verify", proc.stdout,
                          "missing green verify for negative: " + name)
            self.assertIn("ok cap:neg-" + name + "-" + outcome, proc.stdout,
                          "negative hold check missing: " + name)
        # The clean-toponly leg proves the sweep (not the cloner) is
        # exact: its clone fires while no capture-repair counter appears.
        m = re.search(r"neg-clean-toponly-counters (\{.*\})", proc.stdout)
        self.assertIsNotNone(m, "missing clean-toponly counters line")
        self.assertNotIn("capture-repair", m.group(1),
                         "repair sweep must stay silent on exact documents")
        self.assertNotIn("FAIL cap:", proc.stdout,
                         "probe refusal failure:\n" + proc.stdout[-4000:])


class HofCaptureFailClosed(unittest.TestCase):
    """Negative (-): repair-sweep refusals and budgets stay pinned in source."""

    def test_repair_runs_every_round(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("repairLocalCapture(ctx, next)", text,
                      "repair sweep must run after every rewrite round")
        # Gated sweep: clean rounds skip, so refusals stay byte-identical.
        self.assertIn("appendedLastRound", text,
                      "clones landing after the sweep need a re-sweep gate")

    def test_fail_closed_identity(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("Fail closed: never invent an identity", text,
                      "unresolvable capture keys must keep the old list")

    def test_exactness_and_idempotence_pinned(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn(
            "the input list unchanged when every list is already exact",
            text,
            "exact documents must stay byte-identical")
        self.assertIn("binding shape and saturation only", text,
                      "repair walk must stay purely structural")

    def test_no_new_budget_constant(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertNotIn("MAX_CAPTURE", text,
                         "no new capture budget constant (flag/branch sprawl)")
        self.assertIn("MAX_LAM_CALL_SITES", text)
        self.assertIn("MAX_CLONES_PER_HOF", text)
        self.assertIn("MAX_TOTAL_CLONES", text)


if __name__ == "__main__":
    unittest.main()
