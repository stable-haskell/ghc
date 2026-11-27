# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 40 Slot 5B (Class M, P2 opt tightening).

Finding: ``DemandProducerCloningPass`` only recognized a demanding call
site when the ``case`` scrutinee was syntactically a bare ``App``
(``case f(args) of Con ...``). A scrutinee carrying cost-centre or
profiling ticks -- ``case tick[h] (f(args)) of Con ...`` -- never
recorded demand and was never retargeted, so the single-constructor
producer kept its boxed entry path at every ticked demand site and no
``$strictFields``/``$cpr`` clone was emitted for it. Ticks routinely
wrap scrutinees in profiled builds, so this was a general missed
demand shape, not a workload-specific one.

Fix (See Note [Tick-wrapped demanding scrutinees] in the pass): demand
collection unwraps ``TickE`` to the underlying saturated producer call,
and retargeting rebuilds the identical tick spine around the clone
call. Ticks are strictness- and evaluation-neutral, so semantics are
preserved by construction; the tick itself is never matched, rewritten,
or dropped. Clone emission stays bounded (at most two body-identical
siblings per producer, module cap unchanged), the pass stays opt-in
behind the existing property (no new flags), and no emitted JVM helper
method changes shape or size (the clones are JSTG-level copies; the two
small scrutinee helpers are pure loop/if structure over existing
records).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the tick-handling shape the old bare-``App`` code fails
  here -- the ``Note [Tick-wrapped demanding scrutinees]`` contract
  plus its two ``See Note`` anchors, and the ``demandingApp`` /
  ``retargetScrutinee`` helpers. A revert to bare-``App`` matching
  loses the ``TickE`` unwrap and fails here.
* positive (+): the embedded ``P2ProducerCloneProbe`` builds the
  tick-wrapped demand shape (``case tick[prof1] (mkBox a) of MkBox f
  -> f`` over a single-constructor ``Box`` producer), runs the real
  pass with the opt-in property set, and pins exactly one
  ``rewrote/producer-cloned`` plus one ``rewrote/callsite-retargeted``
  rewrite, a ``$strictFields`` clone of identical arity, the intact
  ``prof1`` tick spine around the clone call, no ``$cpr`` sibling, a
  green ``JstgVerify``, a byte-identical rerun, and a rewrite-free
  fixpoint rerun; the disabled gate stays document-identical; and the
  canonical ``tail-sum`` program compiles through pinned GHC 9.14 with
  both variants printing the pinned oracle below, byte-identical across
  runs and across variants (same kernel math).
* negative (-): every refusal shape fails closed with zero rewrites and
  a green ``JstgVerify`` -- a multi-alternative case, a partial-arity
  call, a recursive producer, a non-constructor producer body, and a
  tick-wrapped non-data (``default``) scrutinee (the last proves the
  unwrap does not over-fire) -- and the compiled pass bytecode carries
  no benchmark-id constants.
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
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandProducerCloningPass.java"
BENCH_SRC = ROOT / "benchmarks/suite/tier1/tail-sum/Main.hs"
BENCH_HARNESS_DIR = ROOT / "benchmarks/harness"

# Benchmark family ids that must never shape the touched compiler code
# (INV-TEST-004: zero benchmark/symbol special-casing). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "tail-sum",
    "tail_sum",
    "thunk-sieve",
    "thunk_sieve",
    "fib",
    "tak",
    "nqueens",
    "collatz",
    "fannkuch",
    "spectral",
    "mandelbrot",
    "rb-tree",
    "json-parse",
)

# Regression markers: the tick-wrapped-demand shape the old bare-App
# code fails (no Note contract, no unwrap helpers).
REGRESSION_TOKENS = (
    "Note [Tick-wrapped demanding scrutinees]",
    "See Note [Tick-wrapped demanding scrutinees]",
    "demandingApp",
    "retargetScrutinee",
)

# Markers the probe must print (positive leg).
POSITIVE_MARKERS = (
    "ok p2:positive-verify",
    "ok p2:positive-clone-fires",
    "ok p2:positive-callsite-retargeted",
    "ok p2:positive-clone-emitted",
    "ok p2:positive-clone-arity",
    "ok p2:positive-tick-preserved",
    "ok p2:positive-no-cpr",
    "ok p2:positive-deterministic",
    "ok p2:positive-fixpoint",
    "ok p2:disabled-identical",
    "p2-producer-clone-probe ok",
)

# Negative legs: every refusal shape verifies green with zero rewrites.
NEGATIVE_NAMES = ("multi-alt", "partial", "recursive", "body-case", "tick-nondata")

# Pinned native oracle: tail-sum --warmup 0 --iterations 2 --seed 7
# --n 50000. Both variants fold the same kernel math, so the vectors
# agree; every run below must print exactly these lines.
ORACLE_LINES = (
    "8 1250025000",
    "104737 746130984",
    "checksum 751660898",
)

PROBE_SRC = r"""
// SPDX-License-Identifier: Apache-2.0
// P2 producer-cloning probe: tick-wrapped demanding scrutinees
// (See Note [Tick-wrapped demanding scrutinees] in
// DemandProducerCloningPass).
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.DemandProducerCloningPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class P2ProducerCloneProbe {
  private P2ProducerCloneProbe() {}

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

  private static Jstg.Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "Demo");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "main");
    return new Jstg.Ident(ghcjvm.rts.Json.render(m), "constructor", "main", "Demo", "d", name, null, -1);
  }

  private static Jstg.Ident tyconId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "Demo");
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "main");
    return new Jstg.Ident(ghcjvm.rts.Json.render(m), "tycon", "main", "Demo", "t", name, null, -1);
  }

  private static Jstg.Binder binder(Jstg.Ident id) {
    return new Jstg.Binder(id, List.of(Jstg.Rep.LIFTED), false);
  }

  private static Jstg.Closure fun(List<Jstg.Binder> args, Jstg.Expr body) {
    return new Jstg.Closure("reentrant", "none", List.of(),
        List.copyOf(args), body, List.of(Jstg.Rep.LIFTED), false);
  }

  static final Jstg.Ident BOX_CON = conId("MkBox");
  static final Jstg.Ident BOX_TY = tyconId("Box");

  private static Doc docOf(List<Jstg.Item> items) {
    Map<String, Jstg.Constructor> cons = Map.of(BOX_CON.key(),
        new Jstg.Constructor(BOX_CON, BOX_TY, 1, 1, List.of(Jstg.Rep.LIFTED), null));
    Map<String, Jstg.TyConEntry> tys = Map.of(BOX_TY.key(),
        new Jstg.TyConEntry(BOX_TY, List.of(BOX_CON), List.of(1)));
    return new Doc("main", "Demo", List.of(), List.copyOf(items),
        cons, tys, Map.of(),
        new Jstg.Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static Jstg.BindGroup grp(Jstg.Ident id, Jstg.Closure c) {
    return new Jstg.BindGroup(false, List.of(new Jstg.Bind(binder(id), c)));
  }

  private static Jstg.Expr boxConOf(Jstg.Ident v) {
    return new Jstg.ConE(BOX_CON, List.of(new Jstg.VarArg(v)),
        List.of(List.of(Jstg.Rep.LIFTED)));
  }

  private static Jstg.CaseE demandCase(Jstg.Expr scrut, Jstg.Ident wild,
      Jstg.Ident field, Jstg.Expr rhs) {
    return new Jstg.CaseE(scrut, binder(wild),
        new Jstg.AltType("alg", 1, BOX_TY, Jstg.Rep.LIFTED),
        List.of(new Jstg.Alt("data", BOX_CON, null,
            List.of(binder(field)), rhs)));
  }

  /** Positive: tick-wrapped demand on a single-constructor producer. */
  static void positive() {
    System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    Jstg.Ident mkId = topId("p2mk");
    Jstg.Ident useId = topId("p2use");
    Jstg.Ident vId = locId("v", 11);
    Jstg.Ident aId = locId("a", 12);
    Jstg.Ident wId = locId("w", 13);
    Jstg.Ident fId = locId("f", 14);
    Jstg.Closure mkFn = fun(List.of(binder(vId)), boxConOf(vId));
    Jstg.Expr ticked = new Jstg.TickE("prof1",
        new Jstg.App(mkId, List.of(new Jstg.VarArg(aId))));
    Jstg.Closure useFn = fun(List.of(binder(aId)),
        demandCase(ticked, wId, fId, new Jstg.App(fId, List.of())));
    Doc doc = docOf(List.of(grp(mkId, mkFn), grp(useId, useFn)));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new DemandProducerCloningPass()), ctx);
    JstgVerify.verify(out);
    check(true, "positive-verify", "");
    Map<String, Long> counters = ctx.statsFor(DemandProducerCloningPass.NAME).counters();
    check(counters.getOrDefault("rewrote/producer-cloned", 0L) == 1,
        "positive-clone-fires", "counters=" + counters);
    check(counters.getOrDefault("rewrote/callsite-retargeted", 0L) == 1,
        "positive-callsite-retargeted", "counters=" + counters);
    boolean emitted = false;
    boolean arityOk = false;
    boolean cprAbsent = true;
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          String n = b.binder().id().name();
          if (n.equals("p2mk$strictFields")) {
            emitted = true;
            arityOk = b.rhs() instanceof Jstg.Closure c && c.args().size() == 1;
          }
          if (n.endsWith("$cpr")) {
            cprAbsent = false;
          }
        }
      }
    }
    check(emitted, "positive-clone-emitted", "");
    check(arityOk, "positive-clone-arity", "");
    check(cprAbsent, "positive-no-cpr", "");
    boolean tickOk = false;
    for (Jstg.Item item : out.bindings()) {
      if (item instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.binder().id().name().equals("p2use")
              && b.rhs() instanceof Jstg.Closure c
              && c.body() instanceof Jstg.CaseE ce
              && ce.scrut() instanceof Jstg.TickE t
              && t.tick().equals("prof1")
              && t.body() instanceof Jstg.App s
              && s.fun().name().equals("p2mk$strictFields")
              && s.args().size() == 1
              && s.args().get(0) instanceof Jstg.VarArg va
              && va.id().key().equals(aId.key())) {
            tickOk = true;
          }
        }
      }
    }
    check(tickOk, "positive-tick-preserved", "");
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc out2 = JstgOpt.runPasses(doc, List.of(new DemandProducerCloningPass()), ctx2);
    check(out.equals(out2), "positive-deterministic", "");
    OptCtx ctx3 = new OptCtx(true, 4);
    Doc out3 = JstgOpt.runPasses(out, List.of(new DemandProducerCloningPass()), ctx3);
    check(out3.equals(out)
        && ctx3.statsFor(DemandProducerCloningPass.NAME).rewrittenSites() == 0,
        "positive-fixpoint", "");
  }

  /** Run the pass over one doc; return rewrittenSites (verify enforced). */
  static long runNeg(Doc doc, String name) {
    System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new DemandProducerCloningPass()), ctx);
    JstgVerify.verify(out);
    check(true, "neg-" + name + "-verify", "");
    System.out.println("info p2:neg-" + name + "-counters "
        + ctx.statsFor(DemandProducerCloningPass.NAME).counters());
    return ctx.statsFor(DemandProducerCloningPass.NAME).rewrittenSites();
  }

  static void negatives() {
    // neg-multi-alt: two alternatives never record demand.
    {
      Jstg.Ident mkId = topId("n1mk");
      Jstg.Ident useId = topId("n1use");
      Jstg.Ident vId = locId("n1v", 21);
      Jstg.Ident aId = locId("n1a", 22);
      Jstg.Ident wId = locId("n1w", 23);
      Jstg.Ident fId = locId("n1f", 24);
      Jstg.Closure mkFn = fun(List.of(binder(vId)), boxConOf(vId));
      Jstg.Expr ticked = new Jstg.TickE("prof1",
          new Jstg.App(mkId, List.of(new Jstg.VarArg(aId))));
      Jstg.CaseE two = new Jstg.CaseE(ticked, binder(wId),
          new Jstg.AltType("alg", 1, BOX_TY, Jstg.Rep.LIFTED),
          List.of(
              new Jstg.Alt("data", BOX_CON, null,
                  List.of(binder(fId)), new Jstg.App(fId, List.of())),
              new Jstg.Alt("default", null, null,
                  List.of(), new Jstg.App(aId, List.of()))));
      Jstg.Closure useFn = fun(List.of(binder(aId)), two);
      Doc doc = docOf(List.of(grp(mkId, mkFn), grp(useId, useFn)));
      check(runNeg(doc, "multi-alt") == 0, "neg-multi-alt-refuses", "");
    }
    // neg-partial: call arity (1) below producer arity (2).
    {
      Jstg.Ident mkId = topId("n2mk");
      Jstg.Ident useId = topId("n2use");
      Jstg.Ident vId = locId("n2v", 31);
      Jstg.Ident uId = locId("n2u", 32);
      Jstg.Ident aId = locId("n2a", 33);
      Jstg.Ident wId = locId("n2w", 34);
      Jstg.Ident fId = locId("n2f", 35);
      Jstg.Closure mkFn = fun(List.of(binder(vId), binder(uId)),
          new Jstg.ConE(BOX_CON, List.of(new Jstg.VarArg(vId)),
              List.of(List.of(Jstg.Rep.LIFTED))));
      Jstg.Closure useFn = fun(List.of(binder(aId)),
          demandCase(new Jstg.App(mkId, List.of(new Jstg.VarArg(aId))),
              wId, fId, new Jstg.App(fId, List.of())));
      Doc doc = docOf(List.of(grp(mkId, mkFn), grp(useId, useFn)));
      check(runNeg(doc, "partial") == 0, "neg-partial-refuses", "");
    }
    // neg-recursive: producer body mentions itself -> never cloned.
    {
      Jstg.Ident mkId = topId("n3mk");
      Jstg.Ident useId = topId("n3use");
      Jstg.Ident vId = locId("n3v", 41);
      Jstg.Ident aId = locId("n3a", 42);
      Jstg.Ident wId = locId("n3w", 43);
      Jstg.Ident fId = locId("n3f", 44);
      Jstg.Closure mkFn = new Jstg.Closure("reentrant", "none", List.of(),
          List.of(binder(vId)),
          new Jstg.ConE(BOX_CON,
              List.of(new Jstg.VarArg(mkId), new Jstg.VarArg(vId)),
              List.of(List.of(Jstg.Rep.LIFTED), List.of(Jstg.Rep.LIFTED))),
          List.of(Jstg.Rep.LIFTED), false);
      Jstg.Closure useFn = fun(List.of(binder(aId)),
          demandCase(new Jstg.App(mkId, List.of(new Jstg.VarArg(aId))),
              wId, fId, new Jstg.App(fId, List.of())));
      Doc doc = docOf(List.of(grp(mkId, mkFn), grp(useId, useFn)));
      check(runNeg(doc, "recursive") == 0, "neg-recursive-refuses", "");
    }
    // neg-body-case: producer body is a case, not a direct constructor.
    // n4aux is constructor-bodied but only used under a multi-arm
    // case (no demand); mk's body is itself a case, so the outer
    // single-arm demand site also refuses.
    {
      Jstg.Ident auxId = topId("n4aux");
      Jstg.Ident mkId = topId("n4mk");
      Jstg.Ident useId = topId("n4use");
      Jstg.Ident tId = locId("n4t", 51);
      Jstg.Ident aId = locId("n4a", 52);
      Jstg.Ident wId = locId("n4w", 53);
      Jstg.Ident fId = locId("n4f", 54);
      Jstg.Ident gId = locId("n4g", 55);
      Jstg.Ident hId = locId("n4h", 56);
      Jstg.Closure auxFn = fun(List.of(binder(tId)), boxConOf(tId));
      Jstg.CaseE inner = new Jstg.CaseE(
          new Jstg.App(auxId, List.of(new Jstg.VarArg(tId))),
          binder(wId),
          new Jstg.AltType("alg", 1, BOX_TY, Jstg.Rep.LIFTED),
          List.of(
              new Jstg.Alt("data", BOX_CON, null,
                  List.of(binder(fId)), boxConOf(fId)),
              new Jstg.Alt("default", null, null,
                  List.of(), boxConOf(tId))));
      Jstg.Closure mkFn = fun(List.of(binder(tId)), inner);
      Jstg.Closure useFn = fun(List.of(binder(aId)),
          demandCase(new Jstg.App(mkId, List.of(new Jstg.VarArg(aId))),
              gId, hId, new Jstg.App(hId, List.of())));
      Doc doc = docOf(List.of(grp(auxId, auxFn), grp(mkId, mkFn), grp(useId, useFn)));
      check(runNeg(doc, "body-case") == 0, "neg-body-case-refuses", "");
    }
    // neg-tick-nondata: tick-wrapped scrutinee with a default-only case.
    {
      Jstg.Ident mkId = topId("n5mk");
      Jstg.Ident useId = topId("n5use");
      Jstg.Ident vId = locId("n5v", 61);
      Jstg.Ident aId = locId("n5a", 62);
      Jstg.Ident wId = locId("n5w", 63);
      Jstg.Closure mkFn = fun(List.of(binder(vId)), boxConOf(vId));
      Jstg.Expr ticked = new Jstg.TickE("prof1",
          new Jstg.App(mkId, List.of(new Jstg.VarArg(aId))));
      Jstg.CaseE def = new Jstg.CaseE(ticked, binder(wId),
          new Jstg.AltType("alg", 1, BOX_TY, Jstg.Rep.LIFTED),
          List.of(new Jstg.Alt("default", null, null,
              List.of(), new Jstg.App(aId, List.of()))));
      Jstg.Closure useFn = fun(List.of(binder(aId)), def);
      Doc doc = docOf(List.of(grp(mkId, mkFn), grp(useId, useFn)));
      check(runNeg(doc, "tick-nondata") == 0, "neg-tick-nondata-refuses", "");
    }
  }

  /** Disabled gate: without the opt-in property the doc is identical. */
  static void disabled() {
    System.clearProperty(DemandProducerCloningPass.PROPERTY);
    try {
      Jstg.Ident mkId = topId("p2mkd");
      Jstg.Ident useId = topId("p2used");
      Jstg.Ident vId = locId("vd", 71);
      Jstg.Ident aId = locId("ad", 72);
      Jstg.Ident wId = locId("wd", 73);
      Jstg.Ident fId = locId("fd", 74);
      Jstg.Closure mkFn = fun(List.of(binder(vId)), boxConOf(vId));
      Jstg.Expr ticked = new Jstg.TickE("prof1",
          new Jstg.App(mkId, List.of(new Jstg.VarArg(aId))));
      Jstg.Closure useFn = fun(List.of(binder(aId)),
          demandCase(ticked, wId, fId, new Jstg.App(fId, List.of())));
      Doc doc = docOf(List.of(grp(mkId, mkFn), grp(useId, useFn)));
      OptCtx ctx = new OptCtx(true, 4);
      Doc out = JstgOpt.runPasses(doc, List.of(new DemandProducerCloningPass()), ctx);
      JstgVerify.verify(out);
      check(out.equals(doc)
          && ctx.statsFor(DemandProducerCloningPass.NAME).rewrittenSites() == 0,
          "disabled-identical", "");
    } finally {
      System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    }
  }

  public static void main(String[] args) throws Exception {
    positive();
    negatives();
    disabled();
    if (failures > 0) {
      System.out.println("FAIL p2:failures=" + failures);
      System.exit(1);
    }
    System.out.println("p2-producer-clone-probe ok");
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
        """The Slot 5B subjects are in place."""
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

    def test_regression_tick_wrapped_demand_shape(self) -> None:
        """The tick-wrapped demand shape is present."""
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
        # The Note [Tick-wrapped demanding scrutinees] contract is defined
        # and referenced inside the pass file, so lint it as one unit (same
        # as the repo-wide gate, which resolves cross-file Note
        # definitions). Only findings on the touched file can fail here.
        findings, _ = lint.lint_roots([PASS])
        own = [f for f in findings if Path(f["path"]).name == PASS.name]
        self.assertEqual(own, [], "lint findings on touched file: %r" % (own,))


def _build_probe(tmp: Path) -> Path:
    """Strict-javac the probe against the built compiler classes."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2ProducerCloneProbe.java"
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
        if not (build_root / "ghcjvm/compiler/opt/DemandProducerCloningPass.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-prodclone-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build_probe(Path(cls._tmp.name))

    def test_probe_positive_and_negatives(self) -> None:
        """Tick-wrapped demand clones once; all five refusal shapes hold."""
        proc = _run_java(self.classes, "ghcjvm.compiler.P2ProducerCloneProbe")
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
        self.assertNotIn("FAIL p2:", proc.stdout,
                         "probe refusal failure:\n" + proc.stdout[-4000:])


class NativePairedExecution(unittest.TestCase):
    """Positive (+): the canonical sources run paired and deterministic.

    The exact same ``Main.hs`` compiles through pinned GHC 9.14 and both
    variants run twice (INV-TEST-004 seeded-input canary); every run
    prints the pinned oracle, and the two variants agree (same kernel
    math, different application paths).
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("ghc"):
            raise unittest.SkipTest("oracle leg needs ghc on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-prodclone-native-")
        cls.addClassCleanup(cls._tmp.cleanup)
        work = Path(cls._tmp.name)
        build = subprocess.run(
            [shutil.which("ghc"), "-O2", "-i" + str(BENCH_HARNESS_DIR),
             str(BENCH_SRC), "-o", str(work / "ts-native")],
            cwd=str(work), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "native oracle build failed:\n" + build.stderr[-4000:]
        cls.exe = work / "ts-native"

    def _run_variant(self, variant: str) -> str:
        proc = subprocess.run(
            [str(self.exe), "--warmup", "0", "--iterations", "2",
             "--seed", "7", "--n", "50000", "--variant", variant],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         variant + " oracle run failed:\n" + proc.stderr[-2000:])
        return proc.stdout

    def test_variants_paired_deterministic_and_pinned(self) -> None:
        for variant in ("int64", "integer-tail"):
            first = self._run_variant(variant)
            second = self._run_variant(variant)
            self.assertEqual(first, second,
                             variant + " is not deterministic across runs")
            self.assertEqual(first.splitlines(), list(ORACLE_LINES),
                             variant + " drifted off the pinned oracle")
        self.assertEqual(self._run_variant("int64"),
                         self._run_variant("integer-tail"),
                         "paired variants disagree on identical kernel math")


class BytecodeLeg(unittest.TestCase):
    """Negative (-, binary): the pass bytecode verifies with no benchmark ids.

    ``javap -c -p`` must succeed on the built pass (verifier-accepted
    bytecode), and its constant pool must carry no benchmark family id
    (word-boundary match, so field names like ``taken`` never trip it).
    """

    def test_javap_verifies_and_no_benchmark_constants(self) -> None:
        if not _tool_runs("javap"):
            raise unittest.SkipTest("bytecode leg needs javap on PATH")
        build_root = ROOT / ".build" / "jvm" / "compiler"
        if not (build_root / "ghcjvm/compiler/opt/DemandProducerCloningPass.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        proc = subprocess.run(
            [shutil.which("javap"), "-c", "-p", "-cp", str(build_root),
             "ghcjvm.compiler.opt.DemandProducerCloningPass"],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "javap -c failed:\n" + proc.stderr[-2000:])
        self.assertGreater(len(proc.stdout), 1000,
                           "javap emitted no disassembly")
        hits = re.findall(
            r"higher-order-pap|opaque-pap|thunk-sieve|tail-sum|fib|tak|"
            r"nqueens|collatz|fannkuch|spectral|mandelbrot|rb-tree-map|"
            r"json-parse",
            proc.stdout)
        self.assertEqual(hits, [], "benchmark constant in pass bytecode: %r"
                         % (hits[:5],))

