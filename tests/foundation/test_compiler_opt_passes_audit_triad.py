# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the compiler-opt-passes audit (``JstgVerify``).

Defect (failing-first shape): ``JstgVerify`` — the lint gate ``JstgOpt``
runs before pass 0 and after every pass — never validated case shapes or
``OpE`` descriptors. A document carrying an unknown ``AltType`` kind, a
null ``alt_type``, an unknown ``Alt`` kind, a payload-less ``data``/``lit``
alternative, or a null-``op`` ``OpE`` verified cleanly and died later and
unlocated: ``Writer`` throws ``IllegalArgumentException`` (unknown alt
type/kind) or ``NullPointerException`` (null ``op``/payload) with no pass
attribution. The pre-fix ``VerifyGapDemo`` probe records the gap exactly:
4 of 4 malformed shapes ``UNLINTED`` (``alg``-without-tycon,
bogus-alttype, data-without-con, null-op) on the unmodified verifier.

Remediation (in ``jvm/compiler/src/ghcjvm/compiler/opt/JstgVerify.java``):
rule 5 case-shape/operation soundness — ``checkAltType`` (known kind among
``poly``/``multi``/``alg``/``prim``), ``checkAlt`` (known ``Alt`` kind with
its payload present), and ``checkOp`` (non-null descriptor with kind and
name), plus null argument/binder-list guards on the touched paths so every
refusal is an attributed ``JstgVerifyException`` instead of a bare
``NullPointerException``. Post-fix the same probe refuses 3 of 4 with
path-attributed messages; ``alg``-without-tycon is deliberately still
accepted (pinned by the ``regression-alg-notycon-accepted`` leg) because
real test-only documents case directly on constructors without naming a
tycon and only the JSON wire format — guarded by ``Reader``/``Writer``
themselves — requires it.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact failing-first malformed shapes (bogus/null
  ``alt_type``, bogus ``Alt`` kind, payload-less ``data``/``lit``,
  null-``op``, null argument list) are refused with
  ``JstgVerifyException`` — plus the ``checkAltType``/``checkAlt``/
  ``checkOp``/rule-5 source markers. Reverting the verifier fix fails
  here (the probe prints ``UNLINTED`` and the source markers vanish).
* positive (+): valid general shapes verify clean — the ``poly``-default
  shape ``DemandThunkElisionPass`` emits, ``alg`` with tycon, ``prim``,
  ``multi``, a ``primop`` ``OpE`` body — and the full ``default``
  pipeline runs lint-clean over a small valid document with zero
  rewrites and an identical reference back (identity-stable no-op
  contract), verified again afterwards.
* negative (-): corrupt inputs fail closed deterministically — a null
  document is refused, a custom pass emitting a bogus ``alt_type`` is
  attributed ``after pass evil-pass`` by the ``JstgOpt`` lint gate, and
  an unknown pass name fails closed with ``IllegalArgumentException``.
  No leg hangs, crashes with ``NullPointerException``, or weakens any
  existing check.

Scope note: this is a compiler-correctness triad, not a benchmark perf
triad — no benchmark sources, no native oracles, and no wall-clock
claims. JVM execution evidence is the probe A/B (pre-fix 4 UNLINTED vs
post-fix attributed refusals) plus the green verify runs.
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
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/JstgVerify.java"

# Regression markers: the rule-5 validation the pre-fix verifier lacks.
# A revert removing the checks fails here.
REGRESSION_TOKENS = (
    "checkAltType",
    "checkAlt",
    "checkOp",
    "Case-shape and operation soundness",
    '"unknown alt type "',
    '"op expression has null op"',
)

# Markers the probe must print (positive + regression + negative legs).
POSITIVE_MARKERS = (
    "ok opt:positive-poly-verify",
    "ok opt:positive-alg-tycon-verify",
    "ok opt:positive-prim-verify",
    "ok opt:positive-multi-verify",
    "ok opt:positive-primop-verify",
    "ok opt:positive-pipeline-default-verify",
    "ok opt:positive-pipeline-zero-rewrites",
    "ok opt:positive-pipeline-identical",
    "opt-audit-probe ok",
)

REGRESSION_MARKERS = (
    "ok opt:regression-bogus-alttype-refused",
    "ok opt:regression-null-alttype-refused",
    "ok opt:regression-bogus-altkind-refused",
    "ok opt:regression-data-nocon-refused",
    "ok opt:regression-lit-nolit-refused",
    "ok opt:regression-null-op-refused",
    "ok opt:regression-null-args-refused",
    "ok opt:regression-alg-notycon-accepted",
)

NEGATIVE_MARKERS = (
    "ok opt:neg-null-doc-refused",
    "ok opt:neg-evil-pass-attributed",
    "ok opt:neg-unknown-pass-refused",
)

# This correctness triad names no benchmark family; still, benchmark ids
# must never shape the touched compiler code (INV-TEST-004). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_BENCH_TOKENS = (
    "nofib",
    "fannkuch",
    "knucleotide",
    "mandel",
    "spectral",
    "pidigits",
    "binary-trees",
    "binary_trees",
)

PROBE_SRC = r"""
// Opt-passes audit probe: JstgVerify rule-5 case-shape/OpE validation.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.JstgVerifyException;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class OptAuditProbe {
  static int failures = 0;

  static void check(boolean cond, String name, String detail) {
    System.out.println((cond ? "ok opt:" : "FAIL opt:") + name
        + (cond || detail.isEmpty() ? "" : " " + detail));
    if (!cond) {
      failures++;
    }
  }

  private static Ident topId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Demo");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", "Demo", "v", name, null, -1);
  }

  private static Ident tyconId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "type");
    m.put("module", "Demo");
    m.put("name", name);
    m.put("ns", "tc");
    m.put("unit", "main");
    return new Ident(Json.render(m), "type", "main", "Demo", "tc", name, null, -1);
  }

  private static Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "Demo");
    m.put("name", name);
    m.put("ns", "c");
    m.put("unit", "main");
    return new Ident(Json.render(m), "constructor", "main", "Demo", "c", name, null, -1);
  }

  private static Ident locId(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Binder binder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static Doc docOf(Bind b) {
    return new Doc("main", "Demo", List.of(), List.of(new BindGroup(false, List.of(b))),
        Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static Doc caseDoc(AltType at, List<Alt> alts) {
    Ident f = topId("f");
    Ident wb = locId("wb", 1);
    Expr scrut = new LitE(intLit("1"));
    Expr body = new CaseE(scrut, binder(wb, List.of(Rep.INT)), at, alts);
    Closure c = new Closure("reentrant", "none", List.of(), List.of(), body,
        List.of(Rep.LIFTED), false);
    return docOf(new Bind(binder(f, List.of(Rep.LIFTED)), c));
  }

  private static Alt defaultLitAlt() {
    return new Alt("default", null, null, List.of(), new LitE(intLit("0")));
  }

  /** Positive: the poly-default shape DemandThunkElisionPass emits. */
  static void positivePoly() {
    try {
      JstgVerify.verify(caseDoc(new AltType("poly", 0, null, null),
          List.of(defaultLitAlt())));
      check(true, "positive-poly-verify", "");
    } catch (JstgVerifyException e) {
      check(false, "positive-poly-verify", e.getMessage());
    }
  }

  /** Positive: alg case with tycon and constructor payloads. */
  static void positiveAlgTycon() {
    try {
      Ident ty = tyconId("List");
      Alt nil = new Alt("data", conId("Nil"), null, List.of(), new LitE(intLit("0")));
      Binder h = binder(locId("h", 2), List.of(Rep.LIFTED));
      Binder t = binder(locId("t", 3), List.of(Rep.LIFTED));
      Alt cons = new Alt("data", conId("Cons"), null, List.of(h, t), new LitE(intLit("1")));
      JstgVerify.verify(caseDoc(new AltType("alg", 0, ty, null), List.of(nil, cons)));
      check(true, "positive-alg-tycon-verify", "");
    } catch (JstgVerifyException e) {
      check(false, "positive-alg-tycon-verify", e.getMessage());
    }
  }

  /** Positive: prim case over a primop scrutinee. */
  static void positivePrim() {
    try {
      Op plus = new Op("primop", "+#", null, null, null, null, null);
      OpE scrut = new OpE(plus,
          List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))),
          List.of(Rep.INT), null);
      Ident wb = locId("wb", 4);
      Expr body = new CaseE(scrut, binder(wb, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT), List.of(defaultLitAlt()));
      Closure c = new Closure("reentrant", "none", List.of(), List.of(), body,
          List.of(Rep.LIFTED), false);
      JstgVerify.verify(docOf(new Bind(binder(topId("p"), List.of(Rep.LIFTED)), c)));
      check(true, "positive-prim-verify", "");
    } catch (JstgVerifyException e) {
      check(false, "positive-prim-verify", e.getMessage());
    }
  }

  /** Positive: multi case. */
  static void positiveMulti() {
    try {
      JstgVerify.verify(caseDoc(new AltType("multi", 1, null, null),
          List.of(defaultLitAlt())));
      check(true, "positive-multi-verify", "");
    } catch (JstgVerifyException e) {
      check(false, "positive-multi-verify", e.getMessage());
    }
  }

  /** Positive: a primop OpE body verifies (descriptor present). */
  static void positivePrimop() {
    try {
      Op plus = new Op("primop", "+#", null, null, null, null, null);
      Expr body = new OpE(plus,
          List.of(new LitArg(intLit("3")), new LitArg(intLit("4"))),
          List.of(Rep.INT), null);
      Closure c = new Closure("reentrant", "none", List.of(), List.of(), body,
          List.of(Rep.LIFTED), false);
      JstgVerify.verify(docOf(new Bind(binder(topId("q"), List.of(Rep.LIFTED)), c)));
      check(true, "positive-primop-verify", "");
    } catch (JstgVerifyException e) {
      check(false, "positive-primop-verify", e.getMessage());
    }
  }

  /** Positive: the full default pipeline runs lint-clean with zero rewrites. */
  static void positivePipeline() {
    try {
      Ident f = topId("f");
      Binder x = binder(locId("x", 5), List.of(Rep.LIFTED));
      Expr body = new App(x.id(), List.of());
      Closure c = new Closure("reentrant", "none", List.of(), List.of(x), body,
          List.of(Rep.LIFTED), false);
      Doc doc = docOf(new Bind(binder(f, List.of(Rep.LIFTED)), c));
      OptCtx ctx = new OptCtx(true, 4);
      Doc out = JstgOpt.run(doc, "default", ctx);
      check(out != null, "positive-pipeline-default-verify", "pipeline returned null");
      if (out != null) {
        try {
          JstgVerify.verify(out);
          check(true, "positive-pipeline-default-verify", "");
        } catch (JstgVerifyException e) {
          check(false, "positive-pipeline-default-verify", e.getMessage());
        }
        check(ctx.totalRewrites() == 0, "positive-pipeline-zero-rewrites",
            "rewrites=" + ctx.totalRewrites());
        check(out == doc, "positive-pipeline-identical", "pipeline rebuilt a no-op document");
      }
    } catch (RuntimeException e) {
      check(false, "positive-pipeline-default-verify", e.toString());
    }
  }

  static void expectRefused(Doc doc, String name) {
    try {
      JstgVerify.verify(doc);
      check(false, name, "UNLINTED");
    } catch (JstgVerifyException e) {
      check(true, name, "");
    } catch (RuntimeException e) {
      check(false, name, "wrong failure mode: " + e);
    }
  }

  /** Regression: unknown alt type kind is refused (pre-fix: UNLINTED). */
  static void regressionBogusAltType() {
    expectRefused(caseDoc(new AltType("bogus", 0, null, null),
        List.of(defaultLitAlt())), "regression-bogus-alttype-refused");
  }

  /** Regression: null alt_type is refused (pre-fix: NullPointerException). */
  static void regressionNullAltType() {
    Ident wb = locId("wb", 6);
    Expr scrut = new LitE(intLit("1"));
    Expr body = new CaseE(scrut, binder(wb, List.of(Rep.INT)), null,
        List.of(defaultLitAlt()));
    Closure c = new Closure("reentrant", "none", List.of(), List.of(), body,
        List.of(Rep.LIFTED), false);
    expectRefused(docOf(new Bind(binder(topId("n"), List.of(Rep.LIFTED)), c)),
        "regression-null-alttype-refused");
  }

  /** Regression: unknown Alt kind is refused (pre-fix: UNLINTED). */
  static void regressionBogusAltKind() {
    Alt bogus = new Alt("bogus", null, null, List.of(), new LitE(intLit("0")));
    expectRefused(caseDoc(new AltType("poly", 0, null, null), List.of(bogus)),
        "regression-bogus-altkind-refused");
  }

  /** Regression: data alternative without constructor is refused. */
  static void regressionDataNoCon() {
    Alt noCon = new Alt("data", null, null, List.of(), new LitE(intLit("0")));
    expectRefused(caseDoc(new AltType("poly", 0, null, null), List.of(noCon)),
        "regression-data-nocon-refused");
  }

  /** Regression: lit alternative without literal is refused. */
  static void regressionLitNoLit() {
    Alt noLit = new Alt("lit", null, null, List.of(), new LitE(intLit("0")));
    expectRefused(caseDoc(new AltType("prim", 0, null, Rep.INT), List.of(noLit)),
        "regression-lit-nolit-refused");
  }

  /** Regression: null-op OpE is refused (pre-fix: UNLINTED). */
  static void regressionNullOp() {
    Expr body = new OpE(null, List.of(), List.of(Rep.INT), null);
    Closure c = new Closure("reentrant", "none", List.of(), List.of(), body,
        List.of(Rep.LIFTED), false);
    expectRefused(docOf(new Bind(binder(topId("g"), List.of(Rep.LIFTED)), c)),
        "regression-null-op-refused");
  }

  /** Regression: null argument list is refused, not an NPE. */
  static void regressionNullArgs() {
    try {
      Ident x = locId("x", 7);
      JstgVerify.verify(docOf(new Bind(binder(topId("h"), List.of(Rep.LIFTED)),
          new Closure("reentrant", "none", List.of(),
              List.of(binder(x, List.of(Rep.LIFTED))), new App(x, null),
              List.of(Rep.LIFTED), false))));
      check(false, "regression-null-args-refused", "UNLINTED");
    } catch (JstgVerifyException e) {
      check(true, "regression-null-args-refused", "");
    } catch (RuntimeException e) {
      check(false, "regression-null-args-refused", "wrong failure mode: " + e);
    }
  }

  /** Regression pin: tycon-less alg still verifies (deliberate acceptance). */
  static void regressionAlgNoTyconAccepted() {
    try {
      JstgVerify.verify(caseDoc(new AltType("alg", 0, null, null),
          List.of(defaultLitAlt())));
      check(true, "regression-alg-notycon-accepted", "");
    } catch (JstgVerifyException e) {
      check(false, "regression-alg-notycon-accepted", e.getMessage());
    }
  }

  /** Negative: a null document is refused, never an NPE. */
  static void negativeNullDoc() {
    try {
      JstgVerify.verify(null);
      check(false, "neg-null-doc-refused", "UNLINTED");
    } catch (JstgVerifyException e) {
      check(true, "neg-null-doc-refused", "");
    } catch (RuntimeException e) {
      check(false, "neg-null-doc-refused", "wrong failure mode: " + e);
    }
  }

  /** A pass that emits a bogus alt type; the lint gate must attribute it. */
  static final class EvilPass implements JstgPass {
    @Override
    public String name() {
      return "evil-pass";
    }

    @Override
    public Doc apply(OptCtx ctx, Doc doc) {
      Alt bogus = new Alt("bogus", null, null, List.of(), new LitE(intLit("9")));
      return caseDoc(new AltType("bogus", 0, null, null), List.of(bogus));
    }
  }

  /** Negative: the JstgOpt gate attributes the evil pass by name. */
  static void negativeEvilPass() {
    try {
      Doc valid = caseDoc(new AltType("poly", 0, null, null),
          List.of(defaultLitAlt()));
      JstgOpt.runPasses(valid, List.of(new EvilPass()), new OptCtx(true, 4));
      check(false, "neg-evil-pass-attributed", "UNLINTED");
    } catch (JstgVerifyException e) {
      check(e.getMessage() != null && e.getMessage().contains("after pass evil-pass"),
          "neg-evil-pass-attributed", e.getMessage() == null ? "null message" : e.getMessage());
    } catch (RuntimeException e) {
      check(false, "neg-evil-pass-attributed", "wrong failure mode: " + e);
    }
  }

  /** Negative: an unknown pass name fails closed. */
  static void negativeUnknownPass() {
    try {
      JstgOpt.forName("no-such-pass");
      check(false, "neg-unknown-pass-refused", "UNRESOLVED");
    } catch (IllegalArgumentException e) {
      check(true, "neg-unknown-pass-refused", "");
    } catch (RuntimeException e) {
      check(false, "neg-unknown-pass-refused", "wrong failure mode: " + e);
    }
  }

  public static void main(String[] args) {
    positivePoly();
    positiveAlgTycon();
    positivePrim();
    positiveMulti();
    positivePrimop();
    positivePipeline();
    regressionBogusAltType();
    regressionNullAltType();
    regressionBogusAltKind();
    regressionDataNoCon();
    regressionLitNoLit();
    regressionNullOp();
    regressionNullArgs();
    regressionAlgNoTyconAccepted();
    negativeNullDoc();
    negativeEvilPass();
    negativeUnknownPass();
    if (failures != 0) {
      System.out.println("opt-audit-probe FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("opt-audit-probe ok");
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


class OptAuditFiles(unittest.TestCase):
    def test_subject_present(self) -> None:
        """The audited verifier subject is in place."""
        self.assertTrue(PASS.is_file(), "missing subject: " + str(PASS))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched verifier code."""
        code = self._code_without_comments(
            PASS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_BENCH_TOKENS:
            self.assertNotIn(token, code,
                             "%s special-cases benchmark %r"
                             % (PASS.name, token))

    def test_regression_rule_five_shape(self) -> None:
        """The rule-5 case-shape/Op validation sweep is present."""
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
        findings, _ = lint.lint_roots([PASS])
        own = [f for f in findings if Path(f["path"]).name == PASS.name]
        self.assertEqual(own, [], "lint findings on touched file: %r" % (own,))


def _build_probe(tmp: Path) -> Path:
    """Strict-javac the probe against the built compiler classes."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "OptAuditProbe.java"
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


class JavaOptAuditTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _tool_runs("java", "javac"):
            raise unittest.SkipTest("no working java+javac on PATH")
        build_root = ROOT / ".build" / "jvm" / "compiler"
        if not (build_root / "ghcjvm/compiler/opt/JstgVerify.class"
                ).is_file():
            raise unittest.SkipTest(
                "built compiler classes absent (run compiler-build-fast first)")
        cls._tmp = tempfile.TemporaryDirectory(prefix="opt-audit-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build_probe(Path(cls._tmp.name))

    def test_probe_positive_regression_and_negatives(self) -> None:
        """Rule-5 validation fires on every leg; refusals are attributed."""
        proc = _run_java(self.classes, "ghcjvm.compiler.OptAuditProbe")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        for marker in REGRESSION_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL opt:", proc.stdout,
                         "probe refusal failure:\n" + proc.stdout[-4000:])


class OptAuditFailClosed(unittest.TestCase):
    """Negative (-): rule-5 scope stays pinned in source."""

    def test_alg_tycon_acceptance_documented(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("type-constructor-less", text,
                      "the deliberate alg-without-tycon acceptance must stay documented")
        self.assertIn("only the JSON wire format requires the tycon", text,
                      "the wire-format rationale must stay pinned")

    def test_reader_rules_referenced(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("V6.3", text, "OpE checks must cite Reader V6.3")
        self.assertIn("V6.4", text, "case checks must cite Reader V6.4")

    def test_checks_wired_in_check_expr(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("checkAltType(c.altType())", text,
                      "CaseE branch must validate the alt type")
        self.assertIn("checkAlt(a)", text,
                      "CaseE branch must validate every alternative")
        self.assertIn("checkOp(o.op())", text,
                      "OpE branch must validate the descriptor")

    def test_no_new_budget_constant(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertNotIn("MAX_CASE", text,
                         "no new case budget constant (flag/branch sprawl)")
        self.assertNotIn("MAX_ALT", text,
                         "no new alt budget constant (flag/branch sprawl)")


if __name__ == "__main__":
    unittest.main()

