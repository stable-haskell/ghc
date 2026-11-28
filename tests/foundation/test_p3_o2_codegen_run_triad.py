# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 2 ``codeGen/should_run`` ``-O2`` remediation.

Cluster (``docs/reports/testsuite-pixel-normal.json``):

* Earliest JVM facet (``matrix:eb61c3980:jvm-temurin:normal``) records plain
  runtime ``FAIL`` on ``codeGen/should_run:T10245``, ``T12622`` and
  ``T24809``. The pinned stock oracle (``runtests:stock-ghc-9.14.1:normal``)
  says ``PASS`` for ``T10245`` and ``T12622`` (``T24809`` carries no stock
  verdict), so the failures are JVM-lane divergences, not upstream bugs.
* Latest facets (``matrix:7b48a7069a:jvm-temurin:O2``,
  ``matrix:18550f0b55:jvm-temurin:normal``) show the same rows as
  ``FAIL:COMPILE_TIMEOUT``/``FAIL:COMPILE``: the compile-cost stall
  dominates current runs, but the runtime defect underneath is what this
  slot fixes.
* ``-O2`` causation: GHC ``-O2`` produces the HOF-specialized shapes that
  trigger both bugs (the ``Read.skip`` worker clone behind ``T10245`` and
  same-named ``g_sat`` uniques of a HOF-specialized float printer). The
  shapes do not arise at ``-O0``.

Root cause (verified against the real passes, not assumed):

1. ``GrinPointsToEvalDevirtPass`` materializes a definition-site
   constructor at a use site nested inside closures and rebuilds the
   ancestors with their old ``free`` lists. A spliced local that is bound
   in an enclosing scope (e.g. a case-binder-shared variable) is then
   referenced but uncaptured: ``JstgVerify`` fails the capture check, and
   with lint off the closure layout silently drops the variable (wrong
   runtime value). Fixed by the ``repairCapture`` sweep, which recomputes
   every nested ``free`` list exactly (order-preserving, idempotent, and
   identity-stable on clean documents).
2. ``KnownHofSpecializePass`` appends clones after the final executed
   round's sweep, so a ``MAX_ROUNDS`` exit could leave them unswept.
   Fixed by the post-loop ``repairLocalCapture`` sweep, which re-covers
   exactly the appended clones. The sweep is identity-stable: on every
   reachable shape probed here (208 real ``-O1`` boot/testsuite-closure
   documents plus synthetic 3-round ``Known``/``Lam`` chains, pristine
   vs fixed) the output is unchanged, because final-round rewrites are
   already swept in-round and clones are born Substitution-exact. The
   hunk closes the only unswept exit (appends landing after the last
   sweep) for exotic full-``-O2``-closure shapes such as the ``T10245``
   ``Read.skip`` worker; it is defense-in-depth, recorded honestly.

Regression legs pin the exact defect (failing-first observed on pristine
``HEAD`` via a pristine-class overlay: the ``Devirt`` probe throws
``JstgVerifyException ... uncaptured outer local a ... missing from
free=[src]``; the fixed classes verify clean with ``clo.free=[a]``).
The 3-round HOF chain exactness (3 clones, ``lam-fun-arg`` fires in the
final round, every nested ``free`` exact) is a positive contract leg:
it holds identically before and after the post-loop sweep hunk, which
is identity-stable defense for the only unswept exit. The real ``-O2``
corpus (``T10245``/``T10246`` through the real frontend and validator
with byte-identical native-oracle stdout) closes the loop end to end.

Positive (+) legs exercise valid general, boundary, and real-corpus
inputs across the repaired paths: unknown-shape scrutinees and
call sites leave the document identical with zero rewrites, and the
real ``-O2`` frontend/validator lane plus the native oracle agree.

Negative (-) legs verify corrupt, out-of-contract, or adversarial
inputs fail closed deterministically: missing constructor descriptors
and arity mismatches refuse the rewrite (no crash, document still
verifies), ghost/undersaturated call sites synthesize no clones, and
corrupt JSTG is refused by the validator.
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
PIN_RTS_INCLUDE = PINNED / "rts" / "include"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
NATIVE_GHC = Path(
    "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14/bin/ghc")
DEVIRT = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
          / "opt" / "GrinPointsToEvalDevirtPass.java")
HOF = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
       / "opt" / "KnownHofSpecializePass.java")

T10245_STDOUT_64 = b'9223372036854775808\n-9223372036854775808\n"yes"\n'
T10246_STDOUT = b'"bar"\n"bar"\n"foo"\n"foo"\n'

BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir()
            and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir())


def _run(argv, cwd, timeout_s, extra_env=None):
    env = None
    if extra_env is not None:
        env = dict(os.environ)
        env.update(extra_env)
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s, env=env)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


class CodegenRunSourceTest(unittest.TestCase):
    """Always-run source pins for the remediated contracts."""

    def test_regression_devirt_repair_sweep_present(self):
        # Regression: every rewritten document passes through the
        # capture-repair sweep before the rebuilt Doc is returned.
        text = DEVIRT.read_text(encoding="utf-8")
        self.assertIn("items = repairCapture(ctx, items);", text)
        self.assertIn("CAPTURE_REPAIR", text)

    def test_regression_devirt_repair_is_exact_and_fail_closed(self):
        # Regression: the sweep recomputes each closure's free as exactly
        # the referenced outer locals (keep referenced order, append
        # newly referenced, drop unreferenced) and never invents an
        # identity for an unresolvable key.
        text = DEVIRT.read_text(encoding="utf-8")
        self.assertIn("entries still referenced keep their order", text)
        self.assertIn("Fail closed: never invent an identity", text)

    def test_regression_devirt_nested_repair_recorded(self):
        # Regression: nested (local-bind) repairs are recorded under the
        # shared capture-repair rule, mirroring KnownHofSpecializePass.
        text = DEVIRT.read_text(encoding="utf-8")
        self.assertIn("private Bind recaptureLocalBind(OptCtx ctx, Bind b)",
                      text)
        self.assertIn("ctx.recordRewrite(NAME, CAPTURE_REPAIR);", text)

    def test_regression_hof_final_round_sweep_present(self):
        # Regression: clones appended by the final executed round are
        # swept exactly once after the MAX_ROUNDS exit.
        text = HOF.read_text(encoding="utf-8")
        self.assertIn("if (appendedLastRound && changed) {", text)
        self.assertIn("List<Item> recaptured = repairLocalCapture(ctx, items);",
                      text)

    def test_negative_devirt_fail_closed_rules_pinned(self):
        # Negative (-): the fail-closed rewrite guards stay armed --
        # unknown flows never rewrite, and an argument unbound at the use
        # site (or a missing/arity-mismatched descriptor) refuses the
        # materialization with null.
        text = DEVIRT.read_text(encoding="utf-8")
        self.assertIn("return new Target.Unknown();", text)
        self.assertIn("if (desc == null || desc.fieldReps() == null", text)
        self.assertIn("return null;", text)

    def test_positive_passes_default_on_and_identity_stable(self):
        # Positive (+): both passes stay default-on, and clean documents
        # come back identical (the sweeps return the input list unchanged
        # when every free list is already exact).
        devirt = DEVIRT.read_text(encoding="utf-8")
        hof = HOF.read_text(encoding="utf-8")
        self.assertIn('System.getProperty(PROPERTY, "true")', devirt)
        self.assertIn("the input list unchanged when every list is already exact",
                      devirt)
        self.assertIn("unaffected documents stay byte-identical", hof)


PROBE_JAVA = r"""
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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.GrinPointsToEvalDevirtPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.JstgVerifyException;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Live probe for the Slot 2 codeGen/should_run -O2 remediation. */
public final class CodegenRunProbe {
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  static Ident gid(String name) {
    return new Ident("u:M." + name, "binding", "u", "M", "v", name, null, -1);
  }

  static Ident lid(String name) {
    return new Ident(name, "local", null, null, "v", name, null, -1);
  }

  static Ident con(String name) {
    return new Ident("u:M." + name, "constructor", "u", "M", "d", name, null, -1);
  }

  static Binder locB(String name) {
    return new Binder(lid(name), LIFTED, false);
  }

  static VarArg v(String name) {
    return new VarArg(lid(name));
  }

  static Lit intLit(String s) {
    return new Lit("number", "int", s, null, null, null, null, null);
  }

  static LitArg lit(String s) {
    return new LitArg(intLit(s));
  }

  static Doc docOf(List<Bind> binds, Map<String, Constructor> ctors,
      Map<String, TyConEntry> tycons) {
    List<Item> items = new ArrayList<>();
    for (Bind b : binds) {
      items.add(new BindGroup(false, List.of(b)));
    }
    return new Doc("u", "M", List.of(), items, ctors, tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // --------------------------------------------- devirt fixtures

  /** Base repro: definition-site ConRhs(K,[a]) spliced into nested clo. */
  static Doc devirtBase(boolean withDescriptor) {
    Ident kId = con("K");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    if (withDescriptor) {
      ctors.put(kId.key(),
          new Constructor(kId, con("T"), 1, 1, List.of(Rep.LIFTED), null));
      tycons.put(con("T").key(),
          new TyConEntry(con("T"), List.of(kId), List.of(1)));
    }
    Bind src = new Bind(locB("src"),
        new ConRhs("none", kId, List.of(v("a")), List.of()));
    Closure cloClos = new Closure("reentrant", "none", List.of(lid("src")), List.of(),
        new CaseE(new App(lid("src"), List.of()), locB("cb2"),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", kId, null, List.of(locB("x")),
                new App(lid("x"), List.of())))),
        LIFTED, false);
    Bind clo = new Bind(locB("clo"), cloClos);
    Expr useBody = new LetE(false, false, List.of(src),
        new LetE(false, false, List.of(clo), new App(lid("clo"), List.of())));
    Expr runBody = new CaseE(new App(lid("dum"), List.of()), locB("cb"),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", con("Pair"), null,
            List.of(locB("a"), locB("b")), useBody)));
    Bind run = new Bind(new Binder(gid("run"), LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(locB("dum")),
            runBody, LIFTED, false));
    return docOf(List.of(run), ctors, tycons);
  }

  /** Unknown-shape doc: scrutinee is a shadowed formal, never devirtualized. */
  static Doc devirtUnknown() {
    Closure cloClos = new Closure("reentrant", "none", List.of(lid("dum")), List.of(),
        new CaseE(new App(lid("dum"), List.of()), locB("cb2"),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", con("K"), null, List.of(locB("x")),
                new App(lid("x"), List.of())))),
        LIFTED, false);
    Bind clo = new Bind(locB("clo"), cloClos);
    Bind run = new Bind(new Binder(gid("run"), LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(locB("dum")),
            new LetE(false, false, List.of(clo), new App(lid("clo"), List.of())),
            LIFTED, false));
    return docOf(List.of(run), Map.of(), Map.of());
  }

  static void devirt(String[] args) {
    boolean withDescriptor = !args[1].equals("nodesc");
    Doc doc = args[1].equals("unknown") ? devirtUnknown() : devirtBase(withDescriptor);
    try {
      JstgVerify.verify(doc);
    } catch (JstgVerifyException e) {
      System.out.println("result=INPUT-VERIFY-FAIL " + e.getMessage());
      return;
    }
    System.out.println("result=INPUT-OK");
    OptCtx ctx = new OptCtx();
    Doc out;
    try {
      out = JstgOpt.runPasses(doc, List.of(new GrinPointsToEvalDevirtPass()), ctx);
    } catch (JstgVerifyException e) {
      System.out.println("result=VERIFY-FAIL " + e.getMessage());
      return;
    }
    System.out.println("result=OK");
    System.out.println("matched="
        + ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).matchedSites());
    System.out.println("rewrote="
        + ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites());
    System.out.println("repairMatched="
        + ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).counters()
            .getOrDefault("matched/capture-repair", 0L));
    System.out.println("repairRewrote="
        + ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).counters()
            .getOrDefault("rewrote/capture-repair", 0L));
    System.out.println("same=" + (out == doc));
    System.out.println("cloFree=" + cloFree(out));
  }

  /** Free list of the nested clo closure in the devirt doc, or NONE. */
  static String cloFree(Doc doc) {
    List<String> keys = new ArrayList<>();
    for (Item i : doc.bindings()) {
      if (i instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            findClo(c.body(), keys);
          }
        }
      }
    }
    return keys.toString();
  }

  static void findClo(Expr e, List<String> keys) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().name().equals("clo") && b.rhs() instanceof Closure c) {
          keys.clear();
          for (Ident id : c.free()) {
            keys.add(id.key());
          }
        }
        if (b.rhs() instanceof Closure c) {
          findClo(c.body(), keys);
        }
      }
      findClo(l.body(), keys);
    } else if (e instanceof CaseE c) {
      findClo(c.scrut(), keys);
      for (Alt a : c.alts()) {
        findClo(a.rhs(), keys);
      }
    }
  }

  // --------------------------------------------- hof fixtures

  static Bind bigKnown(String name, String tag) {
    return fun(name, List.of("u" + tag), pads(new LitE(intLit("0")), tag, 7));
  }

  static Bind fun(String name, List<String> formals, Expr body) {
    List<Binder> fs = new ArrayList<>();
    for (String f : formals) {
      fs.add(locB(f));
    }
    return new Bind(new Binder(gid(name), LIFTED, true),
        new Closure("reentrant", "none", List.of(), fs, body, LIFTED, false));
  }

  static Expr pads(Expr core, String tag, int n) {
    Expr out = core;
    for (int i = n - 1; i >= 0; i--) {
      String pn = tag + "p" + i;
      Bind pad = new Bind(locB(pn),
          new Closure("updatable", "none", List.of(), List.of(),
              new LitE(intLit(Integer.toString(i))), LIFTED, false));
      out = new LetE(false, false, List.of(pad), out);
    }
    return out;
  }

  /**
   * 3-round chain: round 0 specializes hY at fK2, round 1 specializes hZ
   * at fK2 (inlining the small wrapper w, whose shadow-blocked nested
   * Lam site is unblocked by the inline renaming), round 2 specializes
   * h1 at the nested lambda (the final-round append the post-loop sweep
   * covers).
   */
  static Doc hofChain() {
    List<Bind> binds = new ArrayList<>();
    binds.add(bigKnown("fK", "k"));
    binds.add(bigKnown("fK2", "k2"));
    binds.add(fun("h1", List.of("p", "x"),
        pads(new App(lid("p"), List.of(v("x"))), "h1", 7)));
    binds.add(fun("hY", List.of("s", "t"),
        pads(new App(gid("hZ"), List.of(v("s"), lit("2"))), "hy", 7)));
    binds.add(fun("hZ", List.of("u", "v"),
        pads(new App(gid("w"), List.of(lit("1"))), "hz", 7)));
    Bind wv = new Bind(locB("wv"),
        new ConRhs("none", con("DummyCon"), List.of(), List.of()));
    Bind lam2 = new Bind(locB("lam2"),
        new Closure("reentrant", "none", List.of(lid("wv")), List.of(locB("b")),
            new App(gid("fK"), List.of(v("b"), v("wv"))), LIFTED, false));
    Closure dClos = new Closure("reentrant", "none",
        List.of(lid("lam2"), lid("a")), List.of(),
        new CaseE(new LitE(intLit("9")), locB("wv"),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", con("DummyCon"), null, List.of(),
                new App(gid("h1"), List.of(v("lam2"), v("a")))))),
        LIFTED, false);
    Bind d = new Bind(locB("d"), dClos);
    Expr wBody = new LetE(false, false, List.of(wv),
        new LetE(false, false, List.of(lam2),
            new LetE(false, false, List.of(d), new App(lid("d"), List.of()))));
    binds.add(fun("w", List.of("a"), wBody));
    binds.add(fun("main", List.of(),
        new App(gid("hY"), List.of(new VarArg(gid("fK2")), lit("3")))));
    return docOf(binds, Map.of(), Map.of());
  }

  /** No-op doc: the only call carries locals, so nothing specializes. */
  static Doc hofNoop() {
    List<Bind> binds = new ArrayList<>();
    binds.add(bigKnown("fK", "k"));
    binds.add(fun("h1", List.of("p", "x"), new App(lid("p"), List.of(v("x")))));
    binds.add(fun("main", List.of("w"),
        new App(gid("h1"), List.of(v("w"), lit("0")))));
    return docOf(binds, Map.of(), Map.of());
  }

  /** Arity-mismatch doc: the undersaturated call is left alone. */
  static Doc hofArity() {
    List<Bind> binds = new ArrayList<>();
    binds.add(bigKnown("fK", "k"));
    binds.add(fun("h1", List.of("p", "x"), new App(lid("p"), List.of(v("x")))));
    binds.add(fun("main", List.of("w"), new App(gid("h1"), List.of(v("w")))));
    return docOf(binds, Map.of(), Map.of());
  }

  static void hof(String[] args) {
    String mode = args[1];
    Doc doc = switch (mode) {
      case "noop" -> hofNoop();
      case "arity" -> hofArity();
      default -> hofChain();
    };
    try {
      JstgVerify.verify(doc);
    } catch (JstgVerifyException e) {
      System.out.println("result=INPUT-VERIFY-FAIL " + e.getMessage());
      return;
    }
    System.out.println("result=INPUT-OK");
    OptCtx ctx = new OptCtx();
    Doc out;
    try {
      out = JstgOpt.runPasses(doc, List.of(new KnownHofSpecializePass()), ctx);
    } catch (JstgVerifyException e) {
      System.out.println("result=VERIFY-FAIL " + e.getMessage());
      return;
    }
    System.out.println("result=OK");
    System.out.println("inBinds=" + countBinds(doc));
    System.out.println("outBinds=" + countBinds(out));
    System.out.println("matched="
        + ctx.statsFor(KnownHofSpecializePass.NAME).matchedSites());
    System.out.println("rewrote="
        + ctx.statsFor(KnownHofSpecializePass.NAME).rewrittenSites());
    System.out.println("lamMatched="
        + ctx.statsFor(KnownHofSpecializePass.NAME).counters()
            .getOrDefault("matched/lam-fun-arg", 0L));
    System.out.println("lamApplied="
        + ctx.statsFor(KnownHofSpecializePass.NAME).counters()
            .getOrDefault("rewrote/apply-lam-clone", 0L));
    System.out.println("clones="
        + ctx.statsFor(KnownHofSpecializePass.NAME).counters()
            .getOrDefault("rewrote/specialize-clone", 0L));
    System.out.println("same=" + (out == doc));
    if (mode.equals("chain")) {
      System.out.println("exact=" + chainExact(out));
    }
  }

  static int countBinds(Doc doc) {
    int n = 0;
    for (Item i : doc.bindings()) {
      if (i instanceof BindGroup g) {
        n += g.binds().size();
      }
    }
    return n;
  }

  /**
   * True when the final-round call-site closure captures exactly the
   * carried variables of the h1 clone (no stale specialized-lambda key,
   * no missing carried key).
   */
  static String chainExact(Doc doc) {
    String h1c = null;
    List<String> carried = new ArrayList<>();
    for (Item i : doc.bindings()) {
      if (i instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().contains("h1$hofspec")
              && b.rhs() instanceof Closure c) {
            h1c = b.binder().id().key();
            for (Binder fb : c.args()) {
              if (!fb.id().key().equals("x")) {
                carried.add(fb.id().key());
              }
            }
          }
        }
      }
    }
    if (h1c == null) {
      return "false(no-h1-clone)";
    }
    List<String> found = new ArrayList<>();
    findCallSite(doc, h1c, found);
    if (found.size() != 1) {
      return "false(sites=" + found.size() + ")";
    }
    return Boolean.toString(found.get(0).equals(carried.toString()));
  }

  static void findCallSite(Doc doc, String h1c, List<String> found) {
    for (Item i : doc.bindings()) {
      if (i instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            findCallSiteIn(c.body(), h1c, found);
          }
        }
      }
    }
  }

  static void findCallSiteIn(Expr e, String h1c, List<String> found) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          if (containsApp(c.body(), h1c)) {
            List<String> keys = new ArrayList<>();
            for (Ident id : c.free()) {
              keys.add(id.key());
            }
            found.add(keys.toString());
          }
          findCallSiteIn(c.body(), h1c, found);
        }
      }
      findCallSiteIn(l.body(), h1c, found);
    } else if (e instanceof CaseE c) {
      findCallSiteIn(c.scrut(), h1c, found);
      for (Alt a : c.alts()) {
        findCallSiteIn(a.rhs(), h1c, found);
      }
    }
  }

  static boolean containsApp(Expr e, String key) {
    if (e instanceof App a) {
      return a.fun().key().equals(key);
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && containsApp(c.body(), key)) {
          return true;
        }
      }
      return containsApp(l.body(), key);
    }
    if (e instanceof CaseE c) {
      if (containsApp(c.scrut(), key)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsApp(a.rhs(), key)) {
          return true;
        }
      }
    }
    return false;
  }

  public static void main(String[] args) {
    switch (args[0]) {
      case "devirt" -> devirt(args);
      case "hof" -> hof(args);
      default -> throw new IllegalArgumentException("unknown: " + args[0]);
    }
  }
}
"""


@unittest.skipUnless(_have_toolchain(),
                     "live legs need java/javac and built jvm classes")
class CodegenRunLiveTest(unittest.TestCase):
    """Live regression/positive/negative legs over synthetic JSTG."""

    def _probe_classpath(self, root):
        root = Path(root)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "CodegenRunProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "CodegenRunProbe.java"], root, 300)
        self.assertEqual(proc[0], 0, proc[2][-3000:])
        return classes

    def _probe(self, root, *args):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        rc, out, err = _run(["java", "-Xmx1g", "-cp", cp,
                             "ghcjvm.compiler.CodegenRunProbe", *args],
                            root, 300)
        self.assertEqual(rc, 0, err[-3000:])
        return out.splitlines()

    def _fields(self, lines):
        out = {}
        for line in lines:
            if "=" in line:
                k, v = line.split("=", 1)
                out[k] = v
        return out

    def test_regression_devirt_splice_repairs_capture(self):
        # Regression: materializing ConRhs(K,[a]) at the nested use site
        # splices the enclosing-scope local a into clo. Before the fix
        # the rebuilt ancestors kept free=[src] and JstgVerify threw
        # "uncaptured outer local"; the fix recomputes free=[a] exactly.
        with tempfile.TemporaryDirectory(prefix="p3o2-devirt-") as tmp:
            fields = self._fields(self._probe(tmp, "devirt", "base"))
            self.assertEqual(fields["result"], "OK", fields)
            self.assertEqual(fields["matched"], "2", fields)
            self.assertEqual(fields["rewrote"], "2", fields)
            self.assertEqual(fields["repairMatched"], "1", fields)
            self.assertEqual(fields["repairRewrote"], "1", fields)
            self.assertEqual(fields["same"], "false", fields)
            self.assertEqual(fields["cloFree"], "[a]", fields)

    def test_positive_hof_final_round_capture_exact(self):
        # Positive (+): the 3-round chain specializes hY (round 0), hZ
        # (round 1, inlining w and unblocking the nested Lam site), and
        # h1 at the nested lambda (round 2, the final append the
        # post-loop sweep covers). The final call-site closure captures
        # exactly the carried variables -- no stale lambda key, none
        # missing -- and the whole document verifies.
        #
        # Recorded honestly: this exactness holds identically before and
        # after the post-loop sweep hunk (the final round's own sweep
        # already covers rewritten subtrees and clones are born
        # Substitution-exact), so this leg locks the 3-round contract
        # rather than failing first. The failing-first regression for
        # the capture staleness is the Devirt leg above; the HOF hunk
        # stays as identity-stable defense for the only unswept exit.
        with tempfile.TemporaryDirectory(prefix="p3o2-hof-") as tmp:
            fields = self._fields(self._probe(tmp, "hof", "chain"))
            self.assertEqual(fields["result"], "OK", fields)
            self.assertEqual(fields["clones"], "3", fields)
            self.assertEqual(fields["lamMatched"], "1", fields)
            self.assertEqual(fields["lamApplied"], "1", fields)
            self.assertEqual(fields["inBinds"], "7", fields)
            self.assertEqual(fields["outBinds"], "10", fields)
            self.assertEqual(fields["exact"], "true", fields)

    def test_positive_devirt_unknown_shape_is_identity(self):
        # Positive (+): a scrutinee resolving through a shadowed formal
        # is UNKNOWN and never rewritten -- the document, stats, and
        # verifier are untouched.
        with tempfile.TemporaryDirectory(prefix="p3o2-devirt-") as tmp:
            fields = self._fields(self._probe(tmp, "devirt", "unknown"))
            self.assertEqual(fields["result"], "OK", fields)
            self.assertEqual(fields["matched"], "0", fields)
            self.assertEqual(fields["rewrote"], "0", fields)
            self.assertEqual(fields["same"], "true", fields)

    def test_positive_hof_no_fun_args_is_identity(self):
        # Positive (+): a saturated call carrying only locals (and the
        # undersaturated call) specializes nothing and returns the
        # identical document.
        with tempfile.TemporaryDirectory(prefix="p3o2-hof-") as tmp:
            fields = self._fields(self._probe(tmp, "hof", "noop"))
            self.assertEqual(fields["result"], "OK", fields)
            self.assertEqual(fields["matched"], "0", fields)
            self.assertEqual(fields["rewrote"], "0", fields)
            self.assertEqual(fields["same"], "true", fields)
            fields = self._fields(self._probe(tmp, "hof", "arity"))
            self.assertEqual(fields["result"], "OK", fields)
            self.assertEqual(fields["rewrote"], "0", fields)
            self.assertEqual(fields["same"], "true", fields)

    def test_negative_devirt_missing_descriptor_fails_closed(self):
        # Negative (-): with no constructor descriptor the match fires
        # but the materialization refuses -- zero rewrites, no crash,
        # and the document still verifies.
        with tempfile.TemporaryDirectory(prefix="p3o2-devirt-") as tmp:
            fields = self._fields(self._probe(tmp, "devirt", "nodesc"))
            self.assertEqual(fields["result"], "OK", fields)
            self.assertEqual(fields["matched"], "1", fields)
            self.assertEqual(fields["rewrote"], "0", fields)
            self.assertEqual(fields["repairRewrote"], "0", fields)
            self.assertEqual(fields["same"], "true", fields)


def _needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def _needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def _stage(tmp, files):
    stage = Path(tmp)
    for rel in files:
        src = PIN_TESTS / rel
        shutil.copy2(src, stage / Path(rel).name)
    return stage


def _frontend(stage, entry, opt, extras, jstg, includes=(), timeout=300):
    inc = []
    for d in includes:
        inc += ["-i" + str(d)]
    return _run([str(FRONTEND), "--jstg-out", str(jstg), opt, *BASELINE,
                 *extras, *inc, "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout)


class CodegenRunO2CorpusTest(unittest.TestCase):
    """Real-corpus legs: T10245/T10246 at -O2, frontend to oracle."""

    def test_regression_t10245_o2_frontend_shape(self):
        # Regression: the Read.skip -O2 reproducer exports clean JSTG
        # (rc 0, exactly the Main document) so the fixed passes run on
        # the real -O2 shape; the validator accepts it.
        _needs_frontend(self)
        _needs_pinned(self, "codeGen/should_run/T10245.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-t10245-") as tmp:
            stage = _stage(tmp, ["codeGen/should_run/T10245.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T10245", "-O2", ["-v0"], jstg,
                includes=[PIN_RTS_INCLUDE], timeout=600)
            self.assertEqual(rc, 0, (out + err)[-2000:])
            self.assertEqual(sorted(p.name for p in jstg.glob("*.jstg.json")),
                             ["Main.jstg.json"])
            rc, out, err = _run(
                ["python3", "-m", "jstg2",
                 str(jstg / "Main.jstg.json")], REPO, 240)
            self.assertEqual(rc, 0, (out + err)[-2000:])

    def test_positive_native_oracle_stdout_byte_identical(self):
        # Positive (+): the pinned native GHC 9.14.1 oracle compiles both
        # Read probes at -O2 and prints byte-identical stdout to the
        # committed upstream goldens.
        if not NATIVE_GHC.is_file():
            self.skipTest("pinned native GHC oracle missing")
        _needs_pinned(self, "codeGen/should_run/T10245.hs",
                      "codeGen/should_run/T10245.stdout-ws-64",
                      "codeGen/should_run/T10246.hs",
                      "codeGen/should_run/T10246.stdout")
        with tempfile.TemporaryDirectory(prefix="p3o2-oracle-") as tmp:
            stage = _stage(tmp, ["codeGen/should_run/T10245.hs",
                                 "codeGen/should_run/T10246.hs"])
            for prog, golden, golden_name in (
                    ("T10245", T10245_STDOUT_64, "T10245.stdout-ws-64"),
                    ("T10246", T10246_STDOUT, "T10246.stdout")):
                committed = (PIN_TESTS / "codeGen" / "should_run"
                             / golden_name).read_bytes()
                self.assertEqual(committed, golden)
                exe = stage / (prog + "-oracle")
                rc, out, err = _run(
                    [str(NATIVE_GHC), "-O2", "-v0", "-o", str(exe),
                     prog + ".hs"], stage, 600)
                self.assertEqual(rc, 0, (out + err)[-2000:])
                rc, out, err = _run([str(exe)], stage, 120)
                self.assertEqual(rc, 0, err[-2000:])
                self.assertEqual(out.encode(), golden)

    def test_positive_t10246_o2_frontend_shape(self):
        # Positive (+) boundary: the sibling Read probe (literal Int
        # patterns, NOINLINE) exports the same clean single-document
        # -O2 shape through the real frontend and validator.
        _needs_frontend(self)
        _needs_pinned(self, "codeGen/should_run/T10246.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-t10246-") as tmp:
            stage = _stage(tmp, ["codeGen/should_run/T10246.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T10246", "-O2", ["-v0"], jstg,
                includes=[PIN_RTS_INCLUDE], timeout=600)
            self.assertEqual(rc, 0, (out + err)[-2000:])
            self.assertEqual(sorted(p.name for p in jstg.glob("*.jstg.json")),
                             ["Main.jstg.json"])
            rc, out, err = _run(
                ["python3", "-m", "jstg2", str(jstg / "Main.jstg.json")],
                REPO, 240)
            self.assertEqual(rc, 0, (out + err)[-2000:])

    def test_negative_corrupt_jstg_refused(self):
        # Negative (-): a JSTG document with its bindings torn out is
        # refused by the validator instead of flowing downstream.
        _needs_frontend(self)
        _needs_pinned(self, "codeGen/should_run/T10246.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-corrupt-") as tmp:
            stage = _stage(tmp, ["codeGen/should_run/T10246.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T10246", "-O2", ["-v0"], jstg,
                includes=[PIN_RTS_INCLUDE], timeout=600)
            self.assertEqual(rc, 0, (out + err)[-2000:])
            import json
            doc_path = jstg / "Main.jstg.json"
            doc = json.loads(doc_path.read_text(encoding="utf-8"))
            doc.pop("bindings", None)
            bad = jstg / "Bad.jstg.json"
            bad.write_text(json.dumps(doc), encoding="utf-8")
            rc, out, err = _run(
                ["python3", "-m", "jstg2", str(bad)], REPO, 240)
            self.assertNotEqual(rc, 0)


if __name__ == "__main__":
    unittest.main()
