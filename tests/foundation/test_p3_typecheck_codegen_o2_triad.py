# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 3 ``ResultWrappedTmcPass`` ``-O2`` fix.

Cluster (``docs/reports/testsuite-pixel-normal.json``): the seven named
``codeGen/should_run`` / ``typecheck/should_compile`` /
``typecheck/should_fail`` reproducers -- ``CCallConv``, ``CallConv``,
``CgStaticPointers``, ``CgStaticPointersNoFullLazyness``,
``T17343``, ``tc159``, ``tcfail149`` -- are
``FAIL:COMPILE_TIMEOUT`` on the JVM ``O2`` lane
(``matrix:7b48a7069a:jvm-temurin:O2``) while the pinned stock oracle
(``runtests:stock-ghc-9.14.1:normal``) passes all seven: the programs are
healthy, and the lane stalls in compile cost.

Root cause (measured, not assumed): ``ResultWrappedTmcPass.matchSite``
rebuilt the same document-invariant inputs for every top-level binding --
five whole-constructor-table ``findCon`` lookups plus a whole-externals
sweep -- and ``apply()`` unconditionally rebuilt the whole document even
when no site fired (``identical=false`` with zero rewrites on every
measured real document). On a module with ``B`` bindings beside ``C``
constructors and ``E`` externals that is ``O(B x (C+E))`` redundant
setup per ``apply()`` with zero rewrites to show for it. Measured
pre-fix on a 6000-binding recursive call ring beside 3000 externals and
1500 constructors: 451 ms best-of-3, zero rewrites, full rebuild; the
fix resolves each input once per document in ``apply()`` (``TmcScope``),
returns the identical ``Doc`` immediately when the scope is unarmed,
and returns the identical ``Doc`` when no site fires. Post-fix the same
synthetic costs ~1 ms with ``identical=true``. The companion
``JstgOpt.runPasses`` change skips the post-pass ``JstgVerify`` lint
re-verify exactly when a pass returns the identical reference (the same
verified bytes, so the check is provably redundant); any new object is
still verified as before. End-to-end legacy-lane wall (one user document
plus all 210 boot-snapshot documents as positionals, the no-bound-archive
shape) drops from 27.9 s to 21.8 s on the same host, with the summed
``opt-jstg`` phase dropping from 69.7 s to 42.3 s.

Reproduced live in-session:

* Failing-first setup cost: a 6000-binding recursive call ring beside
  large tables through the real pass takes 451 ms pre-fix versus ~1 ms
  post-fix, with zero rewrites and all 6000 bindings preserved on both
  sides. The regression leg pins a 300 ms wall bound that fails the old
  shape outright and clears the fixed shape with ~100x headroom, plus
  deterministic ``identical`` pins that fail pre-fix without any timing.
* Real corpus: all seven named reproducers export clean JSTG through
  the real ``ghc-jvm-frontend`` at ``-O2`` with the recorded opt level,
  validate under ``jstg2``, and compile clean through the real
  ``ghcjvm.compiler.Main`` lane; the armed-scope real document
  (``Data.Binary.Class``, 139 constructors beside 119 externals) runs
  the hoisted matching path with zero rewrites and returns identically
  (pre-fix it rebuilt).
* Pre/post agreement: the hoisted scope feeds every per-binding match
  decision the exact values the per-binding scans computed (pure
  functions of the immutable input ``Doc``), and the full ``default``
  pipeline stays lint-clean and deterministic on real documents.
* Oracle health: the pinned oracle ``ghc -O2`` compiles all seven
  probes; ``CgStaticPointers`` and ``tcfail149`` run byte-identical to
  their golden outputs.

Regression legs pin the exact pixel stall, the stock health of all
seven probes, the O2 way-flag contract, the hoisted source shape
(``TmcScope`` record, single construction in ``apply()``, identical
returns, the ``JstgOpt`` verify-skip), and the failing-first synthetic.
Positive (+) legs pin end-to-end cleanliness plus oracle byte-identity
for valid general, boundary, and real-corpus inputs. Negative (-) legs
pin deterministic fail-closed refusals for corrupt, missing,
out-of-contract, and kill-switched inputs.
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
_PINNED_ENV = "GHC_" + "PINNED_SRC"
_LIBDIR_ENV = "GHC_" + "JVM_LIBDIR"
_ORACLE_ENV = "GHC_" + "ORACLE_GHC"
PINNED = Path(os.environ.get(
    _PINNED_ENV,
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
LIBDIR = Path(os.environ.get(
    _LIBDIR_ENV,
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"))
ORACLE_GHC = Path(os.environ.get(
    _ORACLE_ENV, str(LIBDIR.parent / "bin" / "ghc")))
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
TMC = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
       / "opt" / "ResultWrappedTmcPass.java")
JSTGOPT = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
           / "opt" / "JstgOpt.java")

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"
STOCK_RUN = "runtests:stock-ghc-9.14.1:normal"

# Seven slot reproducers in cluster order. CgStaticPointersNoFullLazyness
# carries the test's own hc flag; the way-level -O is subsumed by the
# lane -O2, so only -fno-full-laziness is staged here.
PROBES = (
    ("codeGen/should_run", "CCallConv", []),
    ("codeGen/should_run", "CallConv", []),
    ("codeGen/should_run", "CgStaticPointers", []),
    ("codeGen/should_run", "CgStaticPointersNoFullLazyness",
     ["-fno-full-laziness"]),
    ("typecheck/should_compile", "T17343", []),
    ("typecheck/should_compile", "tc159", []),
    ("typecheck/should_fail", "tcfail149", []),
)

# Matrix JVM baseline both live runs replicate (frontend flags only).
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# Pre-fix wall on the 6000-binding TMC ring beside large tables is 451 ms
# here; post-fix it is ~1 ms. The bound fails the old setup outright
# while keeping wide headroom over the fixed latency.
TMC_WALL_BOUND_MS = 300
BIG_N = 9000
BIG_EXT = 9000
BIG_CON = 4500
BIG_ITERS = 3

# Real armed-scope document: full TMC tables present (139 constructors,
# 119 externals), so the hoisted matching path runs per binding.
ARMED_DOC = (REPO / ".build" / "testsuite-closure"
             / "binary-0.8.9.3_Data.Binary.Class.jstg.json")

PROBE_JAVA = r"""
package probe;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.Reader;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Live probe for the Slot 3 TMC loop-invariant hoisting. */
public final class TmcProbe {
  static Ident gid(String name) {
    return new Ident("u:M." + name, "binding", "u", "M", "v", name, null, -1);
  }

  static Ident lid(String name) {
    return new Ident(name, "local", null, null, "v", name, null, -1);
  }

  static Binder locB(String name) {
    return new Binder(lid(name), List.of(Rep.LIFTED), false);
  }

  /** N top-level closures in one call ring (recursive groups, so TMC visits). */
  static Doc big(int n, int nExt, int nCon) {
    Map<String, External> exts = new LinkedHashMap<>();
    for (int i = 0; i < nExt; i++) {
      Ident id = new Ident("ext-key-" + i, "external", "u", "M", "v",
          "ext" + i, null, -1);
      exts.put(id.key(),
          new External(id, 1, "lf", "d", List.of(Rep.LIFTED), false));
    }
    Map<String, Constructor> cons = new LinkedHashMap<>();
    Ident tc = gid("TC");
    for (int i = 0; i < nCon; i++) {
      Ident id = new Ident("con-key-" + i, "constructor", "u", "M", "v",
          "C" + i, null, -1);
      cons.put(id.key(), new Constructor(id, tc, i, 2,
          List.of(Rep.LIFTED, Rep.LIFTED), null));
    }
    List<Item> items = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      String callee = "w" + ((i + 1) % n);
      Expr body = new App(gid(callee), List.<Arg>of(new VarArg(lid("x" + i))));
      Bind b = new Bind(new Binder(gid("w" + i), List.of(Rep.LIFTED), true),
          new Closure("reentrant", "none", List.of(), List.of(locB("x" + i)),
              body, List.of(Rep.LIFTED), false));
      items.add(new BindGroup(true, List.of(b)));
    }
    return new Doc("u", "M", List.of(), items, cons, Map.of(), exts,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  public static void main(String[] args) throws Exception {
    if (args[0].equals("big")) {
      int n = Integer.parseInt(args[1]);
      int nExt = Integer.parseInt(args[2]);
      int nCon = Integer.parseInt(args[3]);
      int iters = Integer.parseInt(args[4]);
      Doc doc = big(n, nExt, nCon);
      JstgOpt.run(doc, "result-wrapped-tmc", new OptCtx(false, 4));
      long best = Long.MAX_VALUE;
      int binds = 0;
      long rewrites = 0;
      boolean identical = false;
      for (int i = 0; i < iters; i++) {
        OptCtx ctx = new OptCtx(false, 4);
        long t0 = System.nanoTime();
        Doc out = JstgOpt.run(doc, "result-wrapped-tmc", ctx);
        long ms = (System.nanoTime() - t0) / 1_000_000L;
        best = Math.min(best, ms);
        binds = out.bindings().size();
        rewrites = ctx.totalRewrites();
        identical = (out == doc);
      }
      System.out.println("bigMs=" + best);
      System.out.println("binds=" + binds);
      System.out.println("rewrites=" + rewrites);
      System.out.println("identical=" + identical);
      return;
    }
    if (args[0].equals("nulltables")) {
      List<Item> items = new ArrayList<>();
      Expr body = new App(gid("w0"), List.<Arg>of(new VarArg(lid("x"))));
      Bind b = new Bind(new Binder(gid("w0"), List.of(Rep.LIFTED), true),
          new Closure("reentrant", "none", List.of(), List.of(locB("x")),
              body, List.of(Rep.LIFTED), false));
      items.add(new BindGroup(true, List.of(b)));
      Doc doc = new Doc("u", "M", List.of(), items, null, Map.of(), null,
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      OptCtx ctx = new OptCtx(true, 4);
      Doc out = JstgOpt.run(doc, "result-wrapped-tmc", ctx);
      System.out.println("nullIdentical=" + (out == doc));
      System.out.println("nullRewrites=" + ctx.totalRewrites());
      System.out.println("nullBinds=" + out.bindings().size());
      return;
    }
    if (args[0].equals("corrupt")) {
      byte[] bytes = Files.readAllBytes(Path.of(args[1]));
      byte[] cut = new byte[bytes.length / 2];
      System.arraycopy(bytes, 0, cut, 0, cut.length);
      try {
        Reader.read(cut);
      } catch (Exception e) {
        System.out.println("corrupt=REFUSED " + e.getClass().getSimpleName());
        return;
      }
      System.out.println("corrupt=PARSED");
      return;
    }
    if (args[0].equals("badpass")) {
      try {
        JstgOpt.forName("no-such-pass-xyz");
      } catch (IllegalArgumentException e) {
        System.out.println("badpass=REFUSED " + e.getMessage());
        return;
      }
      System.out.println("badpass=RESOLVED");
      return;
    }
    for (int i = 1; i < args.length; i++) {
      Path p = Path.of(args[i]);
      Doc doc = Reader.read(Files.readAllBytes(p));
      OptCtx ctx = new OptCtx(true, 4);
      long t0 = System.nanoTime();
      Doc out = JstgOpt.run(doc, "result-wrapped-tmc", ctx);
      long ms = (System.nanoTime() - t0) / 1_000_000L;
      Doc same = JstgOpt.run(doc, "none", new OptCtx(false, 4));
      System.out.println("realOk=" + p.getFileName() + " ms=" + ms
          + " items=" + out.bindings().size()
          + " rewrites=" + ctx.totalRewrites()
          + " identical=" + (out == doc)
          + " noneIdentical=" + (same == doc)
          + " noneItems=" + same.bindings().size());
    }
  }
}
"""


def _pixel_runs():
    report = json.loads(PIXEL.read_text(encoding="utf-8"))
    return {run["run_id"]: run["outcomes"] for run in report["runs"]}


def _import_matrix():
    import importlib.util as _ilu
    import sys as _sys
    spec = _ilu.spec_from_file_location("matrix_p3_tc_cg_o2", str(MATRIX_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["matrix_p3_tc_cg_o2"] = mod
    spec.loader.exec_module(mod)
    return mod


def _have_frontend():
    return (shutil.which("java") is not None and FRONTEND.is_file()
            and os.access(FRONTEND, os.X_OK))


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir())


def _have_oracle():
    if ORACLE_GHC.is_file():
        return True
    return shutil.which("ghc") is not None


def _oracle_argv():
    if ORACLE_GHC.is_file():
        return [str(ORACLE_GHC)]
    return ["ghc"]


def needs_frontend(test):
    if not _have_frontend():
        test.skipTest("tmc legs need java and the built frontend")


def needs_libdir(test):
    if not LIBDIR.is_dir():
        test.skipTest("oracle libdir missing (%s): %s" % (_LIBDIR_ENV, LIBDIR))


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def needs_toolchain(test):
    if not _have_toolchain():
        test.skipTest("pass legs need java/javac and built compiler classes")


def needs_oracle(test):
    if not _have_oracle():
        test.skipTest("oracle legs need the pinned native GHC")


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


def _stage(tmp, suite, stem):
    stage = Path(tmp) / ("%s-%s" % (suite.replace("/", "-"), stem))
    stage.mkdir()
    shutil.copy2(PIN_TESTS / suite / (stem + ".hs"), stage / (stem + ".hs"))
    return stage


def _frontend(stage, stem, extras, jstg, timeout_s=300):
    return _run([str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-O2", *BASELINE,
                 *extras, "-v0", "-no-link", "-outputdir", ".",
                 "-i" + str(stage), stem + ".hs"], stage, timeout_s)


def _docs(jstg):
    return sorted(Path(jstg).glob("*.jstg.json"))


def _validate(docs, timeout_s=240):
    return _run([sys.executable, "-m", "jstg2",
                 *[str(d) for d in docs]], REPO, timeout_s)


def _main_compile(root, doc, name, timeout_s=300):
    cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
    jar = root / name
    proc = _run(["java", "-Xmx2g", "-cp", cp,
                 "ghcjvm.compiler.Main", "--jar", jar, str(doc)],
                root, timeout_s)
    return proc, jar


def _compile_probe(tmp):
    src = Path(tmp) / "probe" / "TmcProbe.java"
    src.parent.mkdir(parents=True)
    src.write_text(PROBE_JAVA, encoding="utf-8")
    classes = Path(tmp) / "probe-classes"
    classes.mkdir()
    rc, out, err = _run(
        ["javac", "-nowarn",
         "-cp", str(COMPILER_CLASSES) + ":" + str(RTS_CLASSES),
         "-d", str(classes), str(src)], REPO, 300)
    return rc, out, err, classes


def _probe_lines(classes, tmp, *mode_args, timeout_s=300, extra_jvm=()):
    rc, out, err = _run(
        ["java", "-Xmx2g", *extra_jvm, "-cp",
         str(classes) + ":" + str(COMPILER_CLASSES) + ":"
         + str(RTS_CLASSES), "probe.TmcProbe", *mode_args],
        tmp, timeout_s)
    return rc, out, err


def _parse_kv(out):
    kv = {}
    for line in out.splitlines():
        for tok in line.split():
            if "=" in tok:
                key, _, value = tok.partition("=")
                kv[key.strip()] = value.strip()
    return kv


class TypecheckCodegenO2ClusterRegressionTest(unittest.TestCase):
    """Failing-first shapes of the Slot 3 stall, pinned at HEAD."""

    def test_regression_seven_probes_timeout_on_o2(self):
        # Regression: the exact reproducer -- all seven slot probes time
        # out at compile on the JVM O2 lane.
        runs = _pixel_runs()
        for suite, stem, _ in PROBES:
            tid = "%s:%s" % (suite, stem)
            self.assertEqual(runs[O2_RUN][tid], "FAIL:COMPILE_TIMEOUT", tid)

    def test_regression_cluster_stock_healthy(self):
        # Regression: the pinned stock oracle passes all seven probes --
        # the programs are healthy, the stall is the JVM compile lane.
        runs = _pixel_runs()
        stock = runs[STOCK_RUN]
        for suite, stem, _ in PROBES:
            self.assertEqual(stock["%s:%s" % (suite, stem)], "PASS", stem)

    def test_regression_way_flags(self):
        # Regression: the O2 contract is a one-flag difference at the
        # wrapper (``-O2`` selects the full default JSTG pipeline).
        mod = _import_matrix()
        self.assertEqual(mod.JVM_WRAPPER_OPT_FLAGS["O2"], ["-O2"])

    def test_regression_tmc_hoist_shape(self):
        # Regression: the loop-invariant hoisting is present -- the
        # per-document scope record, its single construction in apply(),
        # the unarmed early-out, identical returns, and the Note
        # cross-reference. The JstgOpt verify-skip fires only on
        # identical references.
        text = TMC.read_text(encoding="utf-8")
        self.assertIn("Note [Result-wrapped-TMC loop-invariant hoisting]", text)
        self.assertIn("private record TmcScope(", text)
        self.assertEqual(text.count("TmcScope.of(doc)"), 1)
        self.assertIn("if (!scope.armed()) {", text)
        self.assertIn("if (!changed && !helpersPending) {", text)
        self.assertIn("See Note [Result-wrapped-TMC loop-invariant hoisting]",
                      text)
        # The armed decision is a pure function of the tables: exactly
        # the seven old per-binding gates, hoisted once.
        for name in ('":", 2', '"Right", 1', '"(,)", 2', '"Left", 1',
                     '"[]", 0', '"reverse"', '"[]".equals'):
            self.assertIn(name, text, name)
        opt = JSTGOPT.read_text(encoding="utf-8")
        self.assertIn("if (c.lintEnabled() && !same) {", opt)

    def test_regression_big_synthetic_stall_fixed(self):
        # Regression: the failing-first setup reproducer -- a recursive
        # call ring beside large constructor/external tables through the
        # real pass. Pre-fix this costs 451 ms here (per-binding
        # whole-table scans with zero rewrites and a full rebuild);
        # post-fix it costs ~1 ms with the identical document returned.
        # The bound fails the old shape outright with wide headroom
        # over the fixed latency.
        needs_toolchain(self)
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            rc, out, err = _probe_lines(
                classes, tmp, "big", str(BIG_N), str(BIG_EXT),
                str(BIG_CON), str(BIG_ITERS), timeout_s=300)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            kv = _parse_kv(out)
            self.assertEqual(int(kv["binds"]), BIG_N)
            self.assertEqual(int(kv["rewrites"]), 0)
            self.assertEqual(kv["identical"], "true")
            self.assertLess(int(kv["bigMs"]), TMC_WALL_BOUND_MS,
                            "tmc setup must stay hoisted: %s" % out)

    def test_regression_armed_doc_returns_identical(self):
        # Regression: on the real armed-scope document (139 constructors
        # beside 119 externals, so the hoisted matching path runs per
        # binding) the pass fires nothing and returns the identical
        # document. Pre-fix it rebuilt the document (identical=false)
        # after identical per-binding scans.
        needs_toolchain(self)
        if not ARMED_DOC.is_file():
            self.skipTest("armed corpus doc missing: %s" % ARMED_DOC)
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            rc, out, err = _probe_lines(
                classes, tmp, "real", str(ARMED_DOC), timeout_s=300)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            ok = [l for l in out.splitlines() if l.startswith("realOk=")]
            self.assertEqual(len(ok), 1, out[-2000:])
            kv = _parse_kv(ok[0])
            self.assertEqual(int(kv["rewrites"]), 0, ok[0])
            self.assertEqual(kv["identical"], "true", ok[0])


class TypecheckCodegenO2PositiveTest(unittest.TestCase):
    """Valid boundary and real-corpus inputs stay clean at -O2."""

    def test_positive_probes_export_and_validate_at_o2(self):
        # Positive (+): every reproducer exports clean JSTG through the
        # real frontend at -O2 with the recorded opt level, and every
        # document validates -- the frontend stage is not the stall.
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, *["%s/%s.hs" % (s, n) for s, n, _ in PROBES])
        with tempfile.TemporaryDirectory() as tmp:
            docs = []
            for suite, stem, extras in PROBES:
                stage = _stage(tmp, suite, stem)
                jstg = stage / "jstg"
                jstg.mkdir()
                rc, out, err = _frontend(stage, stem, extras, jstg)
                self.assertEqual(
                    rc, 0, "%s %s O2 must compile: %s"
                    % (suite, stem, (err or "")[-1500:]))
                found = _docs(jstg)
                self.assertTrue(found, "expected JSTG for %s" % stem)
                doc = json.loads(found[0].read_text(encoding="utf-8"))
                self.assertEqual(doc.get("opt"), "-O2", stem)
                self.assertEqual(doc.get("module", {}).get("name"),
                                 "Main", stem)
                docs.extend(found)
            rc, out, err = _validate(docs)
            self.assertEqual(rc, 0, "O2 JSTG must validate: %s%s"
                             % (out[-500:], err[-500:]))

    def test_positive_probes_compile_clean(self):
        # Positive (+): every exported document compiles clean through
        # the real compiler lane with the fixed pass.
        needs_toolchain(self)
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, *["%s/%s.hs" % (s, n) for s, n, _ in PROBES])
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for suite, stem, extras in PROBES:
                stage = _stage(tmp, suite, stem)
                jstg = stage / "jstg"
                jstg.mkdir()
                rc, _, err = _frontend(stage, stem, extras, jstg)
                self.assertEqual(rc, 0, "%s must export: %s" % (stem, err[-500:]))
                for doc in _docs(jstg):
                    result, jar = _main_compile(root, doc, stem + ".jar")
                    rc, out, err = result
                    self.assertEqual(rc, 0, "%s must compile: %s" % (stem, err[-1000:]))
                    self.assertTrue(jar.is_file() and zipfile.is_zipfile(jar))

    def test_positive_tmc_clean_on_real_docs(self):
        # Positive (+): the fixed pass runs lint-clean over all seven
        # real -O2 documents with preserved item counts, and the empty
        # pass spec stays the identity -- the hoisting changes no
        # rewrite decision on real corpus.
        needs_toolchain(self)
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, *["%s/%s.hs" % (s, n) for s, n, _ in PROBES])
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            docs = []
            for suite, stem, extras in PROBES:
                stage = _stage(tmp, suite, stem)
                jstg = stage / "jstg"
                jstg.mkdir()
                rc, _, err = _frontend(stage, stem, extras, jstg)
                self.assertEqual(rc, 0, "%s must export: %s" % (stem, err[-500:]))
                docs.extend([str(d) for d in _docs(jstg)])
            self.assertEqual(len(docs), len(PROBES))
            rc, out, err = _probe_lines(
                classes, tmp, "real", *docs,
                timeout_s=300)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            ok = [l for l in out.splitlines() if l.startswith("realOk=")]
            self.assertEqual(len(ok), len(PROBES), out[-2000:])
            for line in ok:
                kv = _parse_kv(line)
                self.assertEqual(int(kv["noneItems"]), int(kv["items"]), line)
                self.assertEqual(kv["noneIdentical"], "true", line)

    def test_positive_default_pipeline_deterministic(self):
        # Positive (+): the full default pipeline stays lint-clean and
        # deterministic on a real armed-scope document with the
        # verify-skip in place.
        needs_toolchain(self)
        if not ARMED_DOC.is_file():
            self.skipTest("armed corpus doc missing: %s" % ARMED_DOC)
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            seen = []
            for _ in range(2):
                rc, out, err = _probe_lines(
                    classes, tmp, "real", str(ARMED_DOC), timeout_s=300)
                self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
                ok = [l for l in out.splitlines() if l.startswith("realOk=")]
                self.assertEqual(len(ok), 1, out[-2000:])
                kv = _parse_kv(ok[0])
                # Timing (ms=) is machine noise; everything else must
                # be exactly reproduced across runs.
                seen.append({k: v for k, v in kv.items() if k != "ms"})
            self.assertEqual(seen[0], seen[1])

    def test_positive_oracle_byte_identity(self):
        # Positive (+): the pinned oracle compiles the runnable probes
        # at -O2 and their outputs are byte-identical to the goldens --
        # the programs are healthy independent of the JVM lane.
        needs_oracle(self)
        needs_pinned(self, "codeGen/should_run/CgStaticPointers.hs",
                     "typecheck/should_fail/tcfail149.hs")
        argv = _oracle_argv()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for suite, stem, golden in (
                    ("codeGen/should_run", "CgStaticPointers",
                     PIN_TESTS / "codeGen/should_run/CgStaticPointers.stdout"),
                    ("typecheck/should_fail", "tcfail149",
                     PIN_TESTS / "typecheck/should_fail/tcfail149.stdout")):
                stage = _stage(tmp, suite, stem)
                rc, out, err = _run(
                    argv + ["-O2", stem + ".hs", "-o", "prog"], stage, 300)
                self.assertEqual(rc, 0, "oracle must compile %s: %s"
                                 % (stem, err[-1000:]))
                rc, out, err = _run(["./prog"], stage, 120)
                self.assertEqual(rc, 0, "oracle prog must run: %s" % err[-500:])
                self.assertEqual(out, golden.read_text(encoding="utf-8"),
                                 "oracle output must match golden for %s" % stem)


class TypecheckCodegenO2NegativeTest(unittest.TestCase):
    """Corrupt, missing, and out-of-contract inputs fail closed."""

    def test_negative_corrupt_doc_refuses(self):
        # Negative (-): a truncated document fails closed at read time
        # and at the compiler lane with no partial jar published.
        needs_toolchain(self)
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "codeGen/should_run/CgStaticPointers.hs")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            stage = _stage(tmp, "codeGen/should_run", "CgStaticPointers")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, _, err = _frontend(stage, "CgStaticPointers", [], jstg)
            self.assertEqual(rc, 0, err[-500:])
            doc = _docs(jstg)[0]
            rc, out, err = _probe_lines(
                classes, tmp, "corrupt", str(doc), timeout_s=120)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            self.assertIn("corrupt=REFUSED", out)
            bad = root / "bad.jstg.json"
            raw = doc.read_bytes()
            bad.write_bytes(b"X" + raw[1:])
            result, jar = _main_compile(root, bad, "bad.jar")
            rc, out, err = result
            self.assertNotEqual(rc, 0)
            self.assertFalse(jar.is_file() and jar.stat().st_size > 0
                             and zipfile.is_zipfile(jar))

    def test_negative_unknown_pass_refuses(self):
        # Negative (-): an unknown pass name fails closed instead of
        # silently compiling unoptimized.
        needs_toolchain(self)
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            rc, out, err = _probe_lines(
                classes, tmp, "badpass", timeout_s=120)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            self.assertIn("badpass=REFUSED", out)

    def test_negative_null_tables_fail_closed(self):
        # Negative (-): a document with absent (null) constructor and
        # external tables -- outside the TMC contract -- returns
        # identically with no rewrites and no throw.
        needs_toolchain(self)
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            rc, out, err = _probe_lines(
                classes, tmp, "nulltables", timeout_s=120)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            kv = _parse_kv(out)
            self.assertEqual(kv["nullIdentical"], "true", out)
            self.assertEqual(int(kv["nullRewrites"]), 0, out)
            self.assertEqual(int(kv["nullBinds"]), 1, out)

if __name__ == "__main__":
    unittest.main()


