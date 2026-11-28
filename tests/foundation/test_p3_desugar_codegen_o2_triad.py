# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 3 ``StreamFoldFusionPass`` ``-O2`` fix.

Cluster (``docs/reports/testsuite-pixel-normal.json``): the five named
``deSugar/should_run`` / ``codeGen/should_run`` reproducers --
``DsLambdaCase``, ``DsMultiWayIf``, ``DsStaticPointers``,
``CgStaticPointers``, ``CgStaticPointersNoFullLazyness`` -- are
``FAIL:COMPILE_TIMEOUT`` on both JVM lanes
(``matrix:7b48a7069a:jvm-temurin:O2`` and
``matrix:18550f0b55:jvm-temurin:normal``) while the pinned stock oracle
(``runtests:stock-ghc-9.14.1:normal``) passes all five: the programs are
healthy, and the lanes stall in compile cost.

Root cause (measured, not assumed): every per-top-binding fusion matcher
in ``StreamFoldFusionPass`` rebuilt the same document-invariant inputs
from scratch -- a whole-document ``topBinds`` map (pack, strict), a
whole-constructor-table index scope, constructor/external ident lookups,
and a full copy of the top-level key set plus whole-body key walks
(every matcher). On a multi-thousand-binding module that is
O(bindings x document) redundant setup per matcher with zero rewrites to
show for it (the pass spends most of its time in setup on large modules
while firing nothing). The fix hoists each invariant to once per
document in ``apply()`` (``DocScope``) and shares one fresh-name
avoidance set per ``apply()`` across all bindings and matchers. This is
semantics-preserving: ``taken`` is only ever contains-checked as a
fresh-name backstop and added to -- never iterated, never removed, never
consulted for a match decision -- so a superset avoidance set can only
pick different fresh suffixes in the backstop collision case, never a
wrong program (see Note [Stream-fold loop-invariant hoisting]).

Reproduced live in-session:

* Failing-first setup cost: a synthetic 6000-binding call-ring module
  through the real pass takes 16612 ms pre-fix (pristine-class overlay)
  versus 55 ms post-fix, with zero rewrites and all 6000 bindings
  preserved on both sides. The regression leg pins a 6000 ms wall bound
  that fails pre-fix and clears post-fix with ~100x headroom.
* Real corpus: all five named reproducers export clean JSTG through the
  real ``ghc-jvm-frontend`` at ``-O2``, validate under ``jstg2``, run
  clean through the fixed ``stream-fold`` pass with lint on (zero
  rewrites, binding counts preserved, ``none``-spec identity holds),
  and print byte-identical pinned-oracle outputs under native GHC.
* Pre/post agreement: the pristine and fixed passes return identical
  item counts with zero rewrites on all five real documents, so the
  hoisting changes no rewrite decision.

Regression legs pin the exact pixel stall, the stock health of all five
probes, the O2/normal way-flag contract, and the hoisted source shape
(``DocScope`` record, single ``topBinds`` build, shared ``taken`` set).
Positive (+) legs pin end-to-end cleanliness plus oracle byte-identity
for valid general, boundary, and real-corpus inputs. Negative (-) legs
pin deterministic fail-closed refusals for corrupt, missing, and
out-of-contract inputs.
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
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
SFF = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
       / "opt" / "StreamFoldFusionPass.java")

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"
NORMAL_RUN = "matrix:18550f0b55:jvm-temurin:normal"
STOCK_RUN = "runtests:stock-ghc-9.14.1:normal"

# Five slot reproducers in cluster order. CgStaticPointersNoFullLazyness
# carries the test's own hc flags; the way-level -O is subsumed by the
# lane -O2, so only -fno-full-laziness is staged here.
PROBES = (
    ("deSugar/should_run", "DsLambdaCase", []),
    ("deSugar/should_run", "DsMultiWayIf", []),
    ("deSugar/should_run", "DsStaticPointers", []),
    ("codeGen/should_run", "CgStaticPointers", []),
    ("codeGen/should_run", "CgStaticPointersNoFullLazyness",
     ["-fno-full-laziness"]),
)

# Matrix JVM baseline both live runs replicate (frontend flags only).
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# Pre-fix wall on the 6000-binding call ring is 16612 ms here; post-fix
# it is 55 ms. The bound fails the old setup outright while keeping
# ~100x headroom over the fixed latency.
STREAM_FOLD_WALL_BOUND_MS = 6000
BIG_N = 6000
BIG_ITERS = 3

PROBE_JAVA = r"""
package probe;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.Reader;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** Live probe for the Slot 3 stream-fold hoisting. */
public final class StreamFoldProbe {
  static Ident gid(String name) {
    return new Ident("u:M." + name, "binding", "u", "M", "v", name, null, -1);
  }

  static Ident lid(String name) {
    return new Ident(name, "local", null, null, "v", name, null, -1);
  }

  static Binder locB(String name) {
    return new Binder(lid(name), List.of(Rep.LIFTED), false);
  }

  /** N top-level closures in one call ring; no fusion matcher fires. */
  static Doc big(int n) {
    List<Item> items = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      String callee = "w" + ((i + 1) % n);
      Expr body = new App(gid(callee), List.<Arg>of(new VarArg(lid("x" + i))));
      Bind b = new Bind(new Binder(gid("w" + i), List.of(Rep.LIFTED), true),
          new Closure("reentrant", "none", List.of(), List.of(locB("x" + i)),
              body, List.of(Rep.LIFTED), false));
      items.add(new BindGroup(false, List.of(b)));
    }
    return new Doc("u", "M", List.of(), items, Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  public static void main(String[] args) throws Exception {
    if (args[0].equals("big")) {
      int n = Integer.parseInt(args[1]);
      int iters = Integer.parseInt(args[2]);
      Doc doc = big(n);
      JstgOpt.runPasses(doc, List.of(new StreamFoldFusionPass()),
          new OptCtx(false, 4));
      long best = Long.MAX_VALUE;
      int binds = 0;
      long rewrites = 0;
      for (int i = 0; i < iters; i++) {
        OptCtx ctx = new OptCtx(false, 4);
        long t0 = System.nanoTime();
        Doc out = JstgOpt.runPasses(doc,
            List.of(new StreamFoldFusionPass()), ctx);
        long ms = (System.nanoTime() - t0) / 1_000_000L;
        best = Math.min(best, ms);
        binds = out.bindings().size();
        rewrites = ctx.totalRewrites();
      }
      System.out.println("bigMs=" + best);
      System.out.println("binds=" + binds);
      System.out.println("rewrites=" + rewrites);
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
      Doc out = JstgOpt.run(doc, "stream-fold", ctx);
      long ms = (System.nanoTime() - t0) / 1_000_000L;
      Doc same = JstgOpt.run(doc, "none", new OptCtx(false, 4));
      System.out.println("realOk=" + p.getFileName() + " ms=" + ms
          + " items=" + out.bindings().size()
          + " rewrites=" + ctx.totalRewrites()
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
    spec = _ilu.spec_from_file_location("matrix_p3_ds_cg_o2", str(MATRIX_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["matrix_p3_ds_cg_o2"] = mod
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
        test.skipTest("stream-fold legs need java and the built frontend")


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


def _compile_probe(tmp):
    src = Path(tmp) / "probe" / "StreamFoldProbe.java"
    src.parent.mkdir(parents=True)
    src.write_text(PROBE_JAVA, encoding="utf-8")
    classes = Path(tmp) / "probe-classes"
    classes.mkdir()
    rc, out, err = _run(
        ["javac", "-nowarn",
         "-cp", str(COMPILER_CLASSES) + ":" + str(RTS_CLASSES),
         "-d", str(classes), str(src)], REPO, 300)
    return rc, out, err, classes


def _probe_lines(classes, tmp, *mode_args, timeout_s=300):
    rc, out, err = _run(
        ["java", "-Xmx2g", "-cp",
         str(classes) + ":" + str(COMPILER_CLASSES) + ":"
         + str(RTS_CLASSES), "probe.StreamFoldProbe", *mode_args],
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


class DesugarCodegenO2ClusterRegressionTest(unittest.TestCase):
    """Failing-first shapes of the Slot 3 stall, pinned at HEAD."""

    def test_regression_five_probes_timeout_on_both_ways(self):
        # Regression: the exact reproducer -- all five slot probes time
        # out at compile on both the O2 and the normal JVM lanes.
        runs = _pixel_runs()
        for suite, stem, _ in PROBES:
            tid = "%s:%s" % (suite, stem)
            self.assertEqual(runs[O2_RUN][tid], "FAIL:COMPILE_TIMEOUT", tid)
            self.assertEqual(runs[NORMAL_RUN][tid], "FAIL:COMPILE_TIMEOUT",
                             tid)

    def test_regression_cluster_stock_healthy(self):
        # Regression: the pinned stock oracle passes all five probes --
        # the programs are healthy, the stall is the JVM compile lane.
        runs = _pixel_runs()
        stock = runs[STOCK_RUN]
        for suite, stem, _ in PROBES:
            self.assertEqual(stock["%s:%s" % (suite, stem)], "PASS", stem)

    def test_regression_way_flags_and_lane_scope(self):
        # Regression: the O2/normal contract is a one-flag difference at
        # the wrapper, and the C-input leash scope stays pinned per suite
        # (deSugar out of scope, codeGen in scope).
        mod = _import_matrix()
        self.assertEqual(mod.JVM_WRAPPER_OPT_FLAGS["O2"], ["-O2"])
        self.assertEqual(mod.JVM_WRAPPER_OPT_FLAGS["normal"], ["-O0"])
        self.assertFalse(mod._p3_c_inputs_scope("deSugar/should_run"))
        self.assertTrue(mod._p3_c_inputs_scope("codeGen/should_run"))

    def test_regression_docscope_hoist_shape(self):
        # Regression: the loop-invariant hoisting is present -- the
        # per-document scope record, its single construction in apply(),
        # the shared avoidance set, and the Note cross-reference. The
        # pre-fix source builds topBinds twice and copies the top-level
        # key set eight times; the fixed source builds each once.
        text = SFF.read_text(encoding="utf-8")
        self.assertIn("Note [Stream-fold loop-invariant hoisting]", text)
        self.assertIn("private record DocScope(", text)
        self.assertIn("DocScope scope = new DocScope(", text)
        self.assertIn("Set<String> taken = new HashSet<>(topKeys);", text)
        self.assertIn("taken.addAll(exts.keySet());", text)
        self.assertIn("rewriteTopBind(ctx, b, ctors, exts, topKeys, taken,"
                      " scope, doc, topClosures)", text)
        self.assertEqual(
            text.count("Map<String, Bind> topBinds = new LinkedHashMap<>();"),
            1)
        self.assertEqual(text.count("new HashSet<>(topKeys)"), 2)

    def test_regression_big_synthetic_stall_fixed(self):
        # Regression: the failing-first setup reproducer -- a 6000-binding
        # call ring through the real pass. Pre-fix this costs 16612 ms
        # here (per-binding topBinds rebuilds plus key-set copies with
        # zero rewrites); post-fix it costs 55 ms. The bound fails the
        # old shape outright with wide headroom over the fixed latency.
        needs_toolchain(self)
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            rc, out, err = _probe_lines(
                classes, tmp,
                "big", str(BIG_N), str(BIG_ITERS), timeout_s=300)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            kv = _parse_kv(out)
            self.assertEqual(int(kv["binds"]), BIG_N)
            self.assertEqual(int(kv["rewrites"]), 0)
            self.assertLess(int(kv["bigMs"]), STREAM_FOLD_WALL_BOUND_MS,
                            "stream-fold setup must stay hoisted: %s" % out)


class DesugarCodegenO2PositiveTest(unittest.TestCase):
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

    def test_positive_streamfold_clean_on_real_docs(self):
        # Positive (+): the fixed stream-fold pass runs lint-clean over
        # all five real -O2 documents with zero rewrites and preserved
        # item counts, and the empty pass spec stays the identity --
        # the hoisting changes no rewrite decision on real corpus.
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
                self.assertEqual(int(kv["rewrites"]), 0, line)
                self.assertEqual(int(kv["noneItems"]), int(kv["items"]), line)

    def test_positive_oracle_stdout_matches_golden(self):
        # Positive (+): the five reproducers print exactly the pinned
        # upstream goldens under native GHC -- the triad expectations
        # are measured, never invented.
        if not _have_oracle():
            self.skipTest("oracle legs need the native GHC 9.14 oracle")
        needs_pinned(self, *["%s/%s.hs" % (s, n) for s, n, _ in PROBES],
                     *["%s/%s.stdout" % (s, n) for s, n, _ in PROBES])
        with tempfile.TemporaryDirectory() as tmp:
            for suite, stem, _ in PROBES:
                prog = Path(tmp) / ("%s.hs" % stem)
                shutil.copy2(PIN_TESTS / suite / (stem + ".hs"), prog)
                binary = Path(tmp) / stem
                compiled = subprocess.run(
                    _oracle_argv() + ["-O2", "-outputdir",
                                      str(Path(tmp) / "obj"),
                                      "-o", str(binary), str(prog)],
                    capture_output=True, text=True, timeout=300)
                self.assertEqual(compiled.returncode, 0,
                                 compiled.stderr[-2000:])
                ran = subprocess.run(
                    [str(binary)], capture_output=True, text=True,
                    timeout=120)
                self.assertEqual(ran.returncode, 0, ran.stderr[-2000:])
                golden = (PIN_TESTS / suite / (stem + ".stdout")).read_text(
                    encoding="utf-8")
                self.assertEqual(ran.stdout, golden, stem)


class DesugarCodegenO2NegativeTest(unittest.TestCase):
    """Corrupt, missing, and out-of-contract inputs fail closed."""

    def test_negative_missing_entry_refused_closed(self):
        # Negative (-): a nonexistent entry fails (rc != 0) with zero
        # documents and no crash.
        needs_frontend(self)
        needs_libdir(self)
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "NoSuchModule", [], jstg)
            self.assertNotEqual(rc, 0, "missing entry must be refused")
            self.assertEqual(_docs(jstg), [])

    def test_negative_bogus_flag_refused_by_frontend(self):
        # Negative (-): an unknown GHC flag is refused loudly with zero
        # documents -- never silently ignored.
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deSugar/should_run/DsLambdaCase.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deSugar/should_run", "DsLambdaCase")
            jstg = Path(tmp) / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "DsLambdaCase", ["-fno-such-flag-xyz"], jstg)
            self.assertNotEqual(rc, 0, "bogus flag must be refused")
            self.assertEqual(_docs(jstg), [])

    def test_negative_corrupt_doc_refused(self):
        # Negative (-): a truncated JSTG document is refused by the
        # reader instead of miscompiled -- corrupt inputs fail closed.
        needs_toolchain(self)
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deSugar/should_run/DsLambdaCase.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deSugar/should_run", "DsLambdaCase")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, _, err = _frontend(stage, "DsLambdaCase", [], jstg)
            self.assertEqual(rc, 0, "seed doc must export: %s" % err[-500:])
            docs = _docs(jstg)
            self.assertTrue(docs)
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            rc, out, err = _probe_lines(
                classes, tmp, "corrupt", str(docs[0]),
                timeout_s=120)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            self.assertIn("corrupt=REFUSED", out)

    def test_negative_unknown_pass_refused(self):
        # Negative (-): an unknown optimizer pass name is refused by the
        # resolver instead of running a wrong pipeline.
        needs_toolchain(self)
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err, classes = _compile_probe(tmp)
            self.assertEqual(rc, 0, "probe must compile: %s" % (err[-2000:],))
            rc, out, err = _probe_lines(
                classes, tmp, "badpass",
                timeout_s=120)
            self.assertEqual(rc, 0, "probe must run: %s" % (err[-2000:],))
            self.assertIn("badpass=REFUSED unknown JSTG opt pass", out)

    def test_negative_companion_free_shapes_proceed(self):
        # Negative (-): companion-free deSugar/codeGen stagings proceed
        # (None) on JVM lanes -- the C-input leash never widens beyond
        # unbuildable in-scope links.
        mod = _import_matrix()
        hs_only = [Path("DsLambdaCase.hs")]
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="deSugar/should_run", staged=hs_only, gates=[]))
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="codeGen/should_run",
            staged=[Path("CgStaticPointers.hs")], gates=[]))


if __name__ == "__main__":
    unittest.main()

