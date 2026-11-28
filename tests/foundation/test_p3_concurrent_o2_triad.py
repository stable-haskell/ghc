# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 9 concurrent ``-O2`` remediation.

Sample (``docs/reports/testsuite-pixel-normal.json``, ``-O2`` facet at
``matrix:7b48a7069a:jvm-temurin:O2``, pinned GHC 9.14.1 source):

* 8 ``concurrent/should_run`` ``FAIL:COMPILE_TIMEOUT`` rows, all
  ``compile_and_run``: ``AtomicPrimops``, ``T13330``, ``T1980``,
  ``T2910``, ``T2910a``, ``T3279``, ``conc002``, ``conc004``. The stock
  oracle passes all 8 on ``normal``; the programs are valid.
* Re-running the sampled cells through the current-code pipeline
  (pinned frontend at ``-O2`` plus each case's catalog ``hc`` flags,
  ``jstg2`` validator, compiler ``Main`` over the entry docs) shows
  every entry admits: no ``primop ... is not supported`` and no arity
  refusal for the exact ``-O2`` primop sets (``fork#``, ``delay#``,
  ``catch#``, ``killThread#``, ``myThreadId#``, ``threadStatus#``,
  ``getMaskingState#``, ``maskAsyncExceptions#``, the ``newMVar#`` /
  ``putMVar#`` / ``takeMVar#`` family, the word/``IntArray#`` fetch and
  ``atomicCasWordAddr#`` / ``casIntArray#`` families, the 8/16-bit
  narrow CAS lanes, and the two ``fetchNand`` lanes).
* End-to-end runs through the installed driver (``jvm-temurin``,
  ``-O2``, generous timeout) pass: ``T13330`` links and runs in
  ~115s before the fix and ~62s after it (same machine, same
  ``PASS`` verdict), so the 30s pixel deadline timeouts are
  structural link cost, never an admission or RTS defect in these
  tests.

Root cause (``jvm/compiler/src/ghcjvm/compiler/Admission.java``,
Note [Refused verdicts share one defined-key universe]): every refused
verdict rebuilt the whole program's defined-key universe by scanning
all ~207 boot-closure documents (~56k binders) inside
``refusedRefs``. The scan ran once per refused binding, so link lanes
-- where refused-but-reachable stubs are routine -- paid a quadratic
rescan that dominates at ``-O2`` (bigger inlined bodies, more
refusals). The frozen and overlay top indexes already carry exactly
that universe (group binds plus string items, deduplicated), so the
fix shares one immutable snapshot per ``Admission`` instance
(volatile read, synchronized fill for the parallel module-emission
pool). The mutable-list API keeps the legacy rescan verbatim.
Verdicts are byte-identical to the rescan by construction.

Regression leg: the exact failing-before pixel ``FAIL:COMPILE_TIMEOUT``
verdicts for the 8 tids, their ``compile_and_run`` runners, the stock
oracle ``PASS`` rows proving the tests valid, and the fix's source
markers (absent before the fix: the ``Note``, the
``definedKeysCache`` snapshot, the
``topIndex != null ? definedKeys() : legacyDefinedKeys()`` dispatch).

Positive (+) legs: the 8 sampled ``-O2`` entry documents validate and
admit clean (frontend ``rc == 0``, ``jstg2`` clean, ``Main``-only
compile with zero primop-support/arity refusals, and the headline
concurrency primops present in the staged union); the frozen and
mutable admission APIs agree verdict-for-verdict on a refusing
synthetic program (fast Java probe).

Negative (-) legs: an unknown primop still refuses fail-closed
(``primop bogus# is not supported``), a short ``fork#`` still
refuses with its exact arity diagnostic, and a dangling body edge
still carries no refs (never a silent edge) -- all via the fast
probe, never a full link.

Residual (out of scope, never weakened): the ~60s link cost stays
above the 30s per-test pixel deadline, so the matrix rows keep
reporting ``FAIL:COMPILE_TIMEOUT`` until boot-archive reuse lands
(Slot 5 owns the matrix/deadline; other slots own codegen/FP).
"""

import importlib.util
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ADMISSION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
             / "compiler" / "Admission.java")
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
PINNED = Path(os.environ.get(
    "GHC_" + "PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
BCPROV_JAR = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"
ORACLE_RUN = "runtests:stock-ghc-9.14.1:normal"

# The eight sampled concurrent/should_run O2 COMPILE_TIMEOUT cells.
TIDS = [
    "concurrent/should_run:AtomicPrimops",
    "concurrent/should_run:T13330",
    "concurrent/should_run:T1980",
    "concurrent/should_run:T2910",
    "concurrent/should_run:T2910a",
    "concurrent/should_run:T3279",
    "concurrent/should_run:conc002",
    "concurrent/should_run:conc004",
]

# Headline concurrency primops the O2 entry documents must exercise
# (union over the 8 staged programs; admission must accept each).
HEADLINE_PRIMOPS = {
    "fork#", "delay#", "catch#", "takeMVar#", "putMVar#", "newMVar#",
    "threadStatus#", "killThread#", "myThreadId#", "fetchAddIntArray#",
    "fetchNandIntArray#", "atomicCasWordAddr#", "casIntArray#",
}


def _load_module(name, relpath):
    spec = importlib.util.spec_from_file_location(
        name, REPO / relpath)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_run(run_id):
    with open(PIXEL, encoding="utf-8") as fh:
        runs = {r["run_id"]: r for r in json.load(fh)["runs"]}
    return runs[run_id]["outcomes"]


def _load_catalog():
    with open(CATALOG, encoding="utf-8") as fh:
        return {t["id"]: t for t in json.load(fh)["tests"]}


def _have_pinned():
    return (_have_pinned_source()
            and (PINNED / "testsuite" / "tests").is_dir())


def _have_pinned_source():
    return PINNED.is_dir()


def _have_live():
    return (_have_pinned() and FRONTEND.is_file()
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir())


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir()
            and RTS_CLASSES.is_dir())


def _run(argv, cwd, timeout_s):
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s)


class ConcurrentO2SourceTest(unittest.TestCase):
    """Regression pins (no toolchain needed)."""

    def test_regression_pixel_o2_timeout_rows(self):
        # Regression: the exact failing-before pixel verdicts this slot
        # samples (O2 facet at 7b48a7069a, jvm-temurin).
        outcomes = _load_run(O2_RUN)
        for tid in TIDS:
            self.assertEqual(outcomes[tid], "FAIL:COMPILE_TIMEOUT", tid)

    def test_regression_catalog_run_runners(self):
        # Regression: every sampled row is a run lane (compile_and_run),
        # never compile-only -- the timeouts burn the link lane.
        catalog = _load_catalog()
        for tid in TIDS:
            with self.subTest(tid=tid):
                self.assertEqual(catalog[tid]["r"], "compile_and_run")
        # T13330 carries the upstream -O file flag the O2 lane upgrades.
        self.assertEqual(catalog["concurrent/should_run:T13330"]["hc"], "-O")

    def test_regression_oracle_passes_samples(self):
        # Regression: the stock oracle passes the same programs, so the
        # tests are valid and the timeouts carry no test-content signal.
        try:
            outcomes = _load_run(ORACLE_RUN)
        except KeyError:
            self.skipTest("oracle run %s absent from pixel report" % ORACLE_RUN)
        for tid in TIDS:
            self.assertEqual(outcomes.get(tid), "PASS", tid)

    def test_regression_defined_keys_note_and_cache(self):
        # Regression: refused verdicts share one cached defined-key
        # universe instead of rescanning the program per refusal.
        text = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("Note [Refused verdicts share one defined-key universe]",
                      text)
        self.assertIn("private volatile Set<String> definedKeysCache;", text)
        self.assertIn("topIndex != null ? definedKeys() : legacyDefinedKeys()",
                      text)
        self.assertIn("See Note [Refused verdicts share one defined-key universe]",
                      text)
        # The mutable-list API keeps its verbatim whole-program scan
        # (exactly one doc-list scan site, in legacyDefinedKeys).
        self.assertEqual(
            text.count("for (Map<String, Doc> docs : List.of(program, overlayProgram))"),
            1)
        # The cache derives from the already-built top indexes.
        self.assertIn("for (Map<String, Object> bindings : topIndex.values())",
                      text)


def _matrix():
    return _load_module("conc_o2_matrix", "scripts/run_full_testsuite_matrix.py")


def _driver():
    return _load_module("conc_o2_ghc_jvm", "scripts/ghc_jvm.py")


def _frontend_argv(mod, drv, test, staged, entry_name):
    """Driver-faithful frontend argv (relative entry, cwd=scratch)."""
    hc_extra = mod._effective_hc_extra(test, PINNED)
    entry_unique = [x for x in hc_extra
                    if x != entry_name
                    and Path(x).stem != Path(entry_name).stem]
    rest = (list(mod.JVM_WRAPPER_OPT_FLAGS.get("O2", []))
            + list(mod.JVM_BASELINE_FLAGS) + entry_unique + [entry_name])
    r1, pass_extra, _, pass_err = drv.extract_frontend_passthrough(rest)
    assert pass_err is None, pass_err
    r2, pre_opt, opt_err = drv.extract_opt_level(r1)
    assert opt_err is None, opt_err
    extra = list(pass_extra)
    for tok in r2:
        if tok.startswith(("-d", "-f", "-W", "-X")):
            extra.append(tok)
    return (pre_opt or "-O1"), extra


def _stage_and_emit(mod, drv, tid):
    """Stage one catalog test and run the pinned frontend at -O2."""
    catalog = _load_catalog()
    test = dict(catalog[tid])
    suite_dir = mod.suite_dir_of(PINNED, test)
    staging = Path(tempfile.mkdtemp(prefix="conc-o2-stg-"))
    (staging / ".scratch").mkdir(exist_ok=True)
    staged = mod.stage_sources(suite_dir, test, staging, PINNED)
    mm = str(test.get("mm") or "")
    tops = mod._split_top_modules(mm) if mm else []
    name = str(test.get("n"))
    by_name = {s.name: s for s in staged
               if s.suffix in (".hs", ".lhs")}
    entry_name = None
    for top in tops:
        if top in by_name:
            entry_name = top
            break
        if top + ".hs" in by_name:
            entry_name = top + ".hs"
            break
    if entry_name is None:
        for s in staged:
            if (s.suffix in (".hs", ".lhs")
                    and (s.stem == name or s.name == name)):
                entry_name = s.name
                break
    assert entry_name is not None, "no entry for %s" % tid
    opt, extra = _frontend_argv(mod, drv, test, staged, entry_name)
    out = Path(tempfile.mkdtemp(prefix="conc-o2-jstg-"))
    fe = _run([str(FRONTEND), "--jstg-out", str(out), opt,
               "-no-link", "-outputdir", ".", "-i" + str(staging)]
              + extra + [entry_name], staging, 180)
    return test, suite_dir, name, fe, out


def _entry_docs(out):
    return sorted(str(p) for p in Path(out).glob("*.jstg.json"))


def _validate_docs(docs):
    return _run(["python3", "-m", "jstg2", *docs], REPO, 120)


def _compile_entry_docs(docs):
    cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES),
                          str(BCPROV_JAR)])
    with tempfile.TemporaryDirectory(prefix="conc-o2-jar-") as jard:
        jar = str(Path(jard) / "out.jar")
        return _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.Main", "--jar", jar, *docs],
                    REPO, 300)


def _primops_of(docs):
    """Union of (kind, name) op pairs over the staged entry documents."""
    ops = set()
    for doc in docs:
        with open(doc, encoding="utf-8") as fh:
            payload = json.load(fh)

        def walk(node):
            if isinstance(node, dict):
                op = node.get("op")
                if isinstance(op, dict):
                    ops.add((op.get("k"), op.get("name")))
                for value in node.values():
                    walk(value)
            elif isinstance(node, list):
                for value in node:
                    walk(value)

        walk(payload)
    return ops


@unittest.skipUnless(_have_live(),
                     "live legs need pinned source and built frontend/jars")
class ConcurrentO2LiveTest(unittest.TestCase):
    """Live positive legs over the sampled -O2 entry documents."""

    @classmethod
    def setUpClass(cls):
        cls.mod = _matrix()
        cls.drv = _driver()

    def test_positive_o2_entries_validate_clean(self):
        # Positive (+): every sampled O2 entry compiles through the
        # pinned frontend and validates -- real corpus, no refusal.
        for tid in TIDS:
            with self.subTest(tid=tid):
                test, suite_dir, name, fe, out = _stage_and_emit(
                    self.mod, self.drv, tid)
                self.assertEqual(fe.returncode, 0, fe.stderr[-2000:])
                docs = _entry_docs(out)
                self.assertTrue(docs)
                self.assertEqual(
                    _validate_docs(docs).returncode, 0, tid)

    def test_positive_o2_admission_clean_and_headline_primops(self):
        # Positive (+): entry-only admission carries zero
        # primop-support/arity refusals, and the staged union covers
        # the slot's headline concurrency primops.
        seen = set()
        for tid in TIDS:
            with self.subTest(tid=tid):
                test, suite_dir, name, fe, out = _stage_and_emit(
                    self.mod, self.drv, tid)
                self.assertEqual(fe.returncode, 0, fe.stderr[-2000:])
                docs = _entry_docs(out)
                self.assertTrue(docs)
                proc = _compile_entry_docs(docs)
                combined = (proc.stdout or "") + (proc.stderr or "")
                self.assertNotIn("is not supported", combined, tid)
                self.assertNotIn("arguments, arity", combined, tid)
                seen |= {name for kind, name in _primops_of(docs)
                         if kind == "primop"}
        missing = HEADLINE_PRIMOPS - seen
        self.assertFalse(missing, "headline primops absent: %s" % (missing,))


DEFINED_KEYS_PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;

public final class DefinedKeysProbe {
  static Ident top(String key, String name) {
    return new Ident(key, "binding", "u", "M", "v", name, null, 0);
  }

  static Ident local(String name) {
    return new Ident(name, "local", null, null, "v", name, null, -1);
  }

  static Binder binder(Ident id) {
    return new Binder(id, List.of(Rep.LIFTED), false);
  }

  static Closure fun(Expr body) {
    Ident arg = local("x");
    return new Closure("reentrant", "", List.of(),
        List.of(new Binder(arg, List.of(Rep.LIFTED), false)),
        body, null, false);
  }

  static Doc docOf(String unit, String module, List<Bind> binds) {
    List<Item> items = new ArrayList<>();
    items.add(new BindGroup(false, List.copyOf(binds)));
    return new Doc(unit, module, List.of(), items,
        Map.of(), Map.of(), Map.of(), null);
  }

  static final String HELPER_KEY = "u:M.helper";
  static final String LEAF_KEY = "u:M.leaf";

  /** helper calls callee; leaf is a plain function. Facts refused. */
  static Map<String, Doc> program(String calleeKey, boolean factsRefused) {
    Ident leafId = top(LEAF_KEY, "leaf");
    Bind leaf = new Bind(binder(leafId),
        fun(new LitE(new Lit("number", "int", "0", null, null, null, null, null))));
    Ident helperId = top(HELPER_KEY, "helper");
    Ident callee = calleeKey.equals(LEAF_KEY) ? leafId
        : new Ident(calleeKey, "binding", "u", "N", "v", "ghost", null, 0);
    Bind helper = new Bind(binder(helperId),
        fun(new App(callee, List.of())));
    Doc docM = docOf("u", "M", List.of(helper, leaf));
    if (factsRefused) {
      ImportDirectLowering.registerDoc(docM, "2.3-draft",
          Map.of(HELPER_KEY, new OptFacts("bogus-tag", null, null, null)));
    }
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put("M", docM);
    return program;
  }

  static Bind findBind(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals(name)) {
            return b;
          }
        }
      }
    }
    throw new IllegalStateException("no bind " + name);
  }

  static void admitBoth(Map<String, Doc> program, Bind bind) {
    Admission frozen = Admission.forFrozenProgram(program);
    Admission.Verdict fv = frozen.admitBind(program.get("M"), bind);
    Admission mutable = new Admission(program);
    Admission.Verdict mv = mutable.admitBind(program.get("M"), bind);
    System.out.println("refusal-frozen=" + fv.refusal());
    System.out.println("refs-frozen=" + new TreeSet<>(fv.refs()));
    System.out.println("refusal-mutable=" + mv.refusal());
    System.out.println("refs-mutable=" + new TreeSet<>(mv.refs()));
  }

  static void equiv() {
    Map<String, Doc> program = program(LEAF_KEY, true);
    admitBoth(program, findBind(program.get("M"), "helper"));
  }

  static void ghost() {
    Map<String, Doc> program = program("u:N.ghost", false);
    admitBoth(program, findBind(program.get("M"), "helper"));
  }

  static void primopNeg() {
    Ident helperId = top(HELPER_KEY, "helper");
    Op op = new Op("primop", "bogus#", null, null, null, null, null);
    Bind helper = new Bind(binder(helperId),
        fun(new OpE(op, List.of(), List.of(), null)));
    Doc docM = docOf("u", "M", List.of(helper));
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put("M", docM);
    Admission admission = Admission.forFrozenProgram(program);
    Admission.Verdict v = admission.admitBind(docM, helper);
    System.out.println("refusal=" + v.refusal());
  }

  static void arityNeg() {
    Ident helperId = top(HELPER_KEY, "helper");
    Op op = new Op("primop", "fork#", null, null, null, null, null);
    Bind helper = new Bind(binder(helperId),
        fun(new OpE(op, List.of(), List.of(), null)));
    Doc docM = docOf("u", "M", List.of(helper));
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put("M", docM);
    Admission admission = Admission.forFrozenProgram(program);
    Admission.Verdict v = admission.admitBind(docM, helper);
    System.out.println("refusal=" + v.refusal());
  }

  public static void main(String[] args) {
    switch (args[0]) {
      case "equiv" -> equiv();
      case "ghost" -> ghost();
      case "primop-neg" -> primopNeg();
      case "arity-neg" -> arityNeg();
      default -> throw new IllegalArgumentException("unknown: " + args[0]);
    }
  }
}
"""


@unittest.skipUnless(_have_toolchain(),
                     "probe legs need java/javac and built jvm classes")
class DefinedKeysProbeTest(unittest.TestCase):
    """Fast admission legs over synthetic JSTG (no link)."""

    def _probe_lines(self, root, *args):
        root = Path(root)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "DefinedKeysProbe.java").write_text(
            DEFINED_KEYS_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV_JAR)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "DefinedKeysProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(BCPROV_JAR)])
        proc = _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.DefinedKeysProbe", *args],
                    root, 120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout.splitlines()

    def _pairs(self, lines):
        out = {}
        for line in lines:
            if "=" in line:
                key, _, value = line.partition("=")
                out[key.strip()] = value.strip()
        return out

    def test_positive_frozen_matches_mutable_verdicts(self):
        # Positive (+): the cached frozen universe agrees
        # verdict-for-verdict with the legacy rescan, including the
        # refused body edge the link walk retains.
        with tempfile.TemporaryDirectory(prefix="conc-o2-probe-") as root:
            pairs = self._pairs(self._probe_lines(root, "equiv"))
        self.assertTrue(pairs["refusal-frozen"], pairs)
        self.assertEqual(pairs["refusal-frozen"], pairs["refusal-mutable"])
        self.assertEqual(pairs["refs-frozen"], pairs["refs-mutable"])
        self.assertEqual(pairs["refs-frozen"], "[u:M.leaf]")

    def test_negative_unknown_primop_refused(self):
        # Negative (-): an unlowered primop fails closed, never admitted.
        with tempfile.TemporaryDirectory(prefix="conc-o2-probe-") as root:
            pairs = self._pairs(self._probe_lines(root, "primop-neg"))
        self.assertIn("primop bogus# is not supported",
                      pairs.get("refusal", ""))

    def test_negative_primop_arity_refused(self):
        # Negative (-): a short primop application fails closed with
        # its exact arity diagnostic.
        with tempfile.TemporaryDirectory(prefix="conc-o2-probe-") as root:
            pairs = self._pairs(self._probe_lines(root, "arity-neg"))
        refusal = pairs.get("refusal", "")
        self.assertIn("fork#", refusal)
        self.assertIn("arity 2", refusal)

    def test_negative_dangling_edge_excluded(self):
        # Negative (-): a body edge with no program binder carries no
        # refs on either API -- fail closed, never a silent edge.
        with tempfile.TemporaryDirectory(prefix="conc-o2-probe-") as root:
            pairs = self._pairs(self._probe_lines(root, "ghost"))
        self.assertTrue(pairs["refusal-frozen"], pairs)
        self.assertEqual(pairs["refusal-frozen"], pairs["refusal-mutable"])
        self.assertEqual(pairs["refs-frozen"], "[]")
        self.assertEqual(pairs["refs-mutable"], "[]")
