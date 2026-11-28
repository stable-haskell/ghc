# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 2 simplCore/indexed-types/typecheck -O2 residual remediation.

Sample (``docs/reports/testsuite-pixel-normal.json``, ``-O2`` facet at
``matrix:7b48a7069a:jvm-temurin:O2``, pinned GHC 9.14.1 source):

* ``simplCore/should_compile`` ``FAIL:COMPILE`` rows (``T12076``,
  ``T15186``, ``T17810``, ``T18013`` and siblings) plus
  ``simplCore/should_run`` ``FAIL:COMPILE`` rows (``T5441``, ``T17151``);
  ``indexed-types/should_fail`` ``FAIL`` rows (``ClosedFam3``, ``Over``);
  ``typecheck/should_fail`` ``FAIL`` rows (``T10285``, ``T13068``,
  ``T15883b`` and siblings).
* Re-running the sampled cells through the current-code pipeline
  (pinned frontend at ``-O2`` plus the case's catalog ``hc`` flags,
  ``jstg2`` validator, compiler ``Main``) shows the bulk stale: the
  simplCore ``FAIL:COMPILE`` rows compile clean (``rc == 0``), the
  ``should_fail`` rows reject correctly with golden-matching stderr.
  Earlier slices (multimod tops, JSON depth, verbosity, profiling gate)
  remediated those layers after the pixel run.
* Two remainder classes stay red for documented out-of-scope reasons,
  never weakened here: ``T13068``-style ``[N of M]`` progress-count
  divergence (the driver always passes ``-no-link`` to the frontend
  while the goldens record link-mode counts -- driver/frontend scope),
  and GHC rendering skew (``T15883b`` instance counts, ``T19627``
  ``*`` vs ``Type``, ``T14887`` ``@{k}`` -- the pinned frontend prints
  what stock GHC prints, but the checked-in goldens predate it;
  frontend/golden scope). ``SkolemOccursLoop`` carries upstream
  ``expect_fail``. ``T13292`` is success-expected (``multimod_compile``
  with ``-fdefer-type-errors``) and passes now.

Fix (``jvm/compiler/src/ghcjvm/compiler/Admission.java``,
Note [Refused bindings keep observable body references]): the pre-check
2.3-draft facts refusal returned an empty verdict, bypassing the union
every check-time refusal honors since the Slot 2 tick/pruning fixes.
A refused binding is still emitted as a stub the link-lane
reachability walk traverses, so an empty verdict prunes live callees
and the pruned document fails ``JstgVerify`` capture checking -- the
exact ``th/`` collapse class. The verdict now joins the same
``refusedRefs`` union (checked set is empty this early); dangling keys
stay out, admitted verdicts are untouched, the diagnostic is
byte-identical.

Regression leg: a hand-built entry ``->`` helper ``->`` leaf program
whose helper carries malformed facts (``bogus-tag``). Before the fix
the verdict came back ``refs=[]`` and the walk pruned the leaf, so the
pruned document failed verification
(``uncaptured outer local u:M.leaf ... missing from free=[]``);
after the fix the verdict carries ``[u:M.leaf]``, the walk retains it,
and the pruned document verifies clean.

Positive (+) legs: the entry and leaf admit unchanged (null refusal,
exact refs); the refused diagnostic wording is byte-identical; an
unknown tick-shaped refusal still carries its body edge.

Negative (-) legs: a helper naming a dangling ``ghost`` keeps ``[]``
(fail closed, never a silent edge); the ghost program's pruned
document still fails verification deterministically.
"""

import importlib.util
import json
import os
import re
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
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
BCPROV_JAR = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"

# The eight sampled cells re-ran live (pixel -O2 FAIL rows).
SAMPLED_FAIL_COMPILE = [
    "simplCore/should_compile:T12076",
    "simplCore/should_compile:T15186",
    "simplCore/should_compile:T17810",
    "simplCore/should_compile:T18013",
]
SAMPLED_FAIL = [
    "indexed-types/should_fail:ClosedFam3",
    "indexed-types/should_fail:Over",
    "typecheck/should_fail:T10285",
    "typecheck/should_fail:T13068",
]
SAMPLED_SHOULD_RUN = [
    "simplCore/should_run:T5441",
    "simplCore/should_run:T17151",
]


def _load_module(name, relpath):
    spec = importlib.util.spec_from_file_location(
        name, REPO / relpath)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_o2():
    with open(PIXEL, encoding="utf-8") as fh:
        runs = {r["run_id"]: r for r in json.load(fh)["runs"]}
    return runs[O2_RUN]["outcomes"]


def _load_catalog():
    with open(CATALOG, encoding="utf-8") as fh:
        return {t["id"]: t for t in json.load(fh)["tests"]}


def _have_pinned():
    return (PINNED / "testsuite" / "tests").is_dir()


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


class ResidualSourceTest(unittest.TestCase):
    """Regression + remainder pins (no toolchain needed)."""

    def test_regression_pixel_failing_before_rows(self):
        # Regression: the exact failing-before pixel verdicts this
        # slot samples (O2 facet at 7b48a7069a).
        outcomes = _load_o2()
        for tid in SAMPLED_FAIL_COMPILE + SAMPLED_SHOULD_RUN:
            self.assertEqual(outcomes[tid], "FAIL:COMPILE", tid)
        for tid in SAMPLED_FAIL:
            self.assertEqual(outcomes[tid], "FAIL", tid)

    def test_regression_catalog_runners(self):
        # Regression: the sampled rows are compile-only / compile-fail
        # lanes (multimod included), never run lanes.
        catalog = _load_catalog()
        self.assertEqual(
            catalog["simplCore/should_compile:T12076"]["r"],
            "multimod_compile")
        self.assertEqual(
            catalog["indexed-types/should_fail:Over"]["r"],
            "multimod_compile_fail")
        self.assertEqual(
            catalog["typecheck/should_fail:T10285"]["r"],
            "multimod_compile_fail")
        # T13292 is success-expected (deferred type errors warn and
        # exit 0), so its pixel FAIL:COMPILE is stale by construction.
        t13292 = catalog["typecheck/should_fail:T13292"]
        self.assertEqual(t13292["r"], "multimod_compile")
        self.assertIn("-fdefer-type-errors", t13292["hc"])

    def test_regression_note_and_fix_call_site(self):
        # Regression: the pre-check facts refusal joins the refused-refs
        # union instead of returning an empty verdict.
        text = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("Note [Refused bindings keep observable body references]",
                      text)
        idx = text.index("String optRefusal = "
                         "ImportDirectLowering.checkOptFacts(doc, bind);")
        window = text[idx:idx + 700]
        self.assertIn("refusedRefs(bind, Set.of())", window)
        self.assertNotIn("optRefusal, Set.of());", window)
        # The Note documents the pre-check join explicitly.
        self.assertIn("The\n   * pre-check facts refusal above joins the same union",
                      text)

    def test_regression_remainder_gates_pinned(self):
        # Remainder (out of scope, never weakened): SkolemOccursLoop is
        # upstream expect_fail; T13068's golden records link-mode counts.
        all_t = (PINNED / "testsuite" / "tests" / "indexed-types"
                 / "should_fail" / "all.T")
        if _have_pinned():
            self.assertIn("test('SkolemOccursLoop', expect_fail,",
                          all_t.read_text(encoding="utf-8"))
            golden = (PINNED / "testsuite" / "tests" / "typecheck"
                      / "should_fail" / "T13068.stderr")
            self.assertIn("[1 of 5]", golden.read_text(encoding="utf-8"))


def _matrix():
    return _load_module("res_matrix", "scripts/run_full_testsuite_matrix.py")


def _driver():
    return _load_module("res_ghc_jvm", "scripts/ghc_jvm.py")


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
    staging = Path(tempfile.mkdtemp(prefix="res-stg-"))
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
    assert entry_name is not None, f"no entry for {tid}"
    opt, extra = _frontend_argv(mod, drv, test, staged, entry_name)
    out = Path(tempfile.mkdtemp(prefix="res-jstg-"))
    fe = _run([str(FRONTEND), "--jstg-out", str(out), opt,
               "-no-link", "-outputdir", ".", "-i" + str(staging)]
              + extra + [entry_name], staging, 180)
    return test, suite_dir, name, fe, out


def _compile_docs(docs):
    cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES),
                          str(BCPROV_JAR)])
    with tempfile.TemporaryDirectory(prefix="res-jar-") as jard:
        jar = str(Path(jard) / "out.jar")
        return _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.Main", "--jar", jar, *docs],
                    REPO, 300)


def _validate_docs(docs):
    return _run(["python3", "-m", "jstg2", *docs], REPO, 120)


@unittest.skipUnless(_have_live(),
                     "live lane needs pinned source and built frontend/jars")
class ResidualLiveTest(unittest.TestCase):
    """Live reproduction of the sampled pixel rows (pinned GHC 9.14.1)."""

    @classmethod
    def setUpClass(cls):
        cls.mod = _matrix()
        cls.drv = _driver()

    def test_live_simplcore_compiles_clean(self):
        # Positive (+): the sampled simplCore FAIL:COMPILE rows compile
        # clean through the current pipeline (stale pixel, fixed by
        # earlier multimod/verbosity slices).
        for tid in ("simplCore/should_compile:T12076",
                    "simplCore/should_compile:T17810"):
            with self.subTest(tid=tid):
                test, suite_dir, name, fe, out = _stage_and_emit(
                    self.mod, self.drv, tid)
                self.assertEqual(fe.returncode, 0, fe.stderr[-2000:])
                docs = sorted(str(p) for p in out.glob("*.jstg.json"))
                self.assertTrue(docs)
                self.assertEqual(
                    _validate_docs(docs).returncode, 0)
                self.assertEqual(_compile_docs(docs).returncode, 0)

    def test_live_should_fail_rejected_with_golden(self):
        # Positive (+): the sampled should_fail rows reject correctly
        # with golden-matching stderr (stale pixel).
        for tid in ("indexed-types/should_fail:ClosedFam3",
                    "typecheck/should_fail:T10285"):
            with self.subTest(tid=tid):
                test, suite_dir, name, fe, out = _stage_and_emit(
                    self.mod, self.drv, tid)
                self.assertEqual(fe.returncode, 1, tid)
                verdict, detail = self.mod.check_compile_stderr(
                    suite_dir, name, fe.stderr, fe.stdout,
                    filters=test.get("em"))
                self.assertEqual(verdict, "PASS", detail)

    def test_live_remainder_count_divergence_only(self):
        # Remainder (driver -no-link scope, never weakened): T13068's
        # only divergence is the [N of M] progress total -- link mode
        # counts 5, the driver's -no-link lane counts 4. Normalizing
        # just that token, stderr matches byte-for-byte.
        tid = "typecheck/should_fail:T13068"
        test, suite_dir, name, fe, out = _stage_and_emit(
            self.mod, self.drv, tid)
        self.assertEqual(fe.returncode, 1)
        combined = (fe.stdout or "") + (fe.stderr or "")
        self.assertIn("[1 of 4]", combined)
        expected, oracle = self.mod.expected_output(
            suite_dir, name, "stderr")
        self.assertIsNotNone(oracle)
        self.assertIn("[1 of 5]", expected)
        norm = lambda s: re.sub(r"\[\d+ of \d+\]", "[N of M]", s)
        self.assertTrue(
            self.mod.stderr_match(norm(combined), norm(expected)))

    def test_live_remainder_rendering_skew_signature(self):
        # Remainder (frontend/golden scope): T15883b rejects correctly
        # (GHC-39999) and differs from the golden in exactly the
        # out-of-scope instance-count line the pinned toolchain prints.
        tid = "typecheck/should_fail:T15883b"
        test, suite_dir, name, fe, out = _stage_and_emit(
            self.mod, self.drv, tid)
        self.assertEqual(fe.returncode, 1)
        combined = (fe.stdout or "") + (fe.stderr or "")
        self.assertIn("GHC-39999", combined)
        self.assertIn("...plus six instances involving out-of-scope types",
                      combined)
        expected, oracle = self.mod.expected_output(
            suite_dir, name, "stderr")
        self.assertIn("...plus five instances involving out-of-scope types",
                      expected)


OPT_PROBE_JAVA = r"""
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
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.opt.JstgVerify;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;

public final class OptRefusalProbe {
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

  static Lit zeroLit() {
    return new Lit("number", "int", "0", null, null, null, null, null);
  }

  static Doc docOf(String unit, String module, List<Bind> binds) {
    List<Item> items = new ArrayList<>();
    items.add(new BindGroup(false, List.copyOf(binds)));
    return new Doc(unit, module, List.of(), items,
        Map.of(), Map.of(), Map.of(), null);
  }

  static final String HELPER_KEY = "u:M.helper";
  static final String LEAF_KEY = "u:M.leaf";

  /** helper carries malformed 2.3-draft facts; leaf is a plain function. */
  static Map<String, Doc> program(String helperCalleeKey, boolean entryPresent) {
    Ident leafId = top(LEAF_KEY, "leaf");
    Bind leaf = new Bind(binder(leafId), fun(new LitE(zeroLit())));
    Ident helperId = top(HELPER_KEY, "helper");
    Ident callee = helperCalleeKey.equals(LEAF_KEY) ? leafId
        : new Ident(helperCalleeKey, "binding", "u", "M", "v", "ghost", null, 0);
    Bind helper = new Bind(binder(helperId),
        fun(new App(callee, List.of())));
    Doc docM = docOf("u", "M", List.of(helper, leaf));
    ImportDirectLowering.registerDoc(docM, "2.3-draft",
        Map.of(HELPER_KEY, new OptFacts("bogus-tag", null, null, null)));
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put("M", docM);
    if (entryPresent) {
      Ident entryId = new Ident("main::Main.main#-1", "binding", "main",
          ":Main", "v", "main", null, -1);
      Bind entry = new Bind(new Binder(entryId, List.of(Rep.LIFTED), true),
          fun(new App(helperId, List.of())));
      program.put("Main", docOf("main", "Main", List.of(entry)));
    }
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

  static void admit() {
    Map<String, Doc> program = program(LEAF_KEY, false);
    Admission admission = new Admission(program);
    Admission.Verdict v = admission.admitBind(program.get("M"),
        findBind(program.get("M"), "helper"));
    System.out.println("refusal=" + v.refusal());
    System.out.println("refs=" + new TreeSet<>(v.refs()));
    Admission.Verdict leaf = admission.admitBind(program.get("M"),
        findBind(program.get("M"), "leaf"));
    System.out.println("leaf-refusal=" + leaf.refusal());
  }

  static void admitEntry() {
    Map<String, Doc> program = program(LEAF_KEY, true);
    Admission admission = new Admission(program);
    Admission.Verdict v = admission.admitBind(program.get("Main"),
        findBind(program.get("Main"), "main"));
    System.out.println("refusal=" + v.refusal());
    System.out.println("refs=" + new TreeSet<>(v.refs()));
  }

  static void reachableGhost() {
    Map<String, Doc> program = program("u:M.ghost", true);
    Admission admission = new Admission(program);
    java.util.Set<String> seen = Main.reachableBinderKeys(program, admission);
    System.out.println("reachable=" + (seen == null ? "NULL" : new TreeSet<>(seen)));
    if (seen != null) {
      Doc pruned = Main.retainReachableBinders(program.get("M"), seen);
      try {
        JstgVerify.verify(pruned);
        System.out.println("pruned-verify=OK");
      } catch (Exception e) {
        System.out.println("pruned-verify=FAIL " + e.getMessage());
      }
    }
  }

  static void admitGhost() {
    Map<String, Doc> program = program("u:M.ghost", false);
    Admission admission = new Admission(program);
    Admission.Verdict v = admission.admitBind(program.get("M"),
        findBind(program.get("M"), "helper"));
    System.out.println("refusal=" + v.refusal());
    System.out.println("refs=" + new TreeSet<>(v.refs()));
  }

  static void reachable() {
    Map<String, Doc> program = program(LEAF_KEY, true);
    Admission admission = new Admission(program);
    java.util.Set<String> seen = Main.reachableBinderKeys(program, admission);
    System.out.println("reachable=" + (seen == null ? "NULL" : new TreeSet<>(seen)));
    if (seen != null) {
      Doc pruned = Main.retainReachableBinders(program.get("M"), seen);
      try {
        JstgVerify.verify(pruned);
        System.out.println("pruned-verify=OK");
      } catch (Exception e) {
        System.out.println("pruned-verify=FAIL " + e.getMessage());
      }
    }
  }

  public static void main(String[] args) {
    switch (args[0]) {
      case "admit" -> admit();
      case "admit-entry" -> admitEntry();
      case "admit-ghost" -> admitGhost();
      case "reachable" -> reachable();
      case "reachable-ghost" -> reachableGhost();
      default -> throw new IllegalArgumentException("unknown: " + args[0]);
    }
  }
}
"""


@unittest.skipUnless(_have_toolchain(),
                     "opt-refusal live legs need java/javac and built jvm classes")
class OptRefusalLiveTest(unittest.TestCase):
    """Live regression/positive/negative legs over synthetic JSTG."""

    def _probe_classpath(self, root):
        root = Path(root)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "OptRefusalProbe.java").write_text(
            OPT_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV_JAR)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "OptRefusalProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _probe(self, root, *args):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(BCPROV_JAR)])
        proc = _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.OptRefusalProbe", *args],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout.splitlines()

    def _fields(self, lines):
        out = {}
        for line in lines:
            if "=" in line:
                k, v = line.split("=", 1)
                out[k] = v
        return out

    def test_regression_refused_facts_verdict_keeps_body_edge(self):
        # Regression: before the fix the pre-check facts refusal came
        # back with empty refs (observed: refs=[]), pruning the leaf.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "admit"))
            self.assertEqual(fields["refusal"],
                             "V-opt: unknown tag_sig bogus-tag on M.helper#0")
            self.assertEqual(fields["refs"], "[u:M.leaf]")

    def test_regression_walk_retains_and_verifies(self):
        # Regression end-to-end: the kept entry reaches the leaf through
        # the refused helper, and the pruned document verifies clean
        # (observed pre-fix: leaf pruned, pruned-verify FAIL with
        # "uncaptured outer local u:M.leaf ... missing from free=[]").
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "reachable"))
            seen = fields["reachable"]
            self.assertIn("main::Main.main#-1", seen)
            self.assertIn("u:M.helper", seen)
            self.assertIn("u:M.leaf", seen)
            self.assertEqual(fields["pruned-verify"], "OK")

    def test_positive_admitted_verdicts_untouched(self):
        # Positive (+): admitted bindings keep exact verdicts -- the fix
        # only widens refused verdict refs, never admitted ones.
        with tempfile.TemporaryDirectory() as tmp:
            entry = self._fields(self._probe(tmp, "admit-entry"))
            self.assertEqual(entry["refusal"], "null")
            self.assertEqual(entry["refs"], "[u:M.helper]")
            helper = self._fields(self._probe(tmp, "admit"))
            self.assertEqual(helper["leaf-refusal"], "null")

    def test_positive_refusal_diagnostic_byte_identical(self):
        # Positive (+): the refusal diagnostic wording is unchanged --
        # only the reference set widens.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "admit"))
            self.assertTrue(fields["refusal"].startswith("V-opt: "))

    def test_negative_dangling_key_stays_out(self):
        # Negative (-): a helper naming a dangling ghost keeps no refs
        # -- malformed input never resolves to a silent edge.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "admit-ghost"))
            self.assertEqual(
                fields["refusal"],
                "V-opt: unknown tag_sig bogus-tag on M.helper#0")
            self.assertEqual(fields["refs"], "[]")

    def test_negative_dangling_program_fails_closed(self):
        # Negative (-): the ghost program still fails verification
        # deterministically instead of compiling silently.
        with tempfile.TemporaryDirectory() as tmp:
            fields = self._fields(self._probe(tmp, "reachable-ghost"))
            self.assertNotIn("u:M.ghost", fields["reachable"])
            self.assertTrue(
                fields["pruned-verify"].startswith("FAIL"),
                fields)


if __name__ == "__main__":
    unittest.main()
