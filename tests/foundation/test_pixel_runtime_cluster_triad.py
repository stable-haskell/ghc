# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the remaining ``rts`` runtime-parity cluster (Batch 74 Slot 5).

Cluster (``ts-cluster-optasm-rts-fail-compile-timeout`` in
``docs/reports/remediation-backlog.json``): 55 stock-PASS ``rts``-subdir
tests are ``FAIL:COMPILE_TIMEOUT`` on the latest ``jvm-temurin/optasm``
facet (``matrix:5bcaed6c36``), with the same ``rts`` rows also failing
on ``jvm-temurin/O2``. Samples: ``rts/T13287``, ``rts/continuations``
(``T23513``, ``cont_exn_masking``, ``cont_missing_prompt_err``,
``cont_nondet_handler``, ``cont_simple_shift``), ``rts/T5644``,
``rts/flags:T20006``, ``rts/ipe/T24005``, ``rts/linker:T2615`` /
``T21556a/b``. The sibling normal-facet rows fail the same way at
older commits and, once compiled, expose two runtime-parity defects
(``matrix:a285ee726:jvm-temurin:normal`` details). Out of scope and
already owned elsewhere: the C-companion fast-fail (Slot 4A,
``jvm_lane_c_inputs_refusal``), the continuation Loader allowlist
(``c71789529`` admits the prompt/continuation data path), TH flags,
helper-subdir staging, ``-O2`` concurrent/deSugar (Batch 73 Slot 7),
and ``mod5``/``cc001``.

Root cause 1 (verified against the real passes, not assumed): three
more default-pipeline passes defeated the driver's designed identity
fast path. ``JstgOpt`` skips the post-pass re-verify on an identical
reference and ``carryFacts`` files nothing for an unchanged document,
but ``PeepholeLicmPass.apply`` rebuilt every ``BindGroup`` and the
``Doc`` unconditionally, ``LambdaLiftPass.apply`` rebuilt every
``BindGroup`` and the ``Doc`` unconditionally (its ``liftExpr``
``LetE`` arm rebuilt the node even when neither binds nor body
changed), and ``CharBuilderSinkPass.applyOnce`` rebuilt every
``BindGroup`` and the ``Doc`` unconditionally -- even when zero rules
fired (measured on real ``rts`` documents and the biggest boot
document: ``same=false``, ``rewrites=0`` on every no-fire document).
Every no-op invocation therefore paid a full rebuild plus two
bookkeeping walks on top of its discovery walk; on binder-heavy link
closures that overhead dominates the cold per-test link-lane budget
behind the remaining ``rts`` (and ``codeGen`` / ``numeric``)
``COMPILE_TIMEOUT`` clusters. The fix returns the input group/document
identically when nothing fired (per-group ``changed`` flags plus a
conditional ``Doc``), restoring the fast path. Semantics are unchanged:
the rebuilt content was structurally equal, so returning the input is
byte-identical by construction; firing documents still rebuild exactly
the changed paths.

Root cause 2 (verified against pinned ``rts/RtsFlags.c``): three JVM
lane layers each dropped ``--`` against the native rule. Pinned
``RtsFlags.c`` says "The '--' argument is passed through to the
program, but disables all further +RTS ... -RTS processing", so
``rts/T13287`` (``getArgs >>= print`` run with
``a1 +RTS -RTS -- a2 +RTS -RTS a3``) must observe
``["a1","--","a2","+RTS","-RTS","a3"]`` exactly like the oracle, while
the lane produced ``["a1","--","a2","a3"]``: (a) the matrix
``jvm_run_rts_translation`` consumed every ``+RTS ... -RTS`` bracket
anywhere in the run arguments, including after ``--``; (b)
``StockTestsuiteLauncher.splitProgArgs`` dropped ``--`` itself and
stripped a leading ``--``; (c) the stock-lane wrapper splitter
(``split_prog_args`` plus the copy embedded in generated prog
scripts) did the same. Each fix passes ``--`` through and rides
everything after it through verbatim (including a ``--`` met inside
a bracket scan, where the ``+RTS`` opener is swallowed as the mode
switch exactly like the oracle). The packaged target wrapper
(``translate_rts_args``) already implements this rule and is
untouched. No per-test special casing, no new flags, no weakened
refusals: unterminated brackets, lone ``-RTS``, and effective
unsupported RTS tokens still refuse identically.

Recorded dev-time evidence (same-session A/B, pristine pre-fix
classes kept aside under ``/tmp`` first on the classpath):

* ``OptLaneProbe`` (parse all 212 link-lane docs once, run the
  ``default`` spec in one JVM): pre-fix ``same=0/212`` with
  ``rewrites=4132``; post-fix ``same=106/212`` with ``rewrites=4132``
  (identical firing -- semantics preserved, half the lane skips all
  bookkeeping). Settled iteration walls ``~3.2s`` -> ``~2.2s`` on
  this loaded host (indicative, JIT-settled tail).
* Per-pass probe on the biggest boot document
  (``GHC.Internal.Types``): ``char-builder-sink`` / ``peephole-licm`` /
  ``lambda-lift`` go from ``same=false`` to ``same=true``
  (``rewrites=0`` both); on the four ``rts`` reproducer documents the
  whole ``default`` spec goes from ``same=false`` to ``same=true``
  with ``rewrites=0``.
* Firing preservation: the ``Data.Text`` boot document (which fires
  all three passes: 23/27/22 rewrites) emits byte-identical optimized
  JSTG pre/post fix across all four documents compared
  (``ContIO``/``Main`` no-fire docs included).
* ``jvm_run_rts_translation`` on the exact ``T13287`` run shape now
  yields ``([], ['a1', '--', 'a2', '+RTS', '-RTS', 'a3'], None)``,
  matching the native oracle's observed
  ``["a1","--","a2","+RTS","-RTS","a3"]``; every refusal shape in the
  existing ``test_ccs_prof_ways_triad`` contract is unchanged.
* End-to-end runs through the real warm-driver link lane plus the
  launcher on Temurin 25 vs the native oracle: all four reproducers
  print byte-identical stdout (``[2,3]``, the three masking states,
  the nondeterminism enumeration, and the ``T13287`` argv vector).

Regression legs pin the invariant in the sources (they fail on the
pristine ``HEAD``: unconditional group/``Doc`` rebuilds and the
bracket-eating scan are present there) plus live identity legs over
real ``rts`` corpus documents whose ``same=false`` misses the bound
pre-fix by construction.

Positive (+) legs exercise valid general, boundary, and real-corpus
inputs: real ``rts`` reproducers export and optimize end to end with
deterministic bytes, the firing rewrites still fire (``Data.Text``
records rewrites on all three specs), a degenerate empty document
passes through identically, and the ``T13287``/``--`` argv shapes
translate exactly like the oracle.

Negative (-) legs verify corrupt, out-of-contract, or adversarial
inputs fail closed deterministically: a truncated JSTG document and
an unknown optimizer pass name both refuse with a non-zero exit and
publish no JAR, and unterminated brackets / lone ``-RTS`` / effective
unsupported RTS tokens still refuse through the fixed translator.
"""

import importlib.util as _ilu
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
COMPILER_TEST_CLASSES = REPO / ".build" / "jvm" / "compiler-test"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
BOOT_DOCS = REPO / ".build" / "boot-archive" / "docs"
CLOSURE_DOCS = REPO / ".build" / "testsuite-closure"
PEEPHOLE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
            / "opt" / "PeepholeLicmPass.java")
LAMBDALIFT = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
              / "opt" / "LambdaLiftPass.java")
CHARBUILDER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
               / "opt" / "CharBuilderSinkPass.java")
JSTGOPT = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
           / "opt" / "JstgOpt.java")
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
WRAPPER_PY = REPO / "scripts" / "ghc_testsuite_hc_wrapper.py"
LAUNCHER_JAVA = (REPO / "jvm" / "compiler" / "test" / "ghcjvm" / "rts"
                 / "StockTestsuiteLauncher.java")

BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# Four concrete reproducers from the rts gap cluster: three
# multi-module continuation programs (helper + entry) and the argv
# program. All four are FAIL:COMPILE_TIMEOUT on the optasm/O2 facets
# and stock-PASS on the oracle.
REPROS = [
    ("cont_simple_shift",
     ["rts/continuations/cont_simple_shift.hs",
      "rts/continuations/ContIO.hs"], "cont_simple_shift"),
    ("cont_exn_masking",
     ["rts/continuations/cont_exn_masking.hs",
      "rts/continuations/ContIO.hs"], "cont_exn_masking"),
    ("cont_nondet_handler",
     ["rts/continuations/cont_nondet_handler.hs",
      "rts/continuations/ContIO.hs"], "cont_nondet_handler"),
    ("T13287", ["rts/T13287/T13287.hs"], "T13287"),
]

# Exact T13287 run shape and the oracle-observed argv.
T13287_RUN_OPTS = ["a1", "+RTS", "-RTS", "--", "a2", "+RTS", "-RTS", "a3"]
T13287_WANT_ARGV = ["a1", "--", "a2", "+RTS", "-RTS", "a3"]


def _load_matrix():
    spec = _ilu.spec_from_file_location("matrix_rts_cluster", str(MATRIX_PY))
    mod = _ilu.module_from_spec(spec)
    sys.modules["matrix_rts_cluster"] = mod
    spec.loader.exec_module(mod)
    return mod


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir()
            and RTS_CLASSES.is_dir()
            and BCPROV.is_file())


def _run(argv, cwd, timeout_s):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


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
        shutil.copy2(PIN_TESTS / rel, stage / Path(rel).name)
    return stage


def _frontend(stage, entry, opt, extras, jstg, timeout=300):
    return _run([str(FRONTEND), "--jstg-out", str(jstg), opt, *BASELINE,
                 *extras, "-v0", "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout)


class IdentityStabilitySourceTest(unittest.TestCase):
    """Regression legs that need only the sources."""

    def test_regression_peephole_identity_stable(self):
        # Regression: a no-fire peephole run returns the input groups
        # and document identically (per-group changed flag plus a
        # conditional Doc), restoring the driver's skip-verify/skip-carry
        # fast path. See Note [Identity-stable no-op passes] in JstgOpt.
        text = PEEPHOLE.read_text(encoding="utf-8")
        self.assertIn("boolean groupChanged = false;", text)
        self.assertIn(
            "items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);",
            text)
        self.assertIn("See Note [Identity-stable no-op passes] in JstgOpt",
                      text)

    def test_regression_peephole_no_unconditional_rebuild(self):
        # Regression: the old unconditional group rebuild is gone from
        # apply (phase 2 keeps its own conditional rebuild, which is a
        # different string and stays).
        text = PEEPHOLE.read_text(encoding="utf-8")
        self.assertNotIn(
            "items.add(new BindGroup(g.rec(), List.copyOf(binds)));", text)

    def test_regression_lambdalift_identity_stable(self):
        # Regression: lambda-lift tracks per-group identity and returns
        # the input document when nothing lifted, and its LetE arm
        # returns the input node identically when neither binds nor body
        # changed (previously it rebuilt every LetE unconditionally).
        # See Note [Identity-stable no-op passes] in JstgOpt.
        text = LAMBDALIFT.read_text(encoding="utf-8")
        self.assertIn("boolean groupChanged = false;", text)
        self.assertIn(
            "items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);",
            text)
        self.assertIn("boolean bindsChanged = false;", text)
        self.assertIn(
            "LetE cur = changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;",
            text)
        self.assertIn("See Note [Identity-stable no-op passes] in JstgOpt",
                      text)

    def test_regression_lambdalift_no_unconditional_let_rebuild(self):
        # Regression: the old unconditional LetE rebuild is gone.
        text = LAMBDALIFT.read_text(encoding="utf-8")
        self.assertNotIn("LetE rebuilt = new LetE(", text)

    def test_regression_charbuilder_identity_stable(self):
        # Regression: char-builder tracks per-group identity and returns
        # the input document when nothing sank (sink merge, worker
        # append, and char prepend are the only structural sites).
        # See Note [Identity-stable no-op passes] in JstgOpt.
        text = CHARBUILDER.read_text(encoding="utf-8")
        self.assertIn("boolean groupChanged = false;", text)
        self.assertIn(
            "items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);",
            text)
        self.assertIn("if (!changed) {\n      return doc;\n    }", text)
        self.assertIn("See Note [Identity-stable no-op passes] in JstgOpt",
                      text)

    def test_regression_charbuilder_structural_sites_armed(self):
        # Regression: the three structural mutation sites all mark the
        # document changed, so a firing round can never take the
        # identity path by accident.
        text = CHARBUILDER.read_text(encoding="utf-8")
        self.assertIn("if (!pendingSinks.isEmpty()) {\n      changed = true;",
                      text)
        self.assertIn("if (!pendingTopWorkers.isEmpty()) {\n      changed = true;",
                      text)
        self.assertIn("withChars.addAll(items);\n      items = withChars;\n      changed = true;",
                      text)

    def test_regression_note_and_cross_references(self):
        # Regression: the invariant lives in a named Note with
        # mechanical cross-references, per the Note discipline. All
        # five passes the Note names uphold it now (stream-fold and
        # constructor-specialize landed in Batch 73 Slot 7).
        text = JSTGOPT.read_text(encoding="utf-8")
        self.assertIn("Note [Identity-stable no-op passes]", text)
        self.assertGreaterEqual(
            text.count("See Note [Identity-stable no-op passes]"), 2)
        for path in (PEEPHOLE, LAMBDALIFT, CHARBUILDER):
            self.assertIn(
                "See Note [Identity-stable no-op passes] in JstgOpt",
                path.read_text(encoding="utf-8"))

    def test_regression_translator_dashdash_rule_pinned(self):
        # Regression: the matrix lane implements the pinned RtsFlags.c
        # '--' rule (pass through, end RTS processing) instead of
        # eating every bracket.
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn("disables all further ``+RTS``", text)
        self.assertIn("prog_args.extend(a for a in run_opts[i:] if a is not None)",
                      text)

    def test_regression_launcher_keeps_dashdash(self):
        # Regression: the launcher passes '--' through to the program
        # (pinned RtsFlags.c) instead of stripping it -- the old strip
        # dropped the marker even after the translator preserved it.
        text = LAUNCHER_JAVA.read_text(encoding="utf-8")
        self.assertIn("prog.add(tok);", text)
        self.assertNotIn("prog.remove(0)", text)
        self.assertNotIn("strip a leading", text)

    def test_regression_wrapper_splitter_keeps_dashdash(self):
        # Regression: the stock-lane wrapper splitter implements the
        # same pinned rule (module function and the copy embedded in
        # generated prog scripts).
        text = WRAPPER_PY.read_text(encoding="utf-8")
        self.assertNotIn('prog = prog[1:]', text)
        self.assertNotIn('"    if prog and prog[0] == \'--\':",', text)


class TranslatorDashDashTest(unittest.TestCase):
    """Positive (+) and negative (-) legs for the '--' rule (pure)."""

    @classmethod
    def setUpClass(cls):
        cls.matrix = _load_matrix()

    def test_positive_t13287_matches_oracle(self):
        # Positive (+): the exact T13287 run shape translates to the
        # oracle-observed argv (live oracle run prints
        # ["a1","--","a2","+RTS","-RTS","a3"]).
        jvm_opts, prog_args, refusal = (
            self.matrix.jvm_run_rts_translation(list(T13287_RUN_OPTS)))
        self.assertIsNone(refusal)
        self.assertEqual(jvm_opts, [])
        self.assertEqual(prog_args, T13287_WANT_ARGV)

    def test_positive_plain_and_empty_bracket_unchanged(self):
        # Positive (+) boundary/general: shapes without '--' translate
        # exactly as before the fix.
        t = self.matrix.jvm_run_rts_translation
        self.assertEqual(t(["boom", "+RTS", "-p", "-xc", "-N2", "-RTS"]),
                         (["-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.xc=true"],
                          ["boom"], None))
        self.assertEqual(t(["a1", "+RTS", "-RTS", "a2"]),
                         ([], ["a1", "a2"], None))

    def test_positive_dashdash_first_and_inside_bracket(self):
        # Positive (+) boundary: '--' first rides everything through;
        # '--' met inside a bracket scan swallows only the '+RTS'
        # opener (the mode switch, never program-visible natively)
        # and rides the rest through.
        t = self.matrix.jvm_run_rts_translation
        self.assertEqual(t(["--", "+RTS", "-N2", "-RTS"]),
                         ([], ["--", "+RTS", "-N2", "-RTS"], None))
        self.assertEqual(t(["a", "+RTS", "--", "b", "-RTS", "c"]),
                         ([], ["a", "--", "b", "-RTS", "c"], None))

    def test_negative_refusals_unchanged(self):
        # Negative (-): the fail-closed contract is untouched --
        # unterminated brackets, lone -RTS, and effective unsupported
        # tokens still refuse deterministically.
        t = self.matrix.jvm_run_rts_translation
        for argv in (["+RTS", "-p"], ["-RTS"],
                     ["+RTS", "-M20m", "-RTS"], ["+RTS", "-N4", "-RTS"],
                     ["a", "+RTS", "-hb", "-RTS"]):
            with self.subTest(argv=argv):
                jvm_opts, _prog, refusal = t(list(argv))
                self.assertIsNotNone(refusal)
                self.assertTrue(
                    refusal.startswith("BLOCKED:UNSUPPORTED_RTS"), refusal)
                self.assertEqual(jvm_opts, [])


SPLIT_PROBE_JAVA = r"""
package ghcjvm.rts;

import java.util.Arrays;

/** Live probe: print splitProgArgs over the real launcher code. */
public final class SplitProgArgsProbe {
  public static void main(String[] args) {
    System.out.println(
        StockTestsuiteLauncher.splitProgArgs(Arrays.asList(args)));
  }
}
"""


def _have_launcher_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and (COMPILER_TEST_CLASSES / "ghcjvm" / "rts").is_dir())


@unittest.skipUnless(_have_launcher_toolchain(),
                     "launcher legs need java/javac and built compiler-test classes")
class LauncherSplitLiveTest(unittest.TestCase):
    """Live legs: the real launcher splitter keeps '--' (T13287)."""

    @staticmethod
    def _split(root, argv):
        probe_dir = root / "splitprobe" / "ghcjvm" / "rts"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "SplitProgArgsProbe.java").write_text(
            SPLIT_PROBE_JAVA, encoding="utf-8")
        classes = root / "splitclasses"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join([str(RTS_CLASSES), str(COMPILER_TEST_CLASSES)])
        rc, _out, err = _run(["javac", "-cp", cp, "-d", classes,
                              probe_dir / "SplitProgArgsProbe.java"],
                             root, 300)
        assert rc == 0, err[-3000:]
        rc, out, err = _run(
            ["java", "-cp", os.pathsep.join([str(classes), cp]),
             "ghcjvm.rts.SplitProgArgsProbe", *argv], root, 120)
        assert rc == 0, err[-2000:]
        body = out.strip()
        assert body.startswith("[") and body.endswith("]"), out[-500:]
        inner = body[1:-1]
        return [] if not inner else [t for t in inner.split(", ")]

    def test_positive_t13287_split_matches_oracle(self):
        # Positive (+): the exact T13287 run shape splits to the
        # oracle argv through the real launcher code.
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-split-") as tmp:
            self.assertEqual(
                self._split(Path(tmp), T13287_RUN_OPTS), T13287_WANT_ARGV)

    def test_positive_plain_shapes_unchanged(self):
        # Positive (+) boundary/general: shapes without '--' split
        # exactly as before.
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-split-") as tmp:
            root = Path(tmp)
            self.assertEqual(
                self._split(root, ["+RTS", "-K32m", "-RTS", "arg1"]),
                ["arg1"])
            self.assertEqual(self._split(root, ["--"]), ["--"])
            self.assertEqual(self._split(root, []), [])


PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import java.nio.file.Files;
import java.nio.file.Path;

/** Live probe: run one opt spec N times, report identity and rewrites. */
public final class RtsClusterProbe {
  public static void main(String[] args) throws Exception {
    Path doc = Path.of(args[0]);
    int iters = Integer.parseInt(args[1]);
    String spec = args[2];
    byte[] bytes = Files.readAllBytes(doc);
    Jstg.Doc parsed = DocMemo.parse(bytes);
    for (int i = 0; i < iters; i++) {
      OptCtx ctx = new OptCtx(false, 4);
      long t0 = System.nanoTime();
      Jstg.Doc out = JstgOpt.run(parsed, spec, ctx);
      long dt = System.nanoTime() - t0;
      System.out.println("iter=" + i + " spec=" + spec + " wallMs=" + (dt / 1_000_000)
          + " same=" + (out == parsed) + " rewrites=" + ctx.totalRewrites());
    }
  }
}
"""


@unittest.skipUnless(_have_toolchain(),
                     "live legs need java/javac, built jvm classes, bcprov, "
                     "frontend, and the pinned testsuite source")
class IdentityStabilityLiveTest(unittest.TestCase):
    """Live legs: real rts corpus documents plus the identity probe."""

    def _export(self, root, hs_name, entry):
        jstg_dir = root / "jstg"
        jstg_dir.mkdir()
        rc, out, err = _frontend(
            root, entry, "-O1", ["-v0"], jstg_dir, timeout=600)
        self.assertEqual(rc, 0, (out + err)[-2000:])
        match = sorted(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(match, "frontend produced no JSTG document")
        return match

    def _probe_classes(self, root):
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "RtsClusterProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        rc, _out, err = _run(["javac", "-cp", cp, "-d", classes,
                              probe_dir / "RtsClusterProbe.java"],
                             root, 300)
        self.assertEqual(rc, 0, err[-3000:])
        return classes

    def _probe(self, root, doc, spec, iters=2):
        classes = self._probe_classes(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES)])
        return _run(["java", "-Xmx4g", "-cp", cp,
                     "ghcjvm.compiler.RtsClusterProbe",
                     doc, str(iters), spec], root, 600)

    @staticmethod
    def _parse_probe(out):
        rows = []
        for line in out.splitlines():
            if "same=" in line and "rewrites=" in line:
                same = "same=true" in line
                rew = int(line.split("rewrites=")[1].split()[0])
                rows.append((same, rew))
        return rows

    # (name, entry-doc, spec) triples that really lift on the fixed
    # pipeline: cont_exn_masking's Main lifts two reentrant-local
    # closures. Every other reproducer document is a no-fire document
    # for all three fixed passes.
    FIRING = {("cont_exn_masking", "Main.jstg.json", "lambda-lift")}

    def test_regression_noop_passes_return_input_identically(self):
        # Regression: on the real rts reproducer documents, the three
        # fixed passes return the input identically when nothing fires
        # (pre-fix: same=false on every one of these).
        _needs_frontend(self)
        _needs_pinned(self, *[rel for _, rels, _ in REPROS
                              for rel in rels])
        specs = ["char-builder-sink", "peephole-licm", "lambda-lift"]
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-ident-") as tmp:
            root = Path(tmp)
            docs = []
            for name, rels, entry in REPROS:
                work = root / ("work-" + name)
                work.mkdir()
                for rel in rels:
                    shutil.copy2(PIN_TESTS / rel, work / Path(rel).name)
                exported = self._export(work, rels[0], entry)
                docs.extend((name, doc) for doc in exported)
            self.assertTrue(docs, "no reproducer documents exported")
            for name, doc in docs:
                for spec in specs:
                    if (name, doc.name, spec) in self.FIRING:
                        continue
                    rc, out, err = self._probe(root, doc, spec)
                    self.assertEqual(rc, 0, err[-3000:])
                    rows = self._parse_probe(out)
                    self.assertTrue(rows, "probe printed no rows")
                    for same, rew in rows:
                        self.assertTrue(
                            same, "%s %s: expected same=true, got:\n%s"
                            % (doc.name, spec, out[-2000:]))
                        self.assertEqual(
                            rew, 0, "%s %s: expected 0 rewrites, got %d"
                            % (doc.name, spec, rew))

    def test_positive_rts_doc_lift_preserved(self):
        # Positive (+): the fix does not neuter lambda-lift on real
        # user code -- cont_exn_masking's Main still lifts (rewrites>0)
        # exactly as before the fix.
        _needs_frontend(self)
        _needs_pinned(self, "rts/continuations/cont_exn_masking.hs",
                      "rts/continuations/ContIO.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-lift-") as tmp:
            root = Path(tmp)
            for rel in ("rts/continuations/cont_exn_masking.hs",
                        "rts/continuations/ContIO.hs"):
                shutil.copy2(PIN_TESTS / rel, root / Path(rel).name)
            exported = self._export(root, "cont_exn_masking.hs",
                                    "cont_exn_masking")
            mains = [d for d in exported if d.name == "Main.jstg.json"]
            self.assertTrue(mains, "no Main document exported")
            rc, out, err = self._probe(root, mains[0], "lambda-lift")
            self.assertEqual(rc, 0, err[-3000:])
            rows = self._parse_probe(out)
            self.assertTrue(rows, "probe printed no rows")
            for same, rew in rows:
                self.assertFalse(same, "exn_masking Main must lift")
                self.assertGreaterEqual(rew, 1)

    def test_positive_firing_rewrites_preserved(self):
        # Positive (+): the fix does not neuter the passes -- the
        # Data.Text boot document still fires all three fixed passes.
        boot = CLOSURE_DOCS / "text-2.1.3_Data.Text.jstg.json"
        if not boot.is_file():
            self.skipTest("boot closure document missing: %s" % boot.name)
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-fire-") as tmp:
            root = Path(tmp)
            for spec in ["char-builder-sink", "peephole-licm",
                         "lambda-lift"]:
                rc, out, err = self._probe(root, boot, spec)
                self.assertEqual(rc, 0, err[-3000:])
                rows = self._parse_probe(out)
                self.assertTrue(rows, "probe printed no rows")
                for same, rew in rows:
                    self.assertFalse(
                        same, "%s: Data.Text must still rewrite" % spec)
                    self.assertGreaterEqual(
                        rew, 1, "%s: expected >=1 rewrite, got %d"
                        % (spec, rew))

    def test_positive_optimized_output_deterministic(self):
        # Positive (+): real rts reproducers optimize end to end with
        # deterministic bytes -- repeat runs of the fixed default
        # pipeline agree exactly (the fix changes only accidental
        # copies, never rewritten documents).
        _needs_frontend(self)
        _needs_pinned(self, "rts/continuations/cont_simple_shift.hs",
                      "rts/continuations/ContIO.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-determ-") as tmp:
            root = Path(tmp)
            for rel in ("rts/continuations/cont_simple_shift.hs",
                        "rts/continuations/ContIO.hs"):
                shutil.copy2(PIN_TESTS / rel, root / Path(rel).name)
            first_docs = self._export(root, "cont_simple_shift.hs",
                                      "cont_simple_shift")
            cp = os.pathsep.join(
                [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])
            outs = []
            for tag in ("a", "b"):
                emit = root / ("emit-" + tag)
                emit.mkdir()
                docs = [str(d) for d in first_docs]
                proc = _run(["java", "-Xmx2g", "-cp", cp,
                             "ghcjvm.compiler.Main", "--opt-jstg=default",
                             "--emit-opt-jstg", emit,
                             "--jar", root / (tag + ".jar"), *docs],
                            root, 600)
                self.assertEqual(proc[0], 0, proc[2][-2000:])
                outs.append(
                    {p.name: p.read_bytes()
                     for p in sorted(emit.glob("*.jstg.json"))})
            self.assertTrue(outs[0], "no optimized documents emitted")
            self.assertEqual(outs[0], outs[1])

    def test_positive_empty_doc_passes_through_identically(self):
        # Positive (+) boundary: a degenerate document with no bindings
        # passes through all three fixed passes identically. The
        # envelope is derived from a real -O1 export (exact key order
        # and version the Reader enforces), with only the bindings
        # emptied.
        import json as _json
        _needs_frontend(self)
        _needs_pinned(self, "rts/T13287/T13287.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-empty-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "rts/T13287/T13287.hs",
                         root / "T13287.hs")
            full = self._export(root, "T13287.hs", "T13287")
            doc = root / "empty.jstg.json"
            envelope = _json.loads(full[0].read_text(encoding="utf-8"))
            envelope["bindings"] = []
            doc.write_text(
                _json.dumps(envelope, separators=(",", ":")),
                encoding="utf-8")
            for spec in ["char-builder-sink", "peephole-licm",
                         "lambda-lift"]:
                rc, out, err = self._probe(root, doc, spec)
                self.assertEqual(rc, 0, err[-3000:])
                rows = self._parse_probe(out)
                self.assertTrue(rows, "probe printed no rows")
                for same, _rew in rows:
                    self.assertTrue(
                        same, "%s: empty doc must pass through" % spec)

    def test_negative_truncated_doc_refuses_without_publish(self):
        # Negative (-): a corrupt (truncated) JSTG document refuses
        # closed and publishes no output through the fixed pipeline.
        _needs_frontend(self)
        _needs_pinned(self, "rts/T13287/T13287.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-corrupt-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "rts/T13287/T13287.hs",
                         root / "T13287.hs")
            doc = self._export(root, "T13287.hs", "T13287")[0]
            bad = root / "bad.jstg.json"
            bad.write_bytes(doc.read_bytes()[:100])
            cp = os.pathsep.join(
                [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])
            out = root / "bad.jar"
            proc = _run(["java", "-Xmx2g", "-cp", cp,
                         "ghcjvm.compiler.Main", "--opt-jstg=default",
                         "--jar", out, bad], root, 300)
            self.assertNotEqual(proc[0], 0)
            self.assertFalse(out.exists(),
                             "refused compile must not publish a JAR")

    def test_negative_unknown_pass_refuses_without_publish(self):
        # Negative (-): an adversarial unknown optimizer pass name
        # refuses closed instead of silently compiling a different
        # pipeline.
        _needs_frontend(self)
        _needs_pinned(self, "rts/continuations/cont_simple_shift.hs",
                      "rts/continuations/ContIO.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-rts-bogus-") as tmp:
            root = Path(tmp)
            for rel in ("rts/continuations/cont_simple_shift.hs",
                        "rts/continuations/ContIO.hs"):
                shutil.copy2(PIN_TESTS / rel, root / Path(rel).name)
            doc = self._export(root, "cont_simple_shift.hs",
                               "cont_simple_shift")[0]
            cp = os.pathsep.join(
                [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])
            out = root / "bogus.jar"
            proc = _run(["java", "-Xmx2g", "-cp", cp,
                         "ghcjvm.compiler.Main",
                         "--opt-jstg=does-not-exist-pass",
                         "--jar", out, doc], root, 300)
            self.assertNotEqual(proc[0], 0)
            self.assertFalse(out.exists(),
                             "refused compile must not publish a JAR")


if __name__ == "__main__":
    unittest.main()
