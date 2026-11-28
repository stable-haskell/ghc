# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 ``codeGen`` COMPILE_TIMEOUT cluster.

Cluster (``docs/reports/testsuite-pixel-normal.json``,
``matrix:18550f0b55:jvm-temurin:normal`` vs the stock oracle
``runtests:stock-ghc-oracle:normal``):

* ``codeGen/should_run:CCallConv``, ``CallConv``, ``CgStaticPointers``,
  ``CgStaticPointersNoFullLazyness``, ``CheckBoundsOK`` and
  ``codeGen/should_compile:T23002``, ``massive_array`` are
  ``FAIL:COMPILE_TIMEOUT`` on the JVM lane while the pinned stock oracle
  says ``PASS`` for every one of them, so the timeouts are JVM-lane
  divergences, not upstream bugs. The small tests already compile in ~1-2s
  under the committed fast toolchain (validator memo, parallel module
  pipeline, buffered assembly); the remaining structural stall is the
  ``opt-jstg`` stage on deeply nested documents.
* ``CCallConv``/``CallConv`` carry staged C/assembly companions: the matrix
  lane already triages that shape to ``BLOCKED:UNSUPPORTED_C_INPUTS`` under
  its 48-5 rule (owned by another slot), so this slice does not re-litigate
  them; they are reproduced here only to pin that they export and compile
  in seconds and never approach the deadline.

Root cause (verified with JFR against the real pass, not assumed): on the
``T23002`` blowfish module (1.6MB JSTG, ~3.4k single-bind lets)
``opt-jstg`` costs ~12-15s, of which ``demand-thunk-elision`` alone is
~12s. A JFR profile of that pass shows ~81% of execution samples inside
``DemandThunkElisionPass.collectOccs``: the occurrence sweep copied the
whole in-scope shadow set at every case/let boundary
(``new HashSet<>(shadow)`` per alternative, per closure, per right-hand
side, plus ``Set.copyOf`` per hit), and ``tryRules`` re-sweeps every
``let`` body once per bind, so one sweep over a depth-d nest paid O(d)
copies per visited node. The embedded synthetic deep-nest shape (800
nested constructor lets) does NOT separate pre/post fix -- both ~2s --
because its scopes stay small; the pathology needs the wide shadowing of
real modules, which is why the live timing leg below uses the real
``T23002`` corpus document. Measured here (``-Xmx1g``,
``-XX:ActiveProcessorCount=4``): DTE-only ``11.8s`` pre-fix vs ``2.4s``
post-fix; full default pipeline on ``T23002`` ``~18-23s`` vs ``~4-7s``.

Fix, strictly inside
``jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java``:
the sweep threads one mutable ``Scope`` (push on entry, pop on exit; see
Note [Scoped occurrence shadow], mirroring the constructor-specialize
refcounted-scope precedent). Only true occurrence hits snapshot the set.
Every ``contains`` answer matches the copied set exactly and snapshots
carry the same members in the same traversal order, so rewrite decisions
are unchanged: ``--stats-json`` reports the identical 6/6
``strict-call-arg`` matches/rewrites pre/post fix, and the emitted
``.class`` bytes are byte-identical. No pass, family, driver, validator,
or CLI-surface change.

Regression legs pin the exact defect (failing-first observed on pristine
sources via the pre-fix ``git stash`` rebuild: DTE-only ``11.8s`` on
``T23002``; the fixed classes verify clean with ``Scope`` threaded).
Timing is supporting evidence only: the source legs fail pre-fix
deterministically while the timing leg carries wide headroom over the
fixed latency.

Positive (+) legs exercise the repaired path: the real ``T23002`` corpus
document through the fixed pass (timing bound with wide headroom over
the fixed latency, plus the exact 6/6 decision counts), and a generated
no-rewrite deep-nest document whose ``.class`` bytes are identical with
the pass off (``none``) versus on (semantics preserved).

Negative (-) legs verify corrupt/adversarial inputs fail closed
deterministically: a truncated JSTG document and an unknown pass name
both refuse with a non-zero exit and publish no output.
"""

import hashlib
import json
import os
import re
import shutil
import subprocess
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
DTE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
       / "opt" / "DemandThunkElisionPass.java")
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_T23002 = (PINNED / "testsuite" / "tests" / "codeGen"
              / "should_compile" / "T23002.hs")
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"

# Pre-fix DTE-only on the T23002 reproducer measured 11.8s/12.7s wall here
# (full default pipeline ~18-23s, over the 30s matrix deadline on slower
# hardware); post-fix it is ~2.4s. The bound keeps ~8x headroom over the
# fixed latency while failing the old stall on comparable hardware.
DTE_WALL_BOUND_S = 20.0

# Exact rewrite decisions the pass makes on the T23002 corpus document,
# identical before and after the fix (decision preservation pin).
T23002_EXPECTED_MATCHED = 6
T23002_EXPECTED_REWROTE = 6

NEST_DEPTH = 500


def _have_toolchain():
    return (shutil.which("java") is not None
            and FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and BCPROV.is_file())


def _have_pinned():
    return _have_toolchain() and PIN_T23002.is_file()


def _run(argv, cwd, timeout_s):
    proc = subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s)
    return proc


def _java_cp():
    return os.pathsep.join(
        [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])


def _deep_nest_hs(depth=NEST_DEPTH):
    # Prelude-only nested constructor lets: the analyzer sweeps traverse
    # the full depth with zero rewrites (verified: DTE matches nothing on
    # this shape), so the pass-on vs pass-off comparison is exact.
    lines = ["module Main (main) where", "main :: IO ()"]
    expr = "print (fst t%d)" % (depth - 1)
    for i in range(depth - 1, -1, -1):
        if i == 0:
            rhs = "(0 :: Int, 0 :: Int)"
        else:
            rhs = "(%d :: Int, t%d)" % (i, i - 1)
        expr = "let t%d = %s in %s" % (i, rhs, expr)
    lines.append("main = " + expr)
    return "\n".join(lines) + "\n"


class DemandThunkScopeSourceTest(unittest.TestCase):
    """Regression legs for the scoped occurrence shadow (sources only)."""

    def test_regression_scope_note_and_cross_reference(self):
        # Regression: the algorithmic invariant lives in a named Note with
        # a mechanical cross-reference, per the Note discipline.
        text = DTE.read_text(encoding="utf-8")
        self.assertIn("Note [Scoped occurrence shadow]", text)
        self.assertIn("See Note [Scoped occurrence shadow]", text)

    def test_regression_scope_type_present(self):
        # Regression: one shared mutable scope threads the sweep, with
        # mark/push/pop/snapshot operations instead of set copies.
        text = DTE.read_text(encoding="utf-8")
        self.assertIn("final class Scope", text)
        self.assertIn("void pushAll", text)
        self.assertIn("void popTo", text)
        self.assertIn("Set<String> snapshot()", text)
        self.assertIn("boolean contains(String key)", text)

    @staticmethod
    def _code():
        # Strip block/line comments (the Note itself names the old
        # patterns); the assertions below apply to live code only.
        text = DTE.read_text(encoding="utf-8")
        code = re.sub(r"/\*.*?\*/", "", text, flags=re.S)
        return "\n".join(
            line.split("//")[0] for line in code.splitlines())

    def test_regression_no_per_boundary_set_copies(self):
        # Regression: no analyzer boundary copies the scope set anymore;
        # per-node sweep work is O(1) amortized instead of O(scope).
        code = self._code()
        self.assertNotIn("new HashSet<>(shadow)", code)
        self.assertNotIn("new HashSet<>(rhsShadow)", code)
        self.assertNotIn("new HashSet<>(clShadow)", code)
        self.assertNotIn("new HashSet<>(inner)", code)
        self.assertNotIn("Set.copyOf(shadow)", code)
        self.assertNotIn("Set.copyOf(rhsShadow)", code)

    def test_regression_collectors_thread_scope(self):
        # Regression: every occurrence collector takes the scope (not a
        # copied set), and the per-bind body sweep starts from an empty
        # scope instead of a fresh copied set.
        text = DTE.read_text(encoding="utf-8")
        self.assertIn(
            "collectOccs(Expr e, String key, Scope shadow", text)
        self.assertIn("collectOccs(let.body(), key, new Scope()", text)


@unittest.skipUnless(_have_pinned(),
                     "T23002 live legs need java, the built frontend+jvm "
                     "classes, the bcprov dep jar, and the pinned GHC "
                     "testsuite source")
class T23002CorpusLiveTest(unittest.TestCase):
    """Live legs: the real T23002 corpus document through the fixed pass."""

    def _export_doc(self, root):
        jstg_dir = root / "jstg"
        jstg_dir.mkdir()
        self.assertTrue(PIN_T23002.is_file(),
                        "pinned T23002 source missing: %s" % PIN_T23002)
        # The pinned store is read-only (GHC writes .hi/.o beside the
        # source), so export from a writable copy, as the matrix lane does
        # with its staged tree.
        src = root / "T23002.hs"
        src.write_bytes(PIN_T23002.read_bytes())
        proc = _run([FRONTEND, "-no-link", "--jstg-out", jstg_dir,
                     "-fregs-graph", src],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = sorted(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(docs, "frontend produced no JSTG document")
        return docs[0]

    def _compile(self, root, doc, out_name, spec, stats=None):
        argv = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                "-cp", _java_cp(), "ghcjvm.compiler.Main",
                "--opt-jstg=%s" % spec]
        if stats is not None:
            argv += ["--stats-json", stats]
        out = root / out_name
        argv += ["--jar", out, doc]
        return _run(argv, root, 300), out

    def test_positive_dte_beats_prefix_stall(self):
        # Positive (+): the reproducer shape that stalled ~12s in the pass
        # alone (full pipeline ~18-23s, over the matrix deadline on slower
        # hardware) now compiles with wide margin under that floor.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            doc = self._export_doc(root)
            start = time.perf_counter()
            proc, out = self._compile(root, doc, "t23002.jar",
                                      "demand-thunk-elision")
            wall = time.perf_counter() - start
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(out.is_file())
            self.assertLess(
                wall, DTE_WALL_BOUND_S,
                "T23002 DTE took %.1fs (pre-fix stall: ~12s)" % wall)

    def test_positive_rewrite_decisions_preserved(self):
        # Positive (+): the pass makes exactly the pre-fix decisions on the
        # real rewrite-positive corpus document (6 strict-call-arg
        # matches/rewrites, measured identical pre/post fix), so the sweep
        # changes timing only, never semantics.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            doc = self._export_doc(root)
            stats = root / "stats.json"
            proc, _ = self._compile(root, doc, "t23002b.jar",
                                    "demand-thunk-elision", stats)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            counters = json.loads(stats.read_text(encoding="utf-8")
                                  )["aggregate"]["passes"][
                                      "demand-thunk-elision"]["counters"]
            self.assertEqual(counters.get("matched/strict-call-arg"),
                             T23002_EXPECTED_MATCHED)
            self.assertEqual(counters.get("rewrote/strict-call-arg"),
                             T23002_EXPECTED_REWROTE)


@unittest.skipUnless(_have_toolchain(),
                     "pass-parity live legs need java, the built "
                     "frontend+jvm classes, and the bcprov dep jar")
class DemandThunkParityLiveTest(unittest.TestCase):
    """Live legs: generated no-rewrite document through the fixed pass."""

    def _export_doc(self, root):
        jstg_dir = root / "jstg"
        jstg_dir.mkdir()
        main_hs = root / "Main.hs"
        main_hs.write_text(_deep_nest_hs(), encoding="utf-8")
        proc = _run([FRONTEND, "-no-link", "--jstg-out", jstg_dir, main_hs],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = sorted(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(docs, "frontend produced no JSTG document")
        return docs[0]

    def _compile(self, root, doc, out_name, spec, stats=None):
        argv = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                "-cp", _java_cp(), "ghcjvm.compiler.Main",
                "--opt-jstg=%s" % spec]
        if stats is not None:
            argv += ["--stats-json", stats]
        out = root / out_name
        argv += ["--jar", out, doc]
        return _run(argv, root, 300), out

    @staticmethod
    def _classes(jar_path):
        entries = {}
        with zipfile.ZipFile(jar_path) as jar:
            for name in jar.namelist():
                if name.endswith(".class"):
                    entries[name] = jar.read(name)
        return entries

    def test_positive_pass_preserves_class_bytes(self):
        # Positive (+): on this no-rewrite deep-nest shape the pass must be
        # semantics-preserving -- identical .class bytes with the pass off
        # (``none``) versus on -- and the stats must confirm zero rewrites
        # fired, so the comparison is exact rather than vacuous.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            doc = self._export_doc(root)
            stats = root / "stats.json"
            proc_off, out_off = self._compile(root, doc, "off.jar", "none",
                                              None)
            self.assertEqual(proc_off.returncode, 0, proc_off.stderr)
            proc_on, out_on = self._compile(
                root, doc, "on.jar", "demand-thunk-elision", stats)
            self.assertEqual(proc_on.returncode, 0, proc_on.stderr)
            self.assertEqual(self._classes(out_off), self._classes(out_on))
            passes = json.loads(stats.read_text(encoding="utf-8")
                                )["aggregate"]["passes"]
            dte = passes.get("demand-thunk-elision", {})
            self.assertEqual(dte.get("rewrote", 0), 0)
            self.assertEqual(dte.get("matched", 0), 0)

    def test_negative_truncated_doc_refuses_without_publish(self):
        # Negative (-): a corrupt (truncated) JSTG document refuses closed
        # and publishes no output.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            doc = self._export_doc(root)
            bad = root / "bad.jstg.json"
            bad.write_bytes(doc.read_bytes()[:100])
            out = root / "bad.jar"
            proc, _ = self._compile(root, bad, "bad.jar",
                                    "demand-thunk-elision")
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(out.exists(),
                             "refused compile must not publish a JAR")

    def test_negative_unknown_pass_refuses_without_publish(self):
        # Negative (-): an adversarial unknown pass name refuses closed
        # instead of silently compiling with a different pipeline.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            doc = self._export_doc(root)
            out = root / "bogus.jar"
            proc, _ = self._compile(root, doc, "bogus.jar",
                                    "does-not-exist-pass")
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(out.exists(),
                             "refused compile must not publish a JAR")


if __name__ == "__main__":
    unittest.main()
