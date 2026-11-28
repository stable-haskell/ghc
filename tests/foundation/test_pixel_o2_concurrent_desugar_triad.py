# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``-O2`` ``concurrent`` / ``deSugar`` COMPILE_TIMEOUT speedup.

Cluster (``ts-cluster-o2-concurrent-fail-compile-timeout`` and
``ts-cluster-o2-desugar-fail-compile-timeout`` in
``docs/reports/remediation-backlog.json``): 55 + 55 stock-PASS tests under
``testsuite`` subdirs ``concurrent`` / ``deSugar`` are
``FAIL:COMPILE_TIMEOUT`` on the latest ``jvm-temurin/O2`` facet
(``matrix:7b48a7069a:jvm-temurin:O2``). The link lane compiles the ~173
boot-closure documents plus the ``-O2`` user document in one backend
invocation; with ``--opt-jstg=none`` that lane takes ~8-21s wall on the
dev host while the default optimizer pipeline takes ~28-43s, so the
optimizer is roughly two thirds of the lane and the 30s per-test budget
fails. CPU (JFR) and allocation profiles attribute ~40-50% of optimizer
CPU and ~57% of link-lane allocation pressure to ``HashMap`` /
``LinkedHashMap`` put/copy/iterate/resize: every opt pass hand-rolls a
fresh scope map per ``CaseE`` / ``LetE`` / alternative, and the pipeline
re-verifies plus re-files facts after every pass.

Root cause (verified against the real passes, not assumed): two default
passes defeated the driver's designed identity fast path. ``JstgOpt``
skips the post-pass re-verify on an identical reference (``same``) and
``carryFacts`` files nothing for an unchanged document, but
``StreamFoldFusionPass.apply`` rebuilt every ``BindGroup`` and ``Doc``
unconditionally, and ``ConstructorSpecializePass.apply`` rebuilt every
group before the first firing group (a stale-global ``changed`` flag in
its ternary) plus the ``Doc`` unconditionally -- even when zero rules
fired (measured: ``same=false``, ``rewrites=0`` on every no-fire
document). Every no-op invocation therefore paid a full rebuild plus two
bookkeeping walks on top of its discovery walk. The fix returns the
input group/document identically when nothing fired (per-group
``changed`` flags plus a conditional ``Doc``), restoring the fast path.
Semantics are unchanged: the rebuilt content was structurally equal, so
returning the input is byte-identical by construction; firing documents
still rebuild exactly the changed paths.

Recorded dev-time evidence (same-session A/B, pristine overlay first on
the classpath vs fixed classes; dev host load average ~20, so walls are
reported as medians with the noise labeled rather than single samples):

* ``OptLoopProbe`` (parse once, ``JstgOpt.run`` N iterations in one JVM)
  on ``Data.Binary.Class`` (5.5MB boot doc): ``stream-fold`` goes from
  ``same=false`` to ``same=true`` (``rewrites=0`` both), steady medians
  ~141ms -> ~80ms; ``constructor-specialize`` goes from ``same=false``
  to ``same=true`` (``rewrites=0`` both).
* Same probe on the 19MB generated binder-heavy document: ``stream-fold``
  late-iteration 652ms -> 159ms, ``constructor-specialize`` 2880ms ->
  766ms (indicative single-JVM samples, JIT-settled tail).
* Full link lane (173 boot docs + ``-O2`` ``AtomicPrimops`` user doc,
  default spec): 174/174 emitted ``.class`` entries byte-identical
  before/after; ``concurrent/should_run:T1980`` (which fires
  ``constructor-specialize``) also byte-identical under both the
  single-pass and default specs.
* Repo gates: ``Wave34AFCsdAndJsonCheck`` 15/15 pass;
  ``Wave28DStreamFoldFusionCheck`` 204/207 both before and after (the 3
  failures are a pre-existing missing-``closure.jar`` fixture issue,
  identical on the pristine overlay); ``CompilerAbiCheck`` failure list
  byte-identical before/after (pre-existing environment failures).

Regression legs pin the invariant in the source (they fail on the
pristine ``HEAD``: unconditional group/``Doc`` rebuilds are present
there) plus a live identity leg over real ``-O2`` corpus documents whose
``same=false`` misses the bound pre-fix by construction.

Positive (+) legs exercise valid general, boundary, and real-corpus
inputs: real ``concurrent`` / ``deSugar`` ``-O2`` reproducers compile end
to end with deterministic ``.class`` bytes, the firing rewrite still
fires (``T1980`` records a ``constructor-specialize`` rewrite), and a
degenerate empty document passes through identically.

Negative (-) legs verify corrupt, out-of-contract, or adversarial inputs
fail closed deterministically: a truncated JSTG document and an unknown
optimizer pass name both refuse with a non-zero exit and publish no JAR.
"""

import json
import os
import shutil
import subprocess
import tempfile
import unittest
import zipfile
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
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
STREAM = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
          / "opt" / "StreamFoldFusionPass.java")
CTOR = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
        / "opt" / "ConstructorSpecializePass.java")
JSTGOPT = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
           / "opt" / "JstgOpt.java")

BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# Four concrete reproducers from the two gap clusters (two per subdir).
REPROS = [
    ("concurrent", "concurrent/should_run/AtomicPrimops.hs"),
    ("concurrent", "concurrent/should_run/T1980.hs"),
    ("deSugar", "deSugar/should_run/DsLambdaCase.hs"),
    ("deSugar", "deSugar/should_run/DsStrict.hs"),
]

# Documents on which neither pass fires (identity legs). T1980 fires
# constructor-specialize, so it is excluded here and used for the
# firing-preservation leg instead.
IDENTITY_DOCS = [
    "AtomicPrimops.hs",
    "DsLambdaCase.hs",
    "DsStrict.hs",
]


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


def _frontend(stage, entry, opt, extras, jstg, includes=(), timeout=300):
    inc = []
    for d in includes:
        inc += ["-i" + str(d)]
    return _run([str(FRONTEND), "--jstg-out", str(jstg), opt, *BASELINE,
                 *extras, *inc, "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout)


PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import java.nio.file.Files;
import java.nio.file.Path;

/** Live probe: run one opt spec N times, report identity and rewrites. */
public final class IdentityStabilityProbe {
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


class IdentityStabilitySourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_streamfold_identity_stable(self):
        # Regression: a no-fire stream-fold run returns the input
        # groups and document identically (per-group changed flag plus a
        # conditional Doc), restoring the driver's skip-verify/skip-carry
        # fast path. See Note [Identity-stable no-op passes] in JstgOpt.
        text = STREAM.read_text(encoding="utf-8")
        self.assertIn("boolean groupChanged = false;", text)
        self.assertIn("changed |= !pendingTop.isEmpty();", text)
        self.assertIn("See Note [Identity-stable no-op passes] in JstgOpt", text)

    def test_regression_streamfold_no_unconditional_rebuild(self):
        # Regression: the old unconditional group rebuild is gone.
        text = STREAM.read_text(encoding="utf-8")
        self.assertNotIn(
            "items.add(new BindGroup(g.rec(), List.copyOf(binds)));", text)

    def test_regression_ctor_identity_stable(self):
        # Regression: constructor-specialize tracks per-group identity
        # (not a stale global flag) and returns the input document when
        # nothing fired. See Note [Identity-stable no-op passes] in
        # JstgOpt.
        text = CTOR.read_text(encoding="utf-8")
        self.assertIn(
            "boolean groupChanged = !sameRefs(binds, g.binds());", text)
        self.assertIn(
            "items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);",
            text)
        self.assertIn("See Note [Identity-stable no-op passes] in JstgOpt", text)

    def test_regression_ctor_no_stale_global_ternary(self):
        # Regression: the old stale-global ternary (which rebuilt every
        # group before the first firing group) is gone.
        text = CTOR.read_text(encoding="utf-8")
        self.assertNotIn("changed && sameRefs(binds, g.binds())", text)

    def test_regression_note_and_cross_reference(self):
        # Regression: the invariant lives in a named Note with mechanical
        # cross-references, per the Note discipline.
        text = JSTGOPT.read_text(encoding="utf-8")
        self.assertIn("Note [Identity-stable no-op passes]", text)
        self.assertGreaterEqual(
            text.count("See Note [Identity-stable no-op passes]"), 2)
        for path in (STREAM, CTOR):
            self.assertIn(
                "See Note [Identity-stable no-op passes] in JstgOpt",
                path.read_text(encoding="utf-8"))

    def test_negative_ctor_fail_closed_guards_pinned(self):
        # Negative (-): the fail-closed contract stays armed -- the
        # numeric-blowup guard, the fixpoint sweep cap, and the growth
        # budget that bounds compounding case-floats are all present.
        text = CTOR.read_text(encoding="utf-8")
        self.assertIn('startsWith("GHC.Internal.Bignum.")', text)
        self.assertIn("MAX_ITERS = 25", text)
        self.assertIn("GROWTH_COUNT_CAP", text)

    def test_negative_streamfold_chain_bound_pinned(self):
        # Negative (-): nested-fusion chain flattening stays bounded (at
        # most 6 lets), so adversarial deep-let documents cannot send the
        # matcher into an unbounded walk.
        text = STREAM.read_text(encoding="utf-8")
        self.assertIn("for (int i = 0; i < 6 && cur != null; i++) {", text)


@unittest.skipUnless(_have_toolchain(),
                     "live legs need java/javac, built jvm classes, bcprov, "
                     "frontend, and the pinned testsuite source")
class IdentityStabilityLiveTest(unittest.TestCase):
    """Live legs: real -O2 corpus plus the identity probe."""

    def _compile(self, root, doc, out_name, extra_props=(), extra_specs=()):
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])
        out = root / out_name
        proc = _run(["java", "-Xmx2g", *extra_props,
                     "-cp", cp, "ghcjvm.compiler.Main",
                     *extra_specs,
                     "--require-entry", "--jar", out, doc],
                    root, 600)
        return proc, out

    @staticmethod
    def _classes(jar_path):
        entries = {}
        with zipfile.ZipFile(jar_path) as jar:
            for name in jar.namelist():
                if name.endswith(".class"):
                    entries[name] = jar.read(name)
        return entries

    def _export(self, root, hs_name):
        jstg_dir = root / "jstg"
        jstg_dir.mkdir()
        rc, out, err = _frontend(
            root, hs_name, "-O2", ["-v0"], jstg_dir,
            includes=[PIN_RTS_INCLUDE], timeout=600)
        self.assertEqual(rc, 0, (out + err)[-2000:])
        docs = sorted(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(docs, "frontend produced no JSTG document")
        return docs[0]

    def _probe_classes(self, root):
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "IdentityStabilityProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        rc, out, err = _run(["javac", "-cp", cp, "-d", classes,
                             probe_dir / "IdentityStabilityProbe.java"],
                            root, 300)
        self.assertEqual(rc, 0, err[-3000:])
        return classes

    def _probe(self, root, doc, spec, iters=2):
        classes = self._probe_classes(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES),
             str(RTS_CLASSES)])
        return _run(["java", "-Xmx4g", "-cp", cp,
                     "ghcjvm.compiler.IdentityStabilityProbe",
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

    def test_regression_noop_passes_return_input_identically(self):
        # Regression: on real concurrent/deSugar -O2 documents where
        # neither pass fires, both passes now return the input identically
        # (pre-fix: same=false on every one of these). T1980 is excluded
        # for constructor-specialize: it fires there (see the firing
        # leg below).
        _needs_frontend(self)
        _needs_pinned(self, *[rel for _, rel in REPROS])
        specs = ["stream-fold", "constructor-specialize"]
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-ident-") as tmp:
            root = _stage(tmp, [rel for _, rel in REPROS])
            docs = {}
            for hs in IDENTITY_DOCS:
                work = root / ("work-" + hs.replace(".hs", ""))
                work.mkdir()
                shutil.copy2(root / hs, work / hs)
                docs[hs] = self._export(work, hs)
            for hs in IDENTITY_DOCS:
                for spec in specs:
                    rc, out, err = self._probe(root, docs[hs], spec)
                    self.assertEqual(rc, 0, err[-3000:])
                    rows = self._parse_probe(out)
                    self.assertTrue(rows, "probe printed no rows")
                    for same, rew in rows:
                        self.assertTrue(
                            same,
                            "%s %s: expected same=true, got:\n%s"
                            % (hs, spec, out[-2000:]))
                        self.assertEqual(
                            rew, 0,
                            "%s %s: expected 0 rewrites, got %d"
                            % (hs, spec, rew))

    def test_positive_firing_rewrite_preserved(self):
        # Positive (+): the fix does not neuter the pass -- T1980 still
        # records a constructor-specialize rewrite.
        _needs_frontend(self)
        _needs_pinned(self, "concurrent/should_run/T1980.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-fire-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "concurrent/should_run/T1980.hs",
                         root / "T1980.hs")
            doc = self._export(root, "T1980.hs")
            rc, out, err = self._probe(root, doc, "constructor-specialize")
            self.assertEqual(rc, 0, err[-3000:])
            rows = self._parse_probe(out)
            self.assertTrue(rows, "probe printed no rows")
            for same, rew in rows:
                self.assertFalse(
                    same, "T1980 must still rewrite (same=false)")
                self.assertGreaterEqual(
                    rew, 1, "T1980 must record >=1 rewrite, got %d" % rew)

    def test_positive_real_o2_compiles_are_deterministic(self):
        # Positive (+): real concurrent/deSugar -O2 reproducers compile
        # end to end, and repeat runs carry byte-identical .class entries
        # (the fix changes only accidental copies, never rewritten
        # documents).
        _needs_frontend(self)
        _needs_pinned(self, "concurrent/should_run/AtomicPrimops.hs",
                      "deSugar/should_run/DsLambdaCase.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-conc-desugar-") as tmp:
            root = _stage(tmp, ["concurrent/should_run/AtomicPrimops.hs",
                                "deSugar/should_run/DsLambdaCase.hs"])
            for hs in ("AtomicPrimops.hs", "DsLambdaCase.hs"):
                work = root / ("work-" + hs.replace(".hs", ""))
                work.mkdir()
                shutil.copy2(root / hs, work / hs)
                doc = self._export(work, hs)
                first, out_a = self._compile(work, doc, "a.jar")
                self.assertEqual(first[0], 0, first[2][-2000:])
                second, out_b = self._compile(work, doc, "b.jar")
                self.assertEqual(second[0], 0, second[2][-2000:])
                self.assertEqual(self._classes(out_a),
                                 self._classes(out_b))

    def test_positive_empty_doc_passes_through_identically(self):
        # Positive (+) boundary: a degenerate document with no bindings
        # passes through both fixed passes identically. The envelope is
        # derived from a real -O2 export (exact key order and version the
        # Reader enforces), with only the bindings emptied.
        _needs_frontend(self)
        _needs_pinned(self, "deSugar/should_run/DsStrict.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-empty-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "deSugar/should_run/DsStrict.hs",
                         root / "DsStrict.hs")
            full = self._export(root, "DsStrict.hs")
            doc = root / "empty.jstg.json"
            envelope = json.loads(full.read_text(encoding="utf-8"))
            envelope["bindings"] = []
            doc.write_text(
                json.dumps(envelope, separators=(",", ":")),
                encoding="utf-8")
            for spec in ["stream-fold", "constructor-specialize"]:
                rc, out, err = self._probe(root, doc, spec)
                self.assertEqual(rc, 0, err[-3000:])
                rows = self._parse_probe(out)
                self.assertTrue(rows, "probe printed no rows")
                for same, _rew in rows:
                    self.assertTrue(
                        same, "%s: empty doc must pass through" % spec)

    def test_negative_truncated_doc_refuses_without_publish(self):
        # Negative (-): a corrupt (truncated) JSTG document refuses closed
        # and publishes no output through the fixed pipeline.
        _needs_frontend(self)
        _needs_pinned(self, "concurrent/should_run/T1980.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-corrupt-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "concurrent/should_run/T1980.hs",
                         root / "T1980.hs")
            doc = self._export(root, "T1980.hs")
            bad = root / "bad.jstg.json"
            bad.write_bytes(doc.read_bytes()[:100])
            proc, out = self._compile(root, bad, "bad.jar")
            self.assertNotEqual(proc[0], 0)
            self.assertFalse(out.exists(),
                             "refused compile must not publish a JAR")

    def test_negative_unknown_pass_refuses_without_publish(self):
        # Negative (-): an adversarial unknown optimizer pass name refuses
        # closed instead of silently compiling a different pipeline.
        _needs_frontend(self)
        _needs_pinned(self, "deSugar/should_run/DsStrict.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-bogus-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "deSugar/should_run/DsStrict.hs",
                         root / "DsStrict.hs")
            doc = self._export(root, "DsStrict.hs")
            cp = os.pathsep.join(
                [str(COMPILER_CLASSES), str(RTS_CLASSES),
                 str(BCPROV)])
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
