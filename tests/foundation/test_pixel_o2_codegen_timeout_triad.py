# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``-O2`` ``codeGen`` COMPILE_TIMEOUT speedup.

Cluster (``ts-cluster-o2-codegen-fail-compile-timeout`` in
``docs/reports/remediation-backlog.json``): 160 stock-PASS tests under
``testsuite`` subdir ``codeGen`` are ``FAIL:COMPILE_TIMEOUT`` on the latest
``jvm-temurin/O2`` facet (``matrix:7b48a7069a:jvm-temurin:O2``). ``-O2``
produces the binder-heavy JSTG shapes (specialization clones, HOF workers)
on which the document-level region-escape rewrite dominates ``Codegen``
wall time.

Root cause (verified against the real pass, not assumed): every
``let``-group rewrite in ``RegionEscapeLowering`` (``rewriteLet``,
``inlineLocalClosures``, ``scalarizeJoins``) copied the document-level
taken-key set -- tens of thousands of keys on real modules -- once per
group, and ``rewriteDoc`` re-walked plus re-added the whole rewritten
closure afterwards: ``O(groups x docKeys)`` total. The fix threads one
shared read-only view (``FreshScope``: outer document set, group-local
keys, plus a small per-stage minted set) through all three stages, so one
group costs ``O(its own keys)``; each stage still mints into its own set
(as the old per-stage copies did) and mint order is unchanged (first fit
over ``name``, ``name$v0``, ...), so minted names -- and hence every
rewritten document -- are identical. Post-rewrite absorption drains only
the freshly minted keys (every other key was already taken), and
``rewriteDoc``'s top-level full re-walk is dropped as a set-wise no-op.
No test names, no thresholds, no pass-list changes: purely the
accidental copies removed.

Recorded dev-time evidence (pristine-``HEAD`` class overlay vs fixed
classes, same JVM flags): ``rewriteDoc`` on a generated Prelude-only
binder-heavy ``-O2`` document (6999 ``let`` groups, 17.5MB JSTG) drops
from ~6.5-9.7s per iteration (5 iterations: 43.2s wall) to ~0.03-0.06s
per iteration; a 1749-group document drops from ~0.4-1.0s to ~0.04-0.07s
(quadratic before, flat after). Full ``-O2`` compiles of the real
``codeGen`` reproducers (``T10245``, ``cgrun070``, ``CmmSwitchTest64``,
``CopySmallArray``) carry byte-identical ``.class`` entries before and
after, and repeat runs are deterministic.

Regression legs pin the algorithmic invariant in the source (they fail on
the pristine ``HEAD``: no ``FreshScope``, per-group taken copies, and the
full re-walk are all present there) plus a live timing leg over a
generated binder-heavy ``-O2`` document whose bound the old stall misses
by a wide margin.

Positive (+) legs exercise valid general, boundary, and real-corpus
inputs: real ``codeGen`` ``-O2`` reproducers compile end to end with
deterministic ``.class`` bytes, and the fail-closed property gate still
compiles with the pass disabled.

Negative (-) legs verify corrupt, out-of-contract, or adversarial inputs
fail closed deterministically: a truncated JSTG document and an unknown
optimizer pass name both refuse with a non-zero exit and publish no JAR.
"""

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
REGION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
          / "RegionEscapeLowering.java")

BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# Pre-fix rewriteDoc on the generated 6999-let-group -O2 document measured
# ~6.5-9.7s per iteration (43.2s wall over 5 iterations); post-fix the same
# iterations measure ~0.03-0.06s. The bound keeps ~50x headroom over the
# fixed latency while failing the old stall outright.
REWRITE_WALL_BOUND_MS = 3000
WIDE_FUN_COUNT = 2000
WIDE_ITERS = 3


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


def _wide_module(nfuns):
    # Prelude-only binder-heavy module: every function stays exported (so
    # -O2 keeps all of them) and every body keeps a tuple let alive, which
    # is the general shape whose per-group taken copies stalled.
    lines = ["module Main where", "main :: IO ()",
             "main = print (fst (f%d (0 :: Int)))" % (nfuns - 1)]
    for i in range(nfuns):
        if i > 0:
            lines.append(f"f{i} :: Int -> (Int, Int)")
            lines.append(f"f{i} x = let p = (x, x + 1) in (fst p, snd p)"
                         f" `addPair` f{i-1} (x + 1)")
        else:
            lines.append("f0 :: Int -> (Int, Int)")
            lines.append("f0 x = let p = (x, x + 1) in (fst p, snd p)")
    lines.append("addPair :: (Int, Int) -> (Int, Int) -> (Int, Int)")
    lines.append("addPair (a, b) (c, d) = (a + c, b + d)")
    return "\n".join(lines) + "\n"


PROBE_JAVA = r"""
package ghcjvm.compiler;

import java.nio.file.Files;
import java.nio.file.Path;
import ghcjvm.compiler.Jstg.Doc;

/** Live probe: time rewriteDoc on one JSTG document, print per-iter walls. */
public final class RegionFreshScopeProbe {
  public static void main(String[] args) throws Exception {
    Path doc = Path.of(args[0]);
    int iters = Integer.parseInt(args[1]);
    byte[] bytes = Files.readAllBytes(doc);
    for (int i = 0; i < iters; i++) {
      Doc d = DocMemo.parse(bytes);
      long t0 = System.nanoTime();
      Doc out = RegionEscapeLowering.rewriteDoc(d, id -> false);
      long dt = System.nanoTime() - t0;
      RegionEscapeLowering.Stats s = RegionEscapeLowering.drainStats();
      System.out.println("iter=" + i + " wallMs=" + (dt / 1_000_000)
          + " same=" + (out == d)
          + " folded=" + s.foldedLets() + " sunk=" + s.sunkLets()
          + " scalarJoins=" + s.scalarizedJoins()
          + " inlined=" + s.inlinedClosures());
    }
  }
}
"""


class RegionFreshScopeSourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_fresh_scope_present(self):
        # Regression: one shared union view answers membership over the
        # read-only outer/local sets plus a small per-stage minted set.
        text = REGION.read_text(encoding="utf-8")
        self.assertIn("private static final class FreshScope", text)
        self.assertIn("void drainMintedInto(Set<String> out)", text)

    def test_regression_note_and_cross_reference(self):
        # Regression: the algorithmic invariant lives in a named Note with
        # mechanical cross-references, per the Note discipline.
        text = REGION.read_text(encoding="utf-8")
        self.assertIn("Note [Union freshness scope]", text)
        self.assertIn("See Note [Union freshness scope]", text)
        self.assertGreaterEqual(
            text.count("See Note [Union freshness scope]"), 3)

    def test_regression_no_per_group_taken_copies(self):
        # Regression: no let-group rewrite copies the document-level taken
        # set anymore; per-group work answers union membership instead.
        text = REGION.read_text(encoding="utf-8")
        self.assertNotIn("new LinkedHashSet<>(avoid)", text)
        self.assertNotIn("base.addAll(keysOfLet(let))", text)
        self.assertNotIn("taken.addAll(keysOfClosure", text)

    def test_regression_minted_keys_drained(self):
        # Regression: post-rewrite absorption propagates only the freshly
        # minted keys, at both the per-group and the document level.
        text = REGION.read_text(encoding="utf-8")
        self.assertIn("inlineScope.drainMintedInto(mintedOut)", text)
        self.assertIn("scalarScope.drainMintedInto(mintedOut)", text)
        self.assertIn("taken.addAll(minted)", text)

    def test_negative_fail_closed_guards_pinned(self):
        # Negative (-): the fail-closed contract stays armed -- disabled
        # mode and any internal inconsistency return the input unchanged
        # (never throw), on both the per-group and document hooks.
        text = REGION.read_text(encoding="utf-8")
        self.assertEqual(text.count("if (!isEnabled()) {"), 2)
        self.assertIn("catch (Bail b) {", text)
        self.assertIn("catch (RuntimeException e) {", text)

    def test_negative_fresh_names_stay_bounded(self):
        # Negative (-): minting still probes a bounded candidate chain and
        # fails closed on exhaustion instead of looping forever.
        text = REGION.read_text(encoding="utf-8")
        self.assertIn("for (int i = 0; i < 1000; i++) {", text)
        self.assertIn('throw new Bail("fresh-name exhaustion for " + name)',
                      text)


@unittest.skipUnless(_have_toolchain(),
                     "live legs need java/javac, built jvm classes, bcprov, "
                     "frontend, and the pinned testsuite source")
class RegionFreshScopeLiveTest(unittest.TestCase):
    """Live legs: real -O2 corpus plus a binder-heavy timing reproducer."""

    def _compile(self, root, doc, out_name, extra_props=()):
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])
        out = root / out_name
        proc = _run(["java", "-Xmx2g", *extra_props,
                     "-cp", cp, "ghcjvm.compiler.Main",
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

    def test_positive_real_o2_compiles_are_deterministic(self):
        # Positive (+): real codeGen -O2 reproducers compile end to end,
        # and repeat runs carry byte-identical .class entries (the fix
        # changes only accidental copies, never rewritten documents).
        _needs_frontend(self)
        _needs_pinned(self, "codeGen/should_run/T10245.hs",
                      "codeGen/should_run/cgrun070.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-codegen-") as tmp:
            root = _stage(tmp, ["codeGen/should_run/T10245.hs",
                                "codeGen/should_run/cgrun070.hs"])
            for hs in ("T10245.hs", "cgrun070.hs"):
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

    def test_positive_pass_off_still_compiles(self):
        # Positive (+) boundary: with the pass disabled the same real
        # -O2 document still compiles (fail-closed flag path, legacy
        # allocation), so the gate never breaks the pipeline.
        _needs_frontend(self)
        _needs_pinned(self, "codeGen/should_run/T10245.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-codegen-off-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "codeGen/should_run/T10245.hs",
                         root / "T10245.hs")
            doc = self._export(root, "T10245.hs")
            proc, out = self._compile(
                root, doc, "off.jar",
                ["-Dghcjvm.regionEscape=false"])
            self.assertEqual(proc[0], 0, proc[2][-2000:])
            self.assertTrue(out.is_file())

    def _probe_classes(self, root):
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "RegionFreshScopeProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        rc, out, err = _run(["javac", "-cp", cp, "-d", classes,
                             probe_dir / "RegionFreshScopeProbe.java"],
                            root, 300)
        self.assertEqual(rc, 0, err[-3000:])
        return classes

    def test_regression_wide_o2_rewrite_beats_prestall(self):
        # Regression: the binder-heavy -O2 shape that stalled ~6.5-9.7s
        # per rewriteDoc iteration before the fix (43.2s wall over 5
        # iterations on the 6999-group document) now answers in
        # milliseconds; the bound fails the old stall outright.
        import time
        _needs_frontend(self)
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-wide-") as tmp:
            root = Path(tmp)
            (root / "Main.hs").write_text(
                _wide_module(WIDE_FUN_COUNT), encoding="utf-8")
            jstg_dir = root / "jstg"
            jstg_dir.mkdir()
            rc, out, err = _frontend(
                root, "Main.hs", "-O2", ["-v0"], jstg_dir, timeout=600)
            self.assertEqual(rc, 0, (out + err)[-2000:])
            docs = sorted(jstg_dir.glob("*.jstg.json"))
            self.assertTrue(docs, "frontend produced no JSTG document")
            classes = self._probe_classes(root)
            cp = os.pathsep.join(
                [str(classes), str(COMPILER_CLASSES),
                 str(RTS_CLASSES)])
            start = time.perf_counter()
            rc, out, err = _run(
                ["java", "-Xmx4g", "-cp", cp,
                 "ghcjvm.compiler.RegionFreshScopeProbe",
                 docs[0], str(WIDE_ITERS)], root, 600)
            wall = time.perf_counter() - start
            self.assertEqual(rc, 0, err[-3000:])
            walls = []
            for line in out.splitlines():
                if "wallMs=" in line:
                    walls.append(int(line.split("wallMs=")[1]
                                     .split()[0]))
            self.assertEqual(len(walls), WIDE_ITERS, out[-2000:])
            for w in walls:
                self.assertLess(
                    w, REWRITE_WALL_BOUND_MS,
                    "rewriteDoc iteration took %dms (pre-fix stall: "
                    "~6500-9700ms)" % w)
            self.assertLess(wall, 120.0,
                            "probe wall %.1fs exceeds budget" % wall)

    def test_negative_truncated_doc_refuses_without_publish(self):
        # Negative (-): a corrupt (truncated) JSTG document refuses closed
        # and publishes no output through the fixed pipeline.
        _needs_frontend(self)
        _needs_pinned(self, "codeGen/should_run/T10245.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-corrupt-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "codeGen/should_run/T10245.hs",
                         root / "T10245.hs")
            doc = self._export(root, "T10245.hs")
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
        _needs_pinned(self, "codeGen/should_run/T10245.hs")
        with tempfile.TemporaryDirectory(
                prefix="pixel-o2-bogus-") as tmp:
            root = Path(tmp)
            shutil.copy2(PIN_TESTS / "codeGen/should_run/T10245.hs",
                         root / "T10245.hs")
            doc = self._export(root, "T10245.hs")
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
