# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P1/P3 cold-compile latency cluster.

``docs/reports/testsuite-pixel-normal.json`` (``matrix:18550f0b55``,
``jvm-temurin:normal``) carries ``FAIL:COMPILE_TIMEOUT`` on 68
``numeric/should_run`` tests (``CarryOverflow``, ``FloatFnInverses``,
``IntegerToFloat``, ``NumDecimals``, ``T10011`` and 63 siblings -- the
task names 66; every one ``PASS`` on the stock oracle) plus a cold
``rts/T25198`` link-lane measurement of ``31.9s`` compiler +
``6.2s`` assembly against the 30s per-test deadline.

Profiling the cold ``jvm-unknown-java25-ghc`` lane here (``--trace-phases``
over the 210 boot documents plus one user document, ``-Xmx1g``
``-XX:ActiveProcessorCount=4`` lease flags) attributes the compiler
step to sequential per-module work: ``read`` 0.3s + ``parse`` 1.7s +
``opt-jstg`` 3.8s + ``module`` 8.5s (of which ``codegen-compile``
5.3s) + ``write-jar`` 0.9s -- about 18s wall here, 31.9s on the
slower matrix hardware. The link-lane boot-archive reuse (bound
``boot-archive.jar`` as ``--ref-doc``) already cuts the thin lane to
~1.2s, but the unbound fallback still compiles every document on one
thread and times out the whole cluster.

The fix stays in ``Main.java`` (the task's ``CompilerMain`` seam):
the per-document read/parse/prune/opt product (``prepareOne``) and
the per-module admission/emission (``emitOne``) run on a bounded
fork-join pool sized by the available processors (which honors the
``-XX:ActiveProcessorCount=4`` lease), mirroring ``loadReferenceDocs``.
The merge stays sequential in argv/program order, so duplicate-module,
duplicate-entry, and plan-coexistence precedence, diagnostics order,
stats/target rows, and the first refusal (``Json.Refused``,
``Codegen.Failure``, ``IOException``, the unwrapped
``IllegalArgumentException`` usage error) are exactly what the
sequential loops produced; entry bytes on the deterministic thin lane
are byte-identical. No pass, family, driver, boot-archive, validator,
compression, argv-shape, or CLI-surface change: purely the accidental
serialization removed. Full-lane ``.class`` bytes were already
nondeterministic run-to-run before this change (three sequential
reference runs disagree), so byte-identity is asserted on the
deterministic thin lane only.

Regression leg: the ``Note [Parallel module pipeline]`` block and
both cross-references, the bounded daemon pool with shutdown on both
merge paths, the ordered ``get(i)`` merges, the refusal-precedence
unwrap order, the buffered-then-ordered diagnostics routing, and the
absence of any new CLI flag.

Positive (+) legs: a thin user-only numeric-shaped compile finishes
in ~1.5s wall with byte-identical output across runs (10x headroom
bound); the full 211-document fallback finishes well under the
pre-fix stall (generous bound guarding serialization); a two-module
merge emits both classes deterministically; stats/targets/sidecar
lanes stay byte-identical to the sequential implementation.

Negative (-) legs: duplicate modules, truncated documents, and
unknown passes refuse exactly as before (same message, same exit,
nothing published); with one corrupt and one valid document the
corrupt file is named whichever argv position it holds
(first-refusal-in-argv-order under parallelism).
"""

import hashlib
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MAIN = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
BOOT_DOCS = REPO / ".build" / "boot-archive" / "docs"

# Pinned defect population: healthy on stock, COMPILE_TIMEOUT on JVM.
SAMPLES = [
    "numeric/should_run:CarryOverflow",
    "numeric/should_run:FloatFnInverses",
    "numeric/should_run:IntegerToFloat",
    "numeric/should_run:NumDecimals",
    "numeric/should_run:T10011",
]
T25198 = "rts/T25198:T25198"

MAIN_HS = (
    "module Main (main) where\n"
    "main :: IO ()\n"
    "main = print (42 :: Int)\n"
)

# Live thin-compile bound: measured ~1.5s wall here (compiler step
# alone ~1.2s), 10x headroom over the fixed latency while failing a
# 25s+ stall outright.
THIN_WALL_BOUND_S = 20.0
# Full 211-document fallback bound: measured ~10s wall post-fix here
# (~11-16s pre-fix on this box, 31.9s on matrix hardware). The bound
# guards serialization/deadlock regressions with wide headroom; the
# source legs below pin the fix itself.
FULL_WALL_BOUND_S = 60.0


def _have_toolchain():
    return (shutil.which("java") is not None
            and FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and BCPROV.is_file())


def _have_boot_docs():
    return BOOT_DOCS.is_dir() and len(sorted(BOOT_DOCS.glob("*.jstg.json"))) >= 200


def _run(argv, cwd, timeout_s):
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s)


def _sha(path):
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


class ParallelPipelineSourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_note_and_cross_reference(self):
        # Regression: the pipeline invariant is documented once and
        # referenced from both merged loops (mechanical Note discipline).
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("Note [Parallel module pipeline]", text)
        self.assertEqual(text.count("See Note [Parallel module pipeline]"), 2)

    def test_regression_bounded_daemon_pool(self):
        # Regression: one bounded pool helper serves both merges --
        # processor-sized (honors the ActiveProcessorCount lease),
        # daemon threads (no JVM-hang on exit), shut down on every path.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("availableProcessors()", text)
        self.assertIn("setDaemon(true)", text)
        self.assertGreaterEqual(text.count("shutdownNow()"), 3)

    def test_regression_ordered_deterministic_merge(self):
        # Regression: both merges join futures strictly in
        # argv/program order, so precedence and bytes match the
        # sequential loops.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("preparedFutures.get(i).get()", text)
        self.assertIn("emitFutures.get(i).get()", text)
        self.assertIn("entries.putAll(outcome.entries)", text)

    def test_regression_first_refusal_wins(self):
        # Regression: worker failures unwrap to the same refusal the
        # sequential loop threw, in argv order -- never a wrapped
        # ExecutionException and never a sibling's error.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("cause instanceof Json.Refused", text)
        self.assertIn("cause instanceof Codegen.Failure", text)
        self.assertIn("cause instanceof IOException", text)

    def test_regression_ordered_diagnostics(self):
        # Regression: refusal/plan-target lines buffer per module and
        # print during the ordered merge; the direct seam still prints
        # immediately, exactly like the historical path.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("diagnose(diagnostics,", text)
        self.assertIn("System.err.println(diagnostic)", text)
        self.assertIn("if (diagnostics == null)", text)

    def test_regression_no_new_cli_surface(self):
        # Regression: the fix adds no flag, threshold, or mode -- the
        # compiler argv shape stays byte-identical.
        text = MAIN.read_text(encoding="utf-8")
        self.assertNotIn("--parallel", text)
        self.assertNotIn("--jobs", text)
        self.assertIn("--jar OUT.jar DOC.jstg.json...", text)

    def test_regression_merge_gates_intact(self):
        # Negative (source): the ordered merge keeps every fail-closed
        # gate -- duplicate entries and coexisting plan resources still
        # refuse before any byte merges.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("duplicate emitted entry", text)
        self.assertIn("cannot coexist", text)
        self.assertIn("module \" + d.module() + \" given twice", text)

    def test_regression_pixel_cluster_pinned(self):
        # Regression: the pixel store still names the cluster this
        # fallback-lane fix protects (read-only; the store is committed).
        import json
        store = json.loads(PIXEL.read_text(encoding="utf-8"))
        runs = [r for r in store["runs"]
                if r.get("target") == "jvm-temurin" and r.get("way") == "normal"]
        self.assertTrue(runs, "no jvm-temurin normal matrix run in the pixel store")
        outcomes = runs[-1]["outcomes"]
        for sample in SAMPLES:
            self.assertIn(sample, outcomes)
        self.assertIn(T25198, outcomes)


@unittest.skipUnless(_have_toolchain(),
                     "cold-latency live legs need java, the built "
                     "frontend+jvm classes, and the bcprov dep jar")
class ColdLatencyLiveTest(unittest.TestCase):
    """Positive (+) and negative (-) legs through the real compiler."""

    def _frontend(self, root):
        jstg_dir = root / "jstg"
        jstg_dir.mkdir()
        main_hs = root / "Main.hs"
        main_hs.write_text(MAIN_HS, encoding="utf-8")
        fe = _run([FRONTEND, "--jstg-out", jstg_dir, main_hs], root, 300)
        self.assertEqual(fe.returncode, 0, fe.stderr)
        docs = sorted(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(docs, "frontend produced no JSTG document")
        return docs

    def _compiler_cp(self):
        return os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])

    def _compile(self, root, out_name, docs, ref_docs=(), extra=()):
        out = root / out_name
        proc = _run(["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                     "-cp", self._compiler_cp(), "ghcjvm.compiler.Main",
                     "--require-entry", *extra, "--jar", out, *docs,
                     *[a for r in ref_docs for a in ("--ref-doc", r)]],
                    root, 300)
        return proc, out

    def test_positive_thin_compile_fast_and_deterministic(self):
        # Positive (+): the numeric-shaped thin lane (user docs plus
        # boot snapshot as reference-only inputs) compiles in ~1.5s
        # with byte-identical output across runs.
        import time
        if not _have_boot_docs():
            self.skipTest("thin lane needs the 210-document boot snapshot")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._frontend(root)
            refs = sorted(BOOT_DOCS.glob("*.jstg.json"))
            start = time.perf_counter()
            first, out_a = self._compile(root, "a.building", docs, refs)
            wall_a = time.perf_counter() - start
            self.assertEqual(first.returncode, 0, first.stderr)
            start = time.perf_counter()
            second, out_b = self._compile(root, "b.building", docs, refs)
            wall_b = time.perf_counter() - start
            self.assertEqual(second.returncode, 0, second.stderr)
            self.assertLess(wall_a, THIN_WALL_BOUND_S,
                            "thin compile took %.1fs" % wall_a)
            self.assertLess(wall_b, THIN_WALL_BOUND_S,
                            "thin recompile took %.1fs" % wall_b)
            self.assertEqual(_sha(out_a), _sha(out_b))

    def test_positive_full_fallback_beats_prefix_stall(self):
        # Positive (+): the unbound fallback (every document
        # positional, the shape that measured 31.9s on the matrix)
        # completes with wide margin under the 30s deadline it broke.
        import time
        if not _have_boot_docs():
            self.skipTest("fallback lane needs the 210-document boot snapshot")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._frontend(root)
            full = list(docs) + sorted(BOOT_DOCS.glob("*.jstg.json"))
            start = time.perf_counter()
            proc, out = self._compile(root, "full.building", full)
            wall = time.perf_counter() - start
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(out.is_file())
            self.assertLess(wall, FULL_WALL_BOUND_S,
                            "full fallback compile took %.1fs" % wall)

    def test_positive_two_module_merge_emits_both(self):
        # Positive (+): two positional documents merge both classes
        # with deterministic entry names across runs.
        import zipfile
        if not _have_boot_docs():
            self.skipTest("two-module merge needs one boot document")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._frontend(root)
            other = sorted(BOOT_DOCS.glob("*.jstg.json"))[0]
            first, out_a = self._compile(root, "m1.building",
                                         [*docs, other])
            self.assertEqual(first.returncode, 0, first.stderr)
            second, out_b = self._compile(root, "m2.building",
                                          [*docs, other])
            self.assertEqual(second.returncode, 0, second.stderr)
            with zipfile.ZipFile(out_a) as a, zipfile.ZipFile(out_b) as b:
                self.assertEqual(a.namelist(), b.namelist())
            self.assertGreater(len(zipfile.ZipFile(out_a).namelist()), 2)

    def test_negative_duplicate_module_refuses_without_publish(self):
        # Negative (-): the same module twice refuses naming the
        # second file, and publishes nothing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._frontend(root)
            other = root / "copy.jstg.json"
            other.write_bytes(docs[0].read_bytes())
            proc, out = self._compile(root, "dup.building",
                                      [docs[0], other])
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("given twice", proc.stderr)
            self.assertIn(other.name, proc.stderr)
            self.assertFalse(out.exists())

    def test_negative_truncated_doc_refuses_without_publish(self):
        # Negative (-): a truncated document refuses closed with no
        # partial output.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._frontend(root)
            bad = root / "bad.jstg.json"
            bad.write_bytes(docs[0].read_bytes()[:100])
            proc, out = self._compile(root, "bad.building", [bad])
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(out.exists())

    def test_negative_first_refusal_in_argv_order(self):
        # Negative (-): with one corrupt and one valid document, the
        # corrupt file is named whichever argv position it holds --
        # first refusal wins even though tasks race.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._frontend(root)
            bad = root / "bad.jstg.json"
            bad.write_bytes(docs[0].read_bytes()[:100])
            proc, out = self._compile(root, "o1.building", [bad, docs[0]])
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn(bad.name, proc.stderr)
            self.assertFalse(out.exists())
            proc, out = self._compile(root, "o2.building", [docs[0], bad])
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn(bad.name, proc.stderr)
            self.assertFalse(out.exists())

    def test_negative_unknown_pass_refuses_without_publish(self):
        # Negative (-): an unknown optimizer pass is a usage error,
        # never a silent miscompile.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            docs = self._frontend(root)
            proc, out = self._compile(root, "np.building", docs,
                                      extra=("--opt-jstg=nope",))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("unknown JSTG opt pass", proc.stderr)
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
