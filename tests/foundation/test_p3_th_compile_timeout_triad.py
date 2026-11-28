# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 TH link-lane COMPILE_TIMEOUT cluster.

``docs/reports/testsuite-pixel-normal.json`` (run
``matrix:18550f0b55:jvm-temurin:normal`` vs stock) carries 70
``FAIL:COMPILE_TIMEOUT`` rows in ``th`` / ``th/overloaded``. Every one
is a run-lane test (60 ``compile_and_run``, 9
``multimod_compile_and_run``, 1 ``warn_and_run``); all 328 ``th``
passes are compile-only lanes. Sampling on current master shows the
frontend export is fast for all 70 (0.3-3.4s) and the JVM compile of
the user document alone is fast (~0.5s): the stall is the link lane
recompiling all 207 boot documents per test (~90s single-threaded
codegen, marginal against the 30s per-test deadline on every suite).

Triage split the 70 with the production PureTH classifier: 22 are
impure and must refuse fast, 48 are pure and pay the structural link
cost (residual, shared with 1300+ run-lane timeouts across suites --
out of scope for this slot; no deadline is touched):

* 20 entry-impure (``CatRunIO``/``CatForeignImport``/
  ``CatForeignPtr`` in the entry module, e.g. ``th:T2700``,
  ``th:T16180``),
* 2 helper-impure behind a pure entry (``th:T25083`` helpers,
  ``th:T7064a``),
* 48 pure-admitted (e.g. ``th:Lift_ByteArray``).

Slot-5 follow-up (Batch 67): the former ``th:T10734`` exemplar now
admits the gate on purpose -- its ``runQ`` calls run at program
runtime and the unit carries no executable splice position (see
Note [PureTH splice-scoped admission] and
``tests/foundation/test_pixel_th_cluster_triad.py``). The
entry-impure exemplar below is ``th:T2700`` (``runIO`` inside an
executed ``$(...)``), which keeps refusing fast with the same
category and timing contract.

The defect: the fast-fail plumbing was missing on both JVM lanes.
``PureThPhaseHook`` existed with full entry+sibling coverage but was
never bound in production (``DriverPipeline.run(request)`` used the
identity hooks), so the resident worker -- the fleet lane -- ran
impure TH through the full pipeline into the timeout; and the cold
``ghc_jvm.py`` gate classified only the entry file, missing helper
impurity. The campaign predates even the entry gate, hence 22
timeouts that should have been millisecond refusals.

The fix (no ``runIO`` refusal falsified, no deadline touched):

* ``DriverPipeline.run(request)`` chains ``PureThPhaseHook.hooks()``
  first, so every in-JVM lane refuses entry+sibling impurity before
  resource discovery (exit 3, attributed, nothing published);
* the Java gate honors the ``-fpureth``/``-fno-pureth`` (last wins)
  and ``GHC_JVM_PURETH`` differential fallback, failing closed on a
  garbage env value, and ``SourceCompile.frontendArgv`` strips those
  driver-level spellings so they never reach GHC;
* ``ghc_jvm.py`` classifies the entry plus its bounded sibling
  imports (``pureth_gate_tree``: same-dir + joined ``-i`` dirs,
  transitive, visited, depth <= 8, cap 128 -- the Java walk bounds).

Regression leg: the default binding, the opt-out, the argv strip,
the tree gate, the unchanged per-stage ``request.timeout()`` bound
and the 30s matrix deadline.

Positive (+) legs: real impure entry/helpers refuse fast on the
default pipeline with attribution and no artifact; real pure sources
pass both gates; both lanes agree on the corpus; the opt-out admits
on both lanes.

Negative (-) legs: ``runIO``/``foreign import`` still refuse on the
new default path (never a ``PASS``); garbage env fails closed; an
unreadable sibling passes (the frontend owns that diagnostic);
refusals publish nothing.
"""

import os
import re
import shutil
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PIPE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
        / "driver" / "DriverPipeline.java")
HOOK = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
        / "driver" / "PureThPhaseHook.java")
SOURCE_COMPILE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                  / "driver" / "SourceCompile.java")
DRIVER_PY = REPO / "scripts" / "ghc_jvm.py"
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
WARM_PY = REPO / "scripts" / "testsuite_warm_worker.py"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
PINNED_SRC = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
TH_DIR = "testsuite/tests/th"

# The refusal must land far below the 30s per-test matrix deadline
# the cluster violated (observed ~0.15s cold; the bound keeps two
# orders of magnitude of headroom for loaded CI hosts while failing
# any full-pipeline burn outright).
FAST_FAIL_WALL_S = 20.0

# Corpus rows: (test id, staged files, expectation). Expectations are
# verdict classes, never golden text: both lanes must refuse/admit
# identically without byte-coupled diagnostics.
IMPURE_ENTRY = ("th:T2700", ["T2700.hs"], "CatRunIO")
IMPURE_ENTRY_FFI = ("th:T16180", ["T16180.hs"], "CatForeignImport")
IMPURE_HELPERS = ("th:T25083",
                  ["T25083.hs", "T25083_A.hs", "T25083_B.hs"], "CatRunIO")
PURE_SINGLE = ("th:Lift_ByteArray", ["Lift_ByteArray.hs"], None)
PURE_MULTI = ("th:T10697_source",
              ["T10697_source.hs", "T10697_sourceUtil.hs"], None)

PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;

public final class ThFastFailProbe {
  public static void main(String[] args) throws Exception {
    String mode = args[0];
    Path cwd = Path.of(args[1]).toAbsolutePath();
    String spelling = args[2];
    Path out = cwd.resolve(args[3]).toAbsolutePath();
    List<String> extra =
        args.length > 4 ? List.of(args).subList(4, args.length) : List.of();
    SourceDriver.Request req = new SourceDriver.Request(
        spelling, cwd, out, "-O0",
        Duration.ofSeconds(30), false, false, false, false, false,
        extra);
    if (mode.equals("gate")) {
      var refusal = PureThPhaseHook.hooks().beforeFrontend(
          new DriverPhaseHooks.FrontendStageContext(req));
      System.out.println(refusal.isPresent()
          ? "REFUSED " + refusal.get().reason()
          : "ADMIT");
      return;
    }
    long start = System.nanoTime();
    SourceDriver.Result result = DriverPipeline.run(req);
    double wall = (System.nanoTime() - start) / 1e9;
    System.out.println(result.status() + " rc=" + result.exitCode()
        + " wall=" + wall + " msg=" + result.message());
    System.out.println("outExists=" + Files.exists(out));
  }
}
"""


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir()
            and PINNED_SRC.is_dir()
            and (PINNED_SRC / TH_DIR / "T2700.hs").is_file())


def _import_ghc_jvm():
    import importlib.util as _ilu
    import sys as _sys
    spec = _ilu.spec_from_file_location("ghc_jvm_probe", str(DRIVER_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["ghc_jvm_probe"] = mod
    spec.loader.exec_module(mod)
    return mod


class ThFastFailWiringSourceTest(unittest.TestCase):
    """Regression legs: the fast-fail is wired, bounded, and honest."""

    def test_regression_default_pipeline_binds_pureth_first(self):
        # Regression: the one-arg run -- the resident worker and CLI
        # path -- chains the PureTH gate first instead of running the
        # identity hooks that let impure TH burn the link lane.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("DriverPhaseHooks.chain(", text)
        self.assertIn("PureThPhaseHook.hooks()", text)
        self.assertIn("DriverPhaseHooks.boundOrNoop()", text)
        self.assertNotIn("return run(request, DriverPhaseHooks.boundOrNoop());",
                         text)

    def test_regression_hook_honors_opt_out_and_fails_closed(self):
        # Regression: the differential fallback survives on the Java
        # lane (flags last-wins, env kill switch), and a garbage env
        # value refuses instead of silently defaulting.
        text = HOOK.read_text(encoding="utf-8")
        self.assertIn('PURETH_OPT_IN = "-fpureth"', text)
        self.assertIn('PURETH_OPT_OUT = "-fno-pureth"', text)
        self.assertIn('PURETH_ENV_VAR = "GHC_JVM_PURETH"', text)
        self.assertIn("purethDecision(", text)
        self.assertIn("unrecognized: expected 0/1", text)

    def test_regression_frontend_argv_strips_driver_flags(self):
        # Regression: the driver-level spellings never reach GHC
        # (which would reject them); only these two spellings skip.
        text = SOURCE_COMPILE.read_text(encoding="utf-8")
        self.assertIn("PURETH_OPT_IN.equals(flag)", text)
        self.assertIn("PURETH_OPT_OUT.equals(flag)", text)

    def test_regression_cold_lane_gates_sibling_tree(self):
        # Regression: the cold driver classifies the sibling tree,
        # not just the entry -- helper impurity fast-fails there too.
        text = DRIVER_PY.read_text(encoding="utf-8")
        self.assertIn("def pureth_gate_tree(", text)
        self.assertIn("pureth_gate_tree(", text.split(
            "if bool(getattr(a, \"pureth_enabled\", True)):")[1])
        self.assertIn("PURETH_SIBLING_CAP = 128", text)
        self.assertIn("PURETH_SIBLING_MAX_DEPTH = 8", text)

    def test_regression_deadlines_untouched(self):
        # Regression: the fix removes work, it never relaxes a
        # deadline -- the 30s matrix bound and the per-stage timeouts
        # that define FAIL:COMPILE_TIMEOUT stay exactly as they were.
        matrix = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn("--test-timeout", matrix)
        self.assertRegex(matrix, r"--test-timeout[^\)]*default=30")
        driver = DRIVER_PY.read_text(encoding="utf-8")
        self.assertIn("TIMEOUT = 1800", driver)
        worker_java = (
            REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
            / "driver" / "ResidentSourceWorker.java").read_text(
                encoding="utf-8")
        self.assertIn("DEFAULT_TIMEOUT_MS = 60_000", worker_java)
        warm = WARM_PY.read_text(encoding="utf-8")
        self.assertIn("timeout_ms: int = 60000", warm)


@unittest.skipUnless(_have_toolchain(),
                     "th fast-fail live legs need java/javac, the built "
                     "jvm classes, and the pinned GHC source")
class ThFastFailLiveTest(unittest.TestCase):
    """Live legs: real corpus through both gates and the pipeline."""

    def _probe_classpath(self, root):
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "ThFastFailProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = subprocess.run(
            ["javac", "-nowarn", "-cp", cp, "-d", str(classes),
             str(probe_dir / "ThFastFailProbe.java")],
            cwd=str(root), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _stage(self, root, name, files):
        staged = root / name
        staged.mkdir(parents=True, exist_ok=True)
        for rel in files:
            (staged / rel).write_bytes(
                (PINNED_SRC / TH_DIR / rel).read_bytes())
        return staged

    def _probe(self, root, staged_name, files, entry, mode, *extra,
               env=None):
        classes = self._probe_classpath(root)
        staged = self._stage(root, staged_name, files)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        run_env = dict(os.environ)
        if env:
            run_env.update(env)
        out_name = "out-%s.jar" % mode
        start = time.monotonic()
        proc = subprocess.run(
            ["java", "-Xmx1g", "-cp", cp,
             "ghcjvm.compiler.driver.ThFastFailProbe",
             mode, ".", entry, out_name, *extra],
            cwd=str(staged), capture_output=True, text=True,
            timeout=300, env=run_env)
        wall = time.monotonic() - start
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout, wall, staged / out_name

    @staticmethod
    def _first_line(stdout):
        return stdout.splitlines()[0] if stdout.splitlines() else ""

    def test_positive_impure_entry_refuses_fast(self):
        # Positive (+): a real entry-impure cluster member refuses on
        # the default pipeline in milliseconds with attribution and
        # no artifact -- the timeout it produced before.
        with tempfile.TemporaryDirectory() as tmp:
            tid, files, cat = IMPURE_ENTRY
            out, wall, jar = self._probe(
                Path(tmp), "entry", files, files[0], "run")
            first = self._first_line(out)
            self.assertTrue(first.startswith("REFUSED rc=3"),
                            first)
            self.assertIn("pureth:", first)
            self.assertIn("[%s]" % cat, first)
            self.assertIn("outExists=false", out)
            self.assertLess(
                wall, FAST_FAIL_WALL_S,
                "refusal took %.1fs (cluster deadline: 30s)" % wall)

    def test_positive_impure_helpers_refuse_with_via(self):
        # Positive (+): impurity behind a pure entry refuses with a
        # via-attribution naming the top module (both lanes agree).
        with tempfile.TemporaryDirectory() as tmp:
            tid, files, cat = IMPURE_HELPERS
            out, wall, jar = self._probe(
                Path(tmp), "helpers", files, files[0], "run")
            first = self._first_line(out)
            self.assertTrue(first.startswith("REFUSED rc=3"),
                            first)
            self.assertIn("[%s]" % cat, first)
            self.assertIn("(via %s)" % files[0][:-3], first)
            self.assertIn("outExists=false", out)
            self.assertLess(wall, FAST_FAIL_WALL_S)

    def test_positive_pure_sources_pass_both_gates(self):
        # Positive (+): real pure cluster members pass the Java gate
        # and the Python tree gate identically -- no false refusal.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            for tid, files, _ in (PURE_SINGLE, PURE_MULTI):
                out, _, _ = self._probe(
                    Path(tmp), "pure-" + tid.replace(":", "-"),
                    files, files[0], "gate")
                self.assertEqual(self._first_line(out), "ADMIT",
                                 (tid, out))
                staged = Path(tmp) / ("pure-" + tid.replace(":", "-"))
                entry = staged / files[0]
                self.assertIsNone(gj.pureth_gate_tree(
                    str(entry), entry.read_text(encoding="utf-8"), []),
                    tid)

    def test_positive_gates_agree_on_corpus(self):
        # Positive (+): the Python tree gate and the Java gate return
        # the same verdict class on impure and pure corpus rows.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            for tid, files, cat in (IMPURE_ENTRY, IMPURE_HELPERS,
                                    PURE_SINGLE, PURE_MULTI):
                seg = "agree-" + tid.replace(":", "-").replace("/", "-")
                out, _, _ = self._probe(
                    Path(tmp), seg, files, files[0], "gate")
                java_refused = self._first_line(out).startswith("REFUSED")
                staged = Path(tmp) / seg
                entry = staged / files[0]
                py_refusal = gj.pureth_gate_tree(
                    str(entry), entry.read_text(encoding="utf-8"), [])
                self.assertEqual(py_refusal is not None, java_refused,
                                 (tid, out, py_refusal))
                if cat is not None:
                    self.assertIsNotNone(py_refusal, tid)
                    self.assertIn("[%s]" % cat, py_refusal, tid)
                    self.assertIn("[%s]" % cat,
                                  self._first_line(out), tid)

    def test_positive_opt_out_admits_both_lanes(self):
        # Positive (+): the differential fallback admits an impure
        # source on both lanes -- env on the Java lane, flag and env
        # on the Python lane.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tid, files, _ = IMPURE_ENTRY
            out, _, _ = self._probe(
                Path(tmp), "optout", files, files[0], "gate",
                env={"GHC_JVM_PURETH": "0"})
            self.assertEqual(self._first_line(out), "ADMIT", out)
            out, _, _ = self._probe(
                Path(tmp), "optout", files, files[0], "gate",
                "-fno-pureth")
            self.assertEqual(self._first_line(out), "ADMIT", out)
            staged = Path(tmp) / "optout"
            entry = staged / files[0]
            text = entry.read_text(encoding="utf-8")
            self.assertIsNotNone(
                gj.pureth_gate_source(gj.pureth_module_of(str(entry), text),
                                      text))
            self.assertEqual(gj.pureth_is_enabled("off", {})[0], False)
            self.assertEqual(
                gj.pureth_is_enabled(None, {"GHC_JVM_PURETH": "0"})[0],
                False)

    def test_negative_runio_still_refused(self):
        # Negative (-): the new default path refuses runIO with
        # attribution -- the refusal is fast-failed, never falsified
        # into a pass.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "runio"
            root.mkdir()
            (root / "RunIO.hs").write_text(
                "module RunIO where\n"
                "import Language.Haskell.TH\n"
                "x = $(runIO (return (LitE (IntegerL 1))))\n",
                encoding="utf-8")
            out, wall, jar = self._probe(
                Path(tmp), "runio", [], "RunIO.hs", "run")
            first = self._first_line(out)
            self.assertTrue(first.startswith("REFUSED rc=3"), first)
            self.assertIn("[CatRunIO]", first)
            self.assertIn("runIO", first)
            self.assertIn("outExists=false", out)
            self.assertLess(wall, FAST_FAIL_WALL_S)
            gj = _import_ghc_jvm()
            py = gj.pureth_gate_tree(
                str(root / "RunIO.hs"),
                (root / "RunIO.hs").read_text(encoding="utf-8"), [])
            self.assertIsNotNone(py)
            self.assertIn("[CatRunIO]", py)

    def test_negative_garbage_env_fails_closed(self):
        # Negative (-): an unrecognized GHC_JVM_PURETH value refuses
        # closed on the Java lane and errors on the Python lane --
        # never a silent default-on or default-off.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            tid, files, _ = IMPURE_ENTRY
            out, _, _ = self._probe(
                Path(tmp), "garbage", files, files[0], "run",
                env={"GHC_JVM_PURETH": "bogus"})
            first = self._first_line(out)
            self.assertTrue(first.startswith("REFUSED rc=3"), first)
            self.assertIn("GHC_JVM_PURETH", first)
            self.assertIn("outExists=false", out)
        _enabled, err = gj.pureth_is_enabled(None, {"GHC_JVM_PURETH": "bogus"})
        self.assertIsNotNone(err)

    def test_negative_unreadable_sibling_passes(self):
        # Negative (-): a missing sibling passes the Python walk --
        # the frontend owns the genuine missing-file diagnostic and
        # the gate must not mask it with a fabricated verdict.
        gj = _import_ghc_jvm()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "missing"
            root.mkdir()
            entry = root / "Top.hs"
            entry.write_text(
                "module Top where\nimport DoesNotExist\nx = 1\n",
                encoding="utf-8")
            self.assertIsNone(
                gj.pureth_gate_tree(str(entry),
                                    entry.read_text(encoding="utf-8"), []))


if __name__ == "__main__":
    unittest.main()
