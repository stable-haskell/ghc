# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for true-``-O2`` multimod remediation.

Ground truth: ``matrix:7b48a7069a:jvm-temurin:O2`` regressed exactly these
eight cells from ``PASS`` (``matrix:f57e700085:jvm-temurin:O2``) to
``FAIL:COMPILE`` / ``FAIL``::

    dependent/should_compile:T12088mm1..3 (multimod_compile)
    annotations/should_fail:annfail04..06 (multimod_compile_fail)
    cpranal/should_compile:Cpr001 (multimod_compile)
    dmdanal/should_compile:T8743 (multimod_compile, .hs-boot)

Diagnosis (test-name-free, verified against the stock oracle and the
built driver): all 291 ``PASS`` -> ``FAIL`` regressions between those two
``-O2`` runs are multimod tests. The matrix passes multimod tops bare
(``ghc --make Top``, upstream-faithful since the simplCore/pmcheck O2
triage), and the Python wrapper already resolves bare tops -- but the
Java driver's entry selection only recognised spellings ending in
``.hs``. A bare top that its own ``resolveSourceOperand`` probe resolves
died at usage (exit 2, ``need one existing .hs file``) before any
compilation, so every multimod JVM-lane compile failed: ``FAIL:COMPILE``
for ``should_compile`` runners and ``FAIL`` (never reaching the real
frontend rejection) for ``should_fail`` runners. The defect is
way-general; true ``-O2`` runs exposed it once tops travelled bare.

Fix: ``SourceDriver`` falls back to the first resolving spelling when no
``.hs`` spelling names a file (keeping the ``.hs`` preference, so every
historical diagnostic shape -- duplicate forwarding per ``GHC-29235``,
distinct-file and missing-file refusals -- is byte-identical) and anchors
the bare entry on the resolved file spelling, so downstream file-anchored
stages observe exactly the historical file-spelling behavior.

Coverage contract (INV-QUAL-007): regression (the exact previously-failing
bare-top ``-O2`` usage shape for all eight cells), positive (valid general,
boundary, and real-corpus inputs across the repaired path, including the
true-``-O2`` frontend acceptance of every cell), negative (corrupt,
out-of-range, and adversarial inputs fail closed deterministically -- never
a crash, never a silently swallowed duplicate).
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
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"

# True -O2 frontend flag set: the driver's default co-tuning at -O1/-O2
# (SourceDriver.FRONTEND_COTUNE_FLAGS) plus the -O2 cross-module unfolding
# and specialization passes (SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS).
TRUE_O2_FLAGS = ["-O2", "-fdicts-strict", "-fspec-constr",
                 "-flate-dmd-anal", "-funbox-small-strict-fields",
                 "-fexpose-all-unfoldings", "-fspecialise-aggressively"]


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, REPO / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")

with open(REPO / "docs/testing" / "testsuite-catalog.json") as _cat:
    CATALOG = {t["id"]: t for t in json.load(_cat)["tests"]}

# The eight regressed cells (all multimod).
SHOULD_COMPILE = [
    "dependent/should_compile:T12088mm1",
    "dependent/should_compile:T12088mm2",
    "dependent/should_compile:T12088mm3",
    "cpranal/should_compile:Cpr001",
    "dmdanal/should_compile:T8743",
]
SHOULD_FAIL = [
    "annotations/should_fail:annfail04",
    "annotations/should_fail:annfail05",
    "annotations/should_fail:annfail06",
]


def needs_jars(test):
    if shutil.which("java") is None:
        test.skipTest("java not on PATH")
    if not COMPILER_JAR.is_file():
        test.skipTest("built compiler jar missing (make compiler-build-fast)")


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_pinned(test):
    if not (PINNED / "testsuite" / "tests").is_dir():
        test.skipTest("pinned GHC source missing (GHC_PINNED_SRC)")


def suite_dir_of(tid):
    parts = tid.split(":")[0].split("/")
    return PINNED / "testsuite" / "tests" / "/".join(parts)


def stage_case(tid, dest):
    """Stage a catalog case the way the matrix does (siblings + mm + ef)."""
    t = CATALOG[tid]
    name, dest = t.get("n"), Path(dest)
    sd = suite_dir_of(tid)
    staged = []
    try:
        siblings = sorted(os.listdir(sd))
    except OSError:
        siblings = []
    for f in siblings:
        if f.startswith(name) and f != name and not f.endswith(".run"):
            src = sd / f
            if src.is_file():
                shutil.copy2(src, dest / f)
                staged.append(dest / f)
    for stem in [name, t.get("mm") or ""]:
        if not stem:
            continue
        cands = ([sd / stem] if stem.endswith((".hs", ".lhs"))
                 else [sd / (stem + e)
                       for e in (".hs", ".lhs", ".hs-boot")])
        for c in cands:
            if c.is_file() and (dest / c.name) not in staged:
                shutil.copy2(c, dest / c.name)
                staged.append(dest / c.name)
                break
    for extra in list(t.get("ef") or []):
        src = sd / extra
        if src.is_file() and (dest / src.name) not in staged:
            shutil.copy2(src, dest / src.name)
            staged.append(dest / src.name)
    return t, staged


def driver_usage(tmp, argv):
    """Run the Java driver with usage-layer determinism.

    ``GHC_JVM_HOME`` is unset so probes that pass entry selection stop at
    resource discovery (exit 1), while usage refusals stay exit 2. This
    pins entry selection without needing an install tree.
    """
    env = {k: v for k, v in os.environ.items()
           if k not in ("GHC_JVM_HOME", "JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS")}
    proc = subprocess.run(
        ["java", "-cp", str(COMPILER_JAR),
         "ghcjvm.compiler.SourceDriver", *argv],
        cwd=str(tmp), capture_output=True, text=True, timeout=180, env=env)
    return proc.returncode, proc.stdout, proc.stderr


class BareTopRegressionTest(unittest.TestCase):
    """Regression: bare multimod tops died at driver usage (exit 2).

    Repro: ``SourceDriver -c -O2 -v0 <Top>`` with ``Top.hs`` present in
    the invocation directory reported ``need one existing .hs file`` even
    though the driver's own probe resolves the top -- the entry loop only
    recognised ``.hs``-suffixed spellings. Every multimod JVM-lane compile
    (including all eight cells below at true ``-O2``) failed before any
    compilation ran.
    """

    def test_bare_tops_pass_usage_at_true_o2(self):
        needs_jars(self)
        needs_pinned(self)
        for tid in SHOULD_COMPILE + SHOULD_FAIL:
            with self.subTest(cell=tid), tempfile.TemporaryDirectory() as tmp:
                t, _staged = stage_case(tid, tmp)
                top = t.get("mm") or t.get("n")
                rc, _out, err = driver_usage(tmp, ["-c", "-O2", "-v0", top])
                self.assertNotEqual(
                    rc, 2, f"bare top {top!r} refused at usage: {err}")
                self.assertNotIn("need one existing .hs file", err)

    def test_bare_top_with_helper_present(self):
        # The exact T12088mm1 shape: helper staged beside the top, hc
        # flags verbatim, true -O2. The failure was never about the
        # helper -- it was the bare entry spelling alone.
        needs_jars(self)
        needs_pinned(self)
        with tempfile.TemporaryDirectory() as tmp:
            _t, staged = stage_case(
                "dependent/should_compile:T12088mm1", tmp)
            self.assertTrue(any(p.name == "T12088mm1_helper.hs"
                               for p in staged))
            rc, _out, err = driver_usage(
                tmp, ["-c", "-O2", "-v0", "T12088mm1"])
            self.assertNotEqual(rc, 2, err)
            self.assertNotIn("need one existing .hs file", err)


class TrueO2PositiveTest(unittest.TestCase):
    """Positive (+): valid inputs across the repaired path."""

    def test_file_and_bare_spellings_all_opt_levels(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "Top.hs").write_text("module Top where\n")
            for opt in ("-O0", "-O1", "-O2"):
                for spelling in ("Top.hs", "Top"):
                    with self.subTest(opt=opt, spelling=spelling):
                        rc, _out, err = driver_usage(
                            tmp, ["-c", opt, spelling])
                        self.assertNotEqual(rc, 2, err)
                        self.assertNotIn("need one existing .hs file", err)

    def test_matrix_keeps_hc_flags_for_compile_lane(self):
        # The matrix passes test flags (e.g. -v0) alongside the bare entry
        # on compile lanes; the driver (not the harness) judges them.
        entry = Path("Cpr001.hs")
        self.assertEqual(
            matrix.jvm_entry_unique(["-v0"], entry, [], False), ["-v0"])

    def test_hs_preferred_entry_with_bare_extra(self):
        # Historical shape (ghc A.hs A): the .hs spelling stays the entry
        # and the bare spelling rides for GHC's own duplicate report --
        # usage itself must pass so GHC (not the driver) judges.
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "A.hs").write_text("module A where\n")
            rc, _out, err = driver_usage(tmp, ["-c", "-O2", "A.hs", "A"])
            self.assertNotEqual(rc, 2, err)

    def test_frontend_true_o2_should_compile_corpus(self):
        # Real corpus: every should_compile cell is accepted by the pinned
        # frontend under the exact true -O2 flag set the driver emits.
        needs_frontend(self)
        needs_pinned(self)
        for tid in SHOULD_COMPILE:
            with self.subTest(cell=tid), tempfile.TemporaryDirectory() as tmp:
                t, _staged = stage_case(tid, tmp)
                top = t.get("mm") or t.get("n")
                (Path(tmp) / "jstg").mkdir(exist_ok=True)
                proc = subprocess.run(
                    [str(FRONTEND), "--jstg-out", "jstg", *TRUE_O2_FLAGS,
                     "-no-link", "-outputdir", "out", "-i.", top + ".hs"],
                    cwd=str(tmp), capture_output=True, text=True,
                    timeout=300)
                self.assertEqual(
                    proc.returncode, 0,
                    f"true-O2 frontend rejected {tid}: {proc.stderr}")
                self.assertTrue(
                    (Path(tmp) / "jstg" / (top + ".jstg.json")).is_file(),
                    f"no JSTG document for {top}")

    def test_frontend_true_o2_should_fail_corpus(self):
        # Real corpus: every should_fail cell is still correctly rejected
        # under true -O2 (the fix never weakens an oracle expectation).
        needs_frontend(self)
        needs_pinned(self)
        for tid in SHOULD_FAIL:
            with self.subTest(cell=tid), tempfile.TemporaryDirectory() as tmp:
                t, _staged = stage_case(tid, tmp)
                top = t.get("mm") or t.get("n")
                (Path(tmp) / "jstg").mkdir(exist_ok=True)
                proc = subprocess.run(
                    [str(FRONTEND), "--jstg-out", "jstg", *TRUE_O2_FLAGS,
                     "-no-link", "-outputdir", "out", "-i.", top + ".hs"],
                    cwd=str(tmp), capture_output=True, text=True,
                    timeout=300)
                self.assertNotEqual(
                    proc.returncode, 0, f"true-O2 wrongly accepted {tid}")
                self.assertIn(".hs:", proc.stderr)
                self.assertFalse(list((Path(tmp) / "jstg").glob("*.json"))
                                 if (Path(tmp) / "jstg").is_dir() else [],
                                 f"rejected {tid} still wrote JSTG")


class RefusalNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and out-of-contract inputs fail closed."""

    def test_missing_file_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            rc, _out, err = driver_usage(tmp, ["-c", "-O2", "Nope.hs"])
            self.assertEqual(rc, 2)
            self.assertIn("need one existing .hs file, got: Nope.hs", err)

    def test_bare_missing_top_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            rc, _out, err = driver_usage(tmp, ["-c", "-O2", "Nope"])
            self.assertEqual(rc, 2)
            self.assertIn("need one existing .hs file, got: Nope", err)

    def test_non_hs_file_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "Main.txt").write_text("hello\n")
            rc, _out, err = driver_usage(tmp, ["-c", "-O2", "Main.txt"])
            self.assertEqual(rc, 2)
            self.assertIn("need one existing .hs file", err)

    def test_distinct_files_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "A.hs").write_text("module A where\n")
            (Path(tmp) / "B.hs").write_text("module B where\n")
            rc, _out, err = driver_usage(
                tmp, ["-c", "-O2", "A.hs", "B.hs"])
            self.assertEqual(rc, 2)
            self.assertIn("only one source file is supported, got: B.hs",
                          err)

    def test_bare_top_with_distinct_file_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "A.hs").write_text("module A where\n")
            (Path(tmp) / "B.hs").write_text("module B where\n")
            rc, _out, err = driver_usage(tmp, ["-c", "-O2", "A", "B.hs"])
            self.assertEqual(rc, 2)
            self.assertIn("only one source file is supported", err)

    def test_nul_byte_fails_closed(self):
        # NUL bytes cannot travel through execve argv at all, so the
        # subprocess shape is untestable here; pin the shared contract at
        # the Python wrapper layer instead (the Java driver's
        # resolveSourceOperand likewise maps unresolvable spellings,
        # including NUL-bearing ones, to the missing-file refusal above).
        import importlib.util as _ilu
        spec = _ilu.spec_from_file_location(
            "ghc_jvm_nul", REPO / "scripts" / "ghc_jvm.py")
        gj = _ilu.module_from_spec(spec)
        spec.loader.exec_module(gj)
        with tempfile.TemporaryDirectory() as tmp:
            old = os.getcwd()
            try:
                os.chdir(tmp)
                (Path(tmp) / "A.hs").write_text("module A where\n")
                entry, extras, err = gj._select_source_spellings(
                    ["A.hs", "A\0x"])
                self.assertIsNone(entry)
                self.assertIn("need one existing .hs file", err)
            finally:
                os.chdir(old)

    def test_unknown_flag_with_bare_top_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "Top.hs").write_text("module Top where\n")
            rc, _out, err = driver_usage(
                tmp, ["-c", "-O2", "--frobnicate", "Top"])
            self.assertEqual(rc, 2)
            self.assertIn("unknown option: --frobnicate", err)


if __name__ == "__main__":
    unittest.main()
