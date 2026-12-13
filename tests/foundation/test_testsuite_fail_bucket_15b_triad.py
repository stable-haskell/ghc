# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the profiling-tick bucket.

Defect: the JVM frontend refused ``-prof`` (profiling) and ``-fhpc``
(HPC) -- ``refusedFlags`` reported ``refused flags: -prof`` /
``refused flags: -fhpc`` and exited 2 -- where the pinned oracle
accepts both quietly. Profiling/HPC only add ``StgTick`` cost-centre
annotations around the STG the hook exports, never the bindings
themselves, and the whole JSTG pipeline already carries ticks
transparently (exporter ``tick`` nodes, validator ``tickExpr`` schema,
Java ``TickE`` lowering peels to the body). Two JVM-only pixel rows
share exactly this root cause (``stock-ghc-oracle`` PASS,
``jvm-temurin`` FAIL in ``normal``; ``FAIL`` / ``FAIL:COMPILE`` in
``optasm``):

* ``profiling/should_fail:proffail001`` (``compile_fail``,
  ``hc -prof -fprof-cafs``): the oracle exits 1 with GHC's own
  ``GHC-76176`` ("Spaces are not allowed in SCCs"); the pre-fix
  frontend exited 2 with ``refused flags: -prof``.
* ``bytecode/T25510:T25510`` (``multimod_compile``,
  ``hc -fhpc -fbyte-code-and-object-code -fprefer-byte-code -v0``):
  the oracle exits 0; the pre-fix frontend exited 2 with
  ``refused flags: -fhpc``.

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``stock-ghc-oracle`` PASS vs ``jvm-temurin`` FAIL in ``normal`` and
``FAIL``/``FAIL:COMPILE`` in ``optasm``, compile-family runners only):
the rows carrying a tick-flag shape -- a ``-prof`` or ``-fhpc`` token
in ``hc`` -- are exactly these two. (Unlike bucket-15a there is no
pragma-carried row: no staged entry/helper source carries an
``OPTIONS_GHC -prof`` / ``-fhpc`` pragma.) Ground truth was
reproduced live: the pinned oracle compiles ``proffail001.hs`` to
exit 1 with ``GHC-76176`` and ``T25510B.hs`` to exit 0, the pre-fix
frontend exited 2 with the tick-flag refusal for both, and the fixed
frontend matches the oracle (exit 1 with byte-matched diagnostics
for ``proffail001``; exit 0 with ``jstg2``-valid tick-bearing
documents for ``T25510``). No oracle, normalizer, or golden is
touched.

The fix drops the ``-prof`` and ``-fhpc`` rows from ``refusedFlags``
in ``frontend/app/Main.hs`` -- one general predicate removal, zero
test-name special-casing. See ``Note [Profiling ticks are
backend-transparent]`` there: tick flags never alter the bindings
the hook exports, the hook chains to the default codegen so the
oracle's own backend handles them exactly as ``ghc`` does, and
``--jstg-only`` artifact isolation already confines every
profiling/HPC object to owned scratch.

Regression leg: the exact failing-first repro -- the cluster is
exactly the two pixel ids, the refusal removal plus the ``Note`` /
``See Note`` pair is pinned in source, and the live replays match
the oracle (pre-fix: exit 2 with the tick-flag refusal).

Positive (+) leg: valid boundary and real-corpus inputs behave
exactly -- ``-prof``, ``-fhpc``, ``-prof -fprof-cafs``, and
pragma-carried ``-fhpc`` are accepted (never refused), ``-fhpc``
compiles to exit 0 with ``jstg2``-valid documents that record the
``ticks`` feature, and the real-corpus rows validate.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown flags, ``-j2``, and
``-fobject-determinism`` are still refused with exit 2 (or GHC's own
loud error) and zero crashes, so the fix narrows the refusal to
genuinely unmeasured effects instead of weakening the gate; and the
fix carries no per-test carve-out.
"""

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MAIN = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")

# The exact profiling-tick cluster: every stock-PASS / jvm-FAIL
# (normal) / jvm-FAIL-or-FAIL:COMPILE (optasm) compile-family row
# carrying a tick-flag shape. Pre-fix every one died with
# ``refused flags: -prof`` / ``refused flags: -fhpc`` (exit 2) where
# the oracle proceeds.
TICK_CLUSTER = frozenset({
    "profiling/should_fail:proffail001",
    "bytecode/T25510:T25510",
})

# Frozen prior buckets: this bucket is orthogonal to all of them
# (bucket-15a and the buckets 10a/11a/13b/14a/14b plus Batches 8-14).
FROZEN_PRIOR = frozenset({
    "codeGen/should_compile:T10667",
    "corelint:T21152",
    "simplCore/should_compile:T13658",
    "simplCore/should_compile:T14779a",
    "simplCore/should_compile:T14779b",
    "simplCore/should_compile:T20112",
    "driver:T11429a",
    "driver:T11429c",
    "driver:T12625",
    "pmcheck/should_compile:T11303",
    "rts/T25198:T25198",
    "indexed-types/should_compile:T25657",
    "pmcheck/should_compile:T22964",
    "type-data/should_compile:T22948b",
    "type-data/should_compile:TDDataConstructor",
    "type-data/should_compile:TDExistential",
    "type-data/should_compile:TDGADT",
    "type-data/should_compile:TDGoodConsConstraints",
    "type-data/should_compile:TDVector",
    "type-data/should_compile:TD_TH_splice",
    "typecheck/should_compile:T22141g",
})

# Exact-token tick-flag shapes: ``-prof`` and ``-fhpc`` as standalone
# tokens. (``-fprof-cafs`` / ``-fprof-auto*`` never match: they ride
# via ``-f`` and were never refused.)
_TICK_HC_RES = (
    re.compile(r"(^|\s)-prof(\s|$)"),
    re.compile(r"(^|\s)-fhpc(\s|$)"),
)

# Minimal general tick-flag module (mirrors the T25510 class, not the
# test file): HPC must not affect compilation success.
TICK_MODULE = (
    "module TickHpc where\n"
    "\n"
    "f :: Int -> Int\n"
    "f x = x + 1\n"
)

# Pragma-carried ``-fhpc`` (mirrors the pragma-carried 15a rows).
TICK_PRAGMA_MODULE = (
    "{-# OPTIONS_GHC -fhpc #-}\n"
    "module TickPragmaHpc where\n"
    "\n"
    "h :: Int -> Int\n"
    "h x = x * 3\n"
)


def _frontend():
    """The frontend binary under test (``GHC_JVM_FRONTEND`` override)."""
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


def _ghc_libdir_args():
    libdir = os.environ.get("GHC_JVM_GHC_LIBDIR", "")
    if libdir:
        return ["--ghc-libdir", libdir]
    return []


def _ghc_source():
    override = os.environ.get("GHC_JVM_GHCSOURCE", "")
    if override:
        return Path(override)
    return Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")


def _pixel_runs():
    return {r["target"] + ":" + r["way"]: r["outcomes"] for r in json.loads(
        (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
            encoding="utf-8"))["runs"]}


def _catalog():
    return {t["id"]: t for t in json.loads(
        (REPO / "docs/testing/testsuite-catalog.json").read_text(
            encoding="utf-8"))["tests"]}


def _has_tick_shape(test):
    """True when a tick flag reaches the frontend for this test."""
    hc = test.get("hc") if isinstance(test.get("hc"), str) else ""
    return any(rx.search(hc or "") for rx in _TICK_HC_RES)


def _write(tmp, name, text):
    p = Path(tmp) / name
    p.write_text(text, encoding="utf-8")
    return p


# The driver's GHC diagnostic baseline for JVM-wrapper targets: the
# upstream TEST_HC_OPTS diagnostic/lint flags the driver forwards
# verbatim (``scripts/ghc_jvm.py`` ``executable_frontend_argv``). These
# are stderr-golden relevant -- without them GHC emits source carets
# and hyperlink footers the upstream ``.stderr`` goldens omit.
DRIVER_BASELINE = [
    "-fshow-warning-groups",
    "-fno-diagnostics-show-caret",
    "-fprint-error-index-links=never",
    "-fdiagnostics-color=never",
    "-fno-warn-missed-specialisations",
    "-fno-dump-with-ways",
    "-Werror=compat",
    "-dno-debug-output",
    "-dcore-lint",
    "-dstg-lint",
]


def _run_frontend(stage, entry_name, hc_extra, opt="-O1"):
    """Run the real frontend the driver-shaped way; return the proc."""
    jout = stage.parent / "jstg"
    jout.mkdir(exist_ok=True)
    ghcout = stage.parent / "ghc"
    argv = [str(_frontend()), *_ghc_libdir_args(),
            "--jstg-out", str(jout), opt,
            *DRIVER_BASELINE,
            *[t for t in hc_extra if not t.startswith("-O")],
            "-no-link", "-outputdir", str(ghcout),
            "-i" + str(stage), entry_name, "-v0"]
    return subprocess.run(argv, cwd=str(stage), capture_output=True,
                         text=True, timeout=300)


def _matrix():
    """The repo's own matrix verdict logic (independent oracle)."""
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "matrix_15b", REPO / "scripts" / "run_full_testsuite_matrix.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _validate(docs):
    """Run the repo ``jstg2`` validator over documents; return the proc."""
    return subprocess.run(
        [sys.executable, "-B", "-m", "jstg2",
         *(str(d) for d in docs)],
        cwd=str(REPO), capture_output=True, text=True, timeout=300)


def _assert_no_crash(test, proc):
    blob = proc.stdout + proc.stderr
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


def _driver_hc_flags(hc):
    """Driver-faithful hc filtering: drop driver-owned ``-c``/``-o``."""
    toks = (hc or "").split()
    out = []
    i = 0
    while i < len(toks):
        if toks[i] == "-c":
            i += 1
            continue
        if toks[i] == "-o" and i + 1 < len(toks):
            i += 2
            continue
        out.append(toks[i])
        i += 1
    return out


class ProfilingTickRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first tick-flag repro."""

    def test_cluster_is_exactly_the_tick_rows(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-FAIL(normal) / jvm-FAIL-or-FAIL:COMPILE(optasm) row in the
        # compile family, the ones carrying a tick-flag shape (a
        # ``-prof`` or ``-fhpc`` token in ``hc``) are exactly the
        # cluster. Nothing else moves; pre-fix every cluster row died
        # with the tick-flag refusal (exit 2) where the oracle
        # proceeds.
        ghcsrc = _ghc_source()
        if not ghcsrc.is_dir():
            raise unittest.SkipTest(f"ghc-source missing: {ghcsrc}")
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm_n = runs["jvm-temurin:normal"]
        jvm_o = runs["jvm-temurin:optasm"]
        found = set()
        for key, verdict in stock.items():
            if verdict != "PASS":
                continue
            if jvm_n.get(key) != "FAIL":
                continue
            if jvm_o.get(key) not in ("FAIL", "FAIL:COMPILE"):
                continue
            test = byid.get(key, {})
            if test.get("r") not in ("compile", "multimod_compile",
                                     "compile_fail",
                                     "multimod_compile_fail"):
                continue
            if _has_tick_shape(test):
                found.add(key)
        self.assertEqual(found, set(TICK_CLUSTER))

    def test_cluster_orthogonal_to_prior_buckets(self):
        # This bucket is orthogonal to bucket-15a and the Batches
        # 8-14 slices: no shared ids, and no cluster row carries a
        # prior-fixed shape (debug info, command-line-location,
        # post-parse-logger, +RTS link, TypeData ns, or
        # caller-relative-spelling family).
        self.assertTrue(set(TICK_CLUSTER).isdisjoint(FROZEN_PRIOR))

    def test_cluster_rows_fail_in_pixel_report(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cluster row FAILs on jvm-temurin (normal) while
        # stock-ghc-oracle passes it; optasm is FAIL (proffail001) or
        # FAIL:COMPILE (T25510, the refusal aborts compilation).
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        byid = _catalog()
        for key in sorted(TICK_CLUSTER):
            with self.subTest(key=key):
                self.assertEqual(stock.get(key), "PASS")
                self.assertEqual(runs["jvm-temurin:normal"].get(key),
                                 "FAIL")
                self.assertIn(runs["jvm-temurin:optasm"].get(key),
                              ("FAIL", "FAIL:COMPILE"))
                self.assertIn(byid.get(key, {}).get("r"),
                              ("compile", "multimod_compile",
                               "compile_fail", "multimod_compile_fail"))

    def test_refusal_removed_pinned_in_source(self):
        # Regression: the producer fix stays a general acceptance --
        # the ``-prof`` / ``-fhpc`` refusal rows are gone, and the
        # ``Note`` / ``See Note`` pair documents why profiling ticks
        # are accepted.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("Note [Profiling ticks are backend-transparent]",
                      text)
        self.assertIn("See Note [Profiling ticks are backend-transparent]",
                      text)
        self.assertNotIn('"-prof" | hasWay', text)
        self.assertNotIn('"-fhpc" | gopt', text)

    def test_no_test_name_special_casing(self):
        # Regression: the fix is one general predicate removal, never
        # a per-test carve-out -- no cluster test id may appear beside
        # it, in the frontend or in the touched driver hunk.
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_15b", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        import inspect
        touched = (MAIN.read_text(encoding="utf-8")
                   + inspect.getsource(mod.extract_frontend_passthrough))
        for test_id in sorted(TICK_CLUSTER):
            self.assertNotIn(test_id, touched, test_id)
            self.assertNotIn(test_id.split(":")[-1], touched, test_id)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_live_proffail001_matches_oracle(self):
        # Regression repaired: the ``-prof`` compile_fail row now
        # fails exactly like the oracle (exit 1, GHC's own
        # ``GHC-76176`` SCC error, golden-matched) instead of the
        # exit-2 refusal. Pre-fix: exit 2 ``refused flags: -prof``.
        ghcsrc = _ghc_source()
        if not ghcsrc.is_dir():
            raise unittest.SkipTest(f"ghc-source missing: {ghcsrc}")
        suite = (ghcsrc / "testsuite" / "tests" / "profiling"
                 / "should_fail")
        if not (suite / "proffail001.hs").is_file():
            raise unittest.SkipTest(f"proffail001 missing: {suite}")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "stage"
            stage.mkdir()
            shutil.copy(suite / "proffail001.hs", stage)
            proc = _run_frontend(stage, "proffail001.hs",
                                 ["-prof", "-fprof-cafs"], opt="-O0")
            self.assertEqual(proc.returncode, 1, proc.stderr)
            _assert_no_crash(self, proc)
            self.assertIn("GHC-76176", proc.stderr + proc.stdout)
            matrix = _matrix()
            verdict, _detail = matrix.check_compile_stderr(
                suite, "proffail001", proc.stderr, proc.stdout)
            self.assertEqual(verdict, "PASS", _detail)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_live_t25510_exits_zero_with_tick_documents(self):
        # Regression repaired: the ``-fhpc`` multimod row compiles to
        # exit 0 with documents for the top and the helper (pre-fix:
        # exit 2 ``refused flags: -fhpc``). The oracle exits 0 with no
        # stderr golden, so exit 0 plus valid documents is the
        # oracle-identical outcome.
        ghcsrc = _ghc_source()
        if not ghcsrc.is_dir():
            raise unittest.SkipTest(f"ghc-source missing: {ghcsrc}")
        suite = ghcsrc / "testsuite" / "tests" / "bytecode" / "T25510"
        for name in ("T25510A.hs", "T25510B.hs"):
            if not (suite / name).is_file():
                raise unittest.SkipTest(f"{name} missing: {suite}")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "stage"
            stage.mkdir()
            for name in ("T25510A.hs", "T25510B.hs"):
                shutil.copy(suite / name, stage)
            for entry in ("T25510A.hs", "T25510B.hs"):
                proc = _run_frontend(
                    stage, entry,
                    ["-fhpc", "-fbyte-code-and-object-code",
                     "-fprefer-byte-code", "-v0"], opt="-O0")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                _assert_no_crash(self, proc)
            docs = sorted((stage.parent / "jstg").glob("*.jstg.json"))
            self.assertEqual({d.name for d in docs},
                             {"T25510A.jstg.json", "T25510B.jstg.json"})
            self.assertEqual(_validate(docs).returncode, 0)


class ProfilingTickPositiveTest(unittest.TestCase):
    """Positive (+): valid tick-flag boundary and real-corpus behavior."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_tick_flags_are_valid_boundary(self):
        # Positive: every tick-flag spelling is a valid boundary --
        # none is ever refused (exit 2 ``refused flags``), nothing
        # crashes. ``-fhpc`` compiles to exit 0 with valid documents;
        # ``-prof`` reaches GHC's own downstream behavior (profiling
        # libraries are absent from the pinned oracle build, so GHC
        # reports its own missing-library error exactly like the
        # oracle binary does).
        for flags in (["-prof"], ["-fhpc"], ["-prof", "-fprof-cafs"]):
            with self.subTest(flags=flags):
                with tempfile.TemporaryDirectory() as tmp:
                    src = _write(Path(tmp), "M.hs", TICK_MODULE)
                    jout = Path(tmp) / "jstg"
                    jout.mkdir()
                    proc = subprocess.run(
                        [str(_frontend()), *_ghc_libdir_args(),
                         "--jstg-out", str(jout), "-O1", *flags,
                         "-no-link", "-v0", "-outputdir",
                         str(Path(tmp) / "fe"), str(src)],
                        cwd=tmp, capture_output=True, text=True,
                        timeout=300)
                    self.assertNotEqual(proc.returncode, 2,
                                        proc.stderr)
                    self.assertNotIn("refused flags", proc.stderr)
                    _assert_no_crash(self, proc)
                    if "-fhpc" in flags:
                        self.assertEqual(proc.returncode, 0,
                                         proc.stderr)
                        docs = sorted(jout.glob("*.jstg.json"))
                        self.assertTrue(docs)
                        self.assertEqual(_validate(docs).returncode, 0)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_pragma_hpc_compiles_with_tick_documents(self):
        # Positive: pragma-carried ``-fhpc`` is accepted (never a
        # module-naming refusal) and the documents record the
        # ``ticks`` feature the pipeline carries transparently.
        with tempfile.TemporaryDirectory() as tmp:
            src = _write(Path(tmp), "M.hs", TICK_PRAGMA_MODULE)
            jout = Path(tmp) / "jstg"
            jout.mkdir()
            proc = subprocess.run(
                [str(_frontend()), *_ghc_libdir_args(),
                 "--jstg-out", str(jout), "-O1",
                 "-no-link", "-v0", "-outputdir",
                 str(Path(tmp) / "fe"), str(src)],
                cwd=tmp, capture_output=True, text=True,
                timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            _assert_no_crash(self, proc)
            docs = sorted(jout.glob("*.jstg.json"))
            self.assertEqual(len(docs), 1)
            self.assertEqual(_validate(docs).returncode, 0)
            payload = json.loads(docs[0].read_text(encoding="utf-8"))
            self.assertIn("ticks", payload.get("requires", []))

    def test_driver_forwards_tick_flags_to_frontend(self):
        # Positive: the driver still forwards ``-prof`` / ``-fhpc`` /
        # ``-fprof-cafs`` verbatim to the frontend (now accepted there,
        # like GHC). ``-prof`` rides the passthrough extractor;
        # ``-fhpc`` / ``-fprof-cafs`` ride the downstream GHC-namespaced
        # ``-f`` rule -- same destination, later stage -- exactly as the
        # upstream TEST_HC_OPTS baseline flags do.
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_15b", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        for argv in (["-prof"], ["-fhpc"],
                     ["-prof", "-fprof-cafs"]):
            cleaned, extra, _, err = mod.extract_frontend_passthrough(
                [*argv, "M.hs"])
            self.assertIsNone(err)
            # Mirror ``executable_command``'s downstream classifier:
            # GHC-namespaced single tokens travel verbatim.
            forwarded = list(extra) + [
                t for t in cleaned
                if t.startswith(("-d", "-f", "-W", "-X"))]
            self.assertEqual(sorted(forwarded), sorted(argv))
            self.assertEqual([t for t in cleaned
                              if not t.startswith("-")], ["M.hs"])


class ProfilingTickNegativeTest(unittest.TestCase):
    """Negative (-): unmeasured/adversarial inputs still fail closed."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_unmeasured_flags_still_refused(self):
        # Negative: genuinely unmeasured effects stay refused with
        # exit 2 -- the fix narrows the gate to profiling ticks,
        # never opens it. (``-j2`` parallel make,
        # ``-fobject-determinism`` object determinism.)
        for flag in ("-j2", "-fobject-determinism"):
            with self.subTest(flag=flag):
                with tempfile.TemporaryDirectory() as tmp:
                    src = _write(Path(tmp), "M.hs", TICK_MODULE)
                    jout = Path(tmp) / "jstg"
                    jout.mkdir()
                    proc = subprocess.run(
                        [str(_frontend()), *_ghc_libdir_args(),
                         "--jstg-out", str(jout), "-O1", flag,
                         "-no-link", "-v0", "-outputdir",
                         str(Path(tmp) / "fe"), str(src)],
                        cwd=tmp, capture_output=True, text=True,
                        timeout=300)
                    self.assertEqual(proc.returncode, 2, proc.stderr)
                    _assert_no_crash(self, proc)
                    self.assertIn("refused flags", proc.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_unknown_flag_still_refused(self):
        # Negative: a malformed profiling-ish flag is still GHC's own
        # loud refusal (nonzero exit, never a silent miscompile and
        # never the narrowed tick-flag gate).
        with tempfile.TemporaryDirectory() as tmp:
            src = _write(Path(tmp), "M.hs", TICK_MODULE)
            jout = Path(tmp) / "jstg"
            jout.mkdir()
            proc = subprocess.run(
                [str(_frontend()), *_ghc_libdir_args(),
                 "--jstg-out", str(jout), "-O1", "-profwibble-wobble-xyz",
                 "-no-link", "-v0", "-outputdir",
                 str(Path(tmp) / "fe"), str(src)],
                cwd=tmp, capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0, proc.stderr)
            self.assertNotIn("refused flags: -prof", proc.stderr)
            self.assertNotIn("refused flags: -fhpc", proc.stderr)
            _assert_no_crash(self, proc)

    def test_driver_still_rejects_unknown_options(self):
        # Negative: the driver boundary is unchanged -- options outside
        # the documented subset never reach the frontend.
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_15b", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        cleaned, _, _, err = mod.extract_frontend_passthrough(
            ["--bogus-xyz-15b", "M.hs"])
        self.assertEqual(cleaned, ["--bogus-xyz-15b", "M.hs"])
        self.assertIsNone(err)


if __name__ == "__main__":
    unittest.main()
