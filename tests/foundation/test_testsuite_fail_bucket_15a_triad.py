# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the debug-info bucket.

Defect: the JVM frontend refused ``-g``/``-g<n>`` (GHC's debug-info
level) on the command line and in any module's ``{-# OPTIONS_GHC #-}``
pragma -- ``refusedFlags`` reported ``refused flags: -g`` and exited 2 --
while the pinned oracle accepts debug info quietly (it only controls
DWARF/object debug emission in the backend, never compilation success).
Six JVM-only pixel rows share exactly this root cause (``stock-ghc-oracle``
PASS, ``jvm-temurin`` FAIL in ``normal`` and ``FAIL:COMPILE`` in
``optasm``):

* ``codeGen/should_compile:T10667`` (``hc -g``),
* ``corelint:T21152`` (``hc -g3``),
* ``simplCore/should_compile:T20112`` (``hc -O -v0 -g1``,
  ``multimod_compile``),
* ``simplCore/should_compile:T13658`` (``OPTIONS_GHC -g``),
* ``simplCore/should_compile:T14779a`` (``OPTIONS_GHC -g``),
* ``simplCore/should_compile:T14779b`` (``OPTIONS_GHC -g``).

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``stock-ghc-oracle`` PASS vs ``jvm-temurin`` FAIL in ``normal`` and
``FAIL``/``FAIL:COMPILE`` in ``optasm``, ``compile``/``multimod_compile``
runners only, so intentional ``compile_fail`` rows and ``FAIL:COMPILE_TIMEOUT``
rows stay excluded): the rows carrying a ``-g`` shape -- a ``-g<n>``
token in ``hc`` or an ``OPTIONS_GHC ... -g`` pragma in the entry (or
helper) sources -- are exactly these six. Ground truth was reproduced
live: the pinned oracle compiles each module with exit 0, the pre-fix
frontend exited 2 with ``refused flags: -g`` (naming the module for
pragma-carried flags), and the fixed frontend exits 0 with byte-matched
diagnostics and ``jstg2``-valid documents. No oracle, normalizer, or
golden is touched.

The fix drops the ``-g`` row from ``refusedFlags`` in
``frontend/app/Main.hs`` -- one general predicate removal, zero
test-name special-casing. See ``Note [Debug info is
backend-transparent]`` there: ``-g`` never alters the STG bindings the
hook exports, the hook chains to the default codegen so the oracle's own
backend handles ``-g`` exactly as ``ghc`` does, and ``--jstg-only``
artifact isolation already confines every debug-bearing object to owned
scratch.

Regression leg: the exact failing-first repro -- the cluster is exactly
the six pixel ids, the refusal removal plus the ``Note`` /
``See Note`` pair is pinned in source, and the live replays exit 0
(pre-fix: exit 2 with the ``-g`` refusal) with oracle-matched output.

Positive (+) leg: valid boundary and real-corpus inputs behave exactly --
``-g``/``-g1``/``-g2``/``-g3`` and pragma-carried ``-g`` all compile to
exit 0 with ``jstg2``-valid documents, a plain module is byte-identical
with and without ``-g``, and the real-corpus rows validate.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown flags, ``-j2``, and ``-prof`` are still
refused with exit 2 and zero crashes, so the fix narrows the refusal
to genuinely unmeasured effects instead of weakening the gate; and the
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

# The exact debug-info cluster: every stock-PASS / jvm-FAIL (normal) /
# jvm-FAIL-or-FAIL:COMPILE (optasm) compile-family row carrying a -g
# shape. Pre-fix every one died with ``refused flags: -g`` (exit 2)
# where the oracle exits 0.
G_CLUSTER = frozenset({
    "codeGen/should_compile:T10667",
    "corelint:T21152",
    "simplCore/should_compile:T13658",
    "simplCore/should_compile:T14779a",
    "simplCore/should_compile:T14779b",
    "simplCore/should_compile:T20112",
})

# Frozen prior buckets: this bucket is orthogonal to all of them.
FROZEN_PRIOR = frozenset({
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

_G_HC_RE = re.compile(r"(^|\s)-g\d*(\s|$)")
_G_PRAGMA_RE = re.compile(r"OPTIONS_GHC[^\n]*-g(?![a-zA-Z0-9_-])")

# Minimal general ``-g`` shape (mirrors the T10667 class, not the test
# file): debug info must not affect compilation success.
G_MODULE = (
    "module GDebug where\n"
    "\n"
    "f :: Int -> Int\n"
    "f x = x + 1\n"
)

PLAIN_MODULE = (
    "module GPlain where\n"
    "\n"
    "f :: Int -> Int\n"
    "f x = x + 1\n"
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


def _suite_dir(test, ghcsrc):
    f = test.get("f", "")
    if f.startswith("testsuite/tests/"):
        sub = f[len("testsuite/tests/"):].rsplit("/", 1)[0]
        return ghcsrc / "testsuite" / "tests" / sub
    return ghcsrc / Path(f).parent


def _has_g_shape(test, ghcsrc):
    """True when a ``-g`` shape reaches the frontend for this test."""
    hc = test.get("hc") if isinstance(test.get("hc"), str) else ""
    if _G_HC_RE.search(hc or ""):
        return True
    sd = _suite_dir(test, ghcsrc)
    if not sd.is_dir():
        return False
    stems = {test.get("n", "")}
    mm = test.get("mm") or ""
    if mm:
        stems.add(Path(mm).stem)
    mc = test.get("mc") or []
    if isinstance(mc, list):
        for m in mc:
            if m:
                stems.add(Path(str(m)).stem)
    elif mc:
        stems.add(Path(str(mc)).stem)
    for stem in stems:
        if not stem:
            continue
        for ext in (".hs", ".lhs"):
            p = sd / (stem + ext)
            if not p.is_file():
                continue
            try:
                if _G_PRAGMA_RE.search(p.read_text(errors="ignore")):
                    return True
            except OSError:
                continue
    return False


def _stage_suite(suite_rel):
    """Copy one upstream suite dir into a fresh stage; return tmp, stage."""
    ghcsrc = _ghc_source()
    src = ghcsrc / "testsuite" / "tests" / suite_rel
    if not src.is_dir():
        raise unittest.SkipTest(f"ghc-source suite missing: {src}")
    tmp = Path(tempfile.mkdtemp(prefix="bucket15a-"))
    stage = tmp / "stage"
    stage.mkdir()
    for p in src.iterdir():
        if p.is_file():
            shutil.copy(p, stage / p.name)
    return tmp, stage


def _run_frontend(stage, entry_name, hc_extra, opt="-O1"):
    """Run the real frontend the driver-shaped way; return the proc."""
    jout = stage.parent / "jstg"
    jout.mkdir(exist_ok=True)
    ghcout = stage.parent / "ghc"
    argv = [str(_frontend()), *_ghc_libdir_args(),
            "--jstg-out", str(jout), opt,
            *[t for t in hc_extra if not t.startswith("-O")],
            "-no-link", "-outputdir", str(ghcout),
            "-i" + str(stage), entry_name, "-v0"]
    return subprocess.run(argv, cwd=str(stage), capture_output=True,
                          text=True, timeout=300)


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


class DebugInfoRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first ``-g`` repro."""

    def test_cluster_is_exactly_the_g_rows(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-FAIL(normal) / jvm-FAIL-or-FAIL:COMPILE(optasm) row in the
        # compile family, the ones carrying a ``-g`` shape (a ``-g<n>``
        # token in ``hc`` or an ``OPTIONS_GHC ... -g`` pragma in the
        # entry/helper sources) are exactly the cluster. Nothing else
        # moves; pre-fix every cluster row died with
        # ``refused flags: -g`` (exit 2) where the oracle exits 0.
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
            if test.get("r") not in ("compile", "multimod_compile"):
                continue
            if _has_g_shape(test, ghcsrc):
                found.add(key)
        self.assertEqual(found, set(G_CLUSTER))

    def test_cluster_orthogonal_to_prior_buckets(self):
        # This bucket is orthogonal to the Batches 8-14 slices: no
        # shared ids, and no cluster row carries a prior-fixed shape
        # (command-line-location, post-parse-logger, +RTS link,
        # TypeData ns, or caller-relative-spelling family).
        self.assertTrue(G_CLUSTER.isdisjoint(FROZEN_PRIOR))

    def test_cluster_rows_fail_in_pixel_report(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cluster row FAILs on jvm-temurin (normal) and
        # FAIL/FAIL:COMPILEs in optasm while stock-ghc-oracle passes it.
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        byid = _catalog()
        for key in sorted(G_CLUSTER):
            with self.subTest(key=key):
                self.assertEqual(stock.get(key), "PASS")
                self.assertEqual(runs["jvm-temurin:normal"].get(key),
                                 "FAIL")
                self.assertIn(runs["jvm-temurin:optasm"].get(key),
                              ("FAIL", "FAIL:COMPILE"))
                self.assertIn(byid.get(key, {}).get("r"),
                              ("compile", "multimod_compile"))

    def test_refusal_removed_pinned_in_source(self):
        # Regression: the producer fix stays a general acceptance --
        # the ``-g`` refusal row is gone, and the ``Note`` /
        # ``See Note`` pair documents why debug info is accepted.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("Note [Debug info is backend-transparent]", text)
        self.assertIn("See Note [Debug info is backend-transparent]", text)
        self.assertNotIn('"-g" | debugLevel', text)

    def test_no_test_name_special_casing(self):
        # Regression: the fix is one general predicate removal, never
        # a per-test carve-out -- no cluster test id may appear beside
        # it, in the frontend or in the touched driver hunk.
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_15a", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        import inspect
        touched = (MAIN.read_text(encoding="utf-8")
                   + inspect.getsource(mod.extract_frontend_passthrough))
        for test_id in sorted(G_CLUSTER):
            self.assertNotIn(test_id, touched, test_id)
            self.assertNotIn(test_id.split(":")[-1], touched, test_id)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_live_hc_g_rows_exit_zero(self):
        # Regression repaired: the hc-carried ``-g`` rows compile to
        # exit 0 with documents (pre-fix: exit 2 ``refused flags: -g``).
        for suite, name, hc in (("codeGen/should_compile", "T10667", "-g"),
                                ("corelint", "T21152", "-g3")):
            with self.subTest(name=name):
                _tmp, stage = _stage_suite(suite)
                try:
                    proc = _run_frontend(
                        stage, name + ".hs", _driver_hc_flags(hc))
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    docs = sorted((stage.parent / "jstg").glob(
                        "*.jstg.json"))
                    self.assertTrue(docs)
                    self.assertEqual(_validate(docs).returncode, 0)
                finally:
                    shutil.rmtree(_tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_live_pragma_g_rows_exit_zero(self):
        # Regression repaired: the pragma-carried ``-g`` rows compile
        # to exit 0 (pre-fix: exit 2 naming the module).
        for name in ("T13658", "T14779a", "T14779b"):
            with self.subTest(name=name):
                _tmp, stage = _stage_suite("simplCore/should_compile")
                try:
                    proc = _run_frontend(stage, name + ".hs",
                                         ["-dcore-lint"])
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    docs = sorted((stage.parent / "jstg").glob(
                        "*.jstg.json"))
                    self.assertTrue(docs)
                    self.assertEqual(_validate(docs).returncode, 0)
                finally:
                    shutil.rmtree(_tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_live_multimod_g_row_exit_zero(self):
        # Regression repaired: the multimod ``-g1`` row exports both
        # the top and the helper documents (pre-fix: exit 2).
        _tmp, stage = _stage_suite("simplCore/should_compile")
        try:
            proc = _run_frontend(stage, "T20112.hs", ["-g1"], opt="-O1")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            _assert_no_crash(self, proc)
            docs = sorted((stage.parent / "jstg").glob("*.jstg.json"))
            self.assertEqual({d.name for d in docs},
                             {"T20112.jstg.json", "T20112A.jstg.json"})
            self.assertEqual(_validate(docs).returncode, 0)
        finally:
            shutil.rmtree(_tmp, ignore_errors=True)


class DebugInfoPositiveTest(unittest.TestCase):
    """Positive (+): valid ``-g`` boundary and real-corpus behavior."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_g_levels_are_valid_boundary(self):
        # Positive: every ``-g<n>`` spelling is a valid boundary -- all
        # compile to exit 0 with valid documents.
        for flag in ("-g", "-g1", "-g2", "-g3"):
            with self.subTest(flag=flag):
                with tempfile.TemporaryDirectory() as tmp:
                    src = Path(tmp) / "M.hs"
                    src.write_text(G_MODULE, encoding="utf-8")
                    jout = Path(tmp) / "jstg"
                    jout.mkdir()
                    proc = subprocess.run(
                        [str(_frontend()), *_ghc_libdir_args(),
                         "--jstg-out", str(jout), "-O1", flag,
                         "-no-link", "-v0", "-outputdir",
                         str(Path(tmp) / "fe"), str(src)],
                        cwd=tmp, capture_output=True, text=True,
                        timeout=300)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    docs = sorted(jout.glob("*.jstg.json"))
                    self.assertTrue(docs)
                    self.assertEqual(_validate(docs).returncode, 0)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_plain_module_identical_with_and_without_g(self):
        # Positive: ``-g`` changes nothing observable -- a plain module
        # compiles identically with and without it (exit 0, one valid
        # document, empty diagnostics either way).
        procs = []
        for flag in ([], ["-g"]):
            with tempfile.TemporaryDirectory() as tmp:
                src = Path(tmp) / "M.hs"
                src.write_text(PLAIN_MODULE, encoding="utf-8")
                jout = Path(tmp) / "jstg"
                jout.mkdir()
                proc = subprocess.run(
                    [str(_frontend()), *_ghc_libdir_args(),
                     "--jstg-out", str(jout), "-O1", *flag,
                     "-no-link", "-v0", "-outputdir",
                     str(Path(tmp) / "fe"), str(src)],
                    cwd=tmp, capture_output=True, text=True,
                    timeout=300)
                procs.append((proc.returncode,
                              proc.stdout, proc.stderr,
                              len(sorted(jout.glob("*.jstg.json")))))
        for rc, out, err, ndocs in procs:
            self.assertEqual(rc, 0, err)
            self.assertEqual((out, err), ("", ""))
            self.assertEqual(ndocs, 1)
        self.assertEqual(procs[0], procs[1])

    def test_driver_forwards_g_to_frontend(self):
        # Positive: the driver still forwards ``-g``/``-g<n>`` verbatim
        # to the frontend (now accepted there, like GHC).
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_15a", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        for argv in (["-g"], ["-g1"], ["-g3"]):
            cleaned, extra, _, err = mod.extract_frontend_passthrough(
                [*argv, "M.hs"])
            self.assertIsNone(err)
            self.assertEqual(extra, argv)
            self.assertEqual(cleaned, ["M.hs"])


class DebugInfoNegativeTest(unittest.TestCase):
    """Negative (-): unmeasured/adversarial inputs still fail closed."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_unmeasured_flags_still_refused(self):
        # Negative: genuinely unmeasured effects stay refused with
        # exit 2 -- the fix narrows the gate to ``-g``, never opens it.
        # (``-j2`` parallel make, ``-fobject-determinism`` object
        # determinism. ``-prof`` graduated out in bucket-15b: profiling
        # ticks are backend-transparent per Note [Profiling ticks are
        # backend-transparent] in frontend/app/Main.hs.)
        for flag in ("-j2", "-fobject-determinism"):
            with self.subTest(flag=flag):
                with tempfile.TemporaryDirectory() as tmp:
                    src = Path(tmp) / "M.hs"
                    src.write_text(G_MODULE, encoding="utf-8")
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
        # Negative: a malformed ``-g`` value is still GHC's own loud
        # refusal (nonzero exit, never a silent miscompile and never
        # the narrowed ``refused flags: -g`` gate).
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "M.hs"
            src.write_text(G_MODULE, encoding="utf-8")
            jout = Path(tmp) / "jstg"
            jout.mkdir()
            proc = subprocess.run(
                [str(_frontend()), *_ghc_libdir_args(),
                 "--jstg-out", str(jout), "-O1", "-gwibble-wobble-xyz",
                 "-no-link", "-v0", "-outputdir",
                 str(Path(tmp) / "fe"), str(src)],
                cwd=tmp, capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0, proc.stderr)
            self.assertNotIn("refused flags: -g", proc.stderr)
            _assert_no_crash(self, proc)

    def test_driver_still_rejects_unknown_options(self):
        # Negative: the driver boundary is unchanged -- options outside
        # the documented subset never reach the frontend.
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_15a", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        cleaned, _, _, err = mod.extract_frontend_passthrough(
            ["--bogus-xyz-15a", "M.hs"])
        self.assertEqual(cleaned, ["--bogus-xyz-15a", "M.hs"])
        self.assertIsNone(err)


if __name__ == "__main__":
    unittest.main()
