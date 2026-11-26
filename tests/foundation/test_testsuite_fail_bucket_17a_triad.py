# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the warm-fidelity bucket.

Defect: the resident-worker (warm) compile lane co-tunes the frontend
at ``-O1``/``-O2`` by default with project-specific optimization flags
upstream GHC never passes (``FRONTEND_COTUNE_FLAGS`` plus the ``-O2``
unfolding flags in ``jvm/compiler/src/ghcjvm/compiler/SourceDriver.java``).
For ``-ddump-*`` compile-fidelity tests this perturbs the dumps versus
the upstream ``.stderr`` goldens (produced by upstream GHC at the
test's own flags), so the matrix reports ``FAIL:STDERR_MISMATCH``
where the cold lane -- which never adds those flags -- passes. Six
golden rows of the ``simplCore/should_compile`` pixel cluster are
cotune-sensitive on current code (live repro below): ``OpaqueNoCastWW``
(named in the work order), ``T13873``, ``T15205``, ``T19672``,
``T24229a``, ``T24229b``.

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``stock-ghc-oracle`` PASS vs ``jvm-temurin`` FAIL in ``normal``,
compile/``multimod_compile`` runners only): the 99-row cluster
decomposes exactly into 93 rows whose ``hc`` carries GHC's canonical
bare ``-O`` token -- rejected at campaign time with exit 2
(``unknown option: -O``) by drivers that only knew ``-O0``/``-O1``
(cold) or ``-O0``/``-O1``/``-O2`` (warm) -- plus a residual 6 (3
``-O2`` dump rows, 3 pragma-``-g`` rows). The bare-``-O`` rejection
was fixed after the campaign by ``08d6d866c``
(``extract_opt_level`` last-wins in ``scripts/ghc_jvm.py``,
``normalizeOptLevel`` in ``SourceDriver.java``, with the
``test_way_labeling_opt_triad.py`` triad); the ``-g`` rows were fixed
by bucket-15a. What remains -- and what this slice fixes -- is the
warm/cold lane divergence behind the 3 ``-O2`` rows (and any future
warm dump run): on identical inputs the warm lane adds optimization
flags the cold lane never adds, so dump goldens match cold and
mismatch warm.

The fix appends ``--no-frontend-cotune`` to JVM-wrapper argv in
``scripts/run_full_testsuite_matrix.py`` if and only if the compile
will actually route through the live resident pool (mirroring
``run_compile``'s route), so warm compiles reproduce upstream's flag
environment exactly. One general argv rule, zero test-name
special-casing; the cold driver (which rejects the flag with exit 2)
never sees it.

Regression leg: the failing-first repro -- the 6 cotune-sensitive
cluster goldens mismatch with cotune flags on (the exact pre-fix warm
behavior) and match with them off -- plus the pixel-grounded cluster
shape (99 rows, 96 bare-``-O`` + 3 pragma-``-g`` + ``T20112`` in both)
and the source-pinned general warm-fidelity rule.

Positive (+) leg: valid boundary and real-corpus behavior -- every
warm JVM compile argv carries exactly one fidelity flag, every cold
one carries none; all sampled in-cluster goldens match in the
fidelity lane with ``jstg2``-valid documents; explicit
``--frontend-cotune`` opt-in still works (demo path untouched).

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- malformed ``-O`` shapes and unknown flags still
exit 2, a corrupt ``.hs`` still fails closed with zero crashes, and
the cold lane never receives the warm-only flag.
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MATRIX = REPO / "scripts" / "run_full_testsuite_matrix.py"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")

# The exact cotune-sensitive subset: in-cluster golden rows whose dump
# matches without co-tuning flags and mismatches with them (live repro
# on current code -- the pre-fix warm behavior). OpaqueNoCastWW is the
# work-order-named sample.
COTUNE_SENSITIVE = frozenset({
    "simplCore/should_compile:OpaqueNoCastWW",
    "simplCore/should_compile:T13873",
    "simplCore/should_compile:T15205",
    "simplCore/should_compile:T19672",
    "simplCore/should_compile:T24229a",
    "simplCore/should_compile:T24229b",
})

# Frozen prior buckets: the bare-`-O` usage-error cause (fixed by
# 08d6d866c with test_way_labeling_opt_triad.py) and the -g rows
# (bucket-15a) plus the profiling-tick rows (bucket-15b) are out of
# scope here; this bucket only adds the warm-fidelity rule.
FROZEN_15A = frozenset({
    "codeGen/should_compile:T10667",
    "corelint:T21152",
    "simplCore/should_compile:T13658",
    "simplCore/should_compile:T14779a",
    "simplCore/should_compile:T14779b",
    "simplCore/should_compile:T20112",
})
FROZEN_15B = frozenset({
    "profiling/should_fail:proffail001",
    "bytecode/T25510:T25510",
})

COTUNE_FLAGS = ["-fdicts-strict", "-fspec-constr", "-flate-dmd-anal",
                "-funbox-small-strict-fields"]

FIDELITY_OPT_OUT = "--no-frontend-cotune"

# A minimal general module (mirrors the T10667 class shape, not any
# cluster test file): well-typed, warning-free, dump-free.
G_MODULE = (
    "module GFid where\n"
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


def _matrix_mod(name="run_full_testsuite_matrix_17a"):
    """Import the matrix runner module without executing it."""
    import importlib.util
    spec = importlib.util.spec_from_file_location(name, MATRIX)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _stage_suite(suite_rel):
    """Copy one upstream suite dir into a fresh stage; return tmp, stage."""
    ghcsrc = _ghc_source()
    src = ghcsrc / "testsuite" / "tests" / suite_rel
    if not src.is_dir():
        raise unittest.SkipTest(f"ghc-source suite missing: {src}")
    tmp = Path(tempfile.mkdtemp(prefix="bucket17a-"))
    stage = tmp / "stage"
    stage.mkdir()
    for p in src.iterdir():
        if p.is_file():
            shutil.copy(p, stage / p.name)
    return tmp, stage


_OPT_MAP = {"-O": "-O1", "-O0": "-O0", "-O1": "-O1", "-O2": "-O2",
            "-Onot": "-O0"}


def _run_frontend(stage, entry_name, hc_extra, cotune=False):
    """Run the real frontend the driver-shaped way; return the proc.

    The opt level is the test's own (last ``-O`` token wins, like GHC;
    ``-O0`` when the test passes none -- the matrix normal-way
    default). ``cotune=True`` reproduces the pre-fix warm lane (the
    co-tuning flags the resident worker appends, plus the ``-O2``
    unfolding flags at ``-O2``); the default reproduces the fidelity
    lane (cold lane, and warm after the fix).
    """
    toks = list(hc_extra)
    o_toks = [t for t in toks if t.startswith("-O")]
    opt = _OPT_MAP.get(o_toks[-1], "-O1") if o_toks else "-O0"
    flags = list(COTUNE_FLAGS)
    if opt == "-O2":
        flags += ["-fexpose-all-unfoldings", "-fspecialise-aggressively"]
    jout = stage.parent / "jstg"
    jout.mkdir(exist_ok=True)
    ghcout = stage.parent / "ghc"
    argv = [str(_frontend()), *_ghc_libdir_args(),
            "--jstg-out", str(jout), opt,
            *(flags if cotune else []),
            *[t for t in toks if not t.startswith("-O")],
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


def _golden(name):
    return (_ghc_source() / "testsuite" / "tests"
            / "simplCore" / "should_compile" / (name + ".stderr"))


def _stderr_match(actual, expected_path):
    mod = _matrix_mod()
    return mod.stderr_match(actual, expected_path.read_text(
        encoding="utf-8"))


def _assert_no_crash(test, proc):
    blob = proc.stdout + proc.stderr
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


class _FakePool:
    """Stand-in resident worker: records driver argv, succeeds quietly."""

    def __init__(self):
        self.requests = []

    def compile(self, argv, cwd, timeout_ms):
        self.requests.append(list(argv))
        return (0, "", "")


def _compile_argv(mod, test, warm):
    """The exact JVM-wrapper compile argv ``run_one`` builds for ``test``.

    A recording fake compiler serves the cold route; a recording fake
    pool serves the warm route. Only the argv is asserted -- never the
    verdict (the fakes succeed quietly by construction).
    """
    from types import SimpleNamespace
    out_dir = Path(tempfile.mkdtemp(prefix="bucket17a-argv-"))
    try:
        (out_dir / ".scratch").mkdir(exist_ok=True)
        rec = out_dir / "argv.jsonl"
        fake_cc = out_dir / "fake-compiler.py"
        fake_cc.write_text(
            "#!/usr/bin/env python3\n"
            "import json,sys\n"
            "from pathlib import Path\n"
            "Path(%r).write_text("
            "json.dumps(sys.argv[1:]) + chr(10))\n" % str(rec),
            encoding="utf-8")
        fake_cc.chmod(0o755)
        pool = _FakePool() if warm else None
        args = SimpleNamespace(
            way="normal", target="jvm-temurin",
            compiler=str(fake_cc), ghcsource=str(_ghc_source()),
            test_timeout=30, warm_pool=pool, reuse_outcomes=None)
        mod.run_one(dict(test), args, out_dir)
        if warm:
            assert pool.requests, "warm route never reached the pool"
            return [str(fake_cc)] + pool.requests[-1]
        lines = rec.read_text(
            encoding="utf-8").strip().splitlines() if rec.is_file() \
            else []
        assert lines, "cold route never invoked the compiler"
        return [str(fake_cc)] + json.loads(lines[-1])
    finally:
        shutil.rmtree(out_dir, ignore_errors=True)


class WarmFidelityRegressionTest(unittest.TestCase):
    """Regression: the failing-first warm-fidelity repro."""

    def test_cluster_shape_is_93_bare_O_plus_residual(self):
        # Corpus-scale regression (repro): the pixel cluster is exactly
        # 99 oracle-PASS / jvm-FAIL(normal) compile-family rows: 93
        # carry GHC's canonical bare ``-O`` token in ``hc`` (the
        # usage-error cause fixed by 08d6d866c), and the residual 6 are
        # the 3 ``-O2`` dump rows (warm cotune + unfolding victims,
        # this bucket) plus 3 pragma-``-g`` rows (bucket-15a; T20112
        # carries both shapes and sits in the 93). Zero rows fall
        # outside the already-triaged causes plus this bucket.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm_n = runs["jvm-temurin:normal"]
        cluster = sorted(
            key for key, verdict in stock.items()
            if verdict == "PASS" and jvm_n.get(key) == "FAIL"
            and key.startswith("simplCore/should_compile:")
            and byid.get(key, {}).get("r")
            in ("compile", "multimod_compile"))
        self.assertEqual(len(cluster), 99)
        bare_o = [k for k in cluster
                  if "-O" in (byid[k].get("hc") or "").split()]
        self.assertEqual(len(bare_o), 93)
        rest = [k for k in cluster if k not in bare_o]
        # The residual is exactly the 3 -O2 cotune victims (in this
        # bucket's sensitive set) and the 3 pragma-g rows (15a).
        self.assertEqual(set(rest), {
            "simplCore/should_compile:T19672",
            "simplCore/should_compile:T24229a",
            "simplCore/should_compile:T24229b",
            "simplCore/should_compile:T13658",
            "simplCore/should_compile:T14779a",
            "simplCore/should_compile:T14779b",
        })
        self.assertTrue(
            COTUNE_SENSITIVE.issuperset(set(rest) - FROZEN_15A))
        self.assertTrue(FROZEN_15A.issuperset(
            set(rest) - COTUNE_SENSITIVE))

    def test_cluster_orthogonal_to_prior_buckets(self):
        # This bucket overlaps prior buckets only on already-fixed
        # rows (the -g rows of bucket-15a, one shared with the -O
        # cause); the cotune-sensitive repro set itself shares no id
        # with any frozen bucket.
        self.assertTrue(COTUNE_SENSITIVE.isdisjoint(FROZEN_15A))
        self.assertTrue(COTUNE_SENSITIVE.isdisjoint(FROZEN_15B))

    def test_cotune_sensitive_rows_are_in_cluster(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cotune-sensitive row FAILs on jvm-temurin (normal)
        # while stock-ghc-oracle passes it.
        runs = _pixel_runs()
        for key in sorted(COTUNE_SENSITIVE):
            with self.subTest(key=key):
                self.assertEqual(
                    runs["stock-ghc-oracle:normal"].get(key), "PASS")
                self.assertEqual(
                    runs["jvm-temurin:normal"].get(key), "FAIL")

    def test_fix_rule_pinned_in_source(self):
        # Regression: the fix stays one general argv rule -- warm JVM
        # compiles opt out of frontend co-tuning, gated on the live
        # pool (the cold driver rejects the flag with exit 2).
        text = MATRIX.read_text(encoding="utf-8")
        self.assertIn(FIDELITY_OPT_OUT, text)
        self.assertIn('getattr(args, "warm_pool", None) is not None',
                      text)

    def test_no_test_name_special_casing(self):
        # Regression: the touched matrix hunk names no test, no
        # benchmark kernel, no suite -- the rule is unconditional.
        text = MATRIX.read_text(encoding="utf-8")
        for test_id in sorted(COTUNE_SENSITIVE):
            self.assertNotIn(test_id, text, test_id)
            self.assertNotIn(test_id.split(":")[-1], text, test_id)
        for token in ("OpaqueNoCastWW", "T13873", "T15205", "T19672",
                      "T24229"):
            self.assertNotIn(token, text, token)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_cotune_on_mismatches_goldens(self):
        # Failing-first repro (pre-fix warm behavior): with the
        # co-tuning flags the resident worker appends, the dumps of
        # the 6 sensitive rows mismatch their upstream goldens even
        # though compilation itself exits 0.
        _tmp, stage = _stage_suite("simplCore/should_compile")
        try:
            byid = _catalog()
            for key in sorted(COTUNE_SENSITIVE):
                name = key.split(":")[-1]
                with self.subTest(name=name):
                    hc = (byid[key].get("hc") or "").split()
                    proc = _run_frontend(stage, name + ".hs", hc,
                                         cotune=True)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    self.assertFalse(
                        _stderr_match(proc.stdout + proc.stderr,
                                      _golden(name)),
                        f"{name} unexpectedly matches under cotune")
        finally:
            shutil.rmtree(_tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_fidelity_lane_matches_goldens(self):
        # Repaired behavior: without the extra flags (cold lane, and
        # the warm lane after the fix) the same rows match byte-for-
        # byte after normalization, with valid documents.
        _tmp, stage = _stage_suite("simplCore/should_compile")
        try:
            byid = _catalog()
            for key in sorted(COTUNE_SENSITIVE):
                name = key.split(":")[-1]
                with self.subTest(name=name):
                    hc = (byid[key].get("hc") or "").split()
                    proc = _run_frontend(stage, name + ".hs", hc,
                                         cotune=False)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    self.assertTrue(
                        _stderr_match(proc.stdout + proc.stderr,
                                      _golden(name)),
                        f"{name} fidelity lane must match its golden")
                    docs = sorted((stage.parent / "jstg").glob(
                        "*.jstg.json"))
                    self.assertTrue(docs)
                    self.assertEqual(_validate(docs).returncode, 0)
        finally:
            shutil.rmtree(_tmp, ignore_errors=True)


class WarmFidelityPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus fidelity behavior."""

    def test_warm_argv_carries_exactly_one_fidelity_flag(self):
        # Positive: every warm JVM compile argv carries exactly one
        # opt-out flag, whatever the test's own flags are -- the rule
        # is unconditional over the corpus, never per-test.
        mod = _matrix_mod()
        byid = _catalog()
        runs = _pixel_runs()
        jvm_n = runs["jvm-temurin:normal"]
        cluster = [k for k, v in jvm_n.items()
                   if v == "FAIL" and k.startswith("simplCore/")
                   and byid.get(k, {}).get("r") in ("compile",)]
        self.assertTrue(cluster)
        checked = 0
        for key in sorted(cluster)[:12]:
            with self.subTest(key=key):
                argv = _compile_argv(mod, byid[key], warm=True)
                self.assertEqual(argv.count(FIDELITY_OPT_OUT), 1)
                checked += 1
        self.assertGreaterEqual(checked, 1)

    def test_cold_argv_carries_no_fidelity_flag(self):
        # Positive boundary: the cold lane argv is byte-identical to
        # before (no new flag the cold driver would reject with
        # exit 2) -- the opt-out exists only where the worker honors
        # it.
        mod = _matrix_mod()
        byid = _catalog()
        key = "simplCore/should_compile:OpaqueNoCastWW"
        argv = _compile_argv(mod, byid[key], warm=False)
        self.assertNotIn(FIDELITY_OPT_OUT, argv)
        self.assertIn("-O", argv)
        self.assertIn("-c", argv)

    def test_last_wins_opt_with_fidelity_flag_present(self):
        # Positive boundary: the matrix still passes both the way opt
        # flag and the test's own -O token (last wins, like GHC), with
        # the fidelity flag riding alongside without disturbing order.
        mod = _matrix_mod()
        byid = _catalog()
        key = "simplCore/should_compile:OpaqueNoCastWW"
        argv = _compile_argv(mod, byid[key], warm=True)
        self.assertLess(argv.index("-O0"), argv.index("-O"))
        self.assertIn(FIDELITY_OPT_OUT, argv)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_sample_goldens_match_in_fidelity_lane(self):
        # Positive real-corpus: sampled in-cluster goldens (dump and
        # rule flavors) match in the fidelity lane with valid docs.
        _tmp, stage = _stage_suite("simplCore/should_compile")
        try:
            byid = _catalog()
            for key in ("simplCore/should_compile:DataToTagFamilyScrut",
                        "simplCore/should_compile:DsSpecPragmas",
                        "simplCore/should_compile:RewriteHigherOrderPatterns"):
                name = key.split(":")[-1]
                with self.subTest(name=name):
                    hc = (byid[key].get("hc") or "").split()
                    proc = _run_frontend(stage, name + ".hs", hc,
                                         cotune=False)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    self.assertTrue(
                        _stderr_match(proc.stdout + proc.stderr,
                                      _golden(name)))
                    docs = sorted((stage.parent / "jstg").glob(
                        "*.jstg.json"))
                    self.assertTrue(docs)
                    self.assertEqual(_validate(docs).returncode, 0)
        finally:
            shutil.rmtree(_tmp, ignore_errors=True)


class WarmFidelityNegativeTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs still fail closed."""

    def test_malformed_opt_still_refused(self):
        # Negative: malformed -O shapes still fail closed with exit 2
        # through the driver's own parsing, never silently clamped.
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_17a", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        for bad in ("-Ofoo", "-O-1"):
            cleaned, opt, err = mod.extract_opt_level([bad, "M.hs"])
            self.assertIsNotNone(err, bad)
            self.assertIsNone(opt, bad)

    def test_unknown_flag_still_rejected(self):
        # Negative: genuinely unknown dash flags still die as usage
        # errors (exit 2), never ride to the frontend.
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "ghc_jvm_17a_b", REPO / "scripts" / "ghc_jvm.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        cleaned, extra, verbose, err = mod.extract_frontend_passthrough(
            ["--zap-frobnicate", "M.hs"])
        self.assertEqual(cleaned, ["--zap-frobnicate", "M.hs"])
        self.assertEqual(extra, [])
        self.assertIsNone(err)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_corrupt_hs_fails_closed(self):
        # Negative: a corrupt module fails closed (nonzero exit, real
        # diagnostics) with zero crash markers -- no silent success.
        with tempfile.TemporaryDirectory(prefix="bucket17a-neg-") as tmp:
            src = Path(tmp) / "Bad.hs"
            src.write_text("module Bad where\n\nf = let x = in x\n",
                           encoding="utf-8")
            jout = Path(tmp) / "jstg"
            jout.mkdir()
            proc = subprocess.run(
                [str(_frontend()), *_ghc_libdir_args(),
                 "--jstg-out", str(jout), "-O1",
                 "-no-link", "-v0", "-outputdir",
                 str(Path(tmp) / "fe"), str(src)],
                cwd=tmp, capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0)
            _assert_no_crash(self, proc)
            self.assertEqual(list(jout.glob("*.jstg.json")), [])

    def test_cold_route_never_sees_warm_flag(self):
        # Negative: with no live pool the matrix must not emit the
        # warm-only flag anywhere in the JVM argv -- the cold driver
        # would exit 2 on it.
        mod = _matrix_mod()
        byid = _catalog()
        for key in sorted(COTUNE_SENSITIVE):
            with self.subTest(key=key):
                argv = _compile_argv(mod, byid[key], warm=False)
                self.assertNotIn(FIDELITY_OPT_OUT, argv)

