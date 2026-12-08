# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the driver source-spelling bucket.

Defect: the Python driver (``scripts/ghc_jvm.py`` ``executable_build``)
resolved the source operand to an absolute path and ran the frontend
with the owned scratch as its working directory, so GHC printed
absolute scratch paths into diagnostics (``ghc:
/tmp/.../SafeFlags05.hs:1:20-25: ...``) where the pinned oracle -- and
every upstream testsuite ``.stderr`` golden, compared combined
stdout+stderr by ``check_compile_stderr`` -- spells the caller-relative
name (``ghc-stage2: SafeFlags05.hs:1:20-25: ...``). The repo's own Java
lane already keeps the caller spelling (``SourceCompile``:
``invocationCwd`` + ``sourceSpelling`` travel unchanged into the
frontend argv), and upstream ``testlib`` runs GHC with ``cwd=scratch``
and relative names; only the Python lane absolutized. Twenty-six
JVM-only pixel rows share exactly this root cause -- every one is a
``compile_fail``-family test whose golden names its source file, stock
``ghc`` passes it, and the current frontend reproduces the oracle
diagnostic verbatim once it receives the caller-relative spelling:

* ``driver`` x2 (``MultiRootsErr``, ``json_dump``),
* ``gadt:T23023``,
* ``package`` x3 (``T22884``, ``T4806``, ``T4806a``),
* ``parser/should_fail`` x2 (``readFail032``, ``readFail048``),
* ``polykinds:T15577``,
* ``rename/should_fail`` x2 (``T5892a``, ``T5892b``),
* ``safeHaskell/flags`` x8 (``SafeFlags05/06/10/13/14/17/18/30``),
* ``showIface/should_fail`` x2 (``THPutDocExternal``,
  ``THPutDocNonExistent``),
* ``th:T10796b``,
* ``typecheck/should_fail`` x4 (``T15523``, ``T19397E3``, ``T19397E4``,
  ``T2354``).

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``stock-ghc-oracle`` PASS vs ``jvm-temurin`` FAIL in both ways) replayed
through the current matrix argv construction
(``JVM_WRAPPER_OPT_FLAGS`` + ``JVM_BASELINE_FLAGS`` + ``jvm_entry_unique``,
``extract_frontend_passthrough`` + ``extract_opt_level`` + the
``-d``/``-f``/``-W``/``-X`` unknown-token rule) and the current
``stderr_match`` golden comparison: running the pinned frontend with
the absolute spelling reproduces the pixel mismatch for every cluster
row, while the caller-relative spelling with ``cwd=stage`` matches the
golden with the oracle-expected exit code. Nine rows already match both
ways live (repaired by earlier slices: the ``-I``/``-W`` location fix,
the ``-rtsopts``/``+RTS`` link fix, ``-j0``/``-fflul-laziness`` GHC-error
passthrough, ``plugins04``, ``ImpSafe01/04``); nine fail for different
documented root causes (``T10895`` link-lane verdict, ``T21115b``,
``T14887``, ``T19361``, ``SafeLang07``, ``T20232``, ``T19627``,
``proffail001`` ``-prof`` refusal, ``T25198`` ``+RTS`` link lane); six
need multi-module top staging the single-file harness does not attempt
(``Over*`` x3, ``T12035j``, ``WarningCategory4/7``). No oracle,
normalizer, or golden is touched.

The fix keeps the caller spelling in ``scripts/ghc_jvm.py``
(``executable_frontend_argv`` takes the operand from ``args.source``,
falling back to the resolved path for spelling-less callers) and runs
the frontend step with the invocation directory (``executable_build``:
``inv_cwd = Path.cwd()``) -- one general driver rule, zero per-test
carve-out, mirroring ``SourceCompile.frontendArgv``. See
``Note [Frontend source spelling is caller-relative]`` there.

Regression leg: the exact failing-first repro -- the cluster is exactly
the 26 pixel ids (plus the 24 documented exclusions, and disjoint from
the bucket-14a TypeData cluster), the spelling rule is pinned in
source, a stub-frontend run through the real ``executable_build``
records the relative operand plus invocation cwd, and live replays of
``SafeFlags05``/``T15523`` mismatch absolutely but match relatively
with the oracle exit code.

Positive (+) leg: valid boundary inputs behave exactly -- a valid
module compiles identically under both spellings (``rc 0`` + documents
+ validator ``rc 0``), ``-i`` stays absolute, and the wrapper opt /
baseline flags keep riding after the opt level.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown options, a missing source, and a second
source still exit 2 through ``executable_command`` instead of reaching
the frontend.
"""

import argparse
import contextlib
import importlib.util
import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, REPO / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")

# The exact path-spelling cluster: every stock-PASS / jvm-both-ways-FAIL
# compile_fail-family row whose only divergence is the absolutized
# diagnostic path (absolute spelling mismatches, relative spelling
# matches, oracle exit code). Verified live against the pinned frontend
# + repo stderr_match (see triage note above).
PATH_CLUSTER = frozenset({
    "driver:MultiRootsErr",
    "driver:json_dump",
    "gadt:T23023",
    "package:T22884",
    "package:T4806",
    "package:T4806a",
    "parser/should_fail:readFail032",
    "parser/should_fail:readFail048",
    "polykinds:T15577",
    "rename/should_fail:T5892a",
    "rename/should_fail:T5892b",
    "safeHaskell/flags:SafeFlags05",
    "safeHaskell/flags:SafeFlags06",
    "safeHaskell/flags:SafeFlags10",
    "safeHaskell/flags:SafeFlags13",
    "safeHaskell/flags:SafeFlags14",
    "safeHaskell/flags:SafeFlags17",
    "safeHaskell/flags:SafeFlags18",
    "safeHaskell/flags:SafeFlags30",
    "showIface/should_fail:THPutDocExternal",
    "showIface/should_fail:THPutDocNonExistent",
    "th:T10796b",
    "typecheck/should_fail:T15523",
    "typecheck/should_fail:T19397E3",
    "typecheck/should_fail:T19397E4",
    "typecheck/should_fail:T2354",
})

# Already green live under both spellings (repaired by earlier slices:
# WO-11-4A location, WO-13-1A +RTS link, GHC-error passthrough for
# -j0/-fflul-laziness/-rtsopts=somw, plugins04, ImpSafe01/04).
EXCLUDED_FIXED = frozenset({
    "driver/T12062:T12062",
    "driver/should_fail:T11789a",
    "driver/should_fail:T11789b",
    "driver:T11429c",
    "driver:T12625",
    "driver:T7130",
    "plugins:plugins04",
    "safeHaskell/check/pkg01:ImpSafe01",
    "safeHaskell/check/pkg01:ImpSafe04",
})

# Different documented root causes (stay open, orthogonal slices):
# T10895 needs the link lane (driver -c compiles clean where the oracle
# links and fails); T21115b/T14887/T19361/SafeLang07/T20232/T19627 still
# mismatch relatively; proffail001 hits the deliberate -prof refusal
# boundary (rc 2); T25198 is the +RTS link lane (rc 251 in this harness).
EXCLUDED_OTHER = frozenset({
    "corelint:T21115b",
    "driver/should_fail:T10895",
    "indexed-types/should_fail:T14887",
    "linear/should_fail:T19361",
    "safeHaskell/safeLanguage:SafeLang07",
    "typecheck/no_skolem_info:T20232",
    "typecheck/should_fail:T19627",
    "profiling/should_fail:proffail001",
    "rts/T25198:T25198",
})

# Multi-module top staging (Over top is OverD, T12035j/WarningCategory
# need extra_files + top selection) the single-file harness does not
# attempt; root cause unverified, stays open like th:T23309 in 14a.
EXCLUDED_STAGING = frozenset({
    "indexed-types/should_fail:Over",
    "indexed-types/should_fail:OverDirectThisMod",
    "indexed-types/should_fail:OverIndirectThisMod",
    "typecheck/should_fail:T12035j",
    "warnings/should_fail:WarningCategory4",
    "warnings/should_fail:WarningCategory7",
})

# Frozen bucket-14a TypeData cluster: this bucket is orthogonal to it.
FROZEN_14A_TYPEDATA = frozenset({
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
    "th:T23309",
})

# Minimal general failing shape (incompatible Safe flags, mirroring the
# SafeFlags05 class, not the test file): GHC rejects it before codegen,
# so the diagnostic path spelling is the whole verdict.
FAILING_MODULE = (
    "{-# LANGUAGE Safe, Unsafe #-}\n"
    "module PathSpelling where\n"
    "\n"
    "f :: Int\n"
    "f = 1\n"
)

VALID_MODULE = (
    "module PathSpellingOk where\n"
    "\n"
    "f :: Int\n"
    "f = 1\n"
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
        if (toks[i].startswith("-j") and len(toks[i]) > 2
                and toks[i][2:].isdigit()):
            out.append("-j1" if int(toks[i][2:]) != 0 else toks[i])
            i += 1
            continue
        out.append(toks[i])
        i += 1
    return out


def _matrix_frontend_argv(stage, entry_name, hc_extra):
    """Driver-faithful frontend argv pieces through the real fns.

    Returns ``(namespace, positionals)``: the matrix wrapper opt +
    baseline + entry-unique argv run through
    ``extract_frontend_passthrough`` + ``extract_opt_level`` + the
    ``-d``/``-f``/``-W``/``-X`` unknown-token rule from
    ``executable_command``, with the spelling left for the caller.
    """
    entry_unique = matrix.jvm_entry_unique(
        hc_extra, Path(entry_name), [])
    argv = [*matrix.JVM_WRAPPER_OPT_FLAGS["normal"],
            *matrix.JVM_BASELINE_FLAGS,
            *entry_unique, entry_name]
    rest, extra, verbose, perr = ghc_jvm.extract_frontend_passthrough(argv)
    if perr is not None:
        raise AssertionError(f"passthrough refused matrix argv: {perr}")
    rest, opt, oerr = ghc_jvm.extract_opt_level(rest)
    if oerr is not None:
        raise AssertionError(f"opt extractor refused matrix argv: {oerr}")
    extras = list(extra)
    positionals = []
    for tok in rest:
        if tok.startswith(("-d", "-f", "-W", "-X")):
            extras.append(tok)
        elif tok.startswith("-"):
            raise AssertionError(
                f"driver would refuse matrix token: {tok}")
        else:
            positionals.append(tok)
    ns = argparse.Namespace(source=None, opt=opt or "-O1",
                            extra_frontend_args=extras, verbose=verbose)
    return ns, positionals


def _run_frontend(stage, entry_name, hc_extra, spelling):
    """Run the real frontend the fixed-driver way; return the proc."""
    ns, positionals = _matrix_frontend_argv(stage, entry_name, hc_extra)
    assert positionals == [entry_name], positionals
    ns.source = spelling
    src = (stage / entry_name).resolve()
    fe_argv = ghc_jvm.executable_frontend_argv(
        ns, {"frontend": _frontend()}, src, stage)
    return subprocess.run(
        fe_argv, cwd=str(stage), capture_output=True, text=True,
        timeout=300)


def _stage_suite(suite_rel):
    """Copy one upstream suite dir into a fresh stage; return the stage."""
    ghcsrc = _ghc_source()
    src = ghcsrc / "testsuite" / "tests" / suite_rel
    if not src.is_dir():
        raise unittest.SkipTest(f"ghc-source suite missing: {src}")
    tmp = Path(tempfile.mkdtemp(prefix="bucket14b-"))
    stage = tmp / "stage"
    stage.mkdir()
    for p in src.iterdir():
        if p.is_file():
            shutil.copy(p, stage / p.name)
    return tmp, stage


def _expected(suite_rel, name):
    return matrix.expected_output(
        _ghc_source() / "testsuite" / "tests" / suite_rel, name, "stderr")


def _assert_no_crash(test, proc):
    blob = proc.stdout + proc.stderr
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


class PathSpellingRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first path-spelling repro."""

    def test_cluster_is_exactly_the_path_rows(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-both-ways-FAIL row in the compile_fail family, the rows
        # are exactly the path-spelling cluster plus the documented
        # exclusions (fixed live, other causes, multi-module staging).
        # Nothing else moves; pre-fix every cluster row died on the
        # absolutized diagnostic path where the oracle passes.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm_n = runs["jvm-temurin:normal"]
        jvm_o = runs["jvm-temurin:optasm"]
        fail_runners = set(matrix.COMPILE_FAIL)
        found = set()
        for key, verdict in stock.items():
            if verdict != "PASS":
                continue
            if (jvm_n.get(key) not in ("FAIL", "FAIL:COMPILE")
                    or jvm_o.get(key) not in ("FAIL", "FAIL:COMPILE")):
                continue
            if byid.get(key, {}).get("r") not in fail_runners:
                continue
            found.add(key)
        self.assertEqual(
            found, set(PATH_CLUSTER) | set(EXCLUDED_FIXED)
            | set(EXCLUDED_OTHER) | set(EXCLUDED_STAGING))
        for group in (PATH_CLUSTER, EXCLUDED_FIXED, EXCLUDED_OTHER,
                      EXCLUDED_STAGING):
            for other in (PATH_CLUSTER, EXCLUDED_FIXED, EXCLUDED_OTHER,
                          EXCLUDED_STAGING):
                if group is not other:
                    self.assertTrue(group.isdisjoint(other))

    def test_cluster_orthogonal_to_bucket_14a(self):
        # This bucket is orthogonal to the bucket-14a TypeData slice:
        # no shared ids, no shared suite shape.
        self.assertTrue(PATH_CLUSTER.isdisjoint(FROZEN_14A_TYPEDATA))
        self.assertFalse(any(k.startswith("type-data/") for k in PATH_CLUSTER))

    def test_cluster_rows_fail_in_pixel_report(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cluster row FAILs on jvm-temurin (both ways) while
        # stock-ghc-oracle normal passes it.
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        for way in ("normal", "optasm"):
            jvm = runs["jvm-temurin:" + way]
            for key in sorted(PATH_CLUSTER):
                with self.subTest(key=key, way=way):
                    self.assertEqual(stock.get(key), "PASS")
                    self.assertIn(jvm.get(key), ("FAIL", "FAIL:COMPILE"))

    def test_spelling_rule_pinned_in_driver(self):
        # Regression: the producer fix stays caller-relative -- the
        # operand comes from the caller spelling (legacy resolved
        # fallback intact) and the frontend step runs with the
        # invocation directory.
        text = (REPO / "scripts" / "ghc_jvm.py").read_text(encoding="utf-8")
        for marker in ('spelling = getattr(args, "source", None) or str(src)',
                       "Note [Frontend source spelling is caller-relative]",
                       "inv_cwd = Path.cwd()",
                       "fe = executable_step(\"frontend\", fe_argv, inv_cwd,"):
            self.assertIn(marker, text, marker)

    def test_no_test_name_special_casing(self):
        # Regression: the fix is one general driver rule, never a
        # per-test carve-out -- the touched functions carry no test
        # names or ids. (One grounded ``package:T4806`` mention
        # predates this slice in the ``-ignore-package`` flag-table
        # comment; the fix itself adds none.)
        import inspect
        touched = inspect.getsource(
            ghc_jvm.executable_frontend_argv) + inspect.getsource(
                ghc_jvm.executable_build)
        for test_id in sorted(PATH_CLUSTER):
            self.assertNotIn(test_id, touched, test_id)
            self.assertNotIn(test_id.split(":")[-1], touched, test_id)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND (+ GHC_JVM_GHC_LIBDIR)")
    def test_live_absolute_spelling_mismatches(self):
        # Regression: the failing-first repro -- with the pre-fix
        # absolute spelling the pinned frontend exits 1 but its
        # diagnostic names the scratch path, so stderr_match refuses
        # the golden (exactly the pixel FAIL shape).
        for suite, name, hc in (("safeHaskell/flags", "SafeFlags05", None),
                                ("typecheck/should_fail", "T15523", "-O")):
            with self.subTest(name=name):
                _tmp, stage = _stage_suite(suite)
                try:
                    entry = name + ".hs"
                    proc = _run_frontend(
                        stage, entry, _driver_hc_flags(hc),
                        str((stage / entry).resolve()))
                    self.assertEqual(proc.returncode, 1, proc.stderr)
                    _assert_no_crash(self, proc)
                    exp, oracle = _expected(suite, name)
                    self.assertIsNotNone(oracle)
                    got = (proc.stdout or "") + (proc.stderr or "")
                    self.assertFalse(matrix.stderr_match(got, exp))
                finally:
                    shutil.rmtree(_tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND (+ GHC_JVM_GHC_LIBDIR)")
    def test_live_relative_spelling_matches(self):
        # Regression repaired: the same modules with the caller-relative
        # spelling and cwd=stage exit 1 with the oracle diagnostic, so
        # stderr_match accepts the golden (the post-fix pixel shape).
        for suite, name, hc in (("safeHaskell/flags", "SafeFlags05", None),
                                ("typecheck/should_fail", "T15523", "-O")):
            with self.subTest(name=name):
                _tmp, stage = _stage_suite(suite)
                try:
                    entry = name + ".hs"
                    proc = _run_frontend(stage, entry,
                                         _driver_hc_flags(hc), entry)
                    self.assertEqual(proc.returncode, 1, proc.stderr)
                    _assert_no_crash(self, proc)
                    exp, oracle = _expected(suite, name)
                    self.assertIsNotNone(oracle)
                    got = (proc.stdout or "") + (proc.stderr or "")
                    self.assertTrue(matrix.stderr_match(got, exp), got[:500])
                finally:
                    shutil.rmtree(_tmp, ignore_errors=True)

    def test_plumbing_spelling_and_cwd_through_build(self):
        # Regression through the real executable_build: a stub frontend
        # records its operand and working directory -- the relative
        # caller spelling (not the resolved path) travels, with the
        # invocation directory as the child cwd.
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Rel.hs"
            src.write_text("module Rel where\n", encoding="utf-8")
            record = Path(tmp) / "record.txt"
            stub = Path(tmp) / "stub-fe.sh"
            stub.write_text(
                "#!/bin/sh\n"
                f'printf "%s\\n" "$@" > "{record}"\n'
                'pwd >> "' + str(record) + '"\n'
                "exit 1\n",
                encoding="utf-8")
            stub.chmod(0o755)
            args = argparse.Namespace(
                source="Rel.hs", output=str(Path(tmp) / "out.jar"),
                opt="-O1", timeout=60)
            tools = {"frontend": stub}
            old = os.getcwd()
            try:
                os.chdir(tmp)
                with mock.patch.object(
                        ghc_jvm, "frontend_env",
                        return_value=dict(os.environ)):
                    rc = ghc_jvm.executable_build(args, tools, [], "java")
            finally:
                os.chdir(old)
            self.assertEqual(rc, 1)
            lines = record.read_text(encoding="utf-8").splitlines()
            self.assertIn("Rel.hs", lines)
            self.assertNotIn(str(src.resolve()), lines)
            self.assertEqual(os.path.realpath(lines[-1]),
                             os.path.realpath(tmp))
            iparent = next(
                line for line in lines if line.startswith("-i"))
            self.assertTrue(Path(iparent[2:]).is_absolute(), iparent)


class PathSpellingPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid boundary and real-corpus inputs."""

    def test_positive_argv_keeps_spelling_and_absolute_include(self):
        # Positive (+): the valid boundary -- a nested caller spelling
        # rides verbatim while -i stays absolute (imports resolve
        # regardless of the step cwd).
        args = argparse.Namespace(opt="-O1", source="sub/Rel.hs",
                                  extra_frontend_args=["-O0"],
                                  verbose=False)
        tools = {"frontend": Path("/fe/ghc-jvm-frontend")}
        argv = ghc_jvm.executable_frontend_argv(
            args, tools, Path("/abs/sub/Rel.hs"), Path("/abs/tmp"))
        self.assertEqual(argv[-2], "sub/Rel.hs")
        self.assertEqual(argv[-1], "-v0")
        self.assertIn("-i/abs/sub", argv)

    def test_positive_legacy_callers_keep_resolved_operand(self):
        # Positive (+): the no-spelling boundary -- unit probes without
        # args.source keep the legacy resolved operand byte-identical.
        args = argparse.Namespace(opt="-O1", verbose=False,
                                  extra_frontend_args=[])
        tools = {"frontend": Path("/fe/ghc-jvm-frontend")}
        argv = ghc_jvm.executable_frontend_argv(
            args, tools, Path("/w/Foo.hs"), Path("/w/tmp"))
        self.assertEqual(argv[-2], "/w/Foo.hs")
        self.assertEqual(argv[-3], "-i/w")

    def test_positive_wrapper_opt_and_baseline_still_ride(self):
        # Positive (+): the real-corpus lane -- the matrix wrapper opt
        # and diagnostic baseline flow through extraction into the
        # frontend extras after the opt level.
        ns, positionals = _matrix_frontend_argv(
            Path("/w"), "SafeFlags05.hs", [])
        self.assertEqual(positionals, ["SafeFlags05.hs"])
        for flag in ("-fshow-warning-groups", "-dcore-lint", "-dstg-lint"):
            self.assertIn(flag, ns.extra_frontend_args)
        self.assertEqual(ns.opt, "-O0")

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND (+ GHC_JVM_GHC_LIBDIR)")
    def test_positive_valid_module_same_under_both_spellings(self):
        # Positive (+): a valid module compiles identically under both
        # spellings -- rc 0, one document, validator rc 0 -- so the
        # spelling rule changes diagnostics only, never codegen.
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            (stage / "PathSpellingOk.hs").write_text(
                VALID_MODULE, encoding="utf-8")
            for spelling in ("PathSpellingOk.hs",
                             str((stage / "PathSpellingOk.hs").resolve())):
                with self.subTest(spelling=spelling):
                    ns, positionals = _matrix_frontend_argv(
                        stage, "PathSpellingOk.hs", [])
                    ns.source = spelling
                    src = (stage / "PathSpellingOk.hs").resolve()
                    fe_argv = ghc_jvm.executable_frontend_argv(
                        ns, {"frontend": _frontend()}, src, stage)
                    proc = subprocess.run(
                        fe_argv, cwd=str(stage), capture_output=True,
                        text=True, timeout=300)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    docs = sorted((stage / "jstg").glob("*.jstg.json")) \
                        if (stage / "jstg").is_dir() else []
                    self.assertEqual(len(docs), 1)
                    val = subprocess.run(
                        [sys.executable, "-B", "-m", "jstg2",
                         *(str(d) for d in docs)],
                        cwd=str(REPO), capture_output=True, text=True,
                        timeout=300)
                    self.assertEqual(val.returncode, 0, val.stdout)


class PathSpellingNegativeTest(unittest.TestCase):
    """Negative (-) leg: adversarial inputs still fail closed."""

    def _call(self, argv):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": "/nonexistent-home"}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(argv)
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Neg.hs"):
        p = Path(tmp) / name
        p.write_text("module Neg where\n", encoding="utf-8")
        return p

    def test_negative_unknown_option_still_refused(self):
        # Negative (-): an unknown dash option never reaches the
        # frontend -- the driver still exits 2 naming it.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, _out, err = self._call(["-c", "--frobnicate", str(src)])
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments", err)

    def test_negative_missing_source_still_errors(self):
        # Negative (-): no source is still a usage error, never a
        # silent no-op compile.
        rc, _out, _err = self._call(["-c"])
        self.assertEqual(rc, 2)

    def test_negative_second_source_still_refused(self):
        # Negative (-): a second Haskell source still reaches the
        # single-source refusal (exit 2) instead of silently compiling
        # half the program -- the spelling rule never eats positionals.
        with tempfile.TemporaryDirectory() as tmp:
            first = self._hs(tmp, "A.hs")
            second = self._hs(tmp, "B.hs")
            rc, _out, err = self._call(["-c", str(first), str(second)])
            self.assertEqual(rc, 2)
            self.assertIn("only one source file is supported", err)


if __name__ == "__main__":
    unittest.main()
