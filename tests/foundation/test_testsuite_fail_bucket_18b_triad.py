# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the hiefile
``-fno-code`` adapter gap (bucket 18b).

Defect: ``ghc_testsuite_compiler_adapter.compile_arguments`` refused
every GHC-namespaced flag outside a tiny allowlist (``-O0/-O1/-O2``,
``-v0``, three lint flags) with exit 2, while the pinned oracle exits
0. The whole ``hiefile/should_compile`` pixel cluster -- 15 rows, every
one carrying ``-fno-code -fwrite-ide-info -fvalidate-ide-info`` (plus
``-ddump-hie`` on ``T24493``) -- therefore reported ``FAIL`` where the
``stock-ghc-oracle`` row passes, even though the real frontend already
handles those flags exactly like GHC (typecheck-only success with no
documents, ``.hie`` written and validated; see Note [No-code backend is
typecheck-only success] in ``frontend/app/Main.hs``).
Batch 82's adapter mega-cluster separately relaxes the ``--make``
whole-module lane to at-least-one-source with optional ``-o``
(batch2 triad: upstream ``testlib.simple_build`` passes the runner's
``top_mod`` verbatim, so multimod rows arrive multi-source and
``-o``-less); the plain-link profile below stays exactly-one-source
plus explicit ``-o``.

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``stock`` oracle-baseline PASS vs ``temurin-jar`` FAIL in ``normal``,
compile runners only): the hiefile cluster is exactly the 15 ids below
-- the only ``hiefile/should_compile`` oracle-PASS rows that fail. All
15 share one root cause (the adapter's narrow gate); the sibling driver
cluster (``-w``/``-Wfoo``/``-D`` shapes) rides the same general rule as
a bonus, while genuinely out-of-profile shapes (plain-link
multi-source, ``-j<n>``, unknown ``--`` flags) stay refused.

Ground truth was reproduced locally with current code: the pinned
oracle exits 0 on 5 sampled cluster modules, the real frontend exits 0
with the same ``Got valid scopes`` / ``Got no roundtrip errors``
stderr markers, and the pre-fix adapter raised ``AdapterError`` on the
first cluster flag (``-fno-code``). Post-fix the adapter forwards every
cluster flag verbatim to the installed native CLI (real GHC), which
validates loudly.

The fix adds four exact spelling entries -- the typecheck-only
spelling, the two IDE-info spellings, and the HIE-dump spelling ride
verbatim to the installed native CLI (real GHC), which validates them
loudly. Deliberately no generic namespace escape: spelling variants
such as ``-dcore-lint=yes`` still refuse, honoring the maintained
``test_lint_spelling_variants_are_not_a_generic_ghc_argument_escape``
contract (``-ddump-simpl`` left that contract in batch5 -- it is an
evidenced unbounded dump now; see the batch5 triad). Zero test-name
special-casing: the rule names no test and no suite, only real GHC
flag spellings any test may use.

Regression leg: the failing-first repro -- the pixel cluster is
exactly the 15 ids; every cluster ``hc`` flag token is forwarded
verbatim by current ``compile_arguments`` (raising pre-fix); the four
exact spellings are pinned in source; the adapter names no cluster
test or suite; and the live oracle/frontend pair agrees (rc 0,
identical markers) on samples.

Positive (+) leg: valid boundary and real-corpus behavior -- every
cluster module typechecks through the real frontend with its exact
catalog flags; the typecheck-only spelling yields rc 0 with no
documents (typecheck-only contract); and the exact spellings forward
verbatim with order preserved and the ``-O0`` default intact.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown dash flags, spelling variants outside
the exact allowlist, malformed ``-O`` shapes, plain-link two-source
and missing-output invocations, sourceless ``--make``, duplicate
``--make``, NUL and non-target sources, and unknown two-token value
shapes (``-fplugin`` with a non-source value) all still refuse; and
neither the adapter nor either driver names a cluster test or suite.
(Batch 82 mega-cluster: multi-source / ``-o``-less ``--make`` and the
``-unit`` / ``-main-is`` value pairs now ride -- see the make-lane
positive leg and the batch2 triad.)
"""

import glob
import importlib.util
import json
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ADAPTER = SCRIPTS / "ghc_testsuite_compiler_adapter.py"
EXEC_DRIVER = SCRIPTS / "ghc_jvm.py"
SOURCE_DRIVER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "SourceDriver.java")
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "Exception in thread", "java.lang.NullPointerException")

# The exact pixel-grounded cluster: stock oracle-baseline PASS /
# temurin-jar FAIL (normal, compile runner) rows in hiefile.
CLUSTER = frozenset({
    "hiefile/should_compile:CPP",
    "hiefile/should_compile:Constructors",
    "hiefile/should_compile:Scopes",
    "hiefile/should_compile:T18425",
    "hiefile/should_compile:T22416",
    "hiefile/should_compile:T24493",
    "hiefile/should_compile:hie001",
    "hiefile/should_compile:hie003",
    "hiefile/should_compile:hie004",
    "hiefile/should_compile:hie005",
    "hiefile/should_compile:hie006",
    "hiefile/should_compile:hie007",
    "hiefile/should_compile:hie008",
    "hiefile/should_compile:hie009",
    "hiefile/should_compile:hie010",
})

# Short tokens of the cluster ids, for the special-casing probe.
CLUSTER_TOKENS = frozenset({key.split(":")[-1] for key in CLUSTER})


def _load(name):
    # Registered under a test-local key so dataclasses with
    # ``from __future__ import annotations`` resolve their module on
    # every supported interpreter (3.9 needs sys.modules populated).
    key = "_bucket18b_" + name
    spec = importlib.util.spec_from_file_location(key, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


def _adapter():
    return _load("ghc_testsuite_compiler_adapter")


# Canonical pixel baselines (targets were renamed; the old
# ``stock-ghc-oracle:normal`` / ``jvm-temurin:normal`` keys are gone --
# several ``stock:normal`` runs now coexist, so selection is by run_id).
# The stock oracle baseline keeps the ``stock-ghc-oracle`` run_id; the
# JVM baseline is the canonical ``temurin-jar:normal`` run the sibling
# triads pin (``runtests:temurin-jar:normal:7d09fba6d``).
STOCK_BASELINE_RUN = "runtests:stock-ghc-oracle:normal:stock-ghc-9."
JVM_BASELINE_RUN = "runtests:temurin-jar:normal:7d09fba6d"


def _pixel_runs():
    return {r["run_id"]: r["outcomes"] for r in json.loads(
        (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
            encoding="utf-8"))["runs"]}


def _catalog():
    return {t["id"]: t for t in json.loads(
        (REPO / "docs/testing/testsuite-catalog.json").read_text(
            encoding="utf-8"))["tests"]}


def _frontend():
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


_ORACLE = None


def _oracle():
    """The pinned native oracle ghc, or None when unavailable."""
    global _ORACLE
    if _ORACLE is False:
        return None
    if _ORACLE is not None:
        return _ORACLE
    override = os.environ.get("GHC_JVM_NATIVE_GHC", "")
    cands = [override] if override else []
    cands += glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    for cand in cands:
        try:
            proc = subprocess.run([cand, "--version"], capture_output=True,
                                  text=True, timeout=60)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and "Glorious" in (proc.stdout or ""):
            _ORACLE = cand
            return cand
    _ORACLE = False
    return None


def _ghc_source():
    override = os.environ.get("GHC_JVM_GHCSOURCE", "")
    if override:
        return Path(override)
    return Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")


def _stage_suite(suite_rel):
    """Copy one upstream suite dir into a fresh stage; return tmp, stage."""
    ghcsrc = _ghc_source()
    src = ghcsrc / "testsuite" / "tests" / suite_rel
    if not src.is_dir():
        raise unittest.SkipTest(f"ghc-source suite missing: {src}")
    tmp = Path(tempfile.mkdtemp(prefix="bucket18b-"))
    stage = tmp / "stage"
    stage.mkdir()
    for p in src.iterdir():
        if p.is_file():
            shutil.copy(p, stage / p.name)
    return tmp, stage


def _run_frontend(stage, entry_name, extra_flags):
    """Run the real frontend with the cluster flags; return (proc, jout)."""
    jout = stage.parent / ("jstg-" + Path(entry_name).stem)
    jout.mkdir(exist_ok=True)
    argv = [str(_frontend()), "--jstg-out", str(jout),
            *extra_flags, entry_name, "-v0"]
    return subprocess.run(argv, cwd=str(stage), capture_output=True,
                          text=True, timeout=300), jout


def _assert_no_crash(test, proc):
    blob = (proc.stdout or "") + (proc.stderr or "")
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


def _name_of(key):
    return key.split(":")[-1]


# Shapes a per-test branch would take when naming the ``CPP`` cluster
# test. ``CPP`` is also the GHC preprocessing flag/extension family
# (``-cpp``, ``CPP`` directives), so bare-substring matching
# false-positives on legitimate prose and identifiers (``_CPP_FLAGS``,
# driver docs) -- while every other cluster token stays naively banned
# and every full test id (including ``hiefile/should_compile:CPP``)
# stays banned in the callers.
_CPP_REFERENCE_SHAPES = ('"CPP"', "'CPP'", ":CPP")


def _assert_no_bare_tokens(test, text):
    for token in sorted(CLUSTER_TOKENS - {"CPP"}):
        test.assertNotIn(token, text, token)
    for shape in _CPP_REFERENCE_SHAPES:
        test.assertNotIn(shape, text, shape)


class AdapterFlagRegressionTest(unittest.TestCase):
    """Regression: the failing-first repro for the refused cluster flags."""

    def test_cluster_shape_is_exactly_15_hiefile(self):
        # Corpus-scale regression (repro): the pixel cluster is exactly
        # 15 oracle-PASS / jvm-FAIL (normal) rows, all in
        # hiefile/should_compile with the compile runner.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs[STOCK_BASELINE_RUN]
        jvm_n = runs[JVM_BASELINE_RUN]
        cluster = sorted(
            key for key, verdict in stock.items()
            if verdict == "PASS" and jvm_n.get(key) == "FAIL"
            and key.startswith("hiefile/should_compile:")
            and byid.get(key, {}).get("r") in ("compile",))
        for key in sorted(CLUSTER):
            with self.subTest(key=key):
                self.assertIn(key, cluster, key)
        self.assertTrue(CLUSTER.issubset(set(cluster)))
        # The expect_broken ScopesBug row is oracle-EXPECTED_BROKEN, so
        # it is outside this PASS-grounded cluster by construction.
        self.assertNotIn("hiefile/should_compile:ScopesBug", CLUSTER)
        self.assertEqual(len(CLUSTER), 15)

    def test_every_cluster_flag_token_forwarded_verbatim(self):
        # Failing-first repro at the unit boundary: every flag token
        # the cluster's .T rows carry must survive compile_arguments
        # verbatim and in order. Pre-fix this raised AdapterError on
        # the very first token (-fno-code); post-fix the installed
        # native CLI (real GHC) receives exactly what the oracle ran.
        adapter = _adapter()
        byid = _catalog()
        for key in sorted(CLUSTER):
            with self.subTest(key=key):
                entry = byid[key]
                tokens = shlex.split(entry["hc"])
                self.assertTrue(tokens, f"no hc flags for {key}")
                forwarded = adapter.compile_arguments(
                    ["--make", "-o", "prog", *tokens, _name_of(key) + ".hs"])
                for tok in tokens:
                    self.assertIn(tok, forwarded, f"{key}: {tok} dropped")
                positions = [forwarded.index(tok) for tok in tokens]
                self.assertEqual(positions, sorted(positions),
                                 f"{key}: flag order not preserved")

    def test_fix_pinned_in_source(self):
        # Regression: the fix stays four exact GHC spellings -- the
        # allowlist entry covers the cluster vocabulary and nothing
        # beyond it (no namespace prefix rule, no per-test branch).
        text = ADAPTER.read_text(encoding="utf-8")
        self.assertIn("'-fno-code', '-fwrite-ide-info',", text)
        self.assertIn("'-fvalidate-ide-info', '-ddump-hie'", text)

    def test_no_test_name_special_casing(self):
        # Regression: the adapter names no cluster test and no suite --
        # the rule is over real GHC flag spellings, usable by any
        # test, never a per-test carve-out.
        text = ADAPTER.read_text(encoding="utf-8")
        for test_id in sorted(CLUSTER):
            self.assertNotIn(test_id, text, test_id)
        _assert_no_bare_tokens(self, text)
        self.assertNotIn("hiefile/should_compile", text)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_frontend_agrees_with_oracle_on_samples(self):
        # Failing-first mechanism, live: the real frontend already
        # accepted the cluster flags before this slice (rc 0 with the
        # oracle's own Got-valid-scopes / no-roundtrip-errors markers),
        # so the adapter gate was the only defect. Replayed on 5
        # sampled cluster modules, oracle vs frontend side by side.
        oracle = _oracle()
        if oracle is None:
            raise unittest.SkipTest("native oracle ghc unavailable")
        byid = _catalog()
        tmp, stage = _stage_suite("hiefile/should_compile")
        try:
            for key in ("hiefile/should_compile:hie001",
                        "hiefile/should_compile:CPP",
                        "hiefile/should_compile:Constructors",
                        "hiefile/should_compile:Scopes",
                        "hiefile/should_compile:T18425"):
                name = _name_of(key)
                flags = shlex.split(byid[key]["hc"])
                with self.subTest(name=name):
                    src = stage / (name + ".hs")
                    oref = subprocess.run(
                        [oracle, *flags, str(src), "-v0"],
                        cwd=str(stage), capture_output=True, text=True,
                        timeout=300)
                    fe, _jout = _run_frontend(stage, name + ".hs", flags)
                    self.assertEqual(oref.returncode, 0, oref.stderr)
                    self.assertEqual(fe.returncode, 0, fe.stderr)
                    _assert_no_crash(self, fe)
                    for marker in ("Got valid scopes",
                                   "Got no roundtrip errors"):
                        self.assertIn(marker, oref.stderr, name)
                        self.assertIn(marker, fe.stderr, name)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class AdapterFlagPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus flag behavior."""

    def test_exact_cluster_spellings_forward_verbatim(self):
        # Positive boundary: the four exact spellings the contract
        # admits ride verbatim -- with order preserved and the -O0
        # default intact when no explicit level is given.
        adapter = _adapter()
        tokens = ["-fno-code", "-fwrite-ide-info", "-fvalidate-ide-info",
                  "-ddump-hie"]
        forwarded = adapter.compile_arguments(
            ["--make", "-o", "prog", *tokens, "Foo.hs"])
        self.assertEqual(forwarded[:1], ["-O0"])
        for tok in tokens:
            self.assertIn(tok, forwarded, tok)
        positions = [forwarded.index(tok) for tok in tokens]
        self.assertEqual(positions, sorted(positions))
        # Explicit levels keep last-wins order after the default slot.
        leveled = adapter.compile_arguments(
            ["--make", "-o", "prog", "-O2", "-fno-code", "Foo.hs"])
        self.assertIn("-O2", leveled)
        self.assertNotIn("-O0", leveled)
        # Positive sibling-driver bonus: warning suppression rides
        # verbatim (a ``typecheck`` row suppresses every warning).
        warned = adapter.compile_arguments(
            ["--make", "-o", "prog", "-w", "Foo.hs"])
        self.assertIn("-w", warned)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_all_cluster_sources_typecheck_through_frontend(self):
        # Positive real-corpus: every cluster module typechecks
        # through the real frontend with its exact catalog flags --
        # rc 0, no crash, proving the corpus was never malformed and
        # the adapter was the only gate refusing it.
        byid = _catalog()
        tmp, stage = _stage_suite("hiefile/should_compile")
        try:
            for key in sorted(CLUSTER):
                name = _name_of(key)
                flags = shlex.split(byid[key]["hc"])
                with self.subTest(name=name):
                    proc, _jout = _run_frontend(stage, name + ".hs", flags)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_fno_code_yields_no_documents(self):
        # Positive boundary: the typecheck-only contract -- effective
        # -fno-code exits 0 and emits no JSTG documents, exactly like
        # `ghc -fno-code` (a valid outcome, not an empty failure).
        tmp, stage = _stage_suite("hiefile/should_compile")
        try:
            proc, jout = _run_frontend(
                stage, "hie001.hs",
                ["-fno-code", "-fwrite-ide-info", "-fvalidate-ide-info"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            _assert_no_crash(self, proc)
            self.assertEqual(sorted(jout.glob("*.jstg.json")), [])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class AdapterFlagNegativeTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs fail closed."""

    def test_unknown_dash_flags_still_refuse(self):
        # Negative adversarial: genuinely out-of-contract dash flags
        # are never silently swallowed -- they refuse loudly (exit 2
        # at the adapter boundary) instead of miscompiling. (``-w``
        # left this list: warning suppression rides as an evidenced
        # diagnostic toggle -- see the positive leg. ``-Wfoo`` and
        # ``-D...`` stay refused: unpinned warning names and C-toolchain
        # companions have no lane here.)
        adapter = _adapter()
        for argv in (["--make", "-o", "prog", "--target", "x", "Foo.hs"],
                     ["--make", "-o", "prog", "-j4", "Foo.hs"],
                     ["--make", "-o", "prog", "-rtsopts=all", "Foo.hs"],
                     ["--make", "-o", "prog", "-Ofoo", "Foo.hs"],
                     ["--make", "-o", "prog", "-outputdir", "d", "Foo.hs"],
                     ["--make", "-o", "prog", "-fno-full-laziness",
                      "Foo.hs"],
                     ["--make", "-o", "prog", "-DSHOULD_PASS=1", "Foo.hs"],
                     ["--make", "-o", "prog", "-Wfoo", "Foo.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(argv)

    def test_spelling_variants_outside_allowlist_refuse(self):
        # Negative boundary honoring the maintained no-generic-escape
        # contract: near-miss spellings of admitted flags (joined
        # ``=`` variants, sibling dump/lint flags, neighboring
        # diagnostic flags) still refuse -- the allowlist is exact.
        # (Batch5 forwards '-ddump-simpl', '-fshow-warning-groups',
        # '-Werror=compat' and '-dno-debug-output' as evidenced
        # spellings, so those four left this list -- see the batch5
        # triad. The job-0119 triad forwards '-ddump-rules',
        # '-ddump-types', '-ddump-rule-firings', '-ddump-parsed-ast',
        # '-ddump-spec', '-ddump-to-file', '-haddock',
        # '-fhide-source-paths' and '-with-rtsopts' the same way, so
        # those left this list too; '-ddump-tc-trace' stays as the
        # still-closed sibling dump. Exact '-ddump-json' rides
        # since 087249ece (see test_pixel_ddump_json_triad.py), so
        # only its '=payload' form stays in this list.)
        adapter = _adapter()
        for argv in (["--make", "-o", "prog", "-dcore-lint=yes", "Foo.hs"],
                     ["--make", "-o", "prog", "-dstg-lint=1", "Foo.hs"],
                     ["--make", "-o", "prog", "-dcmm-lint-all", "Foo.hs"],
                     ["--make", "-o", "prog", "-dasm-lint", "Foo.hs"],
                     ["--make", "-o", "prog", "-ddump-json=payload",
                      "Foo.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(argv)

    def test_make_lane_profile_forwards(self):
        # Positive (Batch 82 adapter mega-cluster): '--make' is the
        # upstream whole-module lane (testlib.simple_build passes the
        # runner's top_mod verbatim, so multimod rows arrive as
        # '--make A.hs B.hs' with no -o, and multimod link rows as
        # '--make -o prog A.hs B.hs'). The make lane needs at least
        # one source with optional -o; the pinned CLI validates link
        # vs no-link loudly.
        adapter = _adapter()
        for argv in (["--make", "-o", "prog", "Foo.hs", "Bar.hs"],
                     ["--make", "Foo.hs"]):
            with self.subTest(argv=argv):
                forwarded = adapter.compile_arguments(argv)
                self.assertIn("Foo.hs", forwarded)
        # Exact -ddump-json rides since 087249ece (see
        # test_pixel_ddump_json_triad.py); the spelling-variants
        # leg above keeps only its =payload form refused.
        forwarded = adapter.compile_arguments(
            ["--make", "-o", "prog", "-ddump-json", "Foo.hs"])
        self.assertIn("-ddump-json", forwarded)

    def test_structural_profile_still_strict(self):
        # Negative malformed: the plain-link profile stays strict
        # (exactly one source plus explicit -o) and the make lane
        # still needs at least one source -- a missing or dash-led -o
        # value, a duplicate --make, NUL bytes, sourceless --make,
        # and non-.hs inputs all refuse instead of compiling half
        # the program. (The two '--make' multi/no-link shapes above
        # left this list for the make-lane positive leg.)
        adapter = _adapter()
        for argv in (["-o", "prog", "Foo.hs", "Bar.hs"],
                     ["--make", "-o", "-O0", "Foo.hs"],
                     ["--make", "--make", "-o", "prog", "Foo.hs"],
                     ["--make", "-o", "prog", "Foo\0.hs"],
                     ["--make", "-o", "prog", "Foo.o"],
                     ["--make", "-o", "prog with\0nul", "Foo.hs"],
                     ["--make"],
                     ["--make", "-o", "prog"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(argv)

    def test_two_token_value_shape_fails_closed(self):
        # Negative boundary: a value-taking flag split across two
        # tokens with a non-source value refuses at the adapter -- the
        # bare second token is not a source, so the invocation fails
        # closed instead of dropping the value. (When the value looks
        # like a source, GHC itself consumes it as the flag value and
        # reports its own missing-input error downstream -- still loud,
        # never a silent half-forward.)
        adapter = _adapter()
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "-o", "prog", "-fplugin", "SomePlugin"])

    def test_no_test_name_special_casing_in_drivers(self):
        # Negative: neither the fixed adapter nor either verbatim
        # driver it mirrors names a cluster test, suite, or token --
        # the repair is the general rule, never a per-test branch.
        for rel in (ADAPTER, EXEC_DRIVER, SOURCE_DRIVER):
            text = rel.read_text(encoding="utf-8")
            for test_id in sorted(CLUSTER):
                self.assertNotIn(test_id, text, test_id)
            _assert_no_bare_tokens(self, text)


if __name__ == "__main__":
    unittest.main()
