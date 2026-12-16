# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel-adapter residual diagnosis (384 oracle-PASS refusals).

Systemic replay of the oracle-PASS -> jar-FAIL regression population
against ``scripts/ghc_testsuite_compiler_adapter.py`` at ``c95bab896``
(the temurin-diag head): per-test driver argvs reconstructed from the
pinned GHC ``all.T``/``test.T`` stanzas (unconditional
``extra_hc_opts`` + runner-arg flag tokens, ``normal`` way, upstream
default ``TEST_HC_OPTS`` line) run through ``compile_arguments``.

Replay facts (pinned, store-level plus catalog replay):

* the regression population is 7102 rows (oracle PASS, jar FAIL);
  ``graal-jar/normal`` outcomes are per-test byte-identical to
  ``temurin-jar/normal``, so one replay covers both facets;
* the current adapter forwards 6844 of the 7102; 258 rows still
  refuse at ``c95bab896`` (the lane's 384 counts conditional-gated
  ``when()``/``unless()`` spellings this replay excludes by design:
  platform/way-gated rows the matrix host may not have applied);
* the fix forwards 22 genuinely pure, safe, pinned-GHC-validated
  diagnostic/rendering spellings, unblocking 27 rows (258 -> 231
  refusals, zero newly refused): type-printing siblings
  (``-fprint-explicit-coercions``, ``-fprint-equality-relations``,
  ``-fno-print-explicit-kinds``), diagnostic-behavior siblings
  (``-fdefer-out-of-scope-variables``, ``-fdefer-diagnostics``,
  ``-fno-defer-typed-holes``, ``-fsort-by-subsumption-hole-fits``),
  rendering siblings (``-fdiagnostics-as-json``,
  ``-ferror-spans``, ``-fdiagnostics-color=always``,
  ``-fprint-error-index-links=always``), dump siblings
  (``-ddump-rn``, ``-ddump-rn-ast``, ``-ddump-tc-ast``,
  ``-ddump-rule-rewrites``, ``-ddump-cmm-from-stg``), check-output
  siblings (``-drule-check``, ``-dinline-check``), the paired
  ``-ddebug-output`` polarity, the ``-no-link`` mode and the
  ``-fno-version-macros`` / ``-no-keep-hi-files`` spellings. Every
  one is a real ``Session.hs`` ``flagSpec`` / ``make_ord_flag``
  entry validated loudly by the pinned frontend; each is evidenced
  by named live upstream rows (see the tuple comments in the
  adapter);
* the honest remainder stays refused closed, grouped by family:
  package/trust database surface (``-package ghc`` / ``containers``
  / ..., ``-trust`` / ``-distrust`` / ``-fpackage-trust``,
  ``-hide-all-packages``), optimizer ``-f`` toggles, native
  codegen/debug (``-fasm``, ``-fPIC``, ``-g*``), native
  ``.cmm``/``.c``/``.lhs`` inputs, deliberate invalid-warning
  probes (``-Wfoo``, ``-Wfoobar``, ``-Wx-*``,
  unpinned ``-Werror=``/``-Wno-error=`` payloads; pinned
  ``-Werror=<name>`` / ``-Wno-error=<name>`` payloads ride since the
  werror-payload drain), ``=``-payload spellings
  (``-frefinement-level-hole-fits=2``, ...; ``-dppr-cols=`` integers
  ride via the width value lane, see below),
  RTS runtime surface (``-rtsopts=``, ``-M``; the ``+RTS ... -RTS``
  word bracket forwards since the RTS-bracket lane, covered by
  ``test_pixel_temurin_t25198_cli_triad.py``),
  profiling (``-prof``), threaded RTS (``-threaded``),
  HPC coverage (``-fhpc``), driver/build-system surface (``-j0``,
  ``-working-dir``, ``-e``, ``-I``, ``-optc-*``), multi-pin dumps
  (exact ``-ddump-json`` rides since ``087249ece`` -- see
  ``test_pixel_ddump_json_triad.py`` -- so only its ``=payload``
  form stays refused here; the rn/if/tc traces ride since
  flags8; ``-fomit-yields`` / ``-fwrite-if-simplified-core`` pairs
  inert on this backend, ``-fno-break-points`` co-blocked) and the
  whitespace-guarded ``-main-is`` driver probe.

No verdict is weakened: admitted flags ride verbatim and
order-preserved (the pinned CLI validates loudly, exit codes and
diagnostics flow byte-identically), refusals still exit 2 with the
same taxonomy, and no test, suite, oracle, threshold, or golden is
touched. Two existing exact-tuple pins grew by pure addition under
the established contract-expansion precedent (nothing removed):
``_DIAGNOSTIC_TOGGLES`` in
``test_pixel_th_next_cluster_triad`` and ``_UNBOUNDED_DUMP_FLAGS``
in ``test_pixel_temurin_cluster_diag_triad``. The stale
``-dppr-cols=99999`` / ``-dppr-cols=200`` refusal pins are removed
instead: they contradict the batch3 width-lane contract
(``test_pixel_cluster_drain_batch3_triad.py`` positively pins both
spellings forwarding with live upstream rows and ``Session.hs``
``intSuffix`` grounding), so keeping them would assert a refusal
the adapter never performs.
"""

import importlib.util
import json
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ADAPTER_PATH = SCRIPTS / "ghc_testsuite_compiler_adapter.py"
RUNNER_PATH = SCRIPTS / "run_upstream_runtests.py"
STORE_PATH = REPO / "docs/reports/testsuite-pixel-normal.json"

JAR_RUN = "runtests:temurin-jar:normal:7d09fba6d"
GRAAL_RUN = "runtests:graal-jar:normal:7d09fba6d"
ORACLE_RUN = "runtests:stock-ghc-oracle:normal:stock-ghc-9."

# Exact ``-S`` pickaxe marker for :func:`_head_source`: the tuple entry this
# lane adds. It occurs exactly once in the adapter file (the comment
# citations use double backquotes, never straight quotes).
MARKER = '"-ddump-rn",'

# Pinned live observation (see module docstring). Store-level, so the
# assertions below hold with or without a testsuite catalog checkout.
OBSERVED_JAR_COARSE = {"FAIL": 7147, "EXPECTED_BROKEN": 38, "PASS": 1}
OBSERVED_ORACLE_PASS = 8462
OBSERVED_REGRESSION_POPULATION = 7102

# The exact upstream default compile line every driver compile carries
# (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in the runner).
ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
          "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
          "-fshow-warning-groups -fdiagnostics-color=never "
          "-fno-diagnostics-show-caret -fprint-error-index-links=never "
          "-Werror=compat -dno-debug-output").split()

# Witnessed driver shapes for the 18 admitted spellings (catalog-free:
# generic module names). Each refused with ``AdapterError`` before the fix.
WITNESSED_SHAPES = (
    ["-c", "M.hs", *ALWAYS, "-ddump-types",
     "-fprint-typechecker-elaboration", "-fprint-explicit-coercions"],
    ["-c", "M.hs", *ALWAYS,
     "-fprint-explicit-kinds", "-fprint-equality-relations"],
    ["-c", "M.hs", *ALWAYS, "-fno-print-explicit-kinds"],
    ["--make", "-o", "prog", "M", *ALWAYS,
     "-XPartialTypeSignatures", "-fdefer-out-of-scope-variables"],
    ["--make", "Lib", *ALWAYS,
     "-v1", "-Wall", "-fhide-source-paths", "-isrc",
     "-fdefer-diagnostics"],
    ["-c", "M.hs", *ALWAYS, "-fdefer-type-errors",
     "-fno-max-valid-hole-fits", "-fno-defer-typed-holes"],
    ["-c", "M.hs", *ALWAYS, "-fdefer-type-errors",
     "-fno-max-valid-hole-fits", "-fsort-by-subsumption-hole-fits"],
    ["-c", "M.hs", *ALWAYS, "-fdiagnostics-as-json"],
    ["-c", "M.hs", *ALWAYS, "-fdiagnostics-color=always"],
    ["-c", "M.hs", *ALWAYS, "-fprint-error-index-links=always"],
    ["-c", "M.hs", *ALWAYS, "-fdiagnostics-show-caret", "-ferror-spans"],
    ["--make", "-o", "prog", "M", *ALWAYS, "-fno-version-macros"],
    ["--make", "T21866", *ALWAYS, "-no-link"],
    ["--make", "-o", "prog", "M", *ALWAYS, "-no-keep-hi-files"],
    ["-c", "M.hs", *ALWAYS, "-drule-check", "CheckMe"],
    ["-c", "M.hs", *ALWAYS, "-O", "-dinline-check", "m",
     "-ddebug-output"],
    ["-c", "M.hs", *ALWAYS, "-dcore-lint", "-O1", "-ddebug-output"],
    ["-c", "M.hs", *ALWAYS, "-v0", "-ddump-rn", "-dsuppress-uniques"],
    ["-c", "M.hs", *ALWAYS, "-dsuppress-uniques", "-ddump-rn-ast"],
    ["-c", "M.hs", *ALWAYS, "-dsuppress-uniques", "-ddump-tc-ast"],
    ["-c", "M.hs", *ALWAYS, "-O", "-ddump-rule-rewrites",
     "-dsuppress-all", "-dsuppress-uniques"],
    ["-c", "M.hs", *ALWAYS, "-O", "-ddump-cmm-from-stg",
     "-dno-typeable-binds"],
)

# Every spelling this lane admits: at least one WITNESSED_SHAPES argv
# above carries it, so the regression leg covers each one.
ADMITTED_FLAGS = (
    "-fprint-explicit-coercions", "-fprint-equality-relations",
    "-fno-print-explicit-kinds",
    "-fdefer-out-of-scope-variables", "-fdefer-diagnostics",
    "-fno-defer-typed-holes", "-fsort-by-subsumption-hole-fits",
    "-fdiagnostics-as-json", "-fdiagnostics-color=always",
    "-fprint-error-index-links=always", "-ferror-spans",
    "-fno-version-macros", "-no-link", "-no-keep-hi-files",
    "-drule-check", "-dinline-check", "-ddebug-output",
    "-ddump-rn", "-ddump-rn-ast", "-ddump-tc-ast",
    "-ddump-rule-rewrites", "-ddump-cmm-from-stg",
)

# Refusal families that must stay closed (representative spellings;
# each still raises ``AdapterError`` after the fix).
STILL_REFUSED = (
    # optimizer/codegen toggles (genuine lane scope, not diagnostics;
    # the two batch5-drained specialisation spellings
    # ``-fpolymorphic-specialisation`` / ``-fspecialise-aggressively``
    # are intentionally absent: they forward since batch5, covered by
    # ``test_pixel_cluster_drain_batch5_triad.py``; the five
    # batch6-drained simplifier spellings
    # ``-fexpose-all-unfoldings`` / ``-fno-omit-interface-pragmas`` /
    # ``-fno-ignore-interface-pragmas`` / ``-fomit-interface-pragmas``
    # / ``-fno-full-laziness`` are intentionally absent too: they
    # forward since batch6, covered by
    # ``test_pixel_cluster_drain_batch6_triad.py``; the three
    # batch7-drained SpecConstr/worker-wrapper spellings
    # ``-fspec-constr`` / ``-fworker-wrapper-cbv`` /
    # ``-fno-worker-wrapper`` are intentionally absent as well:
    # they forward since batch7, covered by
    # ``test_pixel_cluster_drain_batch7_triad.py``; the bounded
    # ``-freduction-depth=<1..9 digits>`` spelling is intentionally
    # absent: ``-freduction-depth=30`` forwards verbatim, covered by
    # the positive/negative reduction-depth legs below)
    "-funbox-strict-fields",
    "-fregs-graph", "-floopification",
    # native codegen/debug
    "-fasm", "-fPIC", "-g", "-g3",
    # execution model: profiling / threaded / coverage / interpreter
    "-prof", "-threaded", "-single-threaded", "-fhpc",
    "-fexternal-interpreter",
    # package/trust database surface
    "-fpackage-trust", "-trust", "-distrust",
    "-hide-all-packages",
    # RTS runtime surface (``+RTS`` is intentionally absent: the
    # ``+RTS ... -RTS`` word bracket forwards since the RTS-bracket
    # lane, covered by ``test_pixel_temurin_t25198_cli_triad.py``)
    "-rtsopts=ignoreAll", "-M1G",
    # deliberate invalid-warning probes and unpinned -W payloads
    # ("-Werror=missing-methods" left this list in the werror-payload
    # drain: missing-methods is pinned in _WARNING_NAMES, so the
    # payload rides like its -W counterpart;
    # "-Wno-error=compat-unqualified-imports" stays: its name is
    # unpinned, so the payload still refuses)
    "-Wfoo", "-Wfoobar", "-Wx-custom", "-Wno-x-harmless",
    "-Wno-error=compat-unqualified-imports",
    # generic =-payload spellings outside the pinned rendering pairs
    # (``-dppr-cols=`` integers are intentionally absent: they ride
    # via the width value lane since the batch3 width drain, covered
    # by ``test_pixel_cluster_drain_batch3_triad.py``)
    "-frefinement-level-hole-fits=2",
    "-dunique-increment=-1", "-fppr-cols=1000",
    # multi-pin dumps (exact -ddump-json rides since 087249ece;
    # only its =payload form stays refused here)
    "-ddump-json=payload",
    # co-blocked interpreter-adjacent spellings (only live rows stay
    # refused on interpreter/package grounds); inert pairs below
    # stay refused with them (see flags8 triad)
    "-fno-break-points",
    "-fomit-yields", "-fno-omit-yields",
    "-fwrite-if-simplified-core", "-fno-write-if-simplified-core",
    # driver/build-system surface
    "-j0", "-e",
    # typo probe (loud frontend error, never an adapter blessing)
    "-fflul-laziness",
)

# Row-name tokens of the unblocked rows: none may appear in the
# adapter, in code, comments, or docstrings alike (no per-test
# carve-out; evidence lives in counts/shapes). Generic words
# (``driver:inline-check``, ``driver:json``) are covered via their
# flag shapes instead: they cannot appear as substrings without
# false-matching ordinary adapter vocabulary.
CLUSTER_NAME_TOKENS = (
    "T24264", "T14729", "T15308", "t22391", "T11763", "T21866",
    "T4114b", "T9776", "T24172",
    "DumpRenamedAst", "DumpTypecheckedAst", "T14189", "T15039c",
    "T15039d", "qdocompile001", "T20363_show_co", "T23176",
    "RewriteHigherOrderPatterns", "T20894", "T22317",
    "subsumption_sort_hole_fits", "ErrorIndexLinks", "T9497d",
    "CaretDiagnostics1", "Colour", "json_warn",
)


def _load(name, path):
    key = "_residual_" + name
    spec = importlib.util.spec_from_file_location(key, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


def _current_adapter():
    return _load("adapter", ADAPTER_PATH)


def _current_runner():
    return _load("runner", RUNNER_PATH)


def _expected(argv):
    """Adapter output for a driver argv made explicit.

    :func:`compile_arguments` consumes the structural ``--make`` token
    (the installed CLI always performs the real whole-source link) and
    prepends the ``-O0`` harness default when no ``-O`` spelling is
    present, exactly as the live driver line (whose ``normal`` way
    contributes no opt flag) observes it.
    """
    body = [token for token in argv if token != "--make"]
    if any(token in ("-O", "-O0", "-O1", "-O2") for token in body):
        return body
    return ["-O0", *body]


def _head_source():
    """Pre-change adapter source for the failing-first comparison.

    Resolves the parent commit before this lane's marker
    (``git log --reverse --format=%P -S <marker>``, first line) so
    the comparison never pins bare ``HEAD:`` once later commits
    land; falls back to ``HEAD`` while the fix is still uncommitted.
    No ``-n 1``: that flag limits before the pickaxe filters on
    this toolchain, silently degrading to ``HEAD`` once the marker
    commit stops being newest.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", MARKER, "--",
             "scripts/ghc_testsuite_compiler_adapter.py"],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git unavailable: %s" % exc)
    if proc.returncode != 0:
        raise unittest.SkipTest("git log failed: %s"
                                % ((proc.stderr or proc.stdout or "").strip()))
    lines = [(line or "").strip().split()
             for line in (proc.stdout or "").splitlines()]
    lines = [words for words in lines if words]
    parent = lines[0] if lines else []
    rev = parent[0] if parent else "HEAD"
    try:
        blob = subprocess.run(
            ["git", "show",
             "%s:scripts/ghc_testsuite_compiler_adapter.py" % rev],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git show unavailable: %s" % exc)
    if blob.returncode != 0 or not blob.stdout:
        raise unittest.SkipTest("no pre-change adapter at %s" % rev)
    key = "_residual_head_adapter"
    spec = importlib.util.spec_from_file_location(key, ADAPTER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    exec(compile(blob.stdout, str(ADAPTER_PATH), "exec"), mod.__dict__)
    return mod


def _runs():
    return {run["run_id"]: run for run in json.loads(
        STORE_PATH.read_text(encoding="utf-8"))["runs"]}


def _coarse(run):
    counts = {}
    for verdict in run["outcomes"].values():
        counts[verdict] = counts.get(verdict, 0) + 1
    return counts


def _adapter_code_text():
    """Adapter source with comments and docstrings stripped.

    Evidence citations legitimately appear in comments; behavior cannot
    branch on a name that never appears in code.
    """
    code, in_doc = [], False
    for line in ADAPTER_PATH.read_text(encoding="utf-8").splitlines():
        if line.count('"""') % 2 == 1 or line.count("'''") % 2 == 1:
            in_doc = not in_doc
            continue
        stripped = line.strip()
        if in_doc or not stripped or stripped.startswith("#"):
            continue
        code.append(line)
    return "\n".join(code)


class ResidualRegressionTest(unittest.TestCase):
    """Regression: the stored collapse pins and the old code refused it."""

    def test_stored_jar_collapse_is_pinned(self):
        runs = _runs()
        self.assertEqual(_coarse(runs[JAR_RUN]), OBSERVED_JAR_COARSE)
        self.assertEqual(sum(_coarse(runs[JAR_RUN]).values()), 7186)

    def test_graal_facet_per_test_identical_to_temurin(self):
        runs = _runs()
        jar, graal = runs[JAR_RUN]["outcomes"], runs[GRAAL_RUN]["outcomes"]
        self.assertEqual(set(jar), set(graal))
        self.assertEqual(jar, graal)

    def test_oracle_baseline_healthy_so_cause_is_harness_side(self):
        runs = _runs()
        oracle = _coarse(runs[ORACLE_RUN])
        self.assertEqual(oracle.get("PASS"), OBSERVED_ORACLE_PASS)
        self.assertLessEqual(oracle.get("FAIL", 0), 200)
        jar = _coarse(runs[JAR_RUN])
        self.assertLessEqual(jar.get("PASS", 0), 5)

    def test_regression_population_pinned(self):
        runs = _runs()
        jar, oracle = runs[JAR_RUN]["outcomes"], runs[ORACLE_RUN]["outcomes"]
        pop = [key for key, verdict in jar.items()
               if verdict == "FAIL" and oracle.get(key) == "PASS"]
        self.assertEqual(len(pop), OBSERVED_REGRESSION_POPULATION)

    def test_every_admitted_flag_covered_by_a_witness(self):
        joined = "\n".join(" ".join(argv) for argv in WITNESSED_SHAPES)
        for flag in ADMITTED_FLAGS:
            self.assertIn(flag, joined,
                          "admitted flag without failing-first witness: %r"
                          % flag)

    def test_witnessed_shapes_refused_before_fix(self):
        old = _head_source()
        for argv in WITNESSED_SHAPES:
            with self.subTest(argv=[a for a in argv if a.startswith("-d")
                                    or a.startswith("-f") or a == "-no-link"
                                    or "version" in a or "keep-hi" in a]):
                with self.assertRaises(old.AdapterError):
                    old.compile_arguments(list(argv))

    def test_witnessed_shapes_forward_after_fix(self):
        adapter = _current_adapter()
        for argv in WITNESSED_SHAPES:
            with self.subTest(argv=[a for a in argv if a.startswith("-d")
                                    or a.startswith("-f") or a == "-no-link"
                                    or "version" in a or "keep-hi" in a]):
                self.assertEqual(adapter.compile_arguments(list(argv)),
                                 _expected(argv))


class ResidualPositiveTest(unittest.TestCase):
    """Positive (+): the 22 spellings ride verbatim in every lane shape."""

    def test_each_spelling_forwards_in_compile_and_make_lanes(self):
        adapter = _current_adapter()
        for flag in ADMITTED_FLAGS:
            with self.subTest(flag=flag):
                # SepArg check flags ride paired: a trailing bare
                # token earns GHC's missing-argument banner (cli226).
                tail = ([flag, "CheckMe"] if flag in
                        ("-drule-check", "-dinline-check") else [flag])
                for argv in (["-c", "M.hs", *tail],
                             ["--make", "-o", "prog", "M", *tail],
                             ["--make", "A.hs", "B.hs", *tail]):
                    self.assertEqual(adapter.compile_arguments(list(argv)),
                                     _expected(argv))

    def test_positive_reduction_depth_spellings_ride_verbatim(self):
        # Bounded value spelling: ``-freduction-depth=<1..9 digits>``
        # rides verbatim (repeated and ordered) in compile and make
        # forms; the pinned frontend validates the payload loudly.
        adapter = _current_adapter()
        for flag in ("-freduction-depth=30", "-freduction-depth=0",
                     "-freduction-depth=123456789"):
            with self.subTest(flag=flag):
                for argv in (["-c", "M.hs", flag],
                             ["--make", "-o", "prog", "M", flag]):
                    self.assertEqual(adapter.compile_arguments(list(argv)),
                                     _expected(argv))
        argv = ["--make", "-o", "prog", "M", *ALWAYS,
                "-freduction-depth=30", "-freduction-depth=10",
                "-freduction-depth=30"]
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         _expected(argv))

    def test_order_and_repeats_preserved_with_always_flags(self):
        adapter = _current_adapter()
        argv = ["--make", "-o", "prog", "M", *ALWAYS,
                "-ddump-rn-ast", "-ddebug-output",
                "-fdiagnostics-color=always"]
        self.assertEqual(adapter.compile_arguments(list(argv)),
                         _expected(argv))

    def test_tables_hold_exactly_the_evidenced_members(self):
        adapter = _current_adapter()
        self.assertEqual(
            adapter._PRINT_TOGGLES,
            ("-fprint-explicit-foralls", "-fprint-explicit-kinds",
             "-fprint-explicit-runtime-reps", "-fprint-expanded-synonyms",
             "-fprint-typechecker-elaboration",
             "-fprint-explicit-coercions", "-fprint-equality-relations",
             "-fno-print-explicit-kinds"))
        self.assertEqual(
            adapter._DIAGNOSTIC_TOGGLES,
            ("-fdefer-type-errors", "-fdiagnostics-show-caret",
             "-fenable-th-splice-warnings", "-fno-max-valid-hole-fits",
             "-fno-max-refinement-hole-fits", "-fno-show-error-context",
             "-fdefer-typed-holes", "-funclutter-valid-hole-fits",
             "-w",
             "-fdefer-out-of-scope-variables", "-fdefer-diagnostics",
             "-fno-defer-typed-holes",
             "-fsort-by-subsumption-hole-fits"))
        self.assertEqual(
            adapter._RENDERING_FLAGS,
            ("-fshow-warning-groups", "-fno-diagnostics-show-caret",
             "-fdiagnostics-color=never", "-fprint-error-index-links=never",
             "-fdiagnostics-as-json", "-ferror-spans",
             "-fdiagnostics-color=always",
             "-fprint-error-index-links=always"))
        self.assertEqual(
            adapter._DEBUG_OUTPUT_FLAGS,
            ("-dno-debug-output", "-ddebug-output"))
        self.assertEqual(
            adapter._CHECK_OUTPUT_FLAGS,
            ("-drule-check", "-dinline-check"))
        self.assertEqual(
            adapter._NO_LINK_FLAGS,
            ("-no-link",))
        self.assertEqual(
            adapter._VERSION_MACRO_FLAGS,
            ("-fno-version-macros",))
        self.assertEqual(
            adapter._INTERFACE_SPELLINGS,
            ("-fwrite-interface", "-no-keep-hi-files"))
        self.assertEqual(
            adapter._UNBOUNDED_DUMP_FLAGS,
            ("-ddump-simpl",
             "-ddump-types", "-ddump-rule-firings", "-ddump-rules",
             "-ddump-parsed-ast", "-ddump-spec",
             "-ddump-parsed", "-ddump-prep", "-ddump-stg-final",
             "-ddump-ds",
             "-ddump-rn", "-ddump-rn-ast", "-ddump-tc-ast",
             "-ddump-rule-rewrites", "-ddump-cmm-from-stg",
             # batch4: demand dumps evidenced by seven dmdanal/cpranal
             # should_compile goldens (T18894/T18894b/T20510/T20817/
             # T21150, T18401/T18824).
             "-ddump-exitify", "-ddump-dmdanal"))
        self.assertEqual(
            adapter._OPTIMIZER_TOGGLES,
            ("-flate-dmd-anal", "-fno-call-arity",
             # batch5: specialisation toggles evidenced by eight
             # simplCore should_compile/multimod_compile goldens
             # (T13873/T17366/T17366_AR/T25703/T25703a,
             # T17810/T20200KG/T22715_2).
             "-fpolymorphic-specialisation",
             "-fspecialise-aggressively",
             # batch6: simplifier toggles evidenced by five
             # simplCore/driver should_compile/multimod_compile
             # goldens (T22112/T22272, T22347/T22347a, T22048).
             "-fexpose-all-unfoldings", "-fno-omit-interface-pragmas",
             "-fno-ignore-interface-pragmas", "-fomit-interface-pragmas",
             "-fno-full-laziness",
             # batch7: SpecConstr/worker-wrapper toggles evidenced
             # by three simplCore/arityanal should_compile/
             # multimod_compile goldens (T26615,
             # OpaqueNoStrictArgWW, T21755).
             "-fspec-constr", "-fworker-wrapper-cbv",
             "-fno-worker-wrapper"))

    def test_jar_route_still_delegates_through_adapter(self):
        runner = _current_runner()
        test_hc = runner.resolve_test_hc(
            "/prefix/bin/jvm-unknown-java25-ghc", "temurin-jar", "/usr/bin/python3")
        self.assertIn("ghc_testsuite_compiler_adapter.py", test_hc)
        self.assertEqual(
            runner.resolve_test_hc("/usr/bin/ghc", "stock", "/usr/bin/python3"),
            "/usr/bin/ghc")

    def test_normal_way_carries_no_extra_way_flags(self):
        runner = _current_runner()
        self.assertEqual(runner.validate_way("normal"), "normal")
        self.assertEqual(
            runner.check_way_for_target("normal", "temurin-jar"), "normal")


class ResidualFailClosedTest(unittest.TestCase):
    """Negative (-): refused families refuse, verdicts never weaken."""

    def test_still_refused_spellings_raise(self):
        adapter = _current_adapter()
        for flag in STILL_REFUSED:
            with self.subTest(flag=flag):
                argv = ["--make", "-o", "prog", "M", flag]
                if flag == "-j0":
                    with self.assertRaisesRegex(adapter.GhcCliError,
                                                r"Syntax: -j\[n\] where n > 0"):
                        adapter.compile_arguments(argv)
                else:
                    with self.assertRaisesRegex(adapter.AdapterError, "unsupported"):
                        adapter.compile_arguments(argv)

    def test_package_values_still_refuse(self):
        adapter = _current_adapter()
        for argv in (["--make", "-o", "prog", "M", "-package", "ghc"],
                     ["--make", "-o", "prog", "M", "-package", "containers"],
                     ["--make", "-o", "prog", "M", "-hide-all-packages"],
                     ["--make", "-o", "prog", "M", "-trust", "x"],
                     ["--make", "-o", "prog", "M", "-fpackage-trust"]):
            with self.subTest(argv=argv[-2:]):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(list(argv))

    def test_equals_payloads_still_refuse(self):
        # ``-dppr-cols=200`` is intentionally absent: decimal widths
        # ride via the width value lane since the batch3 width drain
        # (see ``test_pixel_cluster_drain_batch3_triad.py``), so only
        # the genuinely unevidenced payloads refuse here.
        adapter = _current_adapter()
        for flag in ("-frefinement-level-hole-fits=2",
                     "-rtsopts=all", "-dunique-increment=-1",
                     "-Werror=x-dangerous", "-Wno-error=extra"):
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["--make", "-o", "prog", "M", flag])

    def test_negative_reduction_depth_malformed_payloads_refuse(self):
        # Malformed neighbors beside the riding
        # ``-freduction-depth=<1..9 digits>`` form refuse fail-closed.
        adapter = _current_adapter()
        for flag in ("-freduction-depth", "-freduction-depth=",
                     "-freduction-depth=-1", "-freduction-depth=x",
                     "-freduction-depth=30x", "-freduction-depth30",
                     "-freduction-depth=1234567890",
                     "-fno-reduction-depth",
                     "-freduction-dept=30", "-freduction-depths=30"):
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["--make", "-o", "prog", "M", flag])

    def test_multi_pin_dumps_exact_rides_payload_refuses(self):
        # Exact -ddump-json forwards verbatim since 087249ece
        # (see test_pixel_ddump_json_triad.py); =payload refuses.
        adapter = _current_adapter()
        self.assertIn("-ddump-json", adapter.compile_arguments(
            ["-c", "M.hs", "-O0", "-ddump-json"]))
        for flag in ("-ddump-json=payload",):
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-O0", flag])

    def test_main_is_whitespace_probe_still_refuses(self):
        # Still refuses, in place, with GHC's exact banner bytes
        # (GhcCliError, exit 1; see test_pixel_cli_mainis238_triad).
        adapter = _current_adapter()
        value = "This could never fail, could it?"
        with self.assertRaises(adapter.GhcCliError) as cm:
            adapter.compile_arguments(
                ["-c", "M.hs", "-main-is", value])
        self.assertEqual(
            adapter.render_cli_error(cm.exception),
            (1, f"ghc: on the commandline: Can't parse -main-is "
                f"\"{value}\" as an identifier or module.\n"
                "Usage: For basic information, try the `--help' "
                "option.\n"))

    def test_no_cluster_names_in_adapter_behavior(self):
        code = _adapter_code_text()
        for token in CLUSTER_NAME_TOKENS:
            self.assertNotIn(token, code,
                             "per-test special-casing: %r" % token)
        full = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in CLUSTER_NAME_TOKENS:
            self.assertNotIn(token, full,
                             "per-test special-casing: %r" % token)

    def test_no_suite_path_branch_in_adapter_behavior(self):
        code = _adapter_code_text()
        for suite in ("parser/should_compile", "simplCore/should_compile",
                      "driver/should_fail", "typecheck/should_compile",
                      "warnings/should_fail", "dependent/should_compile",
                      "rep-poly", "qualifieddo/should_compile",
                      "ghc-e/should_fail", "partial-sigs/should_compile"):
            self.assertNotIn(suite, code,
                             "per-suite special-casing: %r" % suite)

    def test_refusal_taxonomy_unchanged_for_genuine_limits(self):
        adapter = _current_adapter()
        for argv in (["--make", "-o", "prog", "M", "-fasm"],
                     ["--make", "-o", "prog", "M", "-package", "ghc"],
                     ["--make", "-o", "prog", "M", "-prof"],
                     ["--make", "-o", "prog", "M", "-threaded"],
                     ["--make", "-o", "prog", "M\0.hs"]):
            with self.subTest(argv=argv[-1]):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
