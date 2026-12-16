# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
Batch 82 adapter cluster 5 (``temurin-jar/normal`` full run at
``job-0100``: 10,463 upstream tests, 7,276 failures).

Cluster: once ``-c``, ``--make`` target words, bare ``-O``,
warning groups/names, ``-cpp`` and the diagnostic/print/lint/
interface/codegen tables rode (batches 2-4), the remaining harness
refusals from ``scripts/ghc_testsuite_compiler_adapter.py`` were the
upstream default ``TEST_HC_OPTS`` line itself plus four per-test flag
families -- not per-test semantics. Every driver compile carries the
default line ahead of per-test ``extra_hc_opts`` (upstream
``testlib.get_compiler_flags`` prepends
``config.compiler_always_flags``; ``testsuite/config/ghc`` splits the
runner's ``ghc_compiler_always_flags`` verbatim), so the first refused
default token -- ``-fno-dump-with-ways`` -- failed 7,091 compiles
before any compiler stage ran, masking eight further refused default
tokens behind it (``-no-user-package-db``, ``-rtsopts``,
``-fshow-warning-groups``, ``-fdiagnostics-color=never``,
``-fno-diagnostics-show-caret``, ``-fprint-error-index-links=never``,
``-Werror=compat``, ``-dno-debug-output``). Four per-test singletons
surfaced beside the mass failure: ``-ddump-simpl`` (x1),
``-M`` (x2), ``-no-hs-main`` (x1) and joined ``-iT17045`` (x1).

Root cause: ``compile_arguments`` knew the batch2-4 tables plus
``.hs``/target-word positionals, so every upstream
``testlib.simple_build`` shape carrying the default line or one of
the four families fail-closed with ``unsupported compiler flag``
before any compiler stage ran, even though the pinned real-GHC
frontend validates each spelling loudly. At the end of the same run,
upstream ``runtests.py:tabulate_metrics`` died with ``TypeError:
int() ... NoneType`` over the perf stats the failed compiles never
produced (a ``None`` metric value), before writing ``--junit`` /
``--summary-file`` -- leaving ``junit.xml`` 0 bytes and no
``summary.txt`` for the ingest.

Fix (general, zero test-name/symbol special-casing): the whole
upstream default ``TEST_HC_OPTS`` line rides verbatim via pinned
tables (``_DUMP_CONTROL_FLAGS``, ``_PACKAGE_DB_SUPPRESSION_FLAGS``,
``_RTS_LINK_FLAGS``, ``_RENDERING_FLAGS``, ``_WARNING_ERROR_FLAGS``,
``_DEBUG_OUTPUT_FLAGS`` -- each with a stated oracle-fidelity reason
in Note [Adapter upstream default TEST_HC_OPTS], validated loudly by
the pinned frontend, exactly like the native oracle run), and the
four evidenced families ride likewise: ``-fdump-with-ways`` pairs
``-fno-dump-with-ways``, ``-ddump-simpl`` rides as the evidenced
unbounded dump (dump output flows to ``comp.stderr`` for honest
golden comparison), ``-no-hs-main`` rides as the exact
testlib-appended C-source lane marker (``.cmm`` inputs still refuse
on the input itself), and joined ``-i<dir>`` rides by grammar
(``_is_include_dir``; evidenced by
``parser/should_compile:T17045b``). Truly unsupported modes fail
closed loudly and unchanged: dependency mode (``-M``: makefile-
dependency output, never a compile), ``.cmm``/``.lhs``/``.hs-boot``
inputs, ``--backpack``, ``-outputdir`` / ``-hidir`` / ``-odir``,
bare ``-i`` (which would clear the import path), the GHCi flag
(``-ignore-dot-ghci``), C-toolchain companions, unevidenced dumps,
unpinned/custom/payload ``-W``/``-f``/``-d`` shapes, ``+RTS`` and
unknown flags. Separately, ``scripts/run_upstream_runtests.py``
now guarantees its outputs (Note [Driver outputs are always
written]): after the driver exits, ``ensure_driver_outputs``
replaces any missing/empty/malformed ``junit.xml`` / ``summary.txt``
with minimal well-formed harness-error fallbacks and reports
nonzero; valid driver outputs are never touched.

Regression legs: the exact failing-first harness argv shapes --
the default-line mass shape (7,091 job-0100 failures, read off the
runner's own ``DEFAULT_COMPILER_ALWAYS_FLAGS``), T17045b's
``--make -iT17045 Test`` multimod shape, and T17339's
``-ddump-simpl -dsuppress-idinfo -dno-typeable-binds`` compile shape
-- refused before with ``unsupported ...`` and forward after. The
T17045b/T17339 shapes are cross-checked against the repo's own
testsuite catalog (independent evidence, not hand-written
expectations).

Positive (+) legs: the general repaired lanes -- dump-control pair
in every profile with order/repeats preserved, the full default line
(read off the runner module, so the leg fails if the line is edited
without updating the adapter) forwards through the ``-c``,
``--make`` link and ``--make`` multimod profiles, ``-no-hs-main``
rides the C-source lane shape, joined ``-i<dir>`` rides a sampled
grammar, ``-ddump-simpl`` combines with the suppression flags, the
``-O0`` default still applies exactly once when no opt level is
present, and the mega-combine of old and new shapes forwards.

Negative (-) legs: mixed admitted+refused invocations still refuse
(new flags beside closed ``-M`` / ``-ddump-json=payload`` /
``--backpack``; exact ``-ddump-json`` rides since ``087249ece`` --
see ``test_pixel_ddump_json_triad.py`` -- and ``-ddump-rules``
now rides -- see the job-0119 triad -- so that leg uses the
still-closed ``-ddump-json=payload`` sibling); ``-M``,
``.cmm``+``-no-hs-main``+``-outputdir``
(T9050 shape), ``--backpack``+``-outputdir``, bare ``-i``,
``-ignore-dot-ghci``, unevidenced dumps, neighbor payloads and
unknown flags refuse; sourceless ``-c`` / ``--make`` with new flags
still refuse; and the runner guarantee legs (missing/empty/corrupt
``junit.xml`` + missing ``summary.txt`` after a failed driver run
yield non-empty well-formed fallbacks ingesting as one honest
harness FAIL, while valid driver outputs pass through byte-identical
with rc preserved).

Execution note: all legs are in-process adapter/runner calls
(milliseconds), except the pinned-source existence legs which read
the pinned GHC 9.14.1 source tree (skipped when absent) and the
oracle-acceptance facts, which were verified once against upstream
sources (``testsuite/mk/test.mk`` TEST_HC_OPTS, ``testlib.simple_build``
command assembly and the ``-no-hs-main``/``-outputdir`` appends,
``testsuite/config/ghc`` always-flags split, ``runtests.py``
``tabulate_metrics`` ``int(None)`` crash shape, and the T17045b
all.T stanza) and are recorded here as documentation, not
re-executed.
"""

import importlib.util as _ilu
import json
import os
import sys
import tempfile
import unittest
import xml.etree.ElementTree as _ET
from pathlib import Path
from types import SimpleNamespace as _SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
RUNNER_PATH = REPO / "scripts" / "run_upstream_runtests.py"
CATALOG_PATH = REPO / "docs" / "testing" / "testsuite-catalog.json"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))


def _load_adapter():
    spec = _ilu.spec_from_file_location("batch5_cluster_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["batch5_cluster_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_runner():
    spec = _ilu.spec_from_file_location("batch5_cluster_runner",
                                        str(RUNNER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["batch5_cluster_runner"] = mod
    spec.loader.exec_module(mod)
    return mod


def _adapter_code_text():
    """Adapter source with comments and docstrings stripped.

    Evidence citations (member ids) legitimately appear in comments;
    behavior cannot branch on a name that never appears in code.
    The file uses only ``\"\"\"`` docstring fences, one per line.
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


# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting: {{compiler}} to_do srcname
# common-flags extra_hc_opts).
FAILING_FIRST = (
    # The job-0100 mass shape: every driver compile carries the full
    # default TEST_HC_OPTS line (upstream test.mk) ahead of per-test
    # flags; the first refused token failed 7,091 compiles. The line
    # is read off the runner module in the test (never pasted), so
    # this shape tracks the exact bytes the runner sends.
    ("TEST_HC_OPTS mass (job-0100: 7,091)",
     "scripts/run_upstream_runtests.py",
     ["--make", "-o", "MassShape", "MassShape",
      "-dcore-lint", "-dstg-lint", "-dcmm-lint",
      "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts",
      "-fno-warn-missed-specialisations", "-fshow-warning-groups",
      "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
      "-fprint-error-index-links=never", "-Werror=compat",
      "-dno-debug-output"]),
    # parser/should_compile:T17045b: multimod_compile with the
    # '-iT17045 Test' top-mod string ('--make -iT17045 Test' after
    # shell splitting) and '-v0' extra flags. The all.T stanza is the
    # pinned-source existence evidence (the top module is `Test`,
    # not a file named after the test).
    ("parser/should_compile:T17045b",
     "testsuite/tests/parser/should_compile/all.T",
     ["--make", "-iT17045", "Test", "-v0"]),
    # deriving/should_compile:T17339: compile with '-ddump-simpl
    # -dsuppress-idinfo -dno-typeable-binds' (the job-0100
    # -ddump-simpl singleton shape).
    ("deriving/should_compile:T17339",
     "testsuite/tests/deriving/should_compile/T17339.hs",
     ["-c", "T17339.hs", "-ddump-simpl",
      "-dsuppress-idinfo", "-dno-typeable-binds"]),
)


class Batch5RegressionTest(unittest.TestCase):
    """Regression: the exact failing-first harness argvs forward."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_regression_failing_first_argvs_forward(self):
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                # '--make' denotes the installed CLI's own
                # whole-source/module load and is consumed, never
                # forwarded; without an explicit opt level the
                # harness -O0 default is injected ahead. (The mass
                # shape and the T17045b/T17339 shapes carry no -O
                # flag, exactly like the live argvs.)
                if argv[0] == "--make":
                    want = ["-O0", *argv[1:]]
                else:
                    want = ["-O0", *argv]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), want)

    def test_regression_mass_shape_matches_runner_default_line(self):
        # The mass shape is not hand-pasted: it must equal the exact
        # bytes the runner sends on every compile.
        runner = _load_runner()
        live = runner.DEFAULT_COMPILER_ALWAYS_FLAGS.split()
        mass = FAILING_FIRST[0][2]
        self.assertEqual(mass[4:], live)
        self.assertIn("-fno-dump-with-ways", live)

    def test_regression_catalog_shapes_match(self):
        # The member shapes are not hand-pasted either: the repo's
        # own testsuite catalog (built from the pinned tree) records
        # T17045b's '-iT17045 Test' top-mod string with '-v0' extra
        # flags, and T17339's '-ddump-simpl -dsuppress-idinfo
        # -dno-typeable-binds' compile flags.
        catalog = json.loads(CATALOG_PATH.read_text(encoding="utf-8"))
        by_id = {entry["id"]: entry for entry in catalog["tests"]}
        t17045b = by_id["parser/should_compile:T17045b"]
        self.assertEqual(t17045b["mm"], "-iT17045 Test")
        self.assertEqual(t17045b["hc"], "-v0")
        t17339 = by_id["deriving/should_compile:T17339"]
        self.assertEqual(t17339["hc"], "-ddump-simpl -dsuppress-idinfo "
                                       "-dno-typeable-binds")

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is pinned tables plus one import-path
        # grammar, never a per-test allowlist. The '-iT17045 Test'
        # evidence string and the pre-existing T17339
        # normalization-table citation legitimately appear in adapter
        # comments; behavior cannot branch on a name that never
        # appears in code. T9050/T24224 have no surviving citation
        # and appear nowhere at all.
        code = _adapter_code_text()
        full = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in ("T17045b", "T17045", "T17339"):
            self.assertNotIn(token, code,
                             "per-test special-casing: %r" % token)
        for token in ("T9050", "T24224"):
            self.assertNotIn(token, full,
                             "per-test special-casing: %r" % token)
        # The general mechanism is pinned tables, not names.
        for table in ("_DUMP_CONTROL_FLAGS", "_UNBOUNDED_DUMP_FLAGS",
                      "_NO_HS_MAIN_FLAGS",
                      "_PACKAGE_DB_SUPPRESSION_FLAGS", "_RTS_LINK_FLAGS",
                      "_RENDERING_FLAGS", "_WARNING_ERROR_FLAGS",
                      "_DEBUG_OUTPUT_FLAGS"):
            self.assertIn(table, code, "missing general table %r" % table)
        self.assertIn("def _is_include_dir", code)

    def test_regression_pinned_sources_exist(self):
        # The cluster members are real upstream tests, not invented
        # shapes. Pinned-tree paths resolve under PINNED (skipped
        # when absent); the mass-shape row cites the in-repo runner
        # that defines the default line.
        adapter = self.adapter
        del adapter  # existence only; acceptance is covered above.
        for pid, src, _argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                if src.startswith("testsuite/"):
                    if not PINNED.is_dir():
                        self.skipTest("pinned GHC source absent")
                    target = PINNED / src
                else:
                    target = REPO / src
                if src.endswith("all.T"):
                    text = target.read_text(encoding="utf-8")
                    member = pid.split(":")[-1]
                    self.assertIn("test('%s'" % member, text,
                                  "pinned all.T lacks %s" % pid)
                    self.assertIn("-iT17045", text,
                                  "pinned all.T lacks the -i shape")
                else:
                    self.assertTrue(target.is_file(),
                                    "source missing: %s" % src)
        runner_text = (REPO / FAILING_FIRST[0][1]).read_text(
            encoding="utf-8")
        self.assertIn("-fno-dump-with-ways", runner_text)


class Batch5PositiveTest(unittest.TestCase):
    """Positive (+): the general repaired lanes."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()
        cls.runner = _load_runner()

    def test_positive_dump_control_pair_rides_every_profile(self):
        # -fno-dump-with-ways (the default) and -fdump-with-ways
        # (paired per-test overrides) ride verbatim in every profile.
        cases = (
            (["-c", "M.hs", "-O0", "-fno-dump-with-ways"],
             ["-c", "M.hs", "-O0", "-fno-dump-with-ways"]),
            (["-c", "M.hs", "-O0", "-fdump-with-ways"],
             ["-c", "M.hs", "-O0", "-fdump-with-ways"]),
            (["--make", "-o", "M", "M", "-fno-dump-with-ways"],
             ["-O0", "-o", "M", "M", "-fno-dump-with-ways"]),
            (["--make", "M", "-fdump-with-ways"],
             ["-O0", "M", "-fdump-with-ways"]),
        )
        for argv, want in cases:
            with self.subTest(argv=argv):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), want)

    def test_positive_full_default_line_forwards_every_profile(self):
        # The exact bytes the runner sends on every compile forward
        # through the -c, --make link and --make multimod profiles.
        # This leg fails if the default line is edited without
        # updating the adapter.
        live = self.runner.DEFAULT_COMPILER_ALWAYS_FLAGS.split()
        cases = (
            ["-c", "M.hs", *live],
            ["--make", "-o", "M", "M", *live],
            ["--make", "A.hs", "B.hs", *live],
        )
        for argv in cases:
            with self.subTest(profile=argv[:2]):
                forwarded = self.adapter.compile_arguments(list(argv))
                self.assertEqual(forwarded[0], "-O0")
                for tok in live:
                    self.assertIn(tok, forwarded, tok)

    def test_positive_no_hs_main_rides_c_source_lane(self):
        # Upstream testlib.simple_build appends -no-hs-main for every
        # c_src / cxx_src compile; the marker rides the compilable
        # lanes and repeats like every other flag.
        argv = ["--make", "-o", "M", "M", "-O0", "-no-hs-main"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)), argv[1:])
        argv = ["-c", "M.hs", "-O0", "-no-hs-main", "-no-hs-main"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_joined_include_dir_grammar(self):
        # Joined -i<dir> rides; repeats keep order. Sampled across
        # the grammar: plain, dotted, dashed and underscored dirs.
        for flag in ("-iT17045", "-i.", "-isrc/include",
                     "-iGen-2.1", "-i_foo"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O0", flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)
        argv = ["--make", "-iT17045", "Test", "-O0", "-v0", "-iGen"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_simpl_dump_combines_with_suppression(self):
        # The evidenced simplifier dump combines with the already
        # riding suppression flags, exactly like T17339's live shape.
        argv = ["-c", "T17339.hs", "-O0", "-ddump-simpl",
                "-dsuppress-idinfo", "-dno-typeable-binds"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_new_spellings_keep_default_opt(self):
        # With no explicit opt level the harness -O0 default still
        # applies exactly once, ahead of the new spellings.
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-fno-dump-with-ways"]),
            ["-O0", "-c", "M.hs", "-fno-dump-with-ways"])
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-no-hs-main"]),
            ["-O0", "-c", "M.hs", "-no-hs-main"])
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-iT17045"]),
            ["-O0", "-c", "M.hs", "-iT17045"])
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-ddump-simpl"]),
            ["-O0", "-c", "M.hs", "-ddump-simpl"])

    def test_positive_combines_with_forwarded_shapes(self):
        argv = ["--make", "A.hs", "B.hs", "-O", "-v1", "-cpp",
                "-dcore-lint", "-dno-debug-output", "-fno-dump-with-ways",
                "-fdump-with-ways", "-no-user-package-db", "-rtsopts",
                "-fshow-warning-groups", "-fno-diagnostics-show-caret",
                "-fdiagnostics-color=never",
                "-fprint-error-index-links=never", "-Werror=compat",
                "-no-hs-main", "-iT17045", "-ddump-simpl",
                "-fno-show-error-context", "-Werror", "-Wcpp-undef",
                "-fprint-explicit-foralls", "-fcheck-prim-bounds",
                "-fobject-code", "-fno-code", "-fwrite-interface",
                "-XTemplateHaskell", "-package", "template-haskell",
                "-fwarn-missing-local-signatures",
                "-unit", "@u", "-main-is", "M.m", "-O2"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])


class Batch5NegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_negative_mixed_admitted_and_refused_still_refuse(self):
        # One closed flag fails the whole invocation: no partial
        # forwarding of the admitted siblings.
        cases = (
            # New dump-control spellings beside closed -M.
            ["-c", "M.hs", "-O0", "-fno-dump-with-ways", "-M"],
            ["-c", "M.hs", "-O0", "-fdump-with-ways", "-M"],
            # New -no-hs-main beside closed --backpack+outputdir
            # (what testlib emits for backpack rows).
            ["--make", "-o", "M", "M", "-O0", "-no-hs-main",
             "--backpack", "-outputdir", "M.out"],
            # New -i dir beside closed unevidenced dump.
            ["-c", "M.hs", "-O0", "-iT17045", "-ddump-json=payload"],
            # New -ddump-simpl beside the still-closed
            # -ddump-json=payload sibling (exact -ddump-json rides
            # since 087249ece -- see test_pixel_ddump_json_triad.py;
            # -ddump-rules now rides -- see the job-0119 triad).
            ["-c", "M.hs", "-O0", "-ddump-simpl",
             "-ddump-json=payload"],
            # New rendering spellings beside closed payload.
            ["-c", "M.hs", "-O0", "-fshow-warning-groups",
             "-Werror=x-dangerous"],
            # Full default line beside one closed flag.
            ["--make", "-o", "M", "M", "-dcore-lint",
             "-fno-dump-with-ways", "-Werror=compat", "-M"],
        )
        # Exact-token companions ride beside the same admitted
        # siblings (087249ece; see test_pixel_ddump_json_triad.py).
        for argv in (["-c", "M.hs", "-O0", "-iT17045", "-ddump-json"],
                     ["-c", "M.hs", "-O0", "-ddump-simpl",
                      "-ddump-json"]):
            with self.subTest(argv=argv):
                self.assertIn("-ddump-json",
                              self.adapter.compile_arguments(list(argv)))
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_dependency_mode_refuses(self):
        # -M is GHC's makefile-dependency mode (emits .d files
        # instead of compiling): not safely ignorable, so no driver
        # TEST stanza carries it (the job-0100 pair arrived via make
        # recipes) and it stays refused, alone and mixed with the
        # newly-admitted spellings.
        for argv in (["-M", "Main.hs", "-O0"],
                     ["-c", "M.hs", "-O0", "-M"],
                     ["-c", "M.hs", "-O0",
                      "-fno-dump-with-ways", "-M", "-no-hs-main"],
                     ["--make", "M", "-M", "-iT17045"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_cmm_input_with_new_flags_refuses(self):
        # The driver T9050 shape: .cmm input with -outputdir and
        # -no-hs-main. -no-hs-main now rides the compilable lanes,
        # but the .cmm input itself (and the output-dir lane) still
        # refuse first.
        for argv in (["-c", "T9050.cmm", "-O0",
                      "-outputdir=.", "-no-hs-main"],
                     ["-c", "T9050.cmm", "-O0", "-no-hs-main"],
                     ["-c", "T24224.cmm", "-O0", "-ddump-cmm",
                      "-dsuppress-all", "-no-hs-main"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_backpack_lane_refuses(self):
        for argv in (["--make", "-o", "M", "M", "-O0", "--backpack"],
                     ["--make", "-o", "M", "M", "-O0", "--backpack",
                      "-outputdir", "M.out"],
                     ["--make", "M", "--backpack", "-iT17045"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_neighbor_spellings_refuse(self):
        # No generic namespace escape around the new tables: near-miss
        # spellings, bare -i (which would clear the import path),
        # the GHCi flag, non-=never/=always rendering payloads and
        # unknown flags still refuse. (The paired
        # -fdiagnostics-color=always polarity rode after this triad
        # in the pixel-adapter-residual lane with its own triad, so
        # its argv left this list; nothing else was removed.)
        for argv in (["-o", "prog", "Main.hs", "-fno-dump-with-foo"],
                     ["-o", "prog", "Main.hs", "-fdump-with-ways-foo"],
                     ["-o", "prog", "Main.hs", "-fno-dump-with-ways="],
                     ["-o", "prog", "Main.hs", "-ddump-simple"],
                     ["-o", "prog", "Main.hs", "-ddump-simpl-foo"],
                     ["-o", "prog", "Main.hs", "-no-hs-main-foo"],
                     ["-o", "prog", "Main.hs", "-no-hs-mains"],
                     ["-o", "prog", "Main.hs", "-i"],
                     ["-o", "prog", "Main.hs", "-i-foo"],
                     ["--make", "M", "-ignore-dot-ghci"],
                     ["-o", "prog", "Main.hs",
                      "-fprint-error-index-links=yes"],
                     ["-o", "prog", "Main.hs", "-Werror=x-dangerous"],
                     ["-o", "prog", "Main.hs", "-Wno-error=compat"],
                     ["-o", "prog", "Main.hs", "-rtsopts=all"],
                     ["-o", "prog", "Main.hs", "-no-user-package-dbs"],
                     ["-o", "prog", "Main.hs", "-dno-debug-outputs"],
                     ["-o", "prog", "Main.hs", "-bogus-new-flag"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_include_dir_smuggling_refuses(self):
        # The -i grammar is a character class, not a prefix rule:
        # whitespace/NUL/newline smuggling and dash-led values refuse.
        for argv in (["-o", "prog", "Main.hs", "-i foo"],
                     ["-o", "prog", "Main.hs", "-i\tfoo"],
                     ["-o", "prog", "Main.hs", "-i\nfoo"],
                     ["-o", "prog", "Main.hs", "-i\0foo"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_profiles_stay_strict_with_new_flags(self):
        for argv in (["-c", "-O0", "-fno-dump-with-ways"],
                     ["-c", "-O0", "-no-hs-main"],
                     ["-c", "-O0", "-iT17045"],
                     ["-c", "-O0", "-ddump-simpl"],
                     ["--make", "-O0", "-Werror=compat"],
                     ["--make", "-o", "prog"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError,
                        "link profile|source|output"):
                    self.adapter.compile_arguments(list(argv))


class Batch5RunnerOutputsTest(unittest.TestCase):
    """Runner guarantee: junit.xml/summary.txt are always emitted."""

    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def _args(self, tmp, junit="junit.xml", summary="summary.txt"):
        return _SimpleNamespace(junit=str(Path(tmp) / junit),
                                summary_file=str(Path(tmp) / summary))

    def test_none_metric_crash_still_emits_both_files(self):
        # The job-0100 aftermath: tabulate_metrics dies on a None
        # stat before writing outputs (junit.xml 0 bytes, no
        # summary.txt, driver rc=1). The runner must still emit two
        # non-empty well-formed files and report nonzero.
        runner = self.runner
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp)
            Path(args.junit).write_bytes(b"")
            rc = runner.ensure_driver_outputs(args, 1)
            self.assertEqual(rc, 1)
            self.assertTrue(runner._is_usable_junit(args.junit))
            self.assertTrue(runner._is_usable_summary(args.summary_file))
            root = _ET.fromstring(Path(args.junit).read_bytes())
            self.assertEqual(root.tag, "testsuite")
            cases = list(root.iter("testcase"))
            self.assertEqual(len(cases), 1)
            self.assertTrue(list(cases[0].iter("error")))
            text = Path(args.summary_file).read_text(encoding="utf-8")
            self.assertTrue(text.strip())

    def test_corrupt_junit_is_replaced(self):
        # Truncated XML (mismatched tags) is unusable: same fallback
        # contract as the 0-byte case.
        runner = self.runner
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp)
            Path(args.junit).write_bytes(b"<testsuite><oops")
            Path(args.summary_file).write_text("All tests passed\n",
                                               encoding="utf-8")
            rc = runner.ensure_driver_outputs(args, 2)
            self.assertEqual(rc, 1)
            self.assertTrue(runner._is_usable_junit(args.junit))
            self.assertTrue(runner._is_usable_summary(args.summary_file))

    def test_valid_driver_outputs_pass_through_untouched(self):
        # Honest per-test evidence always wins: byte-identical files
        # and the driver's own exit are preserved.
        runner = self.runner
        good = (b'<?xml version="1.0" encoding="UTF-8"?>\n'
                b'<testsuite name="t" tests="1" failures="0" errors="0">\n'
                b'  <testcase classname="normal" name="T1(normal)"/>\n'
                b'</testsuite>\n')
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp)
            Path(args.junit).write_bytes(good)
            Path(args.summary_file).write_text(
                "Unexpected failures:\n   scope001 [bad stderr] (normal)\n",
                encoding="utf-8")
            self.assertEqual(runner.ensure_driver_outputs(args, 0), 0)
            self.assertEqual(Path(args.junit).read_bytes(), good)
            self.assertEqual(runner.ensure_driver_outputs(args, 3), 0)

    def test_fallback_ingests_as_honest_harness_fail(self):
        # The fallback is well-formed for the matrix ingest: one
        # harness FAIL, never invented per-test verdicts.
        sys.path.insert(0, str(REPO / "scripts"))
        try:
            import testsuite_pixel_matrix as matrix
        finally:
            sys.path.remove(str(REPO / "scripts"))
        runner = self.runner
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp)
            Path(args.junit).write_bytes(b"")
            self.assertEqual(runner.ensure_driver_outputs(args, 1), 1)
            entries = matrix.parse_runtests_junit(args.junit)
            self.assertEqual(len(entries), 1)
            _dir, test, way, raw = entries[0]
            self.assertEqual(raw, "FAIL")
            self.assertEqual((test, way), ("driver-outputs", "normal"))
            # The fallback summary carries no verdict sections, so it
            # parses cleanly to zero entries (never a crash).
            self.assertEqual(
                matrix.parse_runtests_summary(args.summary_file), [])


if __name__ == "__main__":
    unittest.main()
