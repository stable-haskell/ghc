# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
Batch 82 adapter cluster 4 (``temurin-jar/normal`` at
``runtests:temurin-jar:normal:7d09fba6d``, after the ``-c`` lane and
the batch2/batch3 clusters).

Cluster: once ``-c``, ``--make`` target words, bare ``-O``,
``-v1``, ``-fwarn-`` / ``-fno-warn-``, ``-unit`` / ``-main-is`` and
the diagnostic/print/lint/interface/codegen tables rode, the
remaining harness refusals from
``scripts/ghc_testsuite_compiler_adapter.py`` were further whole
valid GHC flag families carried by live upstream ``all.T`` rows --
warning groups and WarningFlag spellings (``-W`` / ``-Wall`` /
``-Werror``, ``-W<name>`` / ``-Wno-<name>``), the exact ``-cpp``
preprocessing spelling, and the diagnostic error-context toggles
(``-fno-max-refinement-hole-fits``, ``-fno-show-error-context``) --
not per-test semantics.

Root cause: ``compile_arguments`` knew the batch2/batch3 tables plus
``.hs``/target-word positionals, so every upstream
``testlib.simple_build`` shape carrying one of these spellings
(``ado:T22483``, ``deSugar:ds058``, ``quotes:T20688``,
``parser:readFail032``, ``driver:T4114a``, ``driver:T21722``,
``warnings:WarningCategory1/7``, ...) fail-closed before any
compiler stage ran, even though the pinned real-GHC frontend
validates each spelling loudly (``Session.hs`` /
``GHC.Driver.Flags.warnFlagNames``; oracle-verified on pinned GHC
9.14, including a genuine ``#define`` preprocess under ``-cpp``).

Fix (general, zero test-name/symbol special-casing): the warning
groups ride via ``_WARNING_GROUPS`` and ``-W<name>`` /
``-Wno-<name>`` ride for every ``_WARNING_NAMES`` entry -- the exact
intersection of GHC 9.14 ``warnFlagNames`` with spellings live in
upstream ``simple_build`` rows, in either polarity -- while
``-cpp`` rides via ``_CPP_FLAGS`` and the two error-context toggles
join ``_DIAGNOSTIC_TOGGLES``. Every one is evidenced by live
``all.T`` rows and validated loudly by the pinned frontend. Truly
unsupported modes fail closed loudly and unchanged: unknown
(``-Wfoo``, ``-Wbar``, ``-Wfoobar``), malformed custom-category
(``-Wx-``, ``-Wx``, ``-Wx-foo_bar`` -- valid ``-Wx-...`` /
``-Wno-x-...`` categories ride since ``3e2a6a3c6``; see the w147
pkgflags triad)
and warning-category spellings, the remaining unpinned ``-W``
``=``-payload spellings (``-Wwarn=...`` throughout,
``-Werror=<unpinned>`` / ``-Wno-error=<unpinned>``; pinned
``-Werror=<name>`` / ``-Wno-error=<name>`` payloads ride since the
werror-payload drain), C-toolchain
companions (``-pgmP`` / ``-pgmL``, ``-D`` / ``-U`` / ``-I``,
``-optP*`` / ``-optc*`` / ``-optl*``), ``-outputdir`` / ``-hidir``
/ ``-odir``, non-``.hs`` inputs (``.lhs``, ``.hs-boot``), and
dependency mode (``-M``). The refusals the oracle accepts (``-Wfoo``,
``-frefinement-level-hole-fits=2`` exit 0 on pinned GHC 9.14) stay
refused conservatively under the existing batch2/batch3 pins plus
INV-TEST-003; ``-Werror=compat`` left this list in batch5 -- it is
an upstream default TEST_HC_OPTS member the oracle runs every test
with, so the lane forwards it (see the batch5 triad).

Regression legs: the exact failing-first harness argv shapes for 16
evidenced members -- ``ado:T22483``, ``deSugar:ds058``,
``quotes:T20688``, ``rename:T15957``,
``parser:position002``, ``driver:T21722``,
``parser:readFail032``, ``driver:T4114a``,
``unsatisfiable:UnsatPMWarnings``, ``pmcheck:T17783``,
``default:DefaultImport07``, ``warnings:WarningCategory1``,
``warnings:WarningCategory7``, ``driver:patch-level2``,
``driver:T12752``, ``warnings:T20263`` -- refused before with
``unsupported ...`` and forward after.

Positive (+) legs: the general repaired lanes -- every group and
every sampled name rides verbatim in both polarities with order /
repeats preserved and the ``-O0`` default still applied exactly when
no opt level is present, the single-token
``-Wall-missed-specialisations`` rides, ``-cpp`` rides in the
``-c``, ``--make`` link and ``--make`` multimod lanes, the isolated
hole-fit / error-context toggles ride (no clean live row carries
them alone: ``refinement_hole_fits`` always pairs
``-fno-max-refinement-hole-fits`` with the refused ``=``-payload),
and the mega-combine of old and new shapes forwards.

Negative (-) legs: mixed admitted+refused invocations still refuse
(``driver:T11429a/b/c`` pair admitted warning spellings with closed
``-Wfoobar``; ``driver:T21682`` pairs the closed ``-Werror=``
payload with closed ``-Wfoo``; ``warnings:WarningCategory2/3/5/6``
pair admitted ``-Werror`` / ``-Wall`` / ``-w`` (plus the valid
custom ``-Wno-x-harmless``, riding since ``3e2a6a3c6``) with
closed category and payload spellings; ``driver:T12752pass`` pairs
admitted ``-Wcpp-undef`` with closed ``-D``; ``simplCore:T23864``
pairs admitted lint with the still-closed ``-package base``
(``-package ghc`` rides since ``3e2a6a3c6`` -- see the w147
pkgflags triad);
``simplCore:T18649`` pairs admitted ``-O`` with the still-closed
``-ddump-json=payload`` sibling (exact ``-ddump-json`` rides
since ``087249ece`` -- see ``test_pixel_ddump_json_triad.py``; its
exact ``-ddump-rules`` argv now forwards -- see the job-0119
triad); ``driver:json_warn`` pairs
admitted ``-Wunused-matches`` and the valid custom ``-Wx-partial``
with the still-closed ``-Werror=x-dangerous`` payload
(``-fdiagnostics-as-json`` rides since ``fe10140384``);
``json2`` pairs dumps (``-ddump-types``
now rides beside the still-closed ``-ddump-json=payload``; exact
``-ddump-json`` rides since ``087249ece``) with the
admitted name;
``typecheck:refinement_hole_fits`` pairs the admitted hole-fit
toggles with the closed ``=``-payload; ``driver:T9050`` pairs
closed ``-outputdir=.`` with ``-no-hs-main`` (riding since batch5)
on the refused ``.cmm`` input;
``unsatisfiable:UnsatClassMethods`` was the pure ``-Werror=``
payload (it rides since the werror-payload drain: genuine pinned
``-Werror=missing-methods`` now forwards);
``warnings:T22676`` rode too (valid ``-working-dir src`` beside
admitted ``-Wmissing-home-modules`` -- see the positive lane;
malformed directory values still refuse); unknown/malformed-custom/
category/unpinned-payload ``-W`` shapes, the remaining groups, C-toolchain
companions, output-dir spellings, non-``.hs`` inputs and ``-M``
refuse; ``-c`` / ``--make`` with no source still refuse.

Execution note: all legs are in-process adapter calls
(milliseconds), except the pinned-source existence legs which read
the pinned GHC 9.14.1 source tree (skipped when absent) and the
oracle-acceptance facts, which were verified once against the
pinned native oracle GHC 9.14 (``-cpp`` genuinely preprocesses;
refused ``-Wfoo`` / ``-frefinement-level-hole-fits=2`` exit 0 there;
``-Werror=compat`` exits 0 there too and rides since batch5) and are
recorded here as documentation, not re-executed.
"""

import importlib.util as _ilu
import os
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))


def _load_adapter():
    spec = _ilu.spec_from_file_location("batch4_cluster_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["batch4_cluster_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting: {{compiler}} to_do srcname
# common-flags extra_hc_opts).
FAILING_FIRST = (
    ("ado:T22483",
     "testsuite/tests/ado/T22483.hs",
     ["-c", "T22483.hs", "-O0", "-Wall"]),
    ("deSugar/should_compile:ds058",
     "testsuite/tests/deSugar/should_compile/ds058.hs",
     ["-c", "ds058.hs", "-O0", "-W"]),
    ("quotes:T20688",
     "testsuite/tests/quotes/T20688.hs",
     ["-c", "T20688.hs", "-O0", "-Wimplicit-lift", "-Werror"]),
    ("rename/should_compile:T15957",
     "testsuite/tests/rename/should_compile/T15957.hs",
     ["-c", "T15957.hs", "-O0", "-Werror",
      "-Wredundant-record-wildcards", "-Wunused-record-wildcards"]),
    ("parser/should_fail:position002",
     "testsuite/tests/parser/should_fail/position002.hs",
     ["-c", "position002.hs", "-O0", "-Wno-tabs"]),
    ("driver:T21722",
     "testsuite/tests/driver/T21722.hs",
     ["-c", "T21722.hs", "-O0", "-fno-show-error-context"]),
    ("parser/should_fail:readFail032",
     "testsuite/tests/parser/should_fail/readFail032.hs",
     ["-c", "readFail032.hs", "-O0", "-cpp"]),
    ("driver:T4114a",
     "testsuite/tests/driver/T4114a.hs",
     ["--make", "-o", "T4114a", "T4114a", "-O0", "-cpp"]),
    ("unsatisfiable:UnsatPMWarnings",
     "testsuite/tests/unsatisfiable/UnsatPMWarnings.hs",
     ["-c", "UnsatPMWarnings.hs", "-O0",
      "-Woverlapping-patterns", "-Wincomplete-patterns"]),
    ("pmcheck/should_compile:T17783",
     "testsuite/tests/pmcheck/should_compile/T17783.hs",
     ["-c", "T17783.hs", "-O0", "-Woverlapping-patterns",
      "-Wincomplete-patterns", "-Wincomplete-record-updates"]),
    ("default:DefaultImport07",
     "testsuite/tests/default/DefaultImport07.hs",
     ["--make", "DefaultImport07", "-O0", "-Wtype-defaults"]),
    ("warnings/should_fail:WarningCategory1",
     "testsuite/tests/warnings/should_fail/WarningCategory1.hs",
     ["--make", "WarningCategory1", "-O0", "-v0", "-Werror"]),
    ("warnings/should_fail:WarningCategory7",
     "testsuite/tests/warnings/should_fail/WarningCategory1.hs",
     ["--make", "WarningCategory1", "-O0", "-v0",
      "-Werror", "-w", "-Wall"]),
    ("driver:patch-level2",
     "testsuite/tests/driver/patch-level2.hs",
     ["-c", "patch-level2.hs", "-O0", "-Wcpp-undef"]),
    ("driver/should_fail:T12752",
     "testsuite/tests/driver/should_fail/T12752.hs",
     ["-c", "T12752.hs", "-O0", "-Wcpp-undef", "-Werror"]),
    ("warnings/should_fail:T20263",
     "testsuite/tests/warnings/should_fail/T20263.hs",
     ["-c", "T20263.hs", "-O0",
      "-Wunicode-bidirectional-format-characters", "-Werror"]),
)


class Batch4RegressionTest(unittest.TestCase):
    """Regression: the exact failing-first harness argvs forward."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_regression_failing_first_argvs_forward(self):
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                # '--make' denotes the installed CLI's own
                # whole-source/module load and is consumed, never
                # forwarded; every other token rides verbatim.
                want = argv[1:] if argv[0] == "--make" else argv
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), want)

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is pinned warning tables plus exact
        # preprocessing/diagnostic spellings, never a per-test
        # allowlist -- no member id from the cluster appears in the
        # adapter. Warning *names* (cpp-undef, ...) do appear: they
        # are the Session.hs/Flags.hs-pinned vocabulary, not test
        # identities -- so this leg checks full pids and file stems.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for pid, src, _argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                self.assertNotIn(pid, text,
                                 "per-test special-casing: %r" % pid)
                self.assertNotIn(Path(src).stem, text,
                                 "per-test special-casing: %r" % src)
        for token in ("WarningCategory2", "WarningCategory3",
                      "WarningCategory5", "WarningCategory6",
                      "WarningCategory4", "WarningCategoryInvalid",
                      "T11429a", "T11429b", "T11429c", "T21682",
                      "T12752pass", "T23864", "T18649", "json_warn",
                      "UnsatClassMethods", "T9050",
                      "refinement_hole_fits", "readFail048",
                      "T4114aSub", "andy_cherry", "T515", "read041",
                      "MissingMod", "mod171", "ds058"):
            self.assertNotIn(token, text,
                             "per-test special-casing: %r" % token)
        # Note [Batch4 T22676 evidence citation]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # ``driver:T22676`` is the live upstream row evidencing the
        # ``-working-dir`` value lane (see Note [Adapter
        # working-directory value flag] in the adapter): the doc
        # citation is backtick-quoted evidence, never a code
        # branch. (See Note [Batch4 T22676 evidence citation]: a
        # quoted string literal on the test id would be per-test
        # special-casing under INV-QUAL-006 and stays forbidden.)
        self.assertNotIn('"T22676"', text,
                         "per-test special-casing: T22676 literal")
        self.assertNotIn("'T22676'", text,
                         "per-test special-casing: T22676 literal")

    def test_regression_pinned_sources_exist(self):
        # The cluster members are real upstream tests, not invented
        # shapes.
        for pid, src, _argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                if not PINNED.is_dir():
                    self.skipTest("pinned GHC source absent")
                self.assertTrue((PINNED / src).is_file(),
                                "pinned source missing: %s" % src)


class Batch4PositiveTest(unittest.TestCase):
    """Positive (+): the general repaired lanes."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_positive_groups_ride_verbatim(self):
        # Every pinned group forwards verbatim; order and repeats
        # are preserved like every other flag.
        for flag in ("-W", "-Wall", "-Werror"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O1", flag, flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_names_ride_both_polarities(self):
        # Either polarity rides even when only one is live for the
        # name (Session.hs generates both uniformly): sampled across
        # the table, including -Woverflowed-literals (only -Wno-
        # live) and -Wunused-packages (never in a fully-forwardable
        # row).
        for flag in ("-Wcpp-undef", "-Wno-cpp-undef",
                     "-Wterm-variable-capture",
                     "-Wno-term-variable-capture",
                     "-Wmissing-home-modules", "-Wtype-defaults",
                     "-Woverflowed-literals", "-Wunused-packages",
                     "-Wno-unused-packages",
                     "-Wincomplete-record-updates",
                     "-Wincomplete-uni-patterns",
                     "-Wprepositive-qualified-module",
                     "-Wdefaulted-exception-context",
                     "-Wunrecognised-warning-flags",
                     "-Wno-unrecognised-warning-flags",
                     "-Wredundant-strictness-flags",
                     "-Wderiving-typeable", "-Wname-shadowing",
                     "-Wimplicit-lift", "-Wsafe",
                     "-Wunsupported-llvm-version"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O0", flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_wall_prefixed_name_rides_as_one_token(self):
        # -Wall-missed-specialisations is -W plus the pinned
        # all-missed-specialisations name, one token (warnings:T16282).
        argv = ["-c", "M.hs", "-O0", "-Wall-missed-specialisations"]
        self.assertEqual(
            self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_new_spellings_keep_default_opt(self):
        # With no explicit opt level the harness -O0 default still
        # applies exactly once, ahead of the new spellings.
        self.assertEqual(
            self.adapter.compile_arguments(["-c", "M.hs", "-Wall"]),
            ["-O0", "-c", "M.hs", "-Wall"])
        self.assertEqual(
            self.adapter.compile_arguments(["-c", "M.hs", "-cpp"]),
            ["-O0", "-c", "M.hs", "-cpp"])
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-fno-show-error-context"]),
            ["-O0", "-c", "M.hs", "-fno-show-error-context"])

    def test_positive_cpp_rides_every_profile(self):
        # -cpp rides in the -c lane, the --make link lane
        # (driver:T4114a) and the --make multimod lane
        # (programs/andy_cherry ['Main', '-cpp']).
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "T4114a.hs", "-O0", "-cpp"]),
            ["-c", "T4114a.hs", "-O0", "-cpp"])
        self.assertEqual(
            self.adapter.compile_arguments(
                ["--make", "-o", "T4114a", "T4114a", "-O0", "-cpp"]),
            ["-o", "T4114a", "T4114a", "-O0", "-cpp"])
        self.assertEqual(
            self.adapter.compile_arguments(
                ["--make", "Main", "-O0", "-cpp"]),
            ["Main", "-O0", "-cpp"])

    def test_positive_isolated_toggles_ride(self):
        # No clean live row carries these alone (refinement rows
        # always pair the toggle with the refused =-payload), but
        # the general lane forwards each verbatim.
        for flag in ("-fno-max-refinement-hole-fits",
                     "-fno-show-error-context"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O0", flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_combines_with_forwarded_shapes(self):
        argv = ["--make", "A.hs", "B.hs", "-O", "-v1", "-cpp",
                "-dcore-lint", "-dlinear-core-lint", "-dlint",
                "-dsuppress-uniques", "-dsuppress-all",
                "-dsuppress-ticks", "-ddump-splices", "-ddump-tc",
                "-fdefer-type-errors", "-fno-max-valid-hole-fits",
                "-fno-max-refinement-hole-fits",
                "-fno-show-error-context", "-fdefer-typed-holes",
                "-funclutter-valid-hole-fits", "-w", "-W", "-Wall",
                "-Werror", "-Wcpp-undef", "-Wno-deprecated-flags",
                "-fprint-explicit-foralls", "-fprint-explicit-kinds",
                "-fcheck-prim-bounds", "-fobject-code", "-fno-code",
                "-fwrite-interface", "-XTemplateHaskell",
                "-package", "template-haskell",
                "-fwarn-missing-local-signatures",
                "-unit", "@u", "-main-is", "M.m", "-O2"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])


class Batch4NegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_negative_mixed_admitted_and_refused_still_refuse(self):
        # One closed flag fails the whole invocation: no partial
        # forwarding of the admitted siblings.
        cases = (
            # driver:T11429a: admitted -Wunrecognised-warning-flags
            # beside closed -Wfoobar.
            ["-c", "T11429a.hs", "-O0",
             "-Wunrecognised-warning-flags", "-Wfoobar"],
            # driver:T11429b: the -Wno- polarity beside -Wfoobar.
            ["-c", "T11429b.hs", "-O0",
             "-Wno-unrecognised-warning-flags", "-Wfoobar"],
            # driver:T11429c: two admitted spellings plus -Werror
            # beside closed -Wfoobar.
            ["-c", "T11429c.hs", "-O0",
             "-Wunrecognised-warning-flags", "-Werror", "-Wfoobar"],
            # driver:T21682: closed -Werror= payload with -Wfoo.
            ["-c", "M.hs", "-O0",
             "-Werror=unrecognised-warning-flags", "-Wfoo"],
            # warnings:WarningCategory2: admitted -Werror and
            # valid custom -Wno-x-harmless (riding since
            # 3e2a6a3c6) beside closed payload spellings.
            ["--make", "WarningCategory1", "-O0", "-v0", "-Werror",
             "-Wno-x-harmless", "-Wwarn=x-mostly-harmless",
             "-Werror=x-dangerous"],
            # warnings:WarningCategory3: admitted -Wall/-Werror
            # beside the closed extended-warnings category.
            ["--make", "WarningCategory1", "-O0", "-v0", "-Wall",
             "-Werror", "-Wno-extended-warnings"],
            # warnings:WarningCategory5: closed category spellings
            # with a closed payload.
            ["--make", "WarningCategory1", "-O0", "-v0",
             "-Wwarnings-deprecations", "-Wno-deprecations",
             "-Werror=x-dangerous"],
            # warnings:WarningCategory6: closed categories/payload.
            ["--make", "WarningCategory1", "-O0", "-v0",
             "-Wno-extended-warnings", "-Wdeprecations",
             "-Werror=warnings-deprecations"],
            # driver:T12752pass: admitted -Wcpp-undef beside
            # closed -D.
            ["-c", "T12752pass.hs", "-O0",
             "-DSHOULD_PASS=1", "-Wcpp-undef"],
            # simplCore:T23864: admitted lint/-O/-Wno- name beside
            # the still-closed -package base (``-package ghc``
            # now rides since 3e2a6a3c6 -- see
            # ``test_pixel_w147_pkgflags_triad.py`` -- while
            # unblessed units such as ``base`` stay refused).
            ["-c", "T23864.hs", "-O", "-dcore-lint",
             "-package", "base", "-Wno-gadt-mono-local-binds"],
            # simplCore:T18649: admitted -O/-Wno- name beside the
            # still-closed -ddump-json=payload sibling (exact
            # -ddump-json rides since 087249ece -- see
            # test_pixel_ddump_json_triad.py; T18649's exact
            # -ddump-rules argv now forwards -- see the job-0119
            # triad -- so this leg uses the payload form).
            ["-c", "T18649.hs", "-O", "-ddump-json=payload",
             "-Wno-simplifiable-class-constraints"],
            # driver:json_warn: admitted -Wunused-matches and
            # valid custom -Wx-partial (riding since 3e2a6a3c6)
            # beside the still-closed -Werror=x-dangerous
            # custom payload (``-fdiagnostics-as-json`` also rides
            # since fe10140384, so neither old anchor refuses).
            ["-c", "M.hs", "-O0", "-Werror=x-dangerous",
             "-Wunused-matches", "-Wx-partial"],
            # driver:json2: closed dumps beside admitted name
            # (exact -ddump-json rides since 087249ece, so this
            # leg uses its =payload form; see the companions below).
            ["-c", "M.hs", "-O0", "-ddump-types",
             "-ddump-json=payload", "-Wno-unsupported-llvm-version"],
            # typecheck:refinement_hole_fits: admitted hole-fit
            # toggles beside the closed =-payload spelling.
            ["-c", "refinement_hole_fits.hs", "-O0",
             "-fdefer-type-errors", "-fno-max-valid-hole-fits",
             "-fno-max-refinement-hole-fits",
             "-frefinement-level-hole-fits=2"],
            # driver:T9050: closed -outputdir=. with -no-hs-main
            # (riding since batch5) in a cmm_src lane: the .cmm
            # input itself refuses first.
            ["-c", "T9050.cmm", "-O0",
             "-outputdir=.", "-no-hs-main"],
            # warnings:T22676's lane now forwards (valid
            # ``-working-dir src`` rides beside admitted
            # ``-Wmissing-home-modules`` -- see the positive leg
            # below and the dedicated malformed-value leg after
            # this test).
        )
        # Exact-token companions ride beside the same admitted
        # siblings (087249ece; see test_pixel_ddump_json_triad.py).
        for argv in (["-c", "T18649.hs", "-O", "-ddump-json",
                      "-Wno-simplifiable-class-constraints"],
                     ["-c", "M.hs", "-O0", "-ddump-types",
                      "-ddump-json", "-Wno-unsupported-llvm-version"]):
            with self.subTest(argv=argv):
                self.assertIn("-ddump-json",
                              self.adapter.compile_arguments(list(argv)))
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_malformed_working_dir_values_refuse(self):
        # The value grammar fails closed: absolute, traversal,
        # empty, missing, and flag-led directories refuse even
        # beside admitted ``-Wmissing-home-modules``
        # (``driver:T22676`` evidences only the valid ``src``
        # spelling, which rides -- see the positive leg below).
        cases = (
            ["--make", "src.hs", "-O0", "-working-dir", "/abs",
             "-Wmissing-home-modules", "-v0"],
            ["--make", "src.hs", "-O0", "-working-dir", "../esc",
             "-Wmissing-home-modules", "-v0"],
            ["--make", "src.hs", "-O0", "-working-dir=",
             "-Wmissing-home-modules", "-v0"],
            ["--make", "src.hs", "-O0", "-working-dir",
             "-Wmissing-home-modules", "-v0"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "working-dir"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_unknown_custom_category_warn_shapes_refuse(self):
        # No generic -W escape: unknowns, malformed customs,
        # categories and the remaining groups refuse (existing
        # batch2/batch3 pins hold under INV-TEST-003). ("-Werror=compat"
        # left this list in batch5: it is an upstream default
        # TEST_HC_OPTS member that now rides.
        # "-Werror=missing-methods" and
        # "-Werror=unrecognised-warning-flags" left this list in the
        # werror-payload drain: both names are pinned in
        # _WARNING_NAMES, so the payload spellings ride like their
        # -W counterparts.)
        # Note [Batch4 valid custom categories ride]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # Valid ``-Wx-...`` / ``-Wno-x-...`` custom categories left
        # this refusal list when ``3e2a6a3c6`` (adapter-pkgflags)
        # admitted them via the ``validWarningCategory`` grammar
        # (see Note [Adapter custom warning categories] in the
        # adapter): five ``rename/should_compile`` rows carry
        # ``-Wx-custom`` beside ``-Wno-duplicate-exports``, and the
        # pinned frontend validates each loudly. Their
        # plus/regression coverage lives in
        # ``test_pixel_w147_pkgflags_triad.py``
        # (``test_regression_custom_warning_rides_multimod_lane``,
        # ``test_positive_custom_category_grammar_is_open``,
        # ``test_negative_custom_category_boundaries_refuse``).
        # Genuinely malformed ``-Wx-`` shapes (empty, underscore,
        # missing category) stay refused fail-closed below.
        # Note [Batch4 compat-unqualified-imports payload rides]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # ``-Wno-error=compat-unqualified-imports`` left this
        # refusal list when ``e5fd08197`` (adapter-werror) pinned
        # ``compat-unqualified-imports`` in ``_WARNING_NAMES``
        # (genuine GHC 9.14 ``Opt_WarnCompatUnqualifiedImports``;
        # see Note [Adapter warning payload lanes] in the adapter),
        # so the payload spelling rides like its ``-W``/``-Wno-``
        # counterparts. Its plus/regression coverage lives in
        # ``test_pixel_w150_adapter_werror_triad.py``
        # (``test_positive_all_four_spellings_ride_all_lanes``,
        # ``test_regression_refused_before_fix``); the sibling
        # ``-Werror=`` / ``-Werror=x-dangerous`` / payload shapes
        # below stay refused fail-closed.
        for flag in ("-Wfoo", "-Wbar", "-Wfoobar",
                     "-Wx-", "-Wx", "-Wx-foo_bar", "-Wno-x-",
                     "-Wdeprecations", "-Wno-deprecations",
                     "-Wextended-warnings", "-Wno-extended-warnings",
                     "-Wwarnings-deprecations", "-Wextra",
                     "-Weverything", "-Wdefault", "-Wcompat",
                     "-Wunused-binds", "-Wno-everything", "-Wwarn",
                     "-Wnot", "-Werror=",
                     "-Werror=x-dangerous",
                     "-Werror=warnings-deprecations",
                     "-Wwarn=extended-warnings",
                     "-Wwarn=x-mostly-harmless"):
            with self.subTest(flag=flag):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(
                        ["-o", "prog", "Main.hs", flag])

    def test_positive_working_dir_and_dppr_cols_ride(self):
        # Note [Batch4 working-dir and dppr-cols value lanes]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # Valid ``-working-dir`` directories (space and ``=``
        # spellings, evidenced live by ``driver:T22676``) and
        # ``-dppr-cols`` widths (``=``-joined and glued; see Note
        # [Adapter pretty-printing width value flag] in the
        # adapter) ride verbatim beside the pinned warning
        # vocabulary. (See Note [Batch4 working-dir and
        # dppr-cols value lanes]: malformed values still refuse
        # per the negative legs below.)
        cases = (
            (["--make", "src.hs", "-O0", "-working-dir", "src",
              "-Wmissing-home-modules", "-v0"],
             ["src.hs", "-O0", "-working-dir", "src",
              "-Wmissing-home-modules", "-v0"]),
            (["--make", "src.hs", "-O0", "-working-dir=src",
              "-Wmissing-home-modules", "-v0"],
             ["src.hs", "-O0", "-working-dir=src",
              "-Wmissing-home-modules", "-v0"]),
            (["-c", "M.hs", "-O0", "-dppr-cols=200"],
             ["-c", "M.hs", "-O0", "-dppr-cols=200"]),
            (["-o", "prog", "Main.hs", "-dppr-cols200"],
             ["-O0", "-o", "prog", "Main.hs", "-dppr-cols200"]),
        )
        for argv, want in cases:
            with self.subTest(argv=argv):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), want)

    def test_negative_payload_boundary_holds(self):
        # =-payload spellings refuse anywhere, including the
        # diagnostic family (existing batch3 pin holds):
        # ``-dppr-cols=`` rides only through its own width value
        # lane (see the positive leg above), so bare, empty, and
        # non-decimal widths refuse here like every other
        # unpinned payload.
        for argv in (["-o", "prog", "Main.hs", "-dppr-cols"],
                     ["-o", "prog", "Main.hs", "-dppr-cols="],
                     ["-o", "prog", "Main.hs", "-dppr-cols=abc"],
                     ["-c", "M.hs", "-O0",
                      "-frefinement-level-hole-fits=2"],
                     ["-c", "M.hs", "-O0",
                      "-fmax-refinement-hole-fits=4"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError,
                        "unsupported|needs one"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_ctoolchain_companions_refuse(self):
        # Custom preprocessors and C-toolchain flags have no lane:
        # arbitrary program exec and C/linker surface stay closed.
        for argv in (["-o", "prog", "Main.hs", "-pgmP", "cpphs"],
                     ["-o", "prog", "Main.hs", "-pgmP=/bin/cpp"],
                     ["-o", "prog", "Main.hs", "-pgmL", "unlit"],
                     ["-o", "prog", "Main.hs", "-D", "FOO"],
                     ["-o", "prog", "Main.hs", "-DDEBUG=1"],
                     ["-o", "prog", "Main.hs", "-U", "BAR"],
                     ["-o", "prog", "Main.hs", "-I", "include"],
                     ["-o", "prog", "Main.hs", "-optP-DX"],
                     ["-o", "prog", "Main.hs", "-optc-DFOO"],
                     ["-o", "prog", "Main.hs", "-optc=-DC"],
                     ["-o", "prog", "Main.hs", "-optl-Wl,--export=m"],
                     ["-o", "prog", "Main.hs", "-optcxx=-std=c++11"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_outputdir_hidir_odir_refuse(self):
        # No output-dir lane on this seam (single-tree staging):
        # only driver:T9050 pairs -outputdir=. with -no-hs-main
        # (riding since batch5) on a refused .cmm input; every other
        # use is a makefile/test-framework directive.
        for argv in (["-o", "prog", "Main.hs", "-outputdir", "out"],
                     ["-o", "prog", "Main.hs", "-outputdir=."],
                     ["-o", "prog", "Main.hs", "-outputdir=out"],
                     ["--make", "-o", "prog", "Main.hs",
                      "-hidir", "hi"],
                     ["--make", "-o", "prog", "Main.hs",
                      "-odir", "o"],
                     ["-c", "M.hs", "-O0", "-hidir=hi"],
                     ["-c", "M.hs", "-O0", "-odir=o"],
                     ["-c", "M.hs", "-O0", "-outputdir", "out"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_non_hs_inputs_refuse(self):
        # Literate tests run under the literate way (never selected
        # on this seam) and the JVM frontend tree ships no unlit
        # binary; .hs-boot files only ever arrive as extra_files.
        for argv in (["-c", "A.lhs", "-O0"],
                     ["-c", "B.hs-boot", "-O0"],
                     ["-c", "C.lhs-boot", "-O0"],
                     ["--make", "Main.lhs", "-O0"],
                     ["-o", "prog", "Main.lhs"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported source"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_dependency_mode_refuses(self):
        for argv in (["-M", "Main.hs", "-O0"],
                     ["-c", "M.hs", "-O0", "-M"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_profiles_stay_strict_with_new_flags(self):
        for argv in (["-c", "-O0", "-Wall"],
                     ["-c", "-O0", "-cpp"],
                     ["-c", "-O0", "-fno-show-error-context"],
                     ["--make", "-O0", "-Werror"],
                     ["--make", "-o", "prog"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError,
                        "link profile|source|output"):
                    self.adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
