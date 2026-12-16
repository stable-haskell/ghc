# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
Batch 82 adapter cluster 3 (``temurin-jar/normal`` at
``runtests:temurin-jar:normal:7d09fba6d``, after the ``-c`` lane and the
batch2 mega-cluster).

Cluster: once ``-c``, ``--make`` target words, bare ``-O``, ``-v1``,
``-fwarn-`` / ``-fno-warn-``, ``-unit`` / ``-main-is`` and the first
diagnostic/codegen tables rode, the remaining harness refusals from
``scripts/ghc_testsuite_compiler_adapter.py`` were further whole valid
GHC flag spellings carried by live upstream ``all.T`` rows --
output-normalization (``-dsuppress-all``, ``-dsuppress-ticks``),
typed-hole diagnostics (``-fdefer-typed-holes``,
``-funclutter-valid-hole-fits``), warning suppression (``-w``),
type-printing toggles (``-fprint-explicit-*``,
``-fprint-typechecker-elaboration``), lint spellings
(``-dlinear-core-lint``, ``-dlint``) and interface output
(``-fwrite-interface``) -- not per-test semantics.

Root cause: ``compile_arguments`` knew the batch2 tables plus
``.hs``/target-word positionals, so every upstream
``testlib.simple_build`` shape carrying one of these exact spellings
(``typecheck:holes``, ``simplCore:simpl016``, ``roles:Roles1``,
``linear:T23025``, ``core-to-stg:T23865``,
``driver/fat-iface:fat015``, ...) fail-closed before any compiler
stage ran, even though the pinned real-GHC frontend validates each
spelling loudly.

Fix (general, zero test-name/symbol special-casing): the new exact
spellings ride verbatim via ``_OUTPUT_NORMALIZATION_FLAGS``,
``_DIAGNOSTIC_TOGGLES``, ``_PRINT_TOGGLES``, ``_LINT_FLAGS`` and
``_INTERFACE_SPELLINGS`` -- every one evidenced by live ``all.T``
rows and validated loudly by the pinned frontend. Truly unsupported
modes fail closed loudly and unchanged: ``-W`` spellings (the pinned
warning vocabulary itself now rides -- see the batch4 triad),
``=``-payload spellings, package-database/trust spellings
(``-hide-all-packages`` rides since ``3e2a6a3c6`` -- see the w147
pkgflags triad),
profiling/threaded/dynamic flags, optimizer/codegen toggles,
``-outputdir`` / ``-hidir`` /
``-odir`` (no output-dir lane), ``-cpp``, non-``.hs`` inputs
(``.lhs``, ``.hs-boot``), and dependency mode (``-M``).
(Batch 82 cluster 5 forwards ``-no-hs-main``, ``-ddump-simpl`` and
the default TEST_HC_OPTS line -- see the batch5 triad.)

Regression legs: the exact failing-first harness argv shapes for 16
evidenced members -- ``typecheck:holes``, ``holes2``,
``partial-sigs:T12531``, ``typecheck:T9497b``,
``simplCore:simpl016``, ``roles:Roles1``,
``polykinds:TidyClassKinds``, ``polykinds:T14555``,
``typecheck:ExpandSynsFail1``, ``typecheck:T19346``,
``typecheck:T21558``, ``linear:T23025``, ``core-to-stg:T23865``,
``driver/fat-iface:fat015``, ``corelint:T21115b``,
``typecheck/T24026:T24026a`` -- refused before with
``unsupported ...`` and forward after.

Positive (+) legs: the general repaired lanes -- every new spelling
rides verbatim with order/repeats preserved and the ``-O0`` default
still applied exactly when no opt level is present, the mega-combine
of old and new shapes forwards, multimod ``-fwrite-interface``
reordering rides, and the ``-X`` family stays complete
(``-XHaskell98``, ``-XHaskell2010``).

Negative (-) legs: mixed admitted+refused invocations still refuse
(``driver:T12056a`` pairs admitted ``-w`` with closed ``-Wfoo``;
``refinement_hole_fits`` pairs admitted hole-fit flags with the
closed ``=``-payload spelling; ``WarningCategory4`` pairs admitted
``-w`` with closed ``-W=`` spellings; ``cmm:T24224`` pairs admitted
suppression flags (and ``-no-hs-main``, riding since batch5) with
closed ``-ddump-cmm``; the suppression-flags leg pairs admitted
flags with closed ``-ddump-json=payload`` (exact ``-ddump-json``
rides since ``087249ece`` -- see ``test_pixel_ddump_json_triad.py``;
T16197b's exact ``-ddump-simpl`` argv now forwards -- see the
batch5 triad); ``readFail048`` pairs admitted ``-cpp`` with the
still-closed ``-ddump-json=payload`` sibling (its exact
``-haddock`` argv now forwards -- see the job-0119 triad);
package/db/trust (minus
``-hide-all-packages``, riding since ``3e2a6a3c6`` -- see the
w147 pkgflags triad),
execution-model, output-dir,
dependency-mode, non-``.hs``-input, unpinned/custom/payload
``-W``-family and ``=``-payload shapes refuse (the pinned warning
vocabulary itself now rides -- see the batch4 triad); ``-c`` /
``--make`` with no source still refuse.

Execution note: all legs are in-process adapter calls
(milliseconds), except the pinned-source existence legs which read
the pinned GHC 9.14.1 source tree (skipped when absent).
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
    spec = _ilu.spec_from_file_location("batch3_cluster_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["batch3_cluster_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting: {{compiler}} to_do srcname
# common-flags extra_hc_opts).
FAILING_FIRST = (
    ("typecheck/should_compile:holes",
     "testsuite/tests/typecheck/should_compile/holes.hs",
     ["-c", "holes.hs", "-O0", "-fdefer-type-errors",
      "-fno-max-valid-hole-fits", "-funclutter-valid-hole-fits"]),
    ("typecheck/should_compile:holes2",
     "testsuite/tests/typecheck/should_compile/holes2.hs",
     ["-c", "holes2.hs", "-O0", "-fdefer-type-errors",
      "-fno-max-valid-hole-fits", "-funclutter-valid-hole-fits"]),
    ("partial-sigs/should_compile:T12531",
     "testsuite/tests/partial-sigs/should_compile/T12531.hs",
     ["-c", "T12531.hs", "-O0", "-fdefer-typed-holes"]),
    ("typecheck/should_compile:T9497b",
     "testsuite/tests/typecheck/should_compile/T9497b.hs",
     ["-c", "T9497b.hs", "-O0", "-fdefer-typed-holes",
      "-fno-warn-typed-holes"]),
    ("simplCore/should_compile:simpl016",
     "testsuite/tests/simplCore/should_compile/simpl016.hs",
     ["-c", "simpl016.hs", "-O0", "-dsuppress-uniques",
      "-dsuppress-ticks"]),
    ("roles/should_compile:Roles1",
     "testsuite/tests/roles/should_compile/Roles1.hs",
     ["-c", "Roles1.hs", "-O0", "-ddump-tc",
      "-fprint-explicit-foralls", "-dsuppress-uniques"]),
    ("polykinds:TidyClassKinds",
     "testsuite/tests/polykinds/TidyClassKinds.hs",
     ["-c", "TidyClassKinds.hs", "-O0", "-fprint-explicit-kinds"]),
    ("polykinds:T14555",
     "testsuite/tests/polykinds/T14555.hs",
     ["-c", "T14555.hs", "-O0", "-fprint-explicit-runtime-reps"]),
    ("typecheck/should_fail:ExpandSynsFail1",
     "testsuite/tests/typecheck/should_fail/ExpandSynsFail1.hs",
     ["-c", "ExpandSynsFail1.hs", "-O0",
      "-fprint-expanded-synonyms"]),
    ("typecheck/should_fail:T19346",
     "testsuite/tests/typecheck/should_fail/T19346.hs",
     ["-c", "T19346.hs", "-O0",
      "-fprint-typechecker-elaboration"]),
    ("typecheck/should_compile:T21558",
     "testsuite/tests/typecheck/should_compile/T21558.hs",
     ["-c", "T21558.hs", "-O0", "-w"]),
    ("linear/should_compile:T23025",
     "testsuite/tests/linear/should_compile/T23025.hs",
     ["-c", "T23025.hs", "-O0", "-dlinear-core-lint"]),
    ("core-to-stg:T23865",
     "testsuite/tests/core-to-stg/T23865.hs",
     ["-c", "T23865.hs", "-O0", "-O", "-dlint"]),
    ("driver/fat-iface:fat015",
     "testsuite/tests/driver/fat-iface/FatTHTop.hs",
     ["--make", "FatTHTop", "-O0", "-fno-code",
      "-fwrite-interface"]),
    ("corelint:T21115b",
     "testsuite/tests/corelint/T21115b.hs",
     ["-c", "T21115b.hs", "-O0", "-dsuppress-uniques",
      "-dsuppress-all"]),
    ("typecheck/T24026:T24026a",
     "testsuite/tests/typecheck/T24026/T24026a.hs",
     ["-c", "T24026a.hs", "-O0", "-dlint",
      "-fdefer-type-errors"]),
)


class Batch3RegressionTest(unittest.TestCase):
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
        # INV-QUAL-006: the fix is exact-spelling tables, never a
        # per-test allowlist -- no member id from the cluster appears
        # in the adapter. The bare token "holes" is a substring of
        # the admitted flag -fdefer-typed-holes, so that leg is
        # checked by full pid instead (which is absent).
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for pid, _src, argv in FAILING_FIRST:
            token = pid.split(":")[-1]
            if token == "holes":
                self.assertNotIn(pid, text,
                                 "per-test special-casing: %r" % pid)
                continue
            self.assertNotIn(token, text,
                             "per-test special-casing: %r" % pid)
        for token in ("T12531", "T9497b", "simpl016", "Roles1",
                      "TidyClassKinds", "T14555", "ExpandSynsFail1",
                      "T19346", "T21558", "T23025", "T23865",
                      "FatTHTop", "T21115b", "T24026a", "hole_constraints",
                      "refinement_hole_fits", "readFail048", "T16197b",
                      "WarningCategory1", "T12056a"):
            self.assertNotIn(token, text,
                             "per-test special-casing: %r" % token)

    def test_regression_pinned_sources_exist(self):
        # The cluster members are real upstream tests, not invented
        # shapes.
        for pid, src, _argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                if not PINNED.is_dir():
                    self.skipTest("pinned GHC source absent")
                self.assertTrue((PINNED / src).is_file(),
                                "pinned source missing: %s" % src)


class Batch3PositiveTest(unittest.TestCase):
    """Positive (+): the general repaired lanes."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_positive_new_spellings_ride_verbatim(self):
        # Every new exact spelling forwards verbatim; order and
        # repeats are preserved like every other flag.
        for flag in ("-dsuppress-all", "-dsuppress-ticks",
                     "-fdefer-typed-holes", "-funclutter-valid-hole-fits",
                     "-w", "-fprint-explicit-foralls",
                     "-fprint-explicit-kinds",
                     "-fprint-explicit-runtime-reps",
                     "-fprint-expanded-synonyms",
                     "-fprint-typechecker-elaboration",
                     "-dlinear-core-lint", "-dlint",
                     "-fwrite-interface"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O1", flag, flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_new_spellings_keep_default_opt(self):
        # With no explicit opt level the harness -O0 default still
        # applies exactly once, ahead of the new spellings.
        self.assertEqual(
            self.adapter.compile_arguments(["-c", "M.hs", "-w"]),
            ["-O0", "-c", "M.hs", "-w"])
        self.assertEqual(
            self.adapter.compile_arguments(
                ["-c", "M.hs", "-dsuppress-all", "-dlint"]),
            ["-O0", "-c", "M.hs", "-dsuppress-all", "-dlint"])

    def test_positive_combines_with_forwarded_shapes(self):
        argv = ["--make", "A.hs", "B.hs", "-O", "-v1", "-dcore-lint",
                "-dlinear-core-lint", "-dlint", "-dsuppress-uniques",
                "-dsuppress-all", "-dsuppress-ticks", "-ddump-splices",
                "-ddump-tc", "-fdefer-type-errors",
                "-fdefer-typed-holes", "-funclutter-valid-hole-fits",
                "-fno-max-valid-hole-fits", "-w",
                "-fprint-explicit-foralls", "-fprint-explicit-kinds",
                "-fprint-explicit-runtime-reps",
                "-fprint-expanded-synonyms",
                "-fprint-typechecker-elaboration",
                "-fcheck-prim-bounds", "-fobject-code", "-fno-code",
                "-fwrite-interface", "-XTemplateHaskell",
                "-package", "template-haskell",
                "-unit", "@u", "-main-is", "M.m", "-O2"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_multimod_interface_lane_rides_reordered(self):
        # splice-imports SI07 carries the interface pair in the
        # opposite order to fat015; order is preserved either way.
        argv = ["--make", "SI07", "-O0", "-fwrite-interface", "-fno-code"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_x_family_stays_complete(self):
        # The -X grammar already covered -XHaskell98/-XHaskell2010;
        # batch3 pins the completeness (no new code needed).
        for flag in ("-XHaskell98", "-XHaskell2010",
                     "-XNoImplicitPrelude"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O0", flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)


class Batch3NegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_negative_mixed_admitted_and_refused_still_refuse(self):
        # One closed flag fails the whole invocation: no partial
        # forwarding of the admitted siblings.
        cases = (
            # driver:T12056a: admitted -w beside closed -W spellings.
            ["-c", "T12056a.hs", "-O0", "-w", "-Wfoo", "-Wbar"],
            # refinement_hole_fits: admitted hole-fit flags beside
            # the closed =-payload spelling (and its -fno- form,
            # which has no clean upstream row).
            ["-c", "refinement_hole_fits.hs", "-O0",
             "-fdefer-type-errors", "-fno-max-valid-hole-fits",
             "-fno-max-refinement-hole-fits",
             "-frefinement-level-hole-fits=2"],
            # warnings:WarningCategory4: admitted -w beside closed
            # -W= spellings.
            ["--make", "WarningCategory1", "-v0", "-w",
             "-Wx-mostly-harmless", "-Wwarn=extended-warnings",
             "-Werror=x-dangerous", "-Wx-dangerous"],
            # cmm:T24224: admitted suppression flags (and -no-hs-main,
            # which rides the compilable lanes since batch5) beside
            # closed -ddump-cmm.
            ["-c", "T24224.hs", "-O0", "-no-hs-main", "-ddump-cmm",
             "-dsuppress-all", "-dsuppress-uniques"],
            # Admitted suppression flags beside closed
            # -ddump-json=payload (exact -ddump-json rides since
            # 087249ece -- see test_pixel_ddump_json_triad.py;
            # T16197b's exact -ddump-simpl argv now forwards -- see
            # the batch5 triad -- so this leg uses the payload form).
            ["-c", "T16197b.hs", "-O0", "-ddump-json=payload",
             "-dsuppress-uniques", "-dsuppress-all"],
            # parser:readFail048: admitted -cpp beside the
            # still-closed -ddump-json=payload sibling (exact
            # -ddump-json rides since 087249ece; readFail048's
            # exact -haddock argv now forwards -- see the job-0119
            # triad -- so this leg uses the payload form).
            ["-c", "readFail048.hs", "-O0", "-cpp",
             "-ddump-json=payload"],
        )
        # Exact-token companions ride beside the same admitted
        # siblings (087249ece; see test_pixel_ddump_json_triad.py).
        for argv in (["-c", "T16197b.hs", "-O0", "-ddump-json",
                      "-dsuppress-uniques", "-dsuppress-all"],
                     ["-c", "readFail048.hs", "-O0", "-cpp",
                      "-ddump-json"]):
            with self.subTest(argv=argv):
                self.assertIn("-ddump-json",
                              self.adapter.compile_arguments(list(argv)))
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_package_db_trust_spellings_refuse(self):
        # Note [Batch3 hide-all-packages refusal superseded]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # ``-hide-all-packages`` left this refusal list when
        # ``3e2a6a3c6`` (adapter-pkgflags) admitted it as an exact
        # single-spelling lane (see Note [Adapter explicit package
        # visibility flag] in the adapter): the ``rename`` and
        # ``package`` rows scope visibility through it, and the
        # pinned frontend validates each explicit ``-package``
        # re-exposure loudly. Its plus/regression coverage lives in
        # ``test_pixel_w147_pkgflags_triad.py``
        # (``test_regression_hide_all_packages_rides``,
        # ``test_positive_hide_all_combines_with_units_and_hpc``).
        # ``-hide-package`` rides its own boot lane (see
        # ``test_pixel_hide_package_triad.py``); ``-package-db``,
        # ``-trust`` and the remaining spellings below stay refused.
        for argv in (["--make", "-o", "prog", "Main.hs",
                      "-package-db", "pkg.conf.d"],
                     ["-o", "prog", "Main.hs",
                      "--package-db=/abs/db"],
                     ["-o", "prog", "Main.hs", "-trust", "base"],
                     ["-o", "prog", "Main.hs", "-distrust", "base"],
                     ["-o", "prog", "Main.hs", "-fpackage-trust"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_execution_model_flags_refuse(self):
        # Profiling, threaded/dynamic, native codegen and interpreter
        # lanes have no JVM target lane. (-no-hs-main left this list
        # in batch5: the testlib-appended C-source lane marker now
        # rides the compilable lanes.)
        for argv in (["-o", "prog", "Main.hs", "-prof"],
                     ["-o", "prog", "Main.hs", "-threaded"],
                     ["-o", "prog", "Main.hs", "-dynamic"],
                     ["-o", "prog", "Main.hs", "-fprof-auto"],
                     ["-o", "prog", "Main.hs", "-fasm"],
                     ["-o", "prog", "Main.hs", "-fprefer-byte-code"],
                     ["-o", "prog", "Main.hs",
                      "-fno-unoptimized-core-for-interpreter"],
                     ["-o", "prog", "Main.hs", "-outputdir", "out.dir"],
                     ["-M", "Main.hs", "-O0"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_positive_dppr_cols_width_lane_rides(self):
        # Note [Batch3 dppr-cols width value lane]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # The adapter forwards ``-dppr-cols`` widths via its own
        # value lane (``=``-joined and glued spellings; see Note
        # [Adapter pretty-printing width value flag] in the
        # adapter). Both spellings ride verbatim in every profile,
        # with the harness ``-O0`` default still applied exactly
        # when no opt level is present. (See Note [Batch3
        # dppr-cols width value lane]: this is the one ``=`` lane
        # that rides here; every other ``=``-payload stays closed
        # per the negative leg below.)
        cases = (
            (["-o", "prog", "Main.hs", "-dppr-cols=200"],
             ["-O0", "-o", "prog", "Main.hs", "-dppr-cols=200"]),
            (["-o", "prog", "Main.hs", "-dppr-cols200"],
             ["-O0", "-o", "prog", "Main.hs", "-dppr-cols200"]),
            (["-c", "M.hs", "-dppr-cols=200"],
             ["-O0", "-c", "M.hs", "-dppr-cols=200"]),
            (["-c", "M.hs", "-O0", "-dppr-cols=+80"],
             ["-c", "M.hs", "-O0", "-dppr-cols=+80"]),
        )
        for argv, want in cases:
            with self.subTest(argv=argv):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), want)

    def test_negative_warn_family_and_payloads_refuse(self):
        # Batch 82 cluster 4 (test_pixel_adapter_batch4_triad)
        # forwards the Session.hs-pinned warning groups and
        # WarningFlag spellings (-Wall, -Werror, -Winvalid-haddock
        # among them), so those three legs moved to the batch4
        # positive triad. What stays closed here is the unpinned
        # payload boundary: ``-dppr-cols=`` rides via its own width
        # value lane (see the positive leg above), but bare and
        # malformed widths refuse alongside every other
        # ``=``-payload spelling.
        for argv in (["-o", "prog", "Main.hs",
                      "-dunique-increment=-1"],
                     ["-o", "prog", "Main.hs", "-dppr-cols"],
                     ["-o", "prog", "Main.hs", "-dppr-cols="],
                     ["-o", "prog", "Main.hs", "-dppr-cols=abc"],
                     ["-c", "M.hs", "-O0", "-dppr-cols", "200"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError,
                        "unsupported|needs one"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_non_hs_inputs_refuse(self):
        for argv in (["-c", "A.lhs", "-O0"],
                     ["-c", "B.hs-boot", "-O0"],
                     ["-c", "C.lhs-boot", "-O0"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported source"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_profiles_stay_strict_with_new_flags(self):
        for argv in (["-c", "-O0", "-w"],
                     ["-c", "-O0", "-dlint"],
                     ["--make", "-O0", "-w"],
                     ["--make", "-O0", "-fwrite-interface"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError,
                        "link profile|source|output"):
                    self.adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
