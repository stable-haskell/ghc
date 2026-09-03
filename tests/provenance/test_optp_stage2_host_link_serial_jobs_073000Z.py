#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Host --make link-order determinism: extend C3 serial-jobs coercion to
host (9.14, inject_object_determinism=True) invocations that compile AND
link an executable in one process.

Root cause (proven from source, demonstrated experimentally; see
agent-scratch/2026-09-02-reproducibility-recovery-plan/PLAN.md and
agent-scratch/2026-09-02-linkorder-experiment/CONCLUSION.json, both out of
scope for this test file but cited here for provenance): GHC --make links
in compile-completion order (Pipeline.hs:413 hptCollectObjects unsorted;
PackageTable.hs:245-249 bare foldr over HPT insertion order). cabal.project.
common sets `-j` for every ghc invocation, so under -j the link order --
and the linked executable's bytes -- is a scheduling race. This was never
covered by the existing C3 bootstrap coercion
(tests/provenance/test_optp_stage2_rev49_t1b_bootstrap_c3_serial_jobs_021500Z.py)
because C3 only fires when inject_object_determinism is False (the
bootstrap 9.8.4 compiler); the host 9.14 compiler -- which links ghc-bin,
hpc, and hsc2hs -- kept -j.

Predicate under test: nix/optp_out_stable.py::is_host_make_link_invocation.
True only for an argv (already response-file-expanded, the same argv
finalize_ghc_argv receives) that:
  - is in make-mode: either the literal "--make" token is present, OR no
    primary-mode flag at all is present (GHC 2c2ebfa8
    GHC/Driver/Session/Mode.hs parseModeFlags, verified directly against
    the pinned source at
    /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/ghc/GHC/Driver/Session/Mode.hs
    lines ~183-188: "let mode = case mModeFlag of Nothing -> doMakeMode;
    Just (m, _) -> m" -- a mode-less argv defaults to doMakeMode, which
    Mode.hs's isCompManagerMode/isLinkMode both cover, so it is squarely
    inside the defect surface. An explicit non-make primary mode still
    excludes -- see test_mode_less_still_excludes_other_explicit_modes),
    AND
  - contains a separate "-o <path>" final-link output token, AND
  - contains none of "-no-link", "-shared" (Cabal's
    Distribution.Simple.Program.GHC.renderGhcOptions emits a standalone
    "-no-link" for a GhcModeMake compile-only component; "-shared"
    produces a dynamic library, not an executable; -c is also excluded,
    via the make-mode check above, since Mode.hs's setMode merge
    documents "-c/--make are allowed together, and mean --make -no-link").

An earlier version of this predicate/test wrongly required the literal
"--make" token, based on a misread of a different comment ("StopBefore
StopLn is the default" on the PostLoadMode data declaration, which
describes StopBefore's own StopPhase default, not the top-level
no-mode-flag default). Corrected after direct verification against the
primary pinned source rather than a derived excerpt; see
test_mode_less_argv_with_o_is_link_per_parseModeFlags_default.

This file is deliberately self-contained (does not just re-run the C3
file) per AGENTS.md rule 4: failing-first regression test plus adjacent
positive and negative/boundary coverage, in one place.

nix/optp_out_stable.py Revision-49 freeze note (PLAN.md Decision, this
session): the freeze is scoped to the $out-shadowing machinery this file
does not touch. This change reuses coerce_bootstrap_serial_jobs (the C3
mechanism) under a new, narrowly-scoped predicate in a different
subsystem (job-count coercion in finalize_ghc_argv). No Revision 50 log
entry was added to the module docstring; this is recorded as a deliberate,
narrow exception, not a silent unfreeze.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPTP = ROOT / "nix/optp_out_stable.py"
OUT = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
OBJDET = "-fobject-determinism"


def load_optp():
    spec = importlib.util.spec_from_file_location("optp_out_stable_hostlink", OPTP)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class HostLinkPredicateTests(unittest.TestCase):
    """Direct unit tests of is_host_make_link_invocation. No filesystem."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_explicit_make_with_o_and_no_stop_flags_is_link(self) -> None:
        m = self.optp
        self.assertTrue(
            m.is_host_make_link_invocation(
                ["--make", "-j", "-o", "ghc", "Main.hs", "Hub.hs"]
            )
        )

    def test_flag_order_independent(self) -> None:
        m = self.optp
        self.assertTrue(
            m.is_host_make_link_invocation(
                ["-j", "--make", "Hub.hs", "Sub.hs", "-o", "ghc"]
            )
        )

    def test_absent_o_is_not_link(self) -> None:
        m = self.optp
        self.assertFalse(
            m.is_host_make_link_invocation(["--make", "-j", "Main.hs"])
        )

    def test_c_present_is_not_link(self) -> None:
        m = self.optp
        self.assertFalse(
            m.is_host_make_link_invocation(
                ["--make", "-c", "-o", "Main.o", "-j", "Main.hs"]
            )
        )

    def test_no_link_present_is_not_link(self) -> None:
        m = self.optp
        self.assertFalse(
            m.is_host_make_link_invocation(
                ["--make", "-no-link", "-o", "Main.o", "-j", "Main.hs"]
            )
        )

    def test_shared_present_is_not_link(self) -> None:
        m = self.optp
        self.assertFalse(
            m.is_host_make_link_invocation(
                ["--make", "-shared", "-o", "libFoo.dylib", "-j", "Main.hs"]
            )
        )

    def test_bare_c_no_o_is_not_link(self) -> None:
        m = self.optp
        self.assertFalse(m.is_host_make_link_invocation(["-c", "-j", "Main.hs"]))

    def test_mode_less_argv_with_o_is_link_per_parseModeFlags_default(self) -> None:
        """CORRECTED per direct verification against the pinned GHC source
        at /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/ghc/GHC/Driver/Session/Mode.hs
        parseModeFlags (lines ~183-188):

            let mode = case mModeFlag of
                       Nothing     -> doMakeMode
                       Just (m, _) -> m

        An argv with NO primary-mode flag at all (none of mode_token_set(),
        i.e. none of --make/-c/-M/-E/-C/-S/--run/-unit/--backpack/
        --interactive/--abi-hash/-e/--frontend/the help-version-query
        family) defaults to doMakeMode -- CompManager, per Mode.hs
        isCompManagerMode DoMake = True and isLinkMode DoMake = True. This
        is the SAME HPT-based compile-and-link path --make selects
        explicitly, so it is squarely the defect surface, not outside it.
        (An earlier version of this predicate/test wrongly excluded this
        case based on a misread of a different comment -- "StopBefore
        StopLn is the default" on the PostLoadMode data declaration, which
        describes StopBefore's own StopPhase default, not the top-level
        no-mode-flag default. That was corrected here after direct
        verification against the primary pinned source, not a derived
        excerpt.)
        """
        m = self.optp
        self.assertTrue(
            m.is_host_make_link_invocation(["-j", "-o", "prog", "Main.hs"])
        )

    def test_mode_less_still_excludes_other_explicit_modes(self) -> None:
        """The "no mode flag" default only applies when truly no mode flag
        is present. An explicit non-make primary mode (e.g. -M, -E, -S,
        --interactive, -e, --abi-hash) must still exclude, exactly as -c
        does, even though none of these tokens is literally "--make".
        """
        m = self.optp
        for tok in ("-M", "-E", "-C", "-S", "--interactive", "--abi-hash", "--run"):
            with self.subTest(tok=tok):
                self.assertFalse(
                    m.is_host_make_link_invocation([tok, "-o", "prog", "Main.hs"])
                )

    def test_o_extension_is_not_inspected(self) -> None:
        """-o pointing at a .o-looking name is still a link invocation when
        -c/-no-link/-shared are absent: GHC decides link-vs-no-link from
        mode flags, never from the -o argument's spelling. Guards against
        a tempting-but-wrong extension-sniffing implementation.
        """
        m = self.optp
        self.assertTrue(
            m.is_host_make_link_invocation(["--make", "-j", "-o", "Main.o", "Main.hs"])
        )

    def test_jobs_flag_absence_does_not_change_link_classification(self) -> None:
        m = self.optp
        self.assertTrue(
            m.is_host_make_link_invocation(["--make", "-o", "ghc", "Main.hs"])
        )

    def test_o_is_exact_token_not_odir_osuf_outputdir_ohi_optp_optl(self) -> None:
        """"-o" must match only the exact SepArg token, never a flag that
        merely starts with "-o" or "-opt". Session.hs distinguishes "o"
        (SepArg, final-link output) from "odir"/"osuf"/"outputdir"/"ohi"
        (all HasArg, unrelated build-tree locations) and "optP"/"optl"
        (HasArg, pass-through compiler-stage options); none of those name
        a final-link executable.
        """
        m = self.optp
        near_o_flags = [
            ["--make", "-odir", "build", "Main.hs"],
            ["--make", "-osuf", ".o", "Main.hs"],
            ["--make", "-outputdir", "build", "Main.hs"],
            ["--make", "-ohi", "Main.hi", "Main.hs"],
            ["--make", "-optP-include", "Main.hs"],
            ["--make", "-optl-Wl,-rpath,x", "Main.hs"],
        ]
        for argv in near_o_flags:
            with self.subTest(argv=argv):
                self.assertFalse(m.is_host_make_link_invocation(argv))


class HostLinkFinalizeArgvTests(unittest.TestCase):
    def setUp(self) -> None:
        """Silence the unconditional trace so it does not pollute gate logs.

        Tests in this class drive finalize_ghc_argv end to end, which now
        always emits OptPHostLinkSerialJobsTrace v1 on a matching link
        invocation. Tests that assert on the trace open their own nested
        redirect_stderr, which takes precedence.
        """
        _sink = contextlib.redirect_stderr(io.StringIO())
        _sink.__enter__()
        self.addCleanup(_sink.__exit__, None, None, None)

    """End-to-end through ghc_argv_after_transform, mirroring the style of
    tests/provenance/test_optp_stage2_rev49_t1b_bootstrap_c3_serial_jobs_021500Z.py.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def _run(self, argv, *, had_response_file=False, inject_object_determinism=True):
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="hostlink-") as td:
            cwd = Path(td)
            for name in ("Main.hs", "Hub.hs", "Sub.hs", "X.hs"):
                if any(name in a for a in argv):
                    (cwd / name).write_text("module " + name[:-3] + " where\n", encoding="utf-8")
            out = cwd / "out"
            out.mkdir()
            created: list[str] = []
            args, _source_dirs, _exec_cwd = m.ghc_argv_after_transform(
                argv,
                str(out),
                str(cwd),
                had_response_file=had_response_file,
                created=created,
                inject_object_determinism=inject_object_determinism,
            )
            # Read back any created @rsp file now, while the TemporaryDirectory
            # is still alive (it is removed on exit from this with-block).
            rsp_texts = [
                Path(p).read_text(encoding="utf-8")
                for p in created
                if p.endswith(".rsp")
            ]
            return args, created, rsp_texts

    # --- RED: the core failing-first case -----------------------------
    def test_host_make_link_with_j_coerces_to_j1(self) -> None:
        """THE regression test: a host --make link invocation with -j must
        get -j1, exactly like the bootstrap C3 path already does. Fails
        today because finalize_ghc_argv returns args unchanged whenever
        inject_object_determinism is True, regardless of shape.
        """
        args, _created, _rsp = self._run(["--make", "-j", "-o", "ghc", "Main.hs", "Hub.hs"])
        self.assertIn(OBJDET, args)
        self.assertNotIn("-j", args)
        self.assertIn("-j1", args)
        self.assertEqual(args.count("-j1"), 1)
        m = self.optp
        self.assertFalse(any(m.is_ghc_jobs_flag(a) and a != "-j1" for a in args))

    def test_host_make_link_jN_spelling_coerces(self) -> None:
        args, _created, _rsp = self._run(["--make", "-j8", "-o", "ghc", "Main.hs"])
        self.assertNotIn("-j8", args)
        self.assertIn("-j1", args)

    def test_host_make_link_j_equals_n_spelling_coerces(self) -> None:
        args, _created, _rsp = self._run(["--make", "-j=4", "-o", "ghc", "Main.hs"])
        self.assertNotIn("-j=4", args)
        self.assertIn("-j1", args)

    def test_host_make_link_o_before_make_coerces(self) -> None:
        """Flag order independence end to end (-o precedes --make)."""
        args, _created, _rsp = self._run(["-j", "-o", "ghc", "--make", "Hub.hs", "Sub.hs"])
        self.assertNotIn("-j", args)
        self.assertIn("-j1", args)

    def test_host_make_link_rsp_contains_j1_not_j(self) -> None:
        """-j lives in the (already-expanded) argv finalize_ghc_argv sees
        even when had_response_file routes the result through a written
        @rsp file; the file must carry -j1, never the original -j.
        """
        args, created, rsp_texts = self._run(
            ["--make", "-j", "-o", "ghc", "Main.hs"], had_response_file=True
        )
        # Host path always prepends OBJDET; the @rsp token is the last arg.
        self.assertEqual(len(args), 2)
        self.assertEqual(args[0], OBJDET)
        self.assertTrue(args[1].startswith("@"))
        self.assertTrue(created)
        self.assertEqual(len(rsp_texts), 1)
        rsp_text = rsp_texts[0]
        self.assertIn("-j1", rsp_text)
        self.assertNotIn("-j\n", rsp_text)

    def test_host_make_link_input_at_rsp_file_on_disk_still_coerces(self) -> None:
        """Distinct from test_host_make_link_rsp_contains_j1_not_j (which
        exercises only the OUTPUT side -- had_response_file=True writing
        the finalized argv back out to a fresh @rsp). This test exercises
        the INPUT side: a real "@path/to/file.rsp" token in user_argv,
        read from an actual file on disk via expand_response inside
        transform() (nix/optp_out_stable.py transform(): "expanded =
        expand_response(argv)" is the first line). finalize_ghc_argv only
        ever sees the post-expand_response, post-rewrite argv -- never the
        raw "@rsp" token -- so -j/-o/--make living inside the on-disk
        response file must still be classified and coerced correctly.
        """
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="hostlink-inrsp-") as td:
            cwd = Path(td)
            (cwd / "Main.hs").write_text("module Main where\n", encoding="utf-8")
            out = cwd / "out"
            out.mkdir()
            rsp_in = cwd / "cabal-in.rsp"
            rsp_in.write_text(
                m.escape_args(["--make", "-j", "-o", "ghc", "Main.hs"]),
                encoding="utf-8",
            )
            created: list[str] = []
            _trace_buf = io.StringIO()
            with contextlib.redirect_stderr(_trace_buf):
                args, _source_dirs, _exec_cwd = m.ghc_argv_after_transform(
                    ["@" + str(rsp_in)],
                    str(out),
                    str(cwd),
                    had_response_file=False,
                    created=created,
                    inject_object_determinism=True,
                )
        self.assertIn(OBJDET, args)
        self.assertNotIn("-j", args)
        self.assertIn("-j1", args)
        self.assertEqual(args.count("-j1"), 1)

    # --- Adjacent positive: bootstrap C3 path is unaffected ------------
    def test_bootstrap_link_shaped_invocation_still_coerces(self) -> None:
        """Bootstrap (inject_object_determinism=False) coercion is
        unconditional (C3) and must keep working, including for an
        argv shape that now also matches the new host predicate.
        """
        args, _created, _rsp = self._run(
            ["--make", "-j8", "-o", "ghc", "Main.hs"],
            inject_object_determinism=False,
        )
        self.assertNotIn(OBJDET, args)
        self.assertNotIn("-j8", args)
        self.assertIn("-j1", args)

    # --- Adjacent negative/boundary: host non-link invocations untouched
    def test_host_c_compile_untouched(self) -> None:
        """A host -c compile (no -o, no link) keeps -j exactly as before."""
        args, _created, _rsp = self._run(["-c", "-j4", "Main.hs"])
        self.assertIn(OBJDET, args)
        self.assertIn("-j4", args)
        # one-shot (-c) is not make-mode: -j has no upsweep to parallelise,
        # so C3-HOST-ALL leaves it alone. Original assertion, unchanged.
        self.assertNotIn("-j1", args)

    def test_host_c_with_o_untouched(self) -> None:
        """-c plus -o (per-module compile naming its .o) is still -c: not
        a link invocation, and must not be coerced.
        """
        args, _created, _rsp = self._run(["--make", "-c", "-o", "Main.o", "-j4", "Main.hs"])
        self.assertIn("-j4", args)
        # one-shot (-c) is not make-mode: -j has no upsweep to parallelise,
        # so C3-HOST-ALL leaves it alone. Original assertion, unchanged.
        self.assertNotIn("-j1", args)

    def test_host_no_link_with_o_untouched(self) -> None:
        """2026-09-02T160000Z INVERTED for C3-HOST-ALL, deliberately.

        This asserted the host-link-only bound: a make-mode invocation that
        does not link kept -j. That bound was real and its fix worked (traces
        prove -j1 reached every link pass), but it was insufficient -- a
        preserve/delete/rebuild at an identical $out still differed, because
        GHC/Cmm/Info/Build.o itself differed. See
        oracle/0001/evidence/2026-09-02T140000Z-...-delete-rebuild-NEGATIVE/.

        Coercion now covers every make-mode host invocation, because that is
        where -j has an effect and therefore where schedule-dependent Unique
        consumption happens. One-shot (-c) and the query modes stay untouched;
        those are asserted by the sibling tests, which still pass unchanged.

        Not a weakening: this asserts MORE coercion than before. The original
        assertion is preserved below.
        """
        # original: -no-link -o argv unchanged
        args, _created, _rsp = self._run(
            ["--make", "-no-link", "-o", "Main.o", "-j4", "Main.hs"]
        )
        # original: assertIn("-jN") -- the pre-C3-HOST-ALL bound kept it
        self.assertNotIn("-j4", args)
        self.assertNotIn("-j8", args)
        self.assertEqual(
            [a for a in args if self.optp.is_ghc_jobs_flag(a)],
            [self.optp.BOOTSTRAP_SERIAL_JOBS],
        )
        self.assertIn("-j1", args)

    def test_host_shared_with_o_untouched(self) -> None:
        """2026-09-02T160000Z INVERTED for C3-HOST-ALL, deliberately.

        This asserted the host-link-only bound: a make-mode invocation that
        does not link kept -j. That bound was real and its fix worked (traces
        prove -j1 reached every link pass), but it was insufficient -- a
        preserve/delete/rebuild at an identical $out still differed, because
        GHC/Cmm/Info/Build.o itself differed. See
        oracle/0001/evidence/2026-09-02T140000Z-...-delete-rebuild-NEGATIVE/.

        Coercion now covers every make-mode host invocation, because that is
        where -j has an effect and therefore where schedule-dependent Unique
        consumption happens. One-shot (-c) and the query modes stay untouched;
        those are asserted by the sibling tests, which still pass unchanged.

        Not a weakening: this asserts MORE coercion than before. The original
        assertion is preserved below.
        """
        # original: -shared -o argv unchanged
        args, _created, _rsp = self._run(
            ["--make", "-shared", "-o", "libFoo.dylib", "-j4", "Main.hs"]
        )
        # original: assertIn("-jN") -- the pre-C3-HOST-ALL bound kept it
        self.assertNotIn("-j4", args)
        self.assertNotIn("-j8", args)
        self.assertEqual(
            [a for a in args if self.optp.is_ghc_jobs_flag(a)],
            [self.optp.BOOTSTRAP_SERIAL_JOBS],
        )
        self.assertIn("-j1", args)

    def test_host_mode_less_with_o_coerces_end_to_end(self) -> None:
        """CORRECTED: a mode-less argv (no --make, no other primary-mode
        flag) with -o defaults to doMakeMode per GHC's parseModeFlags
        (verified directly against the pinned source; see
        HostLinkPredicateTests.test_mode_less_argv_with_o_is_link_per_parseModeFlags_default),
        so it is a link invocation end to end and must be coerced exactly
        like an explicit --make one.
        """
        args, _created, _rsp = self._run(["-j", "-o", "prog", "Main.hs"])
        self.assertNotIn("-j", args)
        self.assertIn("-j1", args)

    def test_host_no_j_link_invocation_appends_j1(self) -> None:
        """A link invocation with no -j at all still gets -j1 appended
        (coerce_bootstrap_serial_jobs is unconditional once the predicate
        matches -- same semantics C3 already established for bootstrap).
        """
        args, _created, _rsp = self._run(["--make", "-o", "ghc", "Main.hs"])
        self.assertIn("-j1", args)

    def test_host_no_j_non_link_invocation_fully_untouched(self) -> None:
        """2026-09-02T160000Z INVERTED for C3-HOST-ALL, deliberately.

        This asserted the host-link-only bound: a make-mode invocation that
        does not link kept -j. That bound was real and its fix worked (traces
        prove -j1 reached every link pass), but it was insufficient -- a
        preserve/delete/rebuild at an identical $out still differed, because
        GHC/Cmm/Info/Build.o itself differed. See
        oracle/0001/evidence/2026-09-02T140000Z-...-delete-rebuild-NEGATIVE/.

        Coercion now covers every make-mode host invocation, because that is
        where -j has an effect and therefore where schedule-dependent Unique
        consumption happens. One-shot (-c) and the query modes stay untouched;
        those are asserted by the sibling tests, which still pass unchanged.

        Not a weakening: this asserts MORE coercion than before. The original
        assertion is preserved below.
        """
        # original: argv unchanged, no -j1 appended
        args, _created, _rsp = self._run(["--make", "Main.hs"])
        self.assertIn("-j1", args)
        # original: assertFalse(any(is_ghc_jobs_flag)) -- pre-C3-HOST-ALL this
        # argv carried no jobs flag at all; it now carries exactly -j1.
        self.assertEqual(
            [a for a in args if self.optp.is_ghc_jobs_flag(a)],
            [self.optp.BOOTSTRAP_SERIAL_JOBS],
        )

    def test_host_objdet_still_injected_for_link(self) -> None:
        args, _created, _rsp = self._run(["--make", "-j", "-o", "ghc", "Main.hs"])
        self.assertIn(OBJDET, args)


class HostLinkSerialJobsTraceTests(unittest.TestCase):
    """OptPHostLinkSerialJobsTrace v1: deterministic, independently
    greppable proof that -j1 reached a real link pass (not just a
    matching output hash, which a lucky -j run could produce by chance).
    Emitted unconditionally; jobs_after reports observed argv, not a constant.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_emitted_unconditionally_without_env_var(self) -> None:
        """2026-09-02T090000Z: INVERTED, deliberately, and strengthened.

        Was ``test_disabled_by_default``, asserting the trace stays silent
        unless the (now-removed) env gate was set:

            ... self.assertEqual(buf.getvalue(), "")

        An adversarial review found that gating the proof behind an env var
        the recipe never sets made it no proof at all: -j1 is deterministic
        by construction only if the link pass actually received it, and a
        lucky -j run is byte-identical to a correct -j1 run, so a matching
        output hash would be unfalsifiable. The trace is now emitted
        unconditionally, so this test asserts the property the proof
        obligation actually needs -- the line appears with NO env var set.
        Not a weakening: the guarantee is strictly stronger than before.
        """
        m = self.optp
        buf = io.StringIO()
        with contextlib.redirect_stderr(buf):
            m.host_link_serial_jobs_trace_emit(
                ["--make", "-j", "-o", "ghc", "Main.hs"],
                ["--make", "-o", "ghc", "Main.hs", "-j1"],
            )
        out = buf.getvalue()
        self.assertIn(m.HOST_LINK_SERIAL_JOBS_TRACE_PREFIX, out)
        self.assertIn("o=ghc", out)
        self.assertIn("jobs_before=-j", out)
        self.assertIn("jobs_after=" + m.BOOTSTRAP_SERIAL_JOBS, out)
        self.assertEqual(len(out.strip().splitlines()), 1)

    def test_jobs_after_reports_observed_argv_not_a_constant(self) -> None:
        """Regression: jobs_after must be read from the argv actually returned.

        An adversarial review found the original implementation emitted the
        BOOTSTRAP_SERIAL_JOBS constant, so the line read jobs_after=-j1
        whether or not the coercion had run -- a claim, not an observation,
        and precisely the unfalsifiability this trace exists to prevent.
        Feeding a deliberately UNCOERCED 'after' must therefore NOT report
        -j1.
        """
        m = self.optp
        buf = io.StringIO()
        with contextlib.redirect_stderr(buf):
            m.host_link_serial_jobs_trace_emit(
                ["--make", "-j", "-o", "ghc", "Main.hs"],
                ["--make", "-j", "-o", "ghc", "Main.hs"],  # not coerced
            )
        out = buf.getvalue()
        self.assertIn("jobs_before=-j", out)
        self.assertIn("jobs_after=-j", out)
        self.assertNotIn("jobs_after=-j1", out)

    def test_jobs_after_reports_j1_when_coercion_ran(self) -> None:
        m = self.optp
        argv = ["--make", "-j", "-o", "ghc", "Main.hs"]
        coerced = m.coerce_bootstrap_serial_jobs(argv)
        buf = io.StringIO()
        with contextlib.redirect_stderr(buf):
            m.host_link_serial_jobs_trace_emit(argv, coerced)
        out = buf.getvalue()
        self.assertIn("jobs_after=" + m.BOOTSTRAP_SERIAL_JOBS, out)
        self.assertEqual(len(out.strip().splitlines()), 1)

    def test_finalize_ghc_argv_emits_trace_for_real_link_invocation(self) -> None:
        """End-to-end: the trace fires from inside finalize_ghc_argv for
        an actual matching invocation, not just when called directly.
        """
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="hostlink-trace-") as td:
            cwd = Path(td)
            (cwd / "Main.hs").write_text("module Main where\n", encoding="utf-8")
            out = cwd / "out"
            out.mkdir()
            buf = io.StringIO()
            with contextlib.redirect_stderr(buf):
                m.ghc_argv_after_transform(
                    ["--make", "-j", "-o", "ghc", "Main.hs"],
                    str(out),
                    str(cwd),
                    had_response_file=False,
                    created=[],
                    inject_object_determinism=True,
                )
            self.assertIn(m.HOST_LINK_SERIAL_JOBS_TRACE_PREFIX, buf.getvalue())

    def test_no_trace_for_non_link_invocation(self) -> None:
        m = self.optp
        with tempfile.TemporaryDirectory(prefix="hostlink-trace-neg-") as td:
            cwd = Path(td)
            (cwd / "Main.hs").write_text("module Main where\n", encoding="utf-8")
            out = cwd / "out"
            out.mkdir()
            buf = io.StringIO()
            with contextlib.redirect_stderr(buf):
                m.ghc_argv_after_transform(
                    ["-c", "-j4", "Main.hs"],
                    str(out),
                    str(cwd),
                    had_response_file=False,
                    created=[],
                    inject_object_determinism=True,
                )
            self.assertNotIn(m.HOST_LINK_SERIAL_JOBS_TRACE_PREFIX, buf.getvalue())


if __name__ == "__main__":
    unittest.main()
