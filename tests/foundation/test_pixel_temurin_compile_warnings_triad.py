# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for compile warnings on
``stderr`` when the compile exits 0 (``testsuite-pixel`` Wave 1).

Defect (live ``temurin-jar`` Wave 1, ``job-1147``): ``should_compile``
warning tests (``ds020``, ``ds022``, ``T10463``, ``ExprSigLocal``, ...)
fail with empty actual ``stderr`` while the upstream golden expects GHC
``-Wdefault`` diagnostics (``[GHC-53633] -Woverlapping-patterns``,
``[GHC-88464] -Wpartial-type-signatures``). These are plain ``compile``
rows (``test('ds020', normal, compile, [''])``): no extra flags, so the
pinned frontend emits the warnings on ``stderr`` with exit 0 -- and the
compile-only lane dropped them. ``runOneFrontend``'s ``toOutcome``
discarded the captured frontend ``stderr`` on ``ProcOk`` (the slot7
byte-silence rule, which stands for wrapper noise only).

Fix (``native-hs/driver/SourceToJar.hs``, Note [Frontend diagnostics on
success]): ``toOutcome`` forwards the captured frontend ``stderr``
byte-verbatim on ``ProcOk`` after stripping exactly the trailing
supervisor terminal marker; clean compiles stay byte-silent;
capped/incomplete/failed streams refuse loudly. The adapter is read-only
here (it never injects ``-v0``, the warning spellings already ride, and
success normalization is identity); ``JarMain.hs`` and
``native-hs/plan/`` are untouched. Full ``ds020`` end-to-end acceptance
stays with the pixel campaign; this triad pins the harness shapes, the
source contract, and the new check legs.

Execution note: adapter legs are in-process (milliseconds). Haskell
legs run ``.build/native-cli/bin/source-to-jar-check`` when this
worktree has built it (``make native-jar-check-build``) and skip
otherwise.
"""

from __future__ import annotations

import importlib.util as _ilu
import io
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
ADAPTER_PATH = ROOT / "scripts" / "ghc_testsuite_compiler_adapter.py"
SOURCE = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
CHECK_SRC = ROOT / "native-hs" / "driver" / "SourceToJarCheck.hs"
JARMAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
CHECK_BIN = ROOT / ".build" / "native-cli" / "bin" / "source-to-jar-check"

NOTE_TITLE = "Frontend diagnostics on success"
TERMINAL_MARKER = b"supervisor: tool-terminal si_code si_status 1 0\n"

# Failing-first shape (live Wave 1): the pinned frontend emits this on
# stderr with exit 0 (ds020 golden head: leading blank line, redundant
# overlapping-patterns warning). The driver saw empty stderr instead.
DS020_DIAGNOSTIC = (
    b"\nds020.hs:9:1: warning: [GHC-53633] "
    b"[-Woverlapping-patterns (in -Wdefault)]\n"
    b"    Pattern match is redundant\n"
)


def _load_adapter():
    spec = _ilu.spec_from_file_location("compile_warnings_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["compile_warnings_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


SCHEMA_FILE = ROOT / "schemas" / "jstg-v2.schema.json"


def _run_check_binary() -> tuple[int, str] | None:
    """(returncode, combined output) or None when the binary is absent."""
    if not CHECK_BIN.is_file() or not os.access(CHECK_BIN, os.X_OK):
        return None
    env = dict(os.environ)
    env["JVM_GHC_SCHEMA"] = str(SCHEMA_FILE)
    try:
        proc = subprocess.run(
            [str(CHECK_BIN)],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            stdin=subprocess.DEVNULL,
            timeout=300,
            cwd="/tmp",
            text=True,
            env=env,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    return proc.returncode, proc.stdout


def _exe(path: Path, body: str) -> str:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


class CompileWarningsRegressionTest(unittest.TestCase):
    """Regression: the failing-first shapes stay fixed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()
        cls.source = SOURCE.read_text(encoding="utf-8")

    def test_no_v0_injection_on_plain_compile(self) -> None:
        # The P0 rows carry no flags at all; the adapter must not inject
        # -v0 (the silence was downstream, never a frontend flag).
        forwarded = self.adapter.compile_arguments(["-c", "ds020.hs"])
        self.assertNotIn("-v0", forwarded)
        self.assertEqual(forwarded, ["-O0", "-c", "ds020.hs"])

    def test_success_stderr_passes_through_adapter_identity(self) -> None:
        # The fix relies on this contract: with no failure envelope the
        # seam returns every diagnostic byte untouched to the driver.
        self.assertEqual(
            self.adapter.normalize_cli_stderr(DS020_DIAGNOSTIC),
            DS020_DIAGNOSTIC)

    def test_p0_warning_spellings_ride(self) -> None:
        # Per-test warning overrides for the P0 goldens' groups must not
        # refuse (the P0 rows themselves pass no flags, but the same
        # groups under explicit spellings share the lane).
        for flag in ("-Woverlapping-patterns",
                     "-Wpartial-type-signatures",
                     "-Wincomplete-patterns"):
            with self.subTest(flag=flag):
                forwarded = self.adapter.compile_arguments(
                    ["-c", flag, "T.hs"])
                self.assertIn(flag, forwarded)

    def test_note_anchor_present(self) -> None:
        self.assertIn(f"Note [{NOTE_TITLE}]", self.source,
                      "regression: the success-diagnostics Note is missing")

    def test_forwarding_wired_into_success_outcome(self) -> None:
        # The ProcOk arm must forward; the failure arm keeps the
        # FrontendFailed envelope byte-identical.
        self.assertIn("forwardFrontendStderr captured", self.source,
                      "regression: ProcOk no longer forwards frontend stderr")
        self.assertIn("stripFrontendSuccessTerminal", self.source,
                      "regression: the marker strip helper is missing")


class CompileWarningsPositiveTest(unittest.TestCase):
    """Positive (``+``): warnings ride end to end on exit 0."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_run_forward_preserves_exit_zero_and_warning_bytes(self) -> None:
        # End to end through the real forward path: stdout verbatim,
        # stderr byte-identical, exit code exact -- no envelope, no
        # stripping, no marker handling on the success path.
        with tempfile.TemporaryDirectory() as td:
            fake = Path(td) / "hc0"
            _exe(fake,
                 "#!/bin/sh\nprintf 'Compiling Ds020.hs\\n'\n"
                 "printf '\\nds020.hs:9:1: warning: [GHC-53633] boom\\n' >&2\n"
                 "exit 0\n")
            out, err = io.BytesIO(), io.BytesIO()
            with mock.patch.object(sys, "stdout",
                                   SimpleNamespace(buffer=out)):
                with mock.patch.object(sys, "stderr",
                                       SimpleNamespace(buffer=err)):
                    rc = self.adapter.run_compiler_and_forward(
                        [str(fake)], {})
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue(), b"Compiling Ds020.hs\n")
            self.assertEqual(
                err.getvalue(),
                b"\nds020.hs:9:1: warning: [GHC-53633] boom\n")

    def test_warning_controls_ride(self) -> None:
        for flag in ("-W", "-Wall", "-Werror",
                     "-fwarn-overlapping-patterns",
                     "-fno-warn-partial-type-signatures"):
            with self.subTest(flag=flag):
                forwarded = self.adapter.compile_arguments(
                    ["-c", flag, "T.hs"])
                self.assertIn(flag, forwarded)

    def test_clean_compile_stays_silent_source_shape(self) -> None:
        # Marker-only stderr strips to empty: the source contract for
        # wrapper silence on clean compiles (executed in Haskell when
        # the check binary is built; see CompileWarningsCheckExecution).
        source = SOURCE.read_text(encoding="utf-8")
        self.assertIn("Clean compiles (stderr is exactly the marker)",
                      source)


class CompileWarningsNegativeTest(unittest.TestCase):
    """Negative (``-``): refusals and foreign shapes stay loud."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()
        cls.source = SOURCE.read_text(encoding="utf-8")
        cls.check_src = CHECK_SRC.read_text(encoding="utf-8")

    def test_unknown_warnings_still_refuse(self) -> None:
        for flag in ("-Wfoo", "-Werror=x-dangerous",
                     "-Wwarn=extended-warnings"):
            with self.subTest(flag=flag):
                with self.assertRaises(Exception):
                    self.adapter.compile_arguments(["-c", flag, "T.hs"])

    def test_bare_terminal_marker_passes_adapter_through(self) -> None:
        # Fail-closed allocation: the adapter never hides a wrapper
        # leak. A leaked terminal marker on the success path stays
        # byte-identical (loud in the golden compare); only the driver
        # strips it, and only before emitting.
        self.assertEqual(
            self.adapter.normalize_cli_stderr(TERMINAL_MARKER),
            TERMINAL_MARKER)

    def test_no_per_test_special_casing(self) -> None:
        # No behavior may branch on a test name. The product Note cites
        # the live failing tests as evidence (repo convention, same as
        # the adapter Notes citing T-numbers), so comment lines may
        # mention them -- but no code line may.
        tokens = ("ds020", "ds022", "T10463", "ExprSigLocal")
        for lineno, line in enumerate(self.source.splitlines(), 1):
            for token in tokens:
                if token in line:
                    self.assertTrue(
                        line.lstrip().startswith("--"),
                        f"special-casing: {token} in code "
                        f"{SOURCE.name}:{lineno}")
        check_text = CHECK_SRC.read_text(encoding="utf-8")
        adapter_text = ADAPTER_PATH.read_text(encoding="utf-8")
        for path, text in ((CHECK_SRC, check_text),
                           (ADAPTER_PATH, adapter_text)):
            for token in tokens:
                self.assertNotIn(token, text,
                                 f"special-casing: {token} in {path.name}")

    def test_disjoint_ownership_intact(self) -> None:
        jar_main = JARMAIN.read_text(encoding="utf-8")
        self.assertNotIn(NOTE_TITLE, jar_main,
                         "scope creep: JarMain.hs must stay untouched")
        self.assertNotIn("stripFrontendSuccessTerminal", jar_main,
                         "scope creep: JarMain.hs must stay untouched")
        self.assertNotIn("forwardFrontendStderr", jar_main,
                         "scope creep: JarMain.hs must stay untouched")

    def test_no_new_cli_flags(self) -> None:
        self.assertNotIn("--forward-warnings", self.source,
                         "flag sprawl: the fix must add no CLI flag")
        self.assertNotIn("--strip-terminal", self.source.lower(),
                         "flag sprawl: the fix must add no CLI flag")


class CompileWarningsSourceContractTest(unittest.TestCase):
    """Source contract: anchored Note, exports, failure path intact."""

    @classmethod
    def setUpClass(cls):
        cls.source = SOURCE.read_text(encoding="utf-8")

    def test_strip_helper_exported_for_checks(self) -> None:
        self.assertIn("stripFrontendSuccessTerminal", self.source,
                      "regression: helper left the export list")

    def test_failure_envelope_kept(self) -> None:
        # The failure arm still carries the raw diagnostic loudly.
        self.assertIn("_ -> pure (Left (FrontendFailed captured))",
                      self.source,
                      "regression: failure path changed shape")

    def test_capped_streams_refuse_loudly(self) -> None:
        # Diagnostics must never be silently truncated on a path the
        # goldens compare byte-exactly (mirrors runStage).
        self.assertIn("doCapped drained -> pure (Left (FrontendFailed captured))",
                      self.source,
                      "regression: capped-stream refusal is missing")


class CompileWarningsCheckExecutionTest(unittest.TestCase):
    """Execution: the focused Haskell checks pass when built."""

    def test_source_to_jar_check_green(self) -> None:
        result = _run_check_binary()
        if result is None:
            self.skipTest("source-to-jar-check not built here")
        code, out = result
        self.assertEqual(code, 0,
                         f"regression: source-to-jar-check failed:\n{out}")
        self.assertIn("SourceToJarCheck: all checks passed", out)
        self.assertNotIn("FAIL", out)

    def test_success_diagnostic_legs_present(self) -> None:
        result = _run_check_binary()
        if result is None:
            self.skipTest("source-to-jar-check not built here")
        _, out = result
        for leg in (
            "PASS success strips exactly the terminal marker after warnings",
            "PASS clean compile stays byte-silent",
            "PASS marker-free diagnostics pass through untouched",
            "PASS mid-stream marker-like line is kept",
            "PASS nonzero-status terminal marker is kept",
            "PASS stripped warnings keep multibyte quotes byte-identical",
        ):
            self.assertIn(leg, f"regression: check leg missing: {leg}")


if __name__ == "__main__":
    unittest.main()
