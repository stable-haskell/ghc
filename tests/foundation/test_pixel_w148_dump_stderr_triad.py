# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for vanished GHC dump output.

Defect (``testsuite-pixel`` cluster ``ado:ado004`` plus row ``54`` of the
``haddock/should_compile_flag_haddock`` family): the native compile exits 0
but the actual ``comp.stderr`` is empty, while the goldens expect dump
output -- the full ``-ddump-types`` dump for ``ado004`` (via its own
``OPTIONS_GHC`` pragma, ending in the ``Dependent modules`` /
``Dependent packages`` footer) and the ``-ddump-parsed`` dump for the
haddock-flag row (via per-test ``-haddock -Winvalid-haddock`` plus the
dump flag). The adapter already forwards every one of these tokens to
the real pinned-GHC frontend verbatim (verified in-process below);
the bytes vanished downstream: both the compile-only lane
(``runOneFrontend.toOutcome``) and the link lane
(``Pipeline.runStagesWithVerifierIn``) dropped the captured frontend
*stdout* on ``ProcOk`` -- only stderr was ever forwarded (Wave 1
warnings fix), so genuine ``-ddump-*`` output never reached the
driver's streams.

Fix (owned seam only: ``native-hs/driver/``,
``native-hs/native-cli/``): ``ProcOk`` now forwards the captured
frontend stdout byte-verbatim to our own stdout
(``frontendStdoutBytes``: no marker strip -- the wrapper terminal
marker lives on stderr only) before forwarding stderr minus the
marker; capped, incomplete, or failed streams still refuse loudly
with the capture as evidence (``FrontendFailed``). Clean compiles
stay byte-silent on both streams: no banner is added or removed on
the dump path. ``JarMain.hs`` is untouched (announcements keep their
existing gated paths).

Execution note: adapter and source-contract legs run in-process
(milliseconds). Haskell legs run
``.build/native-cli/bin/source-to-jar-check`` when this worktree has
built it (``make native-jar-check-build``) and skip otherwise. Live
CLI legs run ``.build/native-cli/bin/jvm-unknown-java25-ghc-native``
against ``GHC_JVM_HOME`` (or ``NATIVE_JAR_BIN``) when present and
skip otherwise.

See Note [Frontend dump output on success] in
``native-hs/driver/SourceToJar.hs`` and Note [Supervisor success
terminal marker] in ``native-hs/driver/SupervisedCapture.hs``.
"""

from __future__ import annotations

import importlib.util as _ilu
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ADAPTER_PATH = ROOT / "scripts" / "ghc_testsuite_compiler_adapter.py"
SOURCE = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
PIPELINE = ROOT / "native-hs" / "native-cli" / "Pipeline.hs"
CAPTURE = ROOT / "native-hs" / "driver" / "SupervisedCapture.hs"
CHECK_SRC = ROOT / "native-hs" / "driver" / "SourceToJarCheck.hs"
JARMAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
CHECK_BIN = ROOT / ".build" / "native-cli" / "bin" / "source-to-jar-check"

DUMP_NOTE = "Frontend dump output on success"
MARKER_NOTE = "Supervisor success terminal marker"
DIAG_NOTE = "Frontend diagnostics on success"
TERMINAL_MARKER = "supervisor: tool-terminal si_code si_status 1 0\n"


def _load_adapter():
    spec = _ilu.spec_from_file_location("dump_stderr_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["dump_stderr_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


def _cli_binary() -> Path | None:
    """The built native CLI, or None when it was never built."""
    override = os.environ.get("NATIVE_JAR_BIN")
    if override:
        candidate = Path(override)
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return candidate
        return None
    candidate = (ROOT / ".build" / "native-cli" / "bin"
                 / "jvm-unknown-java25-ghc-native")
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    return None


def _install_home() -> Path | None:
    """An installed prefix with a working frontend, or None."""
    raw = os.environ.get("GHC_JVM_HOME")
    if not raw:
        return None
    home = Path(raw)
    frontend = (home / "libexec" / "ghc-jvm" / "frontend"
                / "bin" / "ghc-jvm-frontend")
    if frontend.is_file() and os.access(frontend, os.X_OK):
        return home
    return None


def _run_cli(binary: Path, args: list[str], cwd: Path,
             extra_env: dict | None = None) -> subprocess.CompletedProcess:
    env = {"PATH": "/usr/bin:/bin", "HOME": str(cwd)}
    if extra_env:
        env.update(extra_env)
    return subprocess.run([str(binary), *args], cwd=cwd, capture_output=True,
                          text=True, timeout=300, env=env)


DUMP_FIXTURE = "module DumpMe where\ndumpMe :: Int\ndumpMe = 42\n"
HADDOCK_FIXTURE = ("module HaddockMe where\n"
                   "-- | Increment the argument.\n"
                   "inc :: Int -> Int\ninc x = x + 1\n")


def _function_body(source: str, name: str) -> str:
    """The lines of the top-level definition ``name`` (the
    ``name :: ...`` definition site, never an export-list or call
    site) up to the next top-level line."""
    lines = source.splitlines()
    start = next(i for i, line in enumerate(lines)
                 if line == name
                 or line.startswith(name + " ")
                 or line.startswith(name + "::"))
    collected = [lines[start]]
    for line in lines[start + 1:]:
        if (line and not line[0].isspace()
                and not line.startswith("--")
                and not line.startswith(name + " ")
                and not line.startswith(name + "::")
                and line != name):
            break
        collected.append(line)
    return "\n".join(collected)


class DumpRegressionTest(unittest.TestCase):
    """Regression: the failing-first shapes stay fixed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()
        cls.source = SOURCE.read_text(encoding="utf-8")
        cls.pipeline = PIPELINE.read_text(encoding="utf-8")

    def test_adapter_forwards_cluster_dump_spellings(self) -> None:
        # Failing-first direction at the owned boundary: if the
        # adapter ever stopped forwarding these, no downstream fix
        # could restore the goldens. Every cluster dump spelling --
        # including -haddock -- rides verbatim, in order.
        for flags in (["-c", "-ddump-types", "A.hs"],
                      ["-c", "-haddock", "-Winvalid-haddock",
                       "-ddump-parsed", "A.hs"],
                      ["-c", "-haddock", "-Winvalid-haddock",
                       "-ddump-parsed-ast", "A.hs"]):
            with self.subTest(flags=flags):
                forwarded = self.adapter.compile_arguments(list(flags))
                for token in flags:
                    if token not in ("-c", "A.hs"):
                        self.assertIn(token, forwarded)

    def test_note_anchors_present(self) -> None:
        self.assertIn(f"Note [{DUMP_NOTE}]", self.source,
                      "regression: the dump-forwarding Note is missing")
        self.assertIn(f"Note [{MARKER_NOTE}]",
                      CAPTURE.read_text(encoding="utf-8"),
                      "regression: the marker Note is missing")
        self.assertIn(f"See Note [{DUMP_NOTE}]", self.pipeline,
                      "regression: the link-lane Note pointer is missing")

    def test_stdout_forward_wired_into_compile_only_outcome(self) -> None:
        self.assertIn("forwardFrontendStdout captured", self.source,
                      "regression: ProcOk no longer forwards stdout")
        self.assertIn("forwardFrontendStderr captured", self.source,
                      "regression: ProcOk no longer forwards stderr")

    def test_streams_forward_wired_into_link_lane(self) -> None:
        self.assertIn("forwardFrontendStreams captured", self.pipeline,
                      "regression: link-lane ProcOk no longer forwards")
        self.assertIn(", forwardFrontendStreams\n  ) where", self.pipeline,
                      "regression: link-lane forwarder left unexported")
        self.assertIn("BS.hPut stdout (frontendStdoutBytes out)",
                      self.pipeline,
                      "regression: link-lane stdout forward is missing")
        self.assertIn("BS.hPut stderr (stripFrontendSuccessTerminal",
                      self.pipeline,
                      "regression: link-lane stderr forward is missing")

    def test_failure_envelope_kept(self) -> None:
        self.assertIn("_ -> pure (Left (FrontendFailed captured))",
                      self.source,
                      "regression: compile-only failure path changed shape")
        self.assertIn("_ -> return (Left (FrontendFailed captured))",
                      self.pipeline,
                      "regression: link-lane failure path changed shape")


class DumpPositiveTest(unittest.TestCase):
    """Positive (``+``): dump bytes ride end to end on exit 0."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_live_ddump_types_reaches_stdout(self) -> None:
        binary, home = _cli_binary(), _install_home()
        if binary is None or home is None:
            self.skipTest("needs the built native CLI and GHC_JVM_HOME")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "DumpMe.hs").write_text(DUMP_FIXTURE, encoding="utf-8")
            proc = _run_cli(
                binary,
                ["--home", str(home), "-c", "-O0",
                 "-fno-dump-with-ways", "-ddump-types", "DumpMe.hs"],
                work, extra_env={"GHC_JVM_HOME": str(home)})
            self.assertEqual(proc.returncode, 0, proc.stderr)
            # The ado004 golden footer: the full -ddump-types dump,
            # not an empty stream.
            self.assertIn("Dependent modules:", proc.stdout)
            self.assertIn("Dependent packages:", proc.stdout)
            # No wrapper chrome leaks into either stream.
            self.assertNotIn("supervisor: tool-terminal", proc.stdout)
            self.assertNotIn("supervisor: tool-terminal", proc.stderr)

    def test_live_ddump_parsed_reaches_stdout(self) -> None:
        binary, home = _cli_binary(), _install_home()
        if binary is None or home is None:
            self.skipTest("needs the built native CLI and GHC_JVM_HOME")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "HaddockMe.hs").write_text(HADDOCK_FIXTURE,
                                              encoding="utf-8")
            proc = _run_cli(
                binary,
                ["--home", str(home), "-c", "-O0",
                 "-fno-dump-with-ways", "-haddock",
                 "-ddump-parsed", "HaddockMe.hs"],
                work, extra_env={"GHC_JVM_HOME": str(home)})
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(proc.stdout.strip(),
                            "dump output vanished with exit 0")
            self.assertIn("HaddockMe", proc.stdout)
            self.assertNotIn("supervisor: tool-terminal", proc.stdout)
            self.assertNotIn("supervisor: tool-terminal", proc.stderr)

    def test_live_clean_compile_stays_silent(self) -> None:
        binary, home = _cli_binary(), _install_home()
        if binary is None or home is None:
            self.skipTest("needs the built native CLI and GHC_JVM_HOME")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "DumpMe.hs").write_text(DUMP_FIXTURE, encoding="utf-8")
            proc = _run_cli(
                binary,
                ["--home", str(home), "-c", "-O0",
                 "-fno-dump-with-ways", "DumpMe.hs"],
                work, extra_env={"GHC_JVM_HOME": str(home)})
            self.assertEqual(proc.returncode, 0, proc.stderr)
            # No dump requested: both streams stay byte-silent, so no
            # banner or marker can leak through the new forward path.
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")

    def test_check_binary_dump_legs_present(self) -> None:
        if not CHECK_BIN.is_file() or not os.access(CHECK_BIN, os.X_OK):
            self.skipTest("source-to-jar-check not built here")
        try:
            proc = subprocess.run(
                [str(CHECK_BIN)], stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL,
                timeout=300, cwd="/tmp", text=True,
                env={**os.environ,
                     "JVM_GHC_SCHEMA": str(ROOT / "schemas"
                                           / "jstg-v2.schema.json")})
        except (OSError, subprocess.SubprocessError):
            self.skipTest("source-to-jar-check not runnable here")
        self.assertEqual(proc.returncode, 0,
                         f"regression: source-to-jar-check failed:\n{proc.stdout}")
        for leg in (
            "PASS dump stdout rides byte-verbatim",
            "PASS marker-like line inside dump output survives",
            "PASS trailing marker-shaped line survives on stdout",
            "PASS dump stdout keeps multibyte bytes byte-identical",
            "PASS empty dump stdout stays empty",
            "PASS stdout verbatim and stderr strip disagree exactly on the marker",
        ):
            self.assertIn(leg, f"regression: check leg missing: {leg}")


class DumpNegativeTest(unittest.TestCase):
    """Negative (``-``): refusals and foreign shapes stay loud."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()
        cls.source = SOURCE.read_text(encoding="utf-8")
        cls.pipeline = PIPELINE.read_text(encoding="utf-8")

    def test_capped_streams_refuse_loudly(self) -> None:
        # Dump bytes the goldens compare byte-exactly must never be
        # silently truncated: capped or incomplete streams refuse with
        # the capture as evidence on every forward path.
        for body in (
            _function_body(self.source, "forwardFrontendStdout"),
            _function_body(self.source, "forwardFrontendStderr"),
        ):
            with self.subTest(body=body.splitlines()[0]):
                self.assertIn("doCapped drained -> pure "
                              "(Left (FrontendFailed captured))", body)
                self.assertIn("not (doEOF drained) -> pure "
                              "(Left (FrontendFailed captured))", body)
        streams = _function_body(self.pipeline, "forwardFrontendStreams")
        self.assertIn("doCapped out || doCapped err", streams)
        self.assertIn("not (doEOF out) || not (doEOF err)", streams)

    def test_stdout_never_strips(self) -> None:
        # The wrapper terminal marker lives on stderr only: stdout
        # rides byte-verbatim, so a marker-like dump line survives.
        out_body = _function_body(self.source, "forwardFrontendStdout")
        self.assertIn("frontendStdoutBytes", out_body)
        self.assertNotIn("strip", out_body,
                         "stdout must never pass through the marker strip")

    def test_unbounded_dumps_still_refused(self) -> None:
        # Unevidenced unbounded dump siblings stay refused at the
        # adapter (no silent drop, no forward).
        for argv in (["-c", "-ddump-tc-trace", "T.hs"],
                     ["-c", "-ddump-core-trace", "T.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(Exception):
                    self.adapter.compile_arguments(list(argv))

    def test_no_per_test_special_casing(self) -> None:
        # No behavior may branch on a test name. The product Notes
        # cite the live failing tests as evidence (repo convention),
        # so comment lines may mention them -- but no code line may.
        tokens = ("ado004", "should_compile_flag_haddock", "T17544")
        for path, text in ((SOURCE, self.source),
                           (PIPELINE, self.pipeline),
                           (CHECK_SRC, CHECK_SRC.read_text(
                               encoding="utf-8"))):
            for lineno, line in enumerate(text.splitlines(), 1):
                for token in tokens:
                    if token in line:
                        self.assertTrue(
                            line.lstrip().startswith("--"),
                            f"special-casing: {token} in code "
                            f"{path.name}:{lineno}")

    def test_no_new_cli_flags_and_no_banner_writes(self) -> None:
        jar_main = JARMAIN.read_text(encoding="utf-8")
        self.assertNotIn("forwardFrontend", jar_main,
                         "scope creep: JarMain.hs must stay untouched")
        self.assertNotIn("frontendStdoutBytes", jar_main,
                         "scope creep: JarMain.hs must stay untouched")
        for text, name in ((self.source, "SourceToJar"),
                           (self.pipeline, "Pipeline")):
            self.assertNotIn("--forward-dump", text,
                             f"flag sprawl in {name}: the fix adds no flag")
            self.assertNotIn("Compiling dump", text,
                             f"banner leak in {name}: no banner writes")


if __name__ == "__main__":
    unittest.main()
