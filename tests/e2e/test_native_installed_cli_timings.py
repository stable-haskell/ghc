#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Measure installed native CLI phases on fresh Hello and cgrun003 inputs.

Pure, no children or writes:
  python3 -B tests/e2e/test_native_installed_cli_timings.py PureTimings -v
Actual singleton, ONLY under the existing admitted outer controller:
  GHC_JVM_NATIVE_PLAN_LEASED=1 GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_native_installed_cli_timings.py NativeInstalledCliTimings.test_fresh_hello_with_timings -v

Reuse the installed-basics prologue, original Hello source/output, compiler
sandbox exactly once, CPU60/compile300 bounds, clean environment and owned
cleanup. The actual command is the installed CLI --timings Main.hs, with the
normal default output Main.jar. Compiler streams are retained unchanged and
compile-timings.json is written BEFORE checking compiler success, including
nonzero/signal exits and exceptions returned by the shared child helper.
An externally killed controller cannot promise a final JSON write; the shared
compiler tee still retains each received raw prefix before forwarding it.

PipelineTiming.hs is an input binding. BEGIN/END observations and their actual
nanosecond fields are parsed without timing thresholds or invented durations.
Missing END is INCOMPLETE. 'returned' may contain a compiler refusal and never
proves success. A successful compiler must separately create the fresh JAR;
only that JAR is copied elsewhere and run for exact Hello JVM! LF/empty stderr/0.
No native oracle, optimization, speedup or broad compatibility claim is made.
Markers/profile existence are prerequisites, not admission. The outer owner
binds source/tool/install/profile bytes and whole-tree wall/RSS/process/log caps.
All compiler/JVM execution remains UNRUN until such an admitted window.

The cgrun003 case is a phase diagnostic against the current installed CLI,
not an official testsuite-harness pass, a fresh native-GHC differential, or a
speed claim. It binds upstream's original source and 42-LF expected output,
compiles at -O0 with an explicit JAR destination, and records compiler phases
and exit before checking success.
"""
from __future__ import annotations

import importlib.util
import json
import re
import subprocess
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("installed_basics_for_cli_timings",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert SPEC is not None and SPEC.loader is not None
basics = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = basics
SPEC.loader.exec_module(basics)
demo = basics.demo
TIMING_SOURCE = ROOT / "native-hs/native-pipeline/PipelineTiming.hs"
UPSTREAM_CGRUN003_SOURCE = Path(
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/"
    "tests/codeGen/should_run/cgrun003.hs"
)
UPSTREAM_CGRUN003_STDOUT = UPSTREAM_CGRUN003_SOURCE.with_suffix(".stdout")
UPSTREAM_CGRUN003_SOURCE_SHA256 = "834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e"
UPSTREAM_CGRUN003_STDOUT_SHA256 = "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0"
UPSTREAM_CGRUN003_EXPECTED = b"42\n"
PHASES = frozenset(("schema-binding", "source-digest", "jdk-probe", "resource-digests",
    "frontend", "native-full-validation", "native-sibling-validation", "jstg-publication",
    "jvm-emission", "jvm-re-emission", "archive-binding", "assembly", "pruning", "publication",
    "boot-java-validation", "boot-java-pre-digest", "boot-java-dir-setup", "boot-java-post-digest",
    "boot-validator-snapshot", "boot-snapshot-read", "boot-snapshot-write", "boot-snapshot-reread",
    "boot-snapshot-compare", "boot-validator-version-tool", "boot-validator-validation-tool",
    "boot-java-gate", "boot-java-supervisor-wait", "boot-java-supervisor-reap",
    "boot-java-drain-join", "boot-java-cleanup", "boot-receipt-recheck",
    "boot-archive-establishment", "native-envelope", "native-envelope-stage"))
BEGIN = re.compile(rb"timing: BEGIN ([a-z-]+) monotonic_ns=([0-9]+)")
END = re.compile(rb"timing: END ([a-z-]+) monotonic_ns=([0-9]+) elapsed_ns=([0-9]+) outcome=(returned|exception)")


def _compile_argv(cli: Path) -> list[str]:
    return [str(cli), "--timings", "Main.hs"]


def _u64(raw: bytes) -> int | None:
    if len(raw) > 20 or len(raw) > 1 and raw.startswith(b"0"):
        return None
    value = int(raw)
    return value if value < 2**64 else None


def _parse_timings(stderr: bytes | None) -> dict:
    """Parse literal LF records; keep diagnostics raw in the separate stream.

    Issues are measurement facts, never a replacement for compiler status.
    Pair only actual matching events; do not synthesize an end or duration.
    """
    events, phases, stack, issues = [], [], [], []
    if stderr is None:
        return dict(observed=False, events=events, phases=phases,
                    issues=[dict(kind="stderr-not-retained")], diagnostic_lines=0)
    lines = stderr.split(b"\n")
    previous, diagnostic_lines = None, 0
    for index, raw in enumerate(lines):
        if index == len(lines) - 1 and not raw:
            continue
        if not raw.startswith(b"timing:"):
            diagnostic_lines += 1
            continue
        if index == len(lines) - 1:
            issues.append(dict(line=index + 1, kind="incomplete-timing-line"))
            continue
        begin, end = BEGIN.fullmatch(raw), END.fullmatch(raw)
        match = begin or end
        if match is None:
            issues.append(dict(line=index + 1, kind="malformed-timing-line"))
            continue
        phase, now = match[1].decode("ascii"), _u64(match[2])
        elapsed = _u64(end[3]) if end is not None else None
        if phase not in PHASES or now is None or end is not None and elapsed is None:
            issues.append(dict(line=index + 1, kind="invalid-phase-or-word64"))
            continue
        if previous is not None and now < previous:
            issues.append(dict(line=index + 1, kind="nonmonotonic-event"))
        previous = now
        event = dict(line=index + 1, event="BEGIN" if begin else "END",
                     phase=phase, monotonic_ns=now)
        events.append(event)
        if begin:
            record = dict(phase=phase, begin_ns=now, end_ns=None, elapsed_ns=None,
                          outcome=None, completion="INCOMPLETE")
            phases.append(record)
            stack.append(record)
            continue
        event.update(elapsed_ns=elapsed, outcome=end[4].decode("ascii"))
        if not stack or stack[-1]["phase"] != phase:
            issues.append(dict(line=index + 1, kind="END-without-matching-BEGIN"))
            continue
        record = stack.pop()
        valid = now >= record["begin_ns"] and elapsed == now - record["begin_ns"]
        record.update(end_ns=now, elapsed_ns=elapsed, outcome=event["outcome"],
                      completion="COMPLETE" if valid else "INVALID")
        if not valid:
            issues.append(dict(line=index + 1, kind="elapsed-does-not-match-timestamps"))
    return dict(observed=True, events=events, phases=phases, issues=issues,
                diagnostic_lines=diagnostic_lines)


def _optional_binding(path: Path):
    return basics._file_binding(path) if path.is_file() else None


def _read_optional(path: Path):
    return path.read_bytes() if path.is_file() else None


def _retain_compile(pro, argv, work, result, error):
    """Retain factual status/artifacts/measurements before any success assert."""
    source, jar = work / "Main.hs", work / "Main.jar"
    demo.retain_build(pro.logdir, "compile", source, jar)
    stdout, stderr = (pro.logdir / f"compile.{name}.bin" for name in ("stdout", "stderr"))
    command = pro.logdir / "compile.command.txt"
    record = dict(
        schema=1, requested_argv=list(argv), cwd=str(work),
        cpu_seconds=60, compile_timeout_seconds=basics.common.COMPILE_TIMEOUT,
        returncode=result.returncode if result is not None else None,
        wrapper_error_type=type(error).__name__ if error is not None else None,
        source=_optional_binding(source), jar=_optional_binding(jar),
        command_record=_optional_binding(command),
        stdout=_optional_binding(stdout), stderr=_optional_binding(stderr),
        timing=_parse_timings(_read_optional(stderr)),
        timing_meaning="observations only; returned is not compiler success",
    )
    (pro.logdir / "compile-timings.json").write_text(
        json.dumps(record, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    return record


def _compile_measured(test, pro, argv, work):
    try:
        result = basics._compile(test, pro, "compile", argv, work)
    except BaseException as error:
        try:
            _retain_compile(pro, argv, work, None, error)
        except BaseException as retention_error:
            error.add_note("compile measurement retention failed: " + type(retention_error).__name__)
            raise error from retention_error
        raise
    record = _retain_compile(pro, argv, work, result, None)
    return result, record


def _require_compile_success(test, result, record):
    test.assertEqual(result.returncode, 0, "installed compilation failed; inspect compile-timings.json/raw streams")
    test.assertTrue(record["timing"]["events"], "no compiler timing events observed")
    test.assertEqual(record["timing"]["issues"], [], "invalid measurement; raw stderr retained")
    test.assertTrue(record["timing"]["phases"])
    test.assertTrue(all(p["completion"] == "COMPLETE" for p in record["timing"]["phases"]),
                    "incomplete phase measurement; no duration invented")


class NativeInstalledCliTimings(unittest.TestCase):
    def test_fresh_hello_with_timings(self):
        pro = basics._prologue(self, "timings")
        work = demo.fresh_work(self, "native-cli-timings-")
        source = work / "Main.hs"
        source.write_text(basics.HELLO_SRC, encoding="utf-8")
        elsewhere = demo.fresh_work(self, "native-cli-timings-run-")
        copied = elsewhere / "Main.jar"
        argv = _compile_argv(pro.cli)
        run_argv = [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
        files = dict(basics._stable_files(pro), timings_test=Path(__file__), source=source,
                     timing_source=TIMING_SOURCE, demo_helper=Path(demo.__file__),
                     sandbox_helper=Path(basics.common.jvm_sandbox.__file__),
                     procgroup_helper=Path(demo.procgroup.__file__))
        bindings = basics._record_inputs(self, pro.logdir, files=files,
                                         commands=dict(compile=argv, run=run_argv))
        # Added after fresh-work cleanup registrations, so input files still
        # exist when this final check runs on either success or failure.
        self.addCleanup(basics._assert_file_bindings, self, bindings)
        result, record = _compile_measured(self, pro, argv, work)
        _require_compile_success(self, result, record)
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), "fresh Main.jar absent after compiler rc0")
        basics._place_only_jar(self, pro, jar, copied)
        run = basics._run_jar(self, pro, "run", run_argv, elsewhere)
        self.assertEqual((run.returncode, run.stdout, run.stderr), (0, basics.HELLO_OUT, b""))
        self.assertEqual(len(run.stdout), 11)

    def test_fresh_cgrun003_with_timings(self):
        pro = basics._prologue(self, "cgrun003-timings")
        source_bytes = UPSTREAM_CGRUN003_SOURCE.read_bytes()
        expected = UPSTREAM_CGRUN003_STDOUT.read_bytes()
        self.assertEqual(basics._sha(source_bytes), UPSTREAM_CGRUN003_SOURCE_SHA256)
        self.assertEqual(basics._sha(expected), UPSTREAM_CGRUN003_STDOUT_SHA256)
        self.assertEqual(expected, UPSTREAM_CGRUN003_EXPECTED)

        work = demo.fresh_work(self, "native-cli-cgrun003-timings-")
        source = work / "Main.hs"
        jar = work / "Main.jar"
        source.write_bytes(source_bytes)
        self.assertEqual(source.read_bytes(), source_bytes)
        elsewhere = demo.fresh_work(self, "native-cli-cgrun003-timings-run-")
        copied = elsewhere / "Main.jar"
        argv = [str(pro.cli), "--timings", "-O0", "-o", str(jar), "Main.hs"]
        run_argv = [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4",
                    "-jar", str(copied)]
        files = dict(
            basics._stable_files(pro),
            timings_test=Path(__file__),
            source=source,
            upstream_source=UPSTREAM_CGRUN003_SOURCE,
            upstream_expected_stdout=UPSTREAM_CGRUN003_STDOUT,
            timing_source=TIMING_SOURCE,
            demo_helper=Path(demo.__file__),
            sandbox_helper=Path(basics.common.jvm_sandbox.__file__),
            procgroup_helper=Path(demo.procgroup.__file__),
        )
        bindings = basics._record_inputs(
            self, pro.logdir, files=files,
            commands=dict(compile=argv, run=run_argv),
        )
        self.addCleanup(basics._assert_file_bindings, self, bindings)
        # Preserve the immutable upstream contract before compiling, including
        # if the installed compiler exits nonzero or raises in its wrapper.
        demo.retain_build(pro.logdir, "upstream", UPSTREAM_CGRUN003_SOURCE,
                          UPSTREAM_CGRUN003_STDOUT)

        result, record = _compile_measured(self, pro, argv, work)
        _require_compile_success(self, result, record)
        self.assertTrue(jar.is_file(), "fresh explicit-output Main.jar absent after compiler rc0")
        basics._place_only_jar(self, pro, jar, copied)
        run = basics._run_jar(self, pro, "run", run_argv, elsewhere)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, UPSTREAM_CGRUN003_EXPECTED, b""))


class PureTimings(unittest.TestCase):
    def test_pinned_cgrun003_source_and_golden_bindings(self):
        source = UPSTREAM_CGRUN003_SOURCE.read_bytes()
        expected = UPSTREAM_CGRUN003_STDOUT.read_bytes()
        self.assertEqual(basics._sha(source), UPSTREAM_CGRUN003_SOURCE_SHA256)
        self.assertEqual(basics._sha(expected), UPSTREAM_CGRUN003_STDOUT_SHA256)
        self.assertEqual(expected, b"42\n")

    def test_exact_native_argv(self):
        self.assertEqual(_compile_argv(Path("/owned prefix/bin/native")),
                         ["/owned prefix/bin/native", "--timings", "Main.hs"])

    def test_source_bound_phase_names(self):
        names = re.findall(r'-> "([a-z-]+)"', TIMING_SOURCE.read_text())
        self.assertEqual(set(names), PHASES)

    def test_complete_repeated_and_nested_observations(self):
        raw = (b"timing: BEGIN schema-binding monotonic_ns=10\n"
               b"timing: BEGIN frontend monotonic_ns=11\n"
               b"timing: END frontend monotonic_ns=15 elapsed_ns=4 outcome=exception\n"
               b"timing: END schema-binding monotonic_ns=17 elapsed_ns=7 outcome=returned\n"
               b"timing: BEGIN frontend monotonic_ns=20\n"
               b"timing: END frontend monotonic_ns=20 elapsed_ns=0 outcome=returned\n")
        parsed = _parse_timings(raw)
        self.assertEqual(parsed["issues"], [])
        self.assertEqual([p["elapsed_ns"] for p in parsed["phases"]], [7, 4, 0])
        self.assertEqual([p["outcome"] for p in parsed["phases"]], ["returned", "exception", "returned"])
        self.assertTrue(all(p["completion"] == "COMPLETE" for p in parsed["phases"]))

    def test_new_link_phases_parse_with_exact_order_and_durations(self):
        raw = (b"timing: BEGIN boot-receipt-recheck monotonic_ns=10\n"
               b"timing: END boot-receipt-recheck monotonic_ns=15 elapsed_ns=5 outcome=returned\n"
               b"timing: BEGIN boot-archive-establishment monotonic_ns=20\n"
               b"timing: END boot-archive-establishment monotonic_ns=28 elapsed_ns=8 outcome=returned\n"
               b"timing: BEGIN native-envelope monotonic_ns=30\n"
               b"timing: END native-envelope monotonic_ns=40 elapsed_ns=10 outcome=returned\n"
               b"timing: BEGIN native-envelope-stage monotonic_ns=50\n"
               b"timing: END native-envelope-stage monotonic_ns=80 elapsed_ns=30 outcome=returned\n")
        parsed = _parse_timings(raw)
        self.assertEqual(parsed["issues"], [])
        self.assertEqual([p["phase"] for p in parsed["phases"]], [
            "boot-receipt-recheck", "boot-archive-establishment",
            "native-envelope", "native-envelope-stage",
        ])
        self.assertEqual([p["elapsed_ns"] for p in parsed["phases"]], [5, 8, 10, 30])
        self.assertTrue(all(p["completion"] == "COMPLETE" for p in parsed["phases"]))

    def test_incomplete_phase_has_no_invented_end_or_duration(self):
        parsed = _parse_timings(b"timing: BEGIN frontend monotonic_ns=10\n")
        self.assertEqual(parsed["phases"], [dict(phase="frontend", begin_ns=10,
            end_ns=None, elapsed_ns=None, outcome=None, completion="INCOMPLETE")])
        self.assertFalse(_parse_timings(None)["observed"])

    def test_partial_end_is_not_a_complete_event(self):
        parsed = _parse_timings(b"timing: BEGIN frontend monotonic_ns=10\n"
            b"timing: END frontend monotonic_ns=11 elapsed_ns=1 outcome=returned")
        self.assertEqual(len(parsed["events"]), 1)
        self.assertEqual(parsed["issues"][0]["kind"], "incomplete-timing-line")
        self.assertEqual(parsed["phases"][0]["completion"], "INCOMPLETE")

    def test_raw_line_separators_are_not_normalized(self):
        raw = b"timing: BEGIN frontend monotonic_ns=10\n"
        for separator in (b"\r\n", b"\r", b"\xc2\x85", b"\xe2\x80\xa8"):
            with self.subTest(separator=separator):
                parsed = _parse_timings(raw.replace(b"\n", separator))
                self.assertEqual(parsed["events"], [])
                self.assertTrue(parsed["issues"])

    def test_invalid_values_and_unknown_phases_are_retained_as_issues(self):
        for phase, number in (("unknown", "1"), ("frontend", "01"),
                              ("frontend", str(2**64)), ("frontend", "-1")):
            with self.subTest(phase=phase, number=number):
                parsed = _parse_timings(f"timing: BEGIN {phase} monotonic_ns={number}\n".encode())
                self.assertFalse(parsed["events"])
                self.assertTrue(parsed["issues"])

    def test_bad_pair_or_duration_never_becomes_valid(self):
        prefix = b"timing: BEGIN frontend monotonic_ns=10\n"
        for suffix in (b"timing: END assembly monotonic_ns=11 elapsed_ns=1 outcome=returned\n",
                       b"timing: END frontend monotonic_ns=11 elapsed_ns=9 outcome=returned\n",
                       b"timing: END frontend monotonic_ns=9 elapsed_ns=1 outcome=returned\n"):
            with self.subTest(suffix=suffix):
                parsed = _parse_timings(prefix + suffix)
                self.assertTrue(parsed["issues"])
                self.assertNotEqual(parsed["phases"][0]["completion"], "COMPLETE")
        self.assertTrue(_parse_timings(b"timing: END frontend monotonic_ns=11 elapsed_ns=1 outcome=returned\n")["issues"])

    def test_diagnostic_bytes_do_not_hide_or_become_timing_events(self):
        raw = b"error: arbitrary \xff diagnostics\n" + b"timing: BEGIN frontend monotonic_ns=10\n"
        parsed = _parse_timings(raw)
        self.assertEqual(parsed["diagnostic_lines"], 1)
        self.assertEqual(len(parsed["events"]), 1)

    def test_returned_phase_does_not_mean_compiler_success(self):
        parsed = _parse_timings(b"timing: BEGIN frontend monotonic_ns=10\n"
            b"timing: END frontend monotonic_ns=11 elapsed_ns=1 outcome=returned\n")
        self.assertEqual(parsed["phases"][0]["outcome"], "returned")
        result = subprocess.CompletedProcess(["native"], 2, b"", b"refusal")
        with self.assertRaises(AssertionError):
            _require_compile_success(self, result, dict(timing=parsed))

    def test_nonzero_compile_is_retained_before_success_assertion(self):
        result = subprocess.CompletedProcess(["native"], -24, b"raw-out", b"raw-err")
        record = dict(timing=dict(events=[], phases=[], issues=[]))
        with mock.patch.object(basics, "_compile", return_value=result) as compile_call, \
                mock.patch(__name__ + "._retain_compile", return_value=record) as retain:
            actual, saved = _compile_measured(self, "pro", ["native", "--timings", "Main.hs"], Path("/owned"))
            compile_call.assert_called_once_with(self, "pro", "compile", ["native", "--timings", "Main.hs"], Path("/owned"))
            retain.assert_called_once_with("pro", ["native", "--timings", "Main.hs"], Path("/owned"), result, None)
            with self.assertRaises(AssertionError):
                _require_compile_success(self, actual, saved)

    def test_wrapper_failure_is_retained_and_original_exception_survives(self):
        error = AssertionError("shared helper timeout")
        with mock.patch.object(basics, "_compile", side_effect=error), \
                mock.patch(__name__ + "._retain_compile") as retain:
            with self.assertRaises(AssertionError) as caught:
                _compile_measured(self, "pro", ["native"], Path("/owned"))
            self.assertIs(caught.exception, error)
            retain.assert_called_once_with("pro", ["native"], Path("/owned"), None, error)

    def test_retention_error_does_not_replace_compiler_helper_failure(self):
        error = AssertionError("compile")
        with mock.patch.object(basics, "_compile", side_effect=error), \
                mock.patch(__name__ + "._retain_compile", side_effect=OSError("disk")):
            with self.assertRaises(AssertionError) as caught:
                _compile_measured(self, "pro", ["native"], Path("/owned"))
            self.assertIs(caught.exception, error)
            self.assertIn("compile measurement retention failed: OSError", error.__notes__)

    def test_json_retains_status_jar_and_partial_timing_before_any_assert(self):
        pro = mock.Mock(logdir=Path("/owned/log"))
        raw = b"diagnostic\n" + b"timing: BEGIN frontend monotonic_ns=123\n"
        result = subprocess.CompletedProcess(["native"], 7, b"out", raw)
        with mock.patch.object(demo, "retain_build") as artifacts, \
                mock.patch(__name__ + "._optional_binding", side_effect=lambda p: dict(path=str(p))), \
                mock.patch(__name__ + "._read_optional", return_value=raw), \
                mock.patch.object(Path, "write_text", return_value=1) as write:
            record = _retain_compile(pro, ["native", "--timings", "Main.hs"], Path("/owned/work"), result, None)
            artifacts.assert_called_once_with(pro.logdir, "compile", Path("/owned/work/Main.hs"), Path("/owned/work/Main.jar"))
            self.assertEqual(json.loads(write.call_args.args[0]), record)
            self.assertEqual(record["returncode"], 7)
            self.assertEqual(record["jar"], dict(path="/owned/work/Main.jar"))
            self.assertEqual(record["timing"]["phases"][0]["completion"], "INCOMPLETE")
            self.assertIsNone(record["timing"]["phases"][0]["elapsed_ns"])


if __name__ == "__main__":
    unittest.main()
