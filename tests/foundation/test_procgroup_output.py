#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Real child bytes must reach an opt-in observer before the child exits.

Only tiny owned Python children run here; no compiler, JVM or network is used.
The default capture-only process helper remains covered by test_procgroup.py.
"""
from __future__ import annotations

import ast
from contextlib import ExitStack
import importlib.util
import io
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("procgroup_output_test", ROOT / "scripts/procgroup.py")
procgroup = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(procgroup)


def demo_functions(stdout, stderr):
    """Load only the actual helper definitions; do not discover any E2E legs."""
    tree = ast.parse((ROOT / "tests/e2e/test_source_to_jar_demo.py").read_text())
    selected = [node for node in tree.body if isinstance(node, ast.FunctionDef)
                and node.name in {"_write_raw", "run_child", "write_run_log"}]
    assert len(selected) == 3
    namespace = {"ExitStack": ExitStack, "Path": Path, "unittest": unittest,
                 "subprocess": subprocess, "procgroup": procgroup,
                 "sys": type("Streams", (), {"stdout": stdout, "stderr": stderr})(),
                 "is_java_jar_run": lambda argv: False}
    exec(compile(ast.Module(body=selected, type_ignores=[]), "actual-demo-helpers", "exec"), namespace)
    return namespace


class RawStream:
    def __init__(self, sink):
        self.buffer = sink

    def flush(self):
        self.buffer.flush()


class RealOutputBeforeExit(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(prefix="procgroup-output-")
        self.addCleanup(temporary.cleanup)
        self.work = Path(temporary.name)
        self.env = {"HOME": str(self.work), "TMPDIR": str(self.work), "LC_ALL": "C"}

    def argv(self, code):
        return [sys.executable, "-B", "-c",
                "import resource; resource.setrlimit(resource.RLIMIT_CPU, (2, 2))\n" + code]

    def gone(self, pid):
        with self.assertRaises(ProcessLookupError):
            os.kill(pid, 0)

    def test_flushed_both_streams_are_observed_before_exit(self):
        release, exited = self.work / "release", self.work / "exited"
        code = ("import os, pathlib, time\n"
                "os.write(1, b'out\\x00\\xff'); os.write(2, b'err\\x00\\xfe')\n"
                "end = time.monotonic() + .6\n"
                f"while not pathlib.Path({str(release)!r}).exists() and time.monotonic() < end: time.sleep(.005)\n"
                f"pathlib.Path({str(exited)!r}).write_text('done')\n"
                f"raise SystemExit(0 if pathlib.Path({str(release)!r}).exists() else 9)\n")
        chunks = {"stdout": bytearray(), "stderr": bytearray()}

        def observed(stream, raw):
            self.assertIsInstance(raw, bytes)
            self.assertTrue(raw)
            self.assertFalse(exited.exists(), "output arrived only after child exit")
            chunks[stream].extend(raw)
            if all(chunks.values()):
                release.write_text("release after actual bytes")

        result = procgroup.run(self.argv(code), timeout=2, env=self.env, text=False,
                               output_callback=observed)
        self.assertEqual((result.returncode, result.stdout, result.stderr),
                         (0, b"out\x00\xff", b"err\x00\xfe"))
        self.assertEqual({k: bytes(v) for k, v in chunks.items()},
                         {"stdout": result.stdout, "stderr": result.stderr})

    def test_split_utf8_callback_is_raw_and_text_capture_keeps_newline_semantics(self):
        release = self.work / "release"
        chunks = []

        def observed(stream, raw):
            self.assertEqual(stream, "stdout")
            chunks.append(raw)
            release.touch()

        code = ("import os, pathlib, time\n"
                "os.write(1, b'\\xe2')\n"
                f"while not pathlib.Path({str(release)!r}).exists(): time.sleep(.005)\n"
                "os.write(1, b'\\x82\\xac\\r\\nnext\\rend')\n")
        result = procgroup.run(self.argv(code), timeout=2, env=self.env,
                               output_callback=observed)
        self.assertGreaterEqual(len(chunks), 2)
        self.assertEqual(chunks[0], b"\xe2")
        self.assertEqual(b"".join(chunks), b"\xe2\x82\xac\r\nnext\rend")
        self.assertEqual(result.stdout, "€\nnext\nend")

    def test_multiple_chunks_preserve_each_stream_and_exit_status(self):
        chunks = {"stdout": [], "stderr": []}
        result = procgroup.run(self.argv("import os\nos.write(1, b'a' * 150000)\nos.write(2, b'b' * 90000)\nraise SystemExit(7)\n"),
                               timeout=3, env=self.env, text=False,
                               output_callback=lambda stream, raw: chunks[stream].append(raw))
        self.assertEqual(result.returncode, 7)
        for stream, expected in [("stdout", b"a" * 150000), ("stderr", b"b" * 90000)]:
            self.assertGreater(len(chunks[stream]), 1)
            self.assertEqual(b"".join(chunks[stream]), expected)
            self.assertEqual(getattr(result, stream), expected)

    def test_timeout_retains_exact_observed_bytes_and_reaps_child(self):
        chunks = {"stdout": [], "stderr": []}
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            procgroup.run(self.argv("import os,time\nos.write(1, str(os.getpid()).encode()+b'\\n')\nos.write(2, b'error\\xff')\ntime.sleep(5)\n"),
                          timeout=.2, env=self.env, text=False,
                          output_callback=lambda stream, raw: chunks[stream].append(raw))
        self.assertEqual(caught.exception.output, b"".join(chunks["stdout"]))
        self.assertEqual(caught.exception.stderr, b"error\xff")
        self.gone(int(caught.exception.output))

    def test_callback_failure_kills_and_reaps_owned_child_without_retry(self):
        pids = []
        error = OSError("owned sink failed")

        def failed(stream, raw):
            pids.append(int(raw))
            raise error

        with self.assertRaises(OSError) as caught:
            procgroup.run(self.argv("import os,time\nos.write(1,str(os.getpid()).encode())\ntime.sleep(5)\n"),
                          timeout=2, env=self.env, text=False, output_callback=failed)
        self.assertIs(caught.exception, error)
        self.assertEqual(len(pids), 1)
        self.gone(pids[0])

    def test_callback_timeout_exception_remains_callback_failure(self):
        error = subprocess.TimeoutExpired("callback", 17)
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            procgroup.run(self.argv("import os,time\nos.write(1,b'actual')\ntime.sleep(5)\n"),
                          timeout=2, env=self.env, output_callback=mock.Mock(side_effect=error))
        self.assertIs(caught.exception, error)

    def test_closed_streams_do_not_remove_child_wall_timeout(self):
        pidfile = self.work / "pid"
        code = ("import os,pathlib,time\n"
                f"pathlib.Path({str(pidfile)!r}).write_text(str(os.getpid()))\n"
                "os.close(1);os.close(2);time.sleep(5)\n")
        with self.assertRaises(subprocess.TimeoutExpired):
            procgroup.run(self.argv(code), timeout=.2, env=self.env,
                          output_callback=lambda stream, raw: self.fail("unexpected bytes"))
        self.gone(int(pidfile.read_text()))

    def test_invalid_callback_modes_refuse_before_child(self):
        with mock.patch.object(procgroup.subprocess, "Popen") as popen:
            with self.assertRaises(ValueError):
                procgroup.run(["unused"], timeout=1, capture_output=False, output_callback=lambda *a: None)
            with self.assertRaises(TypeError):
                procgroup.run(["unused"], timeout=1, output_callback=42)
            popen.assert_not_called()

    def test_capture_overflow_still_refuses_success_and_timeout(self):
        with mock.patch.object(procgroup, "MAX_CAPTURE_BYTES", 8):
            for sleeping in [False, True]:
                with self.subTest(sleeping=sleeping), self.assertRaises(procgroup.CaptureTruncatedError) as caught:
                    procgroup.run(self.argv("import os,time\nos.write(1,b'x'*32)\n" + ("time.sleep(5)\n" if sleeping else "")),
                                  timeout=.2, env=self.env, text=False, output_callback=lambda *args: None)
                self.assertEqual(caught.exception.timed_out, sleeping)

    def test_text_timeout_matches_capture_only_newline_conversion(self):
        outputs = []
        for callback in [None, lambda *args: None]:
            with self.assertRaises(subprocess.TimeoutExpired) as caught:
                procgroup.run(self.argv("import os,time\nos.write(1,b'line\\r\\nnext\\rend')\ntime.sleep(5)\n"),
                              timeout=.15, env=self.env, output_callback=callback)
            outputs.append(caught.exception.output)
        self.assertEqual(outputs, ["line\nnext\nend"] * 2)

    def test_callback_elapsed_time_counts_toward_deadline(self):
        chunks = []

        def slow(stream, raw):
            chunks.append(raw)
            time.sleep(.15)

        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            procgroup.run(self.argv("import os,time\nos.write(1,b'actual')\ntime.sleep(5)\n"),
                          timeout=.1, env=self.env, text=False, output_callback=slow)
        self.assertEqual(chunks, [b"actual"])
        self.assertEqual(caught.exception.output, b"actual")

    def test_compiler_tee_retains_and_forwards_bytes_before_exit(self):
        release, exited = self.work / "release", self.work / "exited"
        log = self.work / "logs"
        observed = {"stdout": bytearray(), "stderr": bytearray()}
        test = self

        class Sink:
            def __init__(self, stream):
                self.stream = stream

            def write(self, raw):
                test.assertFalse(exited.exists())
                observed[self.stream].extend(raw)
                test.assertEqual((log / f"compiler.{self.stream}.bin").read_bytes(),
                                 bytes(observed[self.stream]))
                if all(observed.values()):
                    release.touch()
                return len(raw)

            def flush(self):
                pass

        helpers = demo_functions(RawStream(Sink("stdout")), RawStream(Sink("stderr")))
        code = ("import os,pathlib,time\nos.write(1,b'out\\x00\\xff');os.write(2,b'err\\x00\\xfe')\n"
                f"while not pathlib.Path({str(release)!r}).exists(): time.sleep(.005)\n"
                f"pathlib.Path({str(exited)!r}).touch()\n")
        result = helpers["run_child"](self, log, "compiler", self.argv(code), self.work,
                                       2, self.env, tee_output=True)
        self.assertEqual((result.stdout, result.stderr), (b"out\x00\xff", b"err\x00\xfe"))
        self.assertEqual((log / "compiler.stdout.bin").read_bytes(), result.stdout)
        self.assertEqual((log / "compiler.stderr.bin").read_bytes(), result.stderr)

    def test_compiler_sink_failure_preserves_received_prefix_and_reaps(self):
        error = OSError("outer output sink failed")
        log = self.work / "logs"

        class FailedSink(io.BytesIO):
            def write(self, raw):
                raise error

        helpers = demo_functions(RawStream(FailedSink()), RawStream(io.BytesIO()))
        with self.assertRaises(OSError) as caught:
            helpers["run_child"](self, log, "compiler",
                                   self.argv("import os,time\nos.write(1,str(os.getpid()).encode())\ntime.sleep(5)\n"),
                                   self.work, 2, self.env, tee_output=True)
        self.assertIs(caught.exception, error)
        self.gone(int((log / "compiler.stdout.bin").read_bytes()))

    def test_default_consumer_has_no_callback_and_unchanged_capture(self):
        output, errors = io.BytesIO(), io.BytesIO()
        helpers = demo_functions(RawStream(output), RawStream(errors))
        result = subprocess.CompletedProcess(["owned-fake"], 3, b"out\xff", b"err\xfe")
        with mock.patch.object(procgroup, "run", return_value=result) as run:
            self.assertIs(helpers["run_child"](self, self.work, "default", ["owned-fake"],
                                                self.work, 2, self.env), result)
        self.assertNotIn("output_callback", run.call_args.kwargs)
        self.assertEqual((output.getvalue(), errors.getvalue()), (b"", b""))
        self.assertEqual((self.work / "default.stdout.bin").read_bytes(), b"out\xff")

    def test_only_compiler_helper_opts_in_without_changing_command(self):
        tree = ast.parse((ROOT / "tests/e2e/test_native_fp_negate_pipeline.py").read_text())
        function = next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                        and node.name == "_run_compiler")
        run_child = mock.Mock(return_value="exact-result")
        namespace = {"demo": type("Demo", (), {"run_child": staticmethod(run_child)})(),
                     "jvm_sandbox": type("Sandbox", (), {"SANDBOX_EXEC": "/usr/bin/sandbox-exec"})(),
                     "_limited": lambda command: command}
        exec(compile(ast.Module(body=[function], type_ignores=[]), "actual-compiler-helper", "exec"), namespace)
        with mock.patch("sys.stdout", io.StringIO()):
            self.assertEqual(namespace["_run_compiler"](self, self.work, "compile",
                                                        ["bound-compiler", "-O1"], self.work,
                                                        2, self.env, "/owned/compiler.sb"), "exact-result")
        self.assertEqual(run_child.call_args.args[3],
                         ["/usr/bin/sandbox-exec", "-f", "/owned/compiler.sb", "bound-compiler", "-O1"])
        self.assertEqual(run_child.call_args.kwargs, {"tee_output": True})


if __name__ == "__main__":
    unittest.main()
