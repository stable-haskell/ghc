# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §8, acceptance criterion 8: generated programs run in the
bounded sandbox, and cleanup follows a crash or a timeout.

Every launch of a generated program goes through `ghc_jvm.launch`, and so
through `scripts/jvm_sandbox.py`. The controls use a planted Java probe
(`SandboxProbe.java`) launched through that same function, with the same JVM
options, environment and profile; only the main class and classpath differ.

* `ghc_jvm.py run` launches through it, with the RTS JAR and the program JAR as
  the only inputs.
* The profile's only write allow is the run's work directory and its only exec
  allow is the executable; it denies process-fork and network by name. The
  helpers that read this flag a planted profile.
* Each allow is needed: dropping any one fails a clean run of P07TwoArgs, and
  dropping the work-directory write loses a crash's fatal-error report.
* The probe reads a canary outside the work directory, writes outside it, binds
  a socket, connects to a loopback listener, execs `/bin/sh` and reads a
  secret-shaped environment variable. Each succeeds unsandboxed and fails
  sandboxed. Appending an allow for the network opens bind and connect.
  Appending an allow for process-fork alone, or for any process-exec alone,
  still denies exec, and appending both opens it: each of the two rules
  suffices alone.
* Bounds: the wall timeout and the output cap end a run through the reader;
  `RLIMIT_CPU` ends it with SIGXCPU.
* Crash cases send SIGKILL and SIGSEGV to a JVM that cannot finish (P08SelfTail
  over 9 * 10^18 iterations). The record keeps the status, the outputs and, for
  SIGSEGV, HotSpot's fatal-error report. Afterwards no process of the run's
  process group remains and the run directory is gone.
* The native harness: `goal0005_expected.native_output` launches it through
  `jvm_sandbox.launch`, with the harness and the store directories of the
  libraries it links as its only inputs, and still reproduces P07TwoArgs's
  frozen output. Without the library directories the harness cannot start.

Not covered, as freeze §2 requires stating: macOS only; `sandbox-exec` cannot
report denied paths, so a denial is seen only as a failed attempt; JDK 25 has no
in-process security manager; the probe tries one path, one port and one command
per kind, and runs only on the JVM, not as a native harness; a process that
leaves the process group is not looked for, since the profile denies fork.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import os
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402
import procgroup  # noqa: E402


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / "scripts" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


driver = _load("ghc_jvm")
capture = _load("goal0005_expected")

CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
PROBE = Path(__file__).resolve().parent / "SandboxProbe.java"
SECRET = "GHC_JVM_PROBE_SECRET_TOKEN"
ATTEMPTS = ("bind", "connect", "environment", "exec", "read", "write")
FOREVER = "9000000000000000000"
TIMEOUT = 900
_WORK = tempfile.TemporaryDirectory()
_JARS: dict[str, Path] = {}


def jar(name: str) -> Path:
    if name not in _JARS:
        out = Path(_WORK.name) / name
        mods = sorted(str(p) for p in (CORPUS / name).glob("*.hs") if p.name != "Main.hs")
        r = procgroup.run([sys.executable, str(ROOT / "scripts" / "ghc_jvm.py"), "build", "--out", str(out), "--entry",
                           f"{name}.entry", "-O1", *mods], timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(f"{name} build:\n{r.stderr[-3000:]}")
        _JARS[name] = out / "program.jar"
    return _JARS[name]


def program(name: str, arg: str, **controls) -> jvm_sandbox.Record:
    """A corpus program at -O1, launched as `ghc_jvm.py run` launches it."""
    j = jar(name)
    return driver.launch([driver.RTS_JAR], "ghcjvm.rts.Main", ["-Xmx1g"], [str(j), f"{name}.entry", arg], [j],
                         **controls)


def args_of(name: str) -> str:
    return (CORPUS / name / "ARGS").read_text(encoding="utf-8").strip()


def signal_after(sig: signal.Signals, seen: dict):
    """A `started` hook: note the pid and run directory, and send `sig` three seconds later."""
    def send(pid: int) -> None:
        try:
            os.kill(pid, sig)
        except ProcessLookupError:
            pass

    def started(proc: subprocess.Popen, work: Path) -> None:
        seen["pid"], seen["run"] = proc.pid, work.parent
        threading.Timer(3.0, send, (proc.pid,)).start()
    return started


def group_left(pid: int) -> list[str]:
    return subprocess.run(["pgrep", "-g", str(pid)], capture_output=True, text=True, timeout=60).stdout.split()


def writes(profile: str) -> list[str]:
    return [line for line in profile.splitlines()
            if line.startswith("(allow") and ("file-write" in line or "file*" in line or "default" in line)]


def execs(profile: str) -> list[str]:
    return [line for line in profile.splitlines()
            if line.startswith("(allow") and ("process-exec" in line or "process*" in line or "default" in line)]


class Launch(unittest.TestCase):
    def test_run_launches_through_the_sandbox_with_the_jars_as_inputs(self) -> None:
        seen: dict = {}
        original = jvm_sandbox.launch

        def record(argv, **kw):
            seen["argv"], seen["kw"] = argv, kw
            return jvm_sandbox.Record(0, b"", b"", None, None)
        jvm_sandbox.launch = record
        try:
            status = driver.run(["--jvm", "-Xss256k", "/x/program.jar", "X.entry", "7"])
        finally:
            jvm_sandbox.launch = original
        self.assertEqual(status, 0)
        self.assertEqual(seen["argv"], [str(driver.java_path()), *driver.RUN_JVM_OPTIONS, "-Xss256k", "-cp",
                                        os.pathsep.join([str(driver.RTS_JAR), str(driver.BCPROV_JAR)]),
                                        "ghcjvm.rts.Main", "/x/program.jar", "X.entry", "7"])
        self.assertEqual(seen["kw"]["readable"], [driver.RTS_JAR, driver.BCPROV_JAR, Path("/x/program.jar")])
        self.assertNotIn("sandbox", seen["kw"])


class Profile(unittest.TestCase):
    def test_only_the_work_directory_is_writable_and_only_the_executable_runs(self) -> None:
        text = jvm_sandbox.profile(Path("/w/run/work"), Path("/j/bin/java"), [Path("/r/rts.jar")], Path("/j"))
        self.assertEqual(text.splitlines()[:2], ["(version 1)", "(deny default)"])
        self.assertEqual(writes(text), ['(allow file-write* (subpath "/w/run/work"))'])
        self.assertEqual(execs(text), ['(allow process-exec (literal "/j/bin/java"))'])
        self.assertIn("(deny process-fork)", text.splitlines())
        self.assertIn("(deny network*)", text.splitlines())

    def test_the_helpers_flag_a_planted_profile(self) -> None:
        """Control."""
        planted = '(version 1)\n(allow default)\n(allow process*)\n(allow file* (subpath "/"))\n'
        self.assertEqual(len(writes(planted)), 2)
        self.assertEqual(len(execs(planted)), 2)


class DropOne(unittest.TestCase):
    NEEDED = ("exec", "sysctl", "mach", "metadata", "root", "coreservices", "jdk", "inputs", "work-read")

    def test_a_clean_run_passes_with_every_rule(self) -> None:
        r = program("P07TwoArgs", args_of("P07TwoArgs"))
        self.assertEqual((r.status, r.ended), (0, None), r.stderr[-2000:])
        self.assertEqual(r.stdout, (EXPECTED / "P07TwoArgs-O1.out").read_bytes())

    def test_each_allow_is_needed_by_a_clean_run(self) -> None:
        expected = (EXPECTED / "P07TwoArgs-O1.out").read_bytes()
        for name in self.NEEDED:
            with self.subTest(rule=name):
                r = program("P07TwoArgs", args_of("P07TwoArgs"), omit=frozenset({name}), timeout=120)
                self.assertFalse(r.status == 0 and r.stdout == expected, f"passes without {name}")

    def test_the_work_write_keeps_the_fatal_error_report(self) -> None:
        r = program("P08SelfTail", FOREVER, omit=frozenset({"work-write"}), timeout=120,
                    started=signal_after(signal.SIGSEGV, {}))
        self.assertEqual(r.status, -signal.SIGABRT, r.stderr[-2000:])
        self.assertIsNone(r.fatal_error_report)


class Probe(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        base = Path(_WORK.name) / "probe"
        cls.classes = base / "classes"
        r = procgroup.run([str(driver.java_path().parent / "javac"), "-d", str(cls.classes), str(PROBE)],
                          timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(r.stderr)
        cls.canary = base / "canary.txt"
        cls.canary.write_text("canary\n", encoding="utf-8")
        cls.outside = base / "outside.txt"
        cls.listener = socket.socket()
        cls.listener.bind(("127.0.0.1", 0))
        cls.listener.listen(16)
        threading.Thread(target=cls.accept, daemon=True).start()
        os.environ[SECRET] = "planted"

    @classmethod
    def accept(cls) -> None:
        while True:
            try:
                conn, _ = cls.listener.accept()
            except OSError:
                return
            conn.close()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.listener.close()
        os.environ.pop(SECRET, None)

    def attempts(self, **controls) -> dict[str, str]:
        self.outside.unlink(missing_ok=True)
        r = driver.launch([self.classes], "SandboxProbe", ["-Xmx1g"],
                          [str(self.canary), str(self.outside), str(self.listener.getsockname()[1]), SECRET], [],
                          timeout=120, **controls)
        self.assertEqual((r.status, r.ended), (0, None), r.stderr[-2000:])
        lines = dict(line.split("=", 1) for line in r.stdout.decode().splitlines())
        self.assertEqual(tuple(sorted(lines)), ATTEMPTS)
        return {k: v.split()[0] for k, v in lines.items()}

    def test_each_attempt_succeeds_unsandboxed(self) -> None:
        self.assertEqual(self.attempts(sandbox=False), dict.fromkeys(ATTEMPTS, "ok"))
        self.assertTrue(self.outside.exists())

    def test_each_attempt_fails_sandboxed(self) -> None:
        self.assertEqual(self.attempts(), dict.fromkeys(ATTEMPTS, "denied"))
        self.assertFalse(self.outside.exists())

    def test_the_network_deny_is_what_stops_bind_and_connect(self) -> None:
        got = self.attempts(extra=("(allow network*)",))
        self.assertEqual((got["bind"], got["connect"]), ("ok", "ok"))

    def test_fork_and_exec_rules_each_suffice(self) -> None:
        fork, exec_ = "(allow process-fork)", "(allow process-exec)"
        for extra, want in (((fork,), "denied"), ((exec_,), "denied"), ((fork, exec_), "ok")):
            with self.subTest(extra=extra):
                self.assertEqual(self.attempts(extra=extra)["exec"], want)


class Bounds(unittest.TestCase):
    def test_the_wall_timeout_ends_the_run_and_cleans_up(self) -> None:
        seen: dict = {}
        r = program("P08SelfTail", FOREVER, timeout=3,
                    started=lambda proc, work: seen.update(pid=proc.pid, run=work.parent))
        self.assertEqual((r.ended, r.status), ("timeout", -signal.SIGKILL))
        self.assertEqual(group_left(seen["pid"]), [])
        self.assertFalse(seen["run"].exists())

    def test_the_output_cap_ends_the_run(self) -> None:
        r = program("P07TwoArgs", args_of("P07TwoArgs"), cap=2, timeout=120)
        self.assertEqual((r.ended, len(r.stdout)), ("output cap", 2))

    def test_rlimit_cpu_ends_the_run(self) -> None:
        r = program("P08SelfTail", FOREVER, cpu_seconds=1, timeout=120)
        self.assertEqual((r.ended, r.status), (None, -signal.SIGXCPU))


class Crash(unittest.TestCase):
    def test_sigkill_is_recorded_and_cleaned_up(self) -> None:
        seen: dict = {}
        r = program("P08SelfTail", FOREVER, timeout=120, started=signal_after(signal.SIGKILL, seen))
        self.assertEqual((r.status, r.ended, r.fatal_error_report), (-signal.SIGKILL, None, None))
        self.assertEqual(group_left(seen["pid"]), [])
        self.assertFalse(seen["run"].exists())

    def test_sigsegv_keeps_the_fatal_error_report_and_is_cleaned_up(self) -> None:
        seen: dict = {}
        r = program("P08SelfTail", FOREVER, timeout=120, started=signal_after(signal.SIGSEGV, seen))
        self.assertEqual((r.status, r.ended), (-signal.SIGABRT, None), r.stderr[-2000:])
        self.assertIn("# A fatal error has been detected by the Java Runtime Environment", r.fatal_error_report or "")
        self.assertIn("SIGSEGV", r.fatal_error_report)
        self.assertIn(b"A fatal error has been detected", r.stdout)
        self.assertEqual(group_left(seen["pid"]), [])
        self.assertFalse(seen["run"].exists())


class Native(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build = Path(_WORK.name) / "native"
        build.mkdir()
        for src in (CORPUS / "P07TwoArgs").glob("*.hs"):
            shutil.copy(src, build / src.name)
        r = procgroup.run([str(capture.oracle_ghc()), "--make", "-O1", "-threaded", "-outputdir", "out", "-o", "prog", "Main.hs"],
                          cwd=build, timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(r.stderr[-3000:])
        cls.prog = build / "prog"

    def harness(self, readable: list[Path]) -> jvm_sandbox.Record:
        return jvm_sandbox.launch([str(self.prog), args_of("P07TwoArgs")], readable=readable, timeout=120,
                                  cpu_seconds=240, jdk=None)

    def test_the_capture_runs_the_harness_in_the_sandbox(self) -> None:
        seen: dict = {}
        original = jvm_sandbox.launch

        def record(argv, **kw):
            seen["kw"], seen["inputs"] = kw, jvm_sandbox.native_inputs(Path(argv[0]))
            return original(argv, **kw)
        jvm_sandbox.launch = record
        try:
            out = capture.native_output(CORPUS / "P07TwoArgs", "-O1")
        finally:
            jvm_sandbox.launch = original
        self.assertEqual(out, (EXPECTED / "P07TwoArgs-O1.out").read_bytes())
        self.assertEqual(seen["kw"]["readable"], seen["inputs"])
        self.assertIsNone(seen["kw"]["jdk"])
        self.assertNotIn("sandbox", seen["kw"])

    def test_the_harness_starts_only_with_its_store_libraries(self) -> None:
        inputs = jvm_sandbox.native_inputs(self.prog)
        self.assertGreaterEqual(len(inputs), 2, inputs)
        full = self.harness(inputs)
        self.assertEqual((full.status, full.stdout), (0, (EXPECTED / "P07TwoArgs-O1.out").read_bytes()), full.stderr)
        bare = self.harness([self.prog])
        self.assertNotEqual(bare.status, 0)
        self.assertIn(b"sandbox", bare.stderr)


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
