#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Packaged Haskell UTF-8 handles E2E: native GHC vs installed `java -jar`.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run
(RED-UNVERIFIED). It covers the UTF-8 codec path on both handles
(disjoint from parked-input/EOF coverage; no general iconv claim).

Legs run native-first (all real execution when enabled; every leg
SKIPS LOUDLY without its env selector, and a skip is NOT acceptance):

  test_01/02  native at -O0/-O1 (GHC_JVM_UTF8_NATIVE_GHC): the
      fixture source compiles with native GHC; the binary, fed the
      9 stdin bytes, prints the identical 9B, empty stderr, rc 0.
      test_02 also records its exact stdout bytes to
      native-O1.out under GHC_JVM_UTF8_RESULTDIR when set.
  test_03     fresh utf8-handles/Main.hs outside checkout ->
      installed compile via the GHC_JVM_UTF8_DRIVER-selected
      command (default `jvm-unknown-java25-ghc`; `java` selects
      `jvm-unknown-java25-ghc-java`) -> ONLY the jar copied
      elsewhere -> clean-env `java -jar` with the install's
      recorded JDK, fed the same 9 stdin bytes: the identical 9B,
      empty stderr, rc 0. Enabled by GHC_JVM_UTF8_INSTALL_HOME (an
      already prepared install; this test never installs or mutates
      it). Records its exact stdout bytes to jvm.out under
      GHC_JVM_UTF8_RESULTDIR when set.
  test_04     differential over recorded outputs only: reads
      native-O1.out and jvm.out (fails clearly when absent: run
      the full module in order); asserts FULL byte equality
      native-vs-JVM as well as equality with the shared golden.
      Compiles nothing.

Cross-leg equality anchor: every leg asserts full observed-bytes
equality against the single shared UTF8_OUT golden (9B
C3 A9 CE BB F0 9F 98 80 0A), so any native-vs-JVM divergence fails
whichever leg runs.

Scope: this exact decode-verify-encode roundtrip only (one line,
codepoints 233/955/128512, buffered UTF-8 stdout + hFlush). No
locale, no unrepresentable-character, no error-recovery claim: the
fixture sets both handle encodings explicitly, so ambient locale
cannot move the result.

Infrastructure mirrors tests/e2e/test_packaged_haskell_stm.py: the
maintained installed source-to-JAR suite's exact fixtures,
sanitized environments, owned child process groups, and logging are
reused via the demo module (never copied). The one addition is a
local piped-stdin runner with procgroup parity (own session, group
kill + reap on timeout), because the maintained runners do not take
stdin; compile steps still go through demo.run_child.
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import shutil
import signal
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

DEMO_TEST = ROOT / "tests" / "e2e" / "test_source_to_jar_demo.py"
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_utf8_handles", DEMO_TEST
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

UTF8_FIXTURE = demo.FIXTURES / "utf8-handles" / "Main.hs"

# Exact fixture bytes, asserted before use (drift fails the leg). The
# fixture names codepoints numerically, so no UTF-8 literal appears
# in the Haskell source.
UTF8_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "import Data.Char (ord)\n"
    "import System.IO (hFlush, hSetEncoding, stdin, stdout, utf8)\n"
    "\n"
    "-- UTF-8 handles demo (RED-UNVERIFIED until leased qualification):\n"
    "-- stdin is explicitly switched to UTF-8, one newline-terminated line\n"
    "-- carrying U+00E9 U+03BB U+1F600 (codepoints 233, 955, 128512) is read,\n"
    "-- its codepoints are verified exactly (anything else raises\n"
    '-- "utf8:codepoint-mismatch", nonzero exit), and the same line is\n'
    "-- echoed back through explicitly UTF-8 stdout followed by hFlush.\n"
    "-- Expected run: stdin bytes C3 A9 CE BB F0 9F 98 80 0A (9B),\n"
    "-- exact stdout 9B, empty stderr, exit 0.\n"
    "main :: IO ()\n"
    "main = do\n"
    "  hSetEncoding stdin utf8\n"
    "  hSetEncoding stdout utf8\n"
    "  line <- getLine\n"
    "  if map ord line /= [233, 955, 128512]\n"
    '    then error "utf8:codepoint-mismatch"\n'
    "    else do\n"
    "      putStrLn line\n"
    "      hFlush stdout\n"
)

# The shared golden: U+00E9 U+03BB U+1F600 + newline, UTF-8 encoded.
# C3 A9 | CE BB | F0 9F 98 80 | 0A = 9 bytes. Written with escapes so
# no invisible character can drift; stdin and expected stdout are the
# same bytes (echo roundtrip).
UTF8_OUT = "éλ\U0001F600\n".encode("utf-8")
assert len(UTF8_OUT) == 9
UTF8_IN = UTF8_OUT


def run_with_stdin(
    test: unittest.TestCase,
    logdir: Path,
    name: str,
    argv: list[str],
    cwd: Path,
    timeout: int,
    env: dict[str, str],
    stdin_bytes: bytes,
) -> subprocess.CompletedProcess:
    """One owned, reaped, logged child run with piped stdin.

    Procgroup parity (scripts/procgroup.py): the child runs in its
    own session; on timeout the whole group is SIGKILLed and the
    direct child reaped. `java -jar ...` runs (generated programs)
    are prefixed with the demo module's deny-default sandbox-exec
    profile exactly as demo.run_child does. Native single-executable
    runs (the compiled `utf8-native` binary) get the same treatment
    built from jvm_sandbox.profile + native_inputs, mirroring the
    float/double native legs: owned TMPDIR writable, cwd as literal,
    no network, no fork. stdin stays a pipe (launch() has no stdin
    support, so no new framework is added). The run log records the
    effective argv plus the owned PID/PGID, and the normal path
    asserts the child reaped and its group gone.
    """
    import jvm_sandbox  # noqa: E402 -- scripts/jvm_sandbox.py, native branch only
    exec_argv = argv
    if demo.is_java_jar_run(argv):
        exec_argv = demo.sandboxed_argv(test, logdir, name, argv, cwd, env)
    elif len(argv) == 1 and Path(argv[0]).is_file() and os.access(argv[0], os.X_OK):
        binary = Path(argv[0]).resolve()
        text = jvm_sandbox.profile(work=Path(env["TMPDIR"]).resolve(),
                                   executable=binary,
                                   readable=jvm_sandbox.native_inputs(binary),
                                   jdk=None, literals=(cwd.resolve(),))
        profile_path = logdir / f"{name}.sb"
        profile_path.write_text(text, encoding="utf-8")
        (logdir / f"{name}.sandboxed.txt").write_text(
            f"binary={binary}\n"
            f"work={env['TMPDIR']}\n"
            f"owned-home={env['HOME']}\n"
            f"cwd-literal={cwd.resolve()}\n"
            f"profile={profile_path}\n",
            encoding="utf-8")
        exec_argv = [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile_path), *argv]
    proc = subprocess.Popen(
        exec_argv,
        cwd=str(cwd),
        env=env,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        start_new_session=True,
    )
    try:
        pgid = os.getpgid(proc.pid)
    except ProcessLookupError:
        pgid = -1
    (logdir / f"{name}.owned-process.txt").write_text(
        f"pid={proc.pid}\npgid={pgid}\n", encoding="utf-8")
    try:
        out, err = proc.communicate(input=stdin_bytes, timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        try:
            # Bounded post-kill drain (scripts/procgroup.py parity:
            # CLEANUP_TIMEOUT = 2s). Never block unbounded here: a
            # grandchild holding the pipe must not hang the caller.
            out, err = proc.communicate(timeout=2)
        except subprocess.TimeoutExpired as cleanup:
            for stream in (proc.stdout, proc.stderr):
                if stream is not None:
                    try:
                        stream.close()
                    except OSError:
                        pass
            try:
                # Reap guaranteed (bounded): never block in Popen.__exit__.
                proc.wait(timeout=2)
            except subprocess.TimeoutExpired:
                pass
            out = cleanup.stdout if cleanup.stdout is not None else b""
            err = cleanup.stderr if cleanup.stderr is not None else b""
        demo.write_run_log(
            logdir, name, argv=exec_argv, cwd=cwd,
            returncode="TIMEOUT", stdout=out or b"", stderr=err or b"",
            env=env,
        )
        test.fail(f"{name}: timed out after {timeout}s (group killed)\n"
                  f"log: {logdir}")
        raise AssertionError("unreachable")
    assert isinstance(out, bytes) and isinstance(err, bytes)
    # communicate() reaps the direct child; the returncode assert pins
    # it. The group-gone assert pins no escaped pipe holder survived:
    # pgid reuse across runs is the known residual race, bounded by the
    # owned fresh session per run above.
    test.assertIsNotNone(proc.returncode, f"{name}: child not reaped\nlog: {logdir}")
    if pgid > 0:
        try:
            os.killpg(pgid, 0)
        except ProcessLookupError:
            pass
        else:
            test.fail(f"{name}: process group {pgid} still alive after reap\n"
                      f"log: {logdir}")
    demo.write_run_log(
        logdir, name, argv=exec_argv, cwd=cwd,
        returncode=proc.returncode, stdout=out, stderr=err, env=env,
    )
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


class PackagedHaskellUtf8Handles(unittest.TestCase):
    maxDiff = 4096

    def _native(self, opt: str) -> bytes:
        raw_ghc = os.environ.get("GHC_JVM_UTF8_NATIVE_GHC")
        if not raw_ghc:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_UTF8_NATIVE_GHC to a "
                "native ghc binary for the leased-window differential leg"
            )
        assert raw_ghc is not None
        native_ghc = shutil.which(raw_ghc) or raw_ghc
        self.assertTrue(
            Path(native_ghc).is_file(), f"native ghc missing: {raw_ghc}"
        )
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "utf8-native-src-")
        tmp = demo.fresh_work(self, "utf8-native-tmp-")
        owned_home = demo.fresh_work(self, "utf8-native-home-")
        demo.install_fixture(self, UTF8_FIXTURE, work / "Main.hs", UTF8_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        binary = work / "utf8-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [native_ghc, opt, "Main.hs", "-o", str(binary)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "native-compile", work / "Main.hs", binary)
        self.assertEqual(
            cpl.returncode, 0, f"native compile rc={cpl.returncode}\nlog: {logdir}"
        )
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        run = run_with_stdin(
            self, logdir, "native-run", [str(binary)], work,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
            UTF8_IN,
        )
        self.assertEqual(
            run.returncode, 0, f"native run rc={run.returncode}\nlog: {logdir}"
        )
        self.assertEqual(
            run.stdout, UTF8_OUT, f"native stdout={run.stdout!r}\nlog: {logdir}"
        )
        self.assertEqual(len(run.stdout), 9)
        self.assertEqual(run.stderr, b"", f"native stderr={run.stderr!r}\nlog: {logdir}")
        resultdir = self._resultdir()
        if resultdir is not None and opt == "-O1":
            (resultdir / "native-O1.out").write_bytes(run.stdout)
        return run.stdout

    def test_01_native_O0(self) -> None:
        """Native at -O0: the 9 stdin bytes roundtrip to the identical
        9B. Structured here; capture runs in a later leased window."""
        self._native("-O0")

    def test_02_native_O1(self) -> None:
        """Native at -O1: the 9 stdin bytes roundtrip to the identical
        9B. Structured here; capture runs in a later leased window."""
        self._native("-O1")

    def _prepared_install(self) -> tuple[Path, Path, str, str]:
        raw_home = os.environ.get("GHC_JVM_UTF8_INSTALL_HOME")
        if not raw_home:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_UTF8_INSTALL_HOME "
                "to an already prepared install"
            )
        assert raw_home is not None
        home = Path(raw_home).resolve()
        # Bind the SELECTED installed command truthfully. The java leg
        # proves the Java-driver route works; it makes no claim about
        # Python being absent (Python may well be present).
        driver = os.environ.get("GHC_JVM_UTF8_DRIVER", "python")
        self.assertIn(
            driver, ("python", "java"),
            f"GHC_JVM_UTF8_DRIVER must be 'python' or 'java', got {driver!r}",
        )
        bindir = home / "bin"
        libexec = home / "libexec" / "ghc-jvm"
        if driver == "java":
            cmd = bindir / "jvm-unknown-java25-ghc-java"
            self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
            self.assertEqual(
                cmd.resolve().parent, bindir.resolve(),
                f"installed java command escapes the install: {cmd}",
            )
        else:
            cmd = bindir / "jvm-unknown-java25-ghc"
            installed_driver = libexec / "ghc_jvm.py"
            self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
            self.assertTrue(
                installed_driver.is_file(),
                f"missing installed driver: {installed_driver}",
            )
            self.assertEqual(installed_driver.resolve().parent, libexec.resolve())
            self.assertEqual(
                hashlib.sha256(installed_driver.read_bytes()).digest(),
                hashlib.sha256((ROOT / "scripts" / "ghc_jvm.py").read_bytes()).digest(),
                "prepared install driver is stale relative to this source tree",
            )
        java_record = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(java_record) / "bin" / "java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, cmd, java, driver

    @staticmethod
    def _resultdir() -> Path | None:
        raw = os.environ.get("GHC_JVM_UTF8_RESULTDIR")
        return Path(raw) if raw else None

    def _installed_run_stdout(self) -> bytes:
        home, cmd, java, driver = self._prepared_install()
        logdir = demo.case_log(self)
        # Record the selected driver route in the run log (no claim
        # about Python being absent on the java leg).
        (logdir / "driver.txt").write_text(
            f"GHC_JVM_UTF8_DRIVER={driver}\ncmd={cmd}\n", encoding="utf-8"
        )
        work = demo.fresh_work(self, "utf8-src-")
        tmp = demo.fresh_work(self, "utf8-tmp-")
        owned_home = demo.fresh_work(self, "utf8-home-")
        demo.install_fixture(self, UTF8_FIXTURE, work / "Main.hs", UTF8_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        # This explicit selector forbids the wrapper's checkout convenience path.
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Utf8Handles.jar"
        cpl = demo.run_child(
            self, logdir, "compile",
            [str(cmd), "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(
            cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}"
        )
        self.assertTrue(jar.is_file(), f"Utf8Handles.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "utf8-run-")
        shutil.copy(jar, elsewhere / "Utf8Handles.jar")
        run = run_with_stdin(
            self, logdir, "run", [java, "-jar", "Utf8Handles.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
            UTF8_IN,
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, UTF8_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 9)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")
        resultdir = self._resultdir()
        if resultdir is not None:
            (resultdir / "jvm.out").write_bytes(run.stdout)
        return run.stdout

    def test_03_installed(self) -> None:
        """Fresh utf8-handles Main.hs -> installed compile -> ONLY the
        jar copied elsewhere -> clean-env `java -jar` with the 9 stdin
        bytes: exact 9B stdout, empty stderr, rc 0."""
        self._installed_run_stdout()

    def test_04_differential(self) -> None:
        """FULL byte equality native-vs-JVM from the producing legs'
        recorded outputs: reads native-O1.out and jvm.out written by
        test_02/test_03 under GHC_JVM_UTF8_RESULTDIR (harness-created
        owned dir) and asserts byte equality with each other and the
        shared golden. Compiles nothing."""
        resultdir = self._resultdir()
        if resultdir is None:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_UTF8_RESULTDIR to the "
                "harness-owned result dir and run the full module in order"
            )
        assert resultdir is not None
        native_path = resultdir / "native-O1.out"
        jvm_path = resultdir / "jvm.out"
        self.assertTrue(
            native_path.is_file() and jvm_path.is_file(),
            "missing leg outputs "
            f"({native_path}, {jvm_path}): run the full module in order",
        )
        native_out = native_path.read_bytes()
        jvm_out = jvm_path.read_bytes()
        self.assertEqual(native_out, jvm_out,
                         f"native-vs-JVM divergence: {native_out!r} != {jvm_out!r}")
        self.assertEqual(native_out, UTF8_OUT)
        self.assertEqual(jvm_out, UTF8_OUT)


if __name__ == "__main__":
    unittest.main()
