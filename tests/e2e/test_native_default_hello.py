# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native DEFAULT-route Hello acceptance: installed CLI, no --prune.

Maintained harness for the DEFAULT route (WITHOUT --prune) of the
installed native source-to-JAR CLI. For each leg below, a fixture
source is copied as ``Main.hs`` into an isolated temp workdir OUTSIDE
the checkout; the CLI default route compiles it; ONLY the produced
JAR is copied elsewhere; a clean-environment ``java -jar`` runs it.
Any mismatch (compile rc, missing jar, stdout bytes, stderr bytes,
exit status) FAILS the leg; cleanup always runs. Nothing here is
ever skipped: a missing binary, missing java, timeout, or contract
deviation fails loudly. A skip is NOT acceptance, and there are no
skips in this file.

Binary resolution: the CLI under test comes from ``$NATIVE_CLI``,
defaulting to ``jvm-unknown-java25-ghc-native`` resolved via PATH.
Java comes from ``$JAVA_BIN``, defaulting to ``java`` resolved via
PATH. This file depends on both being installed and functional; that
dependency is stated here, not hidden.

Exact commands (cwd noted per leg):

  compile (default name):  <cli> Main.hs
                             (cwd = fresh work dir holding Main.hs;
                             output defaults to Main.jar beside it)
  compile (custom name):    <cli> Main.hs -o <Name>.jar
                             (cwd = fresh work dir holding Main.hs)
  run:                     java -jar <Name>.jar [args...]
                             (cwd = separate run dir holding ONLY the
                             copied jar)
  help/version/usage:      <cli> --help | <cli> --version | <cli>

Exit contract (native-hs/native-jar-cli/JarMain.hs): 0 admitted and
published, 1 stage refusal, 2 caller usage/input. ``--help`` and
``--version`` win wherever they appear and exit 0.

Leg status (marked per leg; asserted in all cases, never skipped):

  ROUTE-INDEPENDENT (must already pass on the current binary):
    usage_without_source, help_exits_zero, version_exits_zero,
    broken_fresh_fails_without_jar, broken_rebuild_preserves_artifact
  ROUTE-DEPENDENT (future native contract encoded honestly):
    hello_default, changed_recompile, args_echo, custom_output_name,
    path_with_spaces

Hygiene note (NOT a security claim): copying ONLY the jar into a
separate run dir and running children under a minimal clean env keeps
legs from accidentally coupling to the build cwd, a classpath, or
dev-tree overrides. That hygiene does NOT prove the artifact has no
absolute-path or no-Python dependency; the outer exec/read exclusion
stays authoritative for those claims.

No new framework: unittest plus the Python standard library only.
The owned-process-group / bounded-timeout / always-cleanup pattern
follows tests/e2e/test_native_hello_executable.py, reimplemented
with stdlib ``subprocess`` (``scripts/procgroup.py`` and
``scripts/agent_env.py`` are absent at this HEAD, so they cannot be
imported). No hashes are hand-rolled: outputs are asserted by exact
byte equality, and rebuild preservation by exact byte equality of
the artifact read before and after the refused rebuild.
"""
from __future__ import annotations

import os
import shutil
import signal
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests" / "e2e" / "fixtures-native-default"

NATIVE_CLI_RAW = os.environ.get("NATIVE_CLI") or "jvm-unknown-java25-ghc-native"
JAVA_BIN_RAW = os.environ.get("JAVA_BIN") or "java"

COMPILE_TIMEOUT = 1800
RUN_TIMEOUT = 120
INFO_TIMEOUT = 60

# Exact fixture bytes, asserted before use (fixtures carry an SPDX
# header comment line above the semantic source; run output is
# unaffected).
HELLO_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)
HELLO_OUT = b"Hello JVM!\n"
assert len(HELLO_OUT) == 11

CHANGED_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello Again!"\n'
)
CHANGED_OUT = b"Hello Again!\n"
assert len(CHANGED_OUT) == 13

ARGS_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import System.Environment (getArgs)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  args <- getArgs\n"
    "  mapM_ putStrLn args\n"
)
ARGS_ARGV = ["alpha", "beta"]
ARGS_OUT = b"alpha\nbeta\n"

BROKEN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main =\n"
)

_LOG_ROOT: Path | None = None


def log_root() -> Path:
    """Session log root (created lazily; printed once)."""
    global _LOG_ROOT
    if _LOG_ROOT is None:
        _LOG_ROOT = Path(tempfile.mkdtemp(prefix="native-default-accept-"))
        print(f"[native-default] LOG_ROOT={_LOG_ROOT}", flush=True)
    return _LOG_ROOT


def case_log(test: unittest.TestCase) -> Path:
    """Fresh per-case log dir; its path is printed and asserted with."""
    base = log_root() / f"{type(test).__name__}.{test._testMethodName}"
    path, n = base, 0
    while path.exists():
        n += 1
        path = base.parent / f"{base.name}-{n}"
    path.mkdir(parents=True)
    print(f"[native-default] case log: {path}", flush=True)
    return path


def write_run_log(logdir: Path, name: str, *, argv: list[str],
                  cwd: Path, returncode: object, stdout: bytes,
                  stderr: bytes) -> None:
    """Write the FULL record of one child run: argv/cwd/stdout/stderr/rc."""
    logdir.mkdir(parents=True, exist_ok=True)
    (logdir / f"{name}.command.txt").write_text(
        " ".join(argv) + f"\nreturncode: {returncode}\n"
        f"cwd: {cwd}\nstdout_bytes: {len(stdout)}\n"
        f"stderr_bytes: {len(stderr)}\n", encoding="utf-8")
    (logdir / f"{name}.stdout.bin").write_bytes(stdout)
    (logdir / f"{name}.stderr.bin").write_bytes(stderr)


def resolve_command(test: unittest.TestCase, raw: str, what: str) -> str:
    """Resolve a bare command via PATH; fail loudly when absent.

    Never skips: an unresolvable binary is a contract failure, and the
    message names the override that would provide it.
    """
    if os.path.sep in raw:
        candidate = Path(raw)
        test.assertTrue(candidate.is_file(),
                        f"{what} not found: {raw!r}\nlog: {log_root()}")
        return str(candidate)
    found = shutil.which(raw)
    test.assertIsNotNone(found,
                         f"{what} not on PATH and no override given "
                         f"(set the env override or install {raw!r})\n"
                         f"log: {log_root()}")
    assert found is not None
    return found


def need_cli(test: unittest.TestCase) -> str:
    """The installed native CLI (NATIVE_CLI override or default name)."""
    return resolve_command(test, NATIVE_CLI_RAW,
                           "installed native CLI (NATIVE_CLI)")


def need_java(test: unittest.TestCase) -> str:
    """The java under test (JAVA_BIN override or default name)."""
    return resolve_command(test, JAVA_BIN_RAW, "java under test (JAVA_BIN)")


def clean_env(*, tmpdir: Path, homedir: Path) -> dict[str, str]:
    """Minimal child env: owned TMPDIR/HOME, no dev overrides.

    Hygiene only (see module docstring): this keeps children off the
    dev tree and ambient classpaths; it proves no path/Python
    independence claim.
    """
    env = dict(os.environ)
    # Acceptance is of the INSTALLED command and the STANDALONE jar:
    # dev-tree discovery overrides would invalidate both.
    for var in ("GHC_JVM_HOME", "GHC_JVM_SRC", "GHC_JVM_PROFILE",
                "GHC_JVM_DEMO_CMD", "GHC_JVM_TEST_COMPILER_PROFILE",
                "GHC_JVM_NATIVE_PLAN_LEASED"):
        env.pop(var, None)
    # Popping these PROVES nothing about fallback discovery; a pass
    # under an inherited Nix PYTHONPATH or JAVA_HOME would mask
    # missing automatic discovery, so they are removed here.
    env.pop("PYTHONPATH", None)
    env.pop("JAVA_HOME", None)
    env["TMPDIR"] = str(tmpdir)
    env["HOME"] = str(homedir)
    env["XDG_CONFIG_HOME"] = str(homedir / ".config")
    env["XDG_CACHE_HOME"] = str(homedir / ".cache")
    for key in env:
        assert not key.upper().startswith("HELLO_"), f"HELLO_* leaked: {key}"
        assert key not in ("CLASSPATH", "JAVA_TOOL_OPTIONS",
                           "JDK_JAVA_OPTIONS"), key
    return env


def fresh_work(test: unittest.TestCase, prefix: str) -> Path:
    """Fresh work dir OUTSIDE the checkout (asserted), removed on cleanup."""
    work = Path(tempfile.mkdtemp(prefix=prefix)).resolve()
    test.addCleanup(shutil.rmtree, work, ignore_errors=True)
    test.assertFalse(work == ROOT or ROOT in work.parents,
                     f"work dir inside checkout: {work}")
    test.assertFalse(work in ROOT.parents,
                     f"checkout inside work dir: {work}")
    return work


def install_fixture(test: unittest.TestCase, fixture: Path, dest: Path,
                    expected: str) -> None:
    """Copy a fixture after asserting its EXACT bytes (drift fails the leg)."""
    actual = fixture.read_text(encoding="utf-8")
    test.assertEqual(actual, expected, f"fixture drifted: {fixture}")
    dest.write_text(actual, encoding="utf-8")


def run_child(test: unittest.TestCase, logdir: Path, name: str,
              argv: list[str], cwd: Path, timeout: int,
              env: dict[str, str]) -> subprocess.CompletedProcess:
    """One owned, reaped, logged child run.

    Own process group (a timeout kills the whole group, mirroring the
    scripts/procgroup.py pattern with stdlib only); the FULL record
    goes to the case log; a timeout or spawn failure FAILS the leg.
    """
    try:
        proc = subprocess.Popen(argv, cwd=str(cwd), env=env,
                                stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE,
                                text=False, start_new_session=True)
    except OSError as exc:
        write_run_log(logdir, name, argv=argv, cwd=cwd,
                      returncode=f"SPAWN-FAILED: {exc!r}",
                      stdout=b"", stderr=b"")
        test.fail(f"{name}: could not spawn {argv[0]!r}: {exc}\n"
                  f"log: {logdir}")
        raise AssertionError("unreachable")
    try:
        out, err = proc.communicate(timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass
        out, err = proc.communicate()
        write_run_log(logdir, name, argv=argv, cwd=cwd,
                      returncode="TIMEOUT", stdout=out or b"",
                      stderr=err or b"")
        test.fail(f"{name}: timed out after {timeout}s (group killed)\n"
                  f"log: {logdir}")
        raise AssertionError("unreachable")
    assert isinstance(out, bytes) and isinstance(err, bytes)
    write_run_log(logdir, name, argv=argv, cwd=cwd,
                  returncode=proc.returncode, stdout=out, stderr=err)
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def compile_default(test: unittest.TestCase, logdir: Path, name: str,
                    cmd: str, work: Path, jar: str,
                    env: dict[str, str],
                    extra: list[str] | None = None) -> Path:
    """Compile the fresh Main.hs via the DEFAULT route (NO --prune).

    Asserts exit 0 (admitted+published) and that the jar exists.
    """
    argv = [cmd, "Main.hs"]
    if extra is None:
        argv.extend(["-o", jar])
    else:
        argv.extend(extra)
    proc = run_child(test, logdir, name, argv, work, COMPILE_TIMEOUT, env)
    test.assertEqual(proc.returncode, 0,
                     f"{name} rc={proc.returncode}\nlog: {logdir}")
    out = work / jar
    test.assertTrue(out.is_file(),
                    f"{name} produced no {jar} after rc 0\nlog: {logdir}")
    return out


def run_standalone(test: unittest.TestCase, logdir: Path, name: str,
                   jar: Path, rundir: Path, java: str,
                   env: dict[str, str],
                   args: list[str] | None = None) -> subprocess.CompletedProcess:
    """Run ONLY the copied jar elsewhere.

    Copying just the jar plus the clean env is harness hygiene only:
    it does NOT prove the artifact is free of absolute-path or
    Python dependencies (see module docstring).
    """
    target = rundir / jar.name
    shutil.copy(jar, target)
    test.assertTrue(target.is_file(), f"copied jar missing: {target}")
    return run_child(test, logdir, name,
                     [java, "-jar", jar.name, *(args or [])],
                     rundir, RUN_TIMEOUT, env)


def check_run(test: unittest.TestCase, logdir: Path,
              proc: subprocess.CompletedProcess,
              expected: bytes) -> None:
    """Exact run contract: exit 0, exact stdout bytes, empty runtime stderr."""
    test.assertEqual(proc.returncode, 0,
                     f"run rc={proc.returncode}\nlog: {logdir}")
    test.assertEqual(proc.stdout, expected,
                     f"stdout={proc.stdout!r} want={expected!r}\nlog: {logdir}")
    test.assertEqual(len(proc.stdout), len(expected),
                     f"stdout length drift\nlog: {logdir}")
    test.assertEqual(proc.stderr, b"",
                     f"runtime stderr must be empty: {proc.stderr!r}\nlog: {logdir}")


def check_refusal_names_stage(test: unittest.TestCase, logdir: Path,
                              proc: subprocess.CompletedProcess,
                              name: str) -> None:
    """Refusal contract: nonzero exit AND stderr names the refusing stage."""
    test.assertNotEqual(proc.returncode, 0,
                        f"{name} unexpectedly succeeded\nlog: {logdir}")
    test.assertIn(b"source-to-jar refused:", proc.stderr,
                  f"{name} stderr does not name the refusing stage: "
                  f"{proc.stderr!r}\nlog: {logdir}")


class NativeDefaultHello(unittest.TestCase):
    maxDiff = 4096

    # -- ROUTE-DEPENDENT legs: the future native default-route contract.

    def test_hello_default_compiles_and_runs(self) -> None:
        """ROUTE-DEPENDENT: fresh Hello via the default route (no -o).

        ``<cli> Main.hs`` exits 0 and defaults the output to Main.jar;
        ``java -jar Main.jar`` prints exactly 11B with empty stderr.
        """
        cmd = need_cli(self)
        java = need_java(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-default-hello-")
        tmp = fresh_work(self, "native-default-hello-tmp-")
        home = fresh_work(self, "native-default-hello-home-")
        install_fixture(self, FIXTURES / "Hello.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar = compile_default(self, logdir, "compile", cmd, work,
                              "Main.jar", env, extra=[])
        run = run_standalone(self, logdir, "run", jar,
                             fresh_work(self, "native-default-hello-run-"),
                             java, env)
        check_run(self, logdir, run, HELLO_OUT)

    def test_changed_greeting_recompiles(self) -> None:
        """ROUTE-DEPENDENT: changed greeting recompiles with changed output.

        The NEW jar bytes must differ AND the NEW jar is RUN with its
        changed RUN OUTPUT bytes asserted (not just jar bytes).
        """
        cmd = need_cli(self)
        java = need_java(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-default-re-")
        tmp = fresh_work(self, "native-default-re-tmp-")
        home = fresh_work(self, "native-default-re-home-")
        install_fixture(self, FIXTURES / "Hello.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar1 = compile_default(self, logdir, "compile-1", cmd, work,
                               "Main.jar", env, extra=[])
        first_bytes = jar1.read_bytes()
        run1 = run_standalone(self, logdir, "run-1", jar1,
                              fresh_work(self, "native-default-re-run1-"),
                              java, env)
        check_run(self, logdir, run1, HELLO_OUT)
        install_fixture(self, FIXTURES / "Changed.hs",
                        work / "Main.hs", CHANGED_SRC)
        jar2 = compile_default(self, logdir, "compile-2", cmd, work,
                               "Main.jar", env, extra=[])
        second_bytes = jar2.read_bytes()
        self.assertNotEqual(first_bytes, second_bytes,
                            f"recompile did not change jar bytes\nlog: {logdir}")
        run2 = run_standalone(self, logdir, "run-2", jar2,
                              fresh_work(self, "native-default-re-run2-"),
                              java, env)
        check_run(self, logdir, run2, CHANGED_OUT)
        self.assertNotEqual(run1.stdout, run2.stdout,
                            "RUN OUTPUT did not change after recompile\n"
                            f"log: {logdir}")

    def test_args_echo(self) -> None:
        """ROUTE-DEPENDENT: args Main echoes argv exactly via default route."""
        cmd = need_cli(self)
        java = need_java(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-default-args-")
        tmp = fresh_work(self, "native-default-args-tmp-")
        home = fresh_work(self, "native-default-args-home-")
        install_fixture(self, FIXTURES / "Args.hs",
                        work / "Main.hs", ARGS_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar = compile_default(self, logdir, "compile", cmd, work,
                              "Main.jar", env, extra=[])
        run = run_standalone(self, logdir, "run", jar,
                             fresh_work(self, "native-default-args-run-"),
                             java, env, args=ARGS_ARGV)
        check_run(self, logdir, run, ARGS_OUT)

    def test_custom_output_name(self) -> None:
        """ROUTE-DEPENDENT: ``-o Custom.jar`` is honored and the jar runs."""
        cmd = need_cli(self)
        java = need_java(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-default-custom-")
        tmp = fresh_work(self, "native-default-custom-tmp-")
        home = fresh_work(self, "native-default-custom-home-")
        install_fixture(self, FIXTURES / "Hello.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar = compile_default(self, logdir, "compile", cmd, work,
                              "Custom.jar", env)
        self.assertFalse((work / "Main.jar").exists(),
                         f"default Main.jar must not appear with -o\nlog: {logdir}")
        run = run_standalone(self, logdir, "run", jar,
                             fresh_work(self, "native-default-custom-run-"),
                             java, env)
        check_run(self, logdir, run, HELLO_OUT)

    def test_path_with_spaces(self) -> None:
        """ROUTE-DEPENDENT: spaced dir and spaced ``-o`` name compile+run."""
        cmd = need_cli(self)
        java = need_java(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-default-spaces dir-")
        tmp = fresh_work(self, "native-default-spaces-tmp-")
        home = fresh_work(self, "native-default-spaces-home-")
        install_fixture(self, FIXTURES / "Hello.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar = compile_default(self, logdir, "compile", cmd, work,
                              "Spaced Out.jar", env)
        run = run_standalone(self, logdir, "run", jar,
                             fresh_work(self, "native-default-spaces run-"),
                             java, env)
        check_run(self, logdir, run, HELLO_OUT)

    # -- ROUTE-INDEPENDENT legs: must already pass on the current binary.

    def test_usage_without_source(self) -> None:
        """ROUTE-INDEPENDENT: no positional source is usage refusal (exit 2)."""
        cmd = need_cli(self)
        logdir = case_log(self)
        tmp = fresh_work(self, "native-default-usage-tmp-")
        home = fresh_work(self, "native-default-usage-home-")
        env = clean_env(tmpdir=tmp, homedir=home)
        work = fresh_work(self, "native-default-usage-")
        proc = run_child(self, logdir, "usage", [cmd], work,
                         INFO_TIMEOUT, env)
        self.assertEqual(proc.returncode, 2,
                         f"usage rc={proc.returncode}\nlog: {logdir}")
        self.assertIn(b"usage:", proc.stderr,
                      f"usage text missing: {proc.stderr!r}\nlog: {logdir}")

    def test_help_exits_zero(self) -> None:
        """ROUTE-INDEPENDENT: ``--help`` exits 0 with usage text on stdout."""
        cmd = need_cli(self)
        logdir = case_log(self)
        tmp = fresh_work(self, "native-default-help-tmp-")
        home = fresh_work(self, "native-default-help-home-")
        env = clean_env(tmpdir=tmp, homedir=home)
        work = fresh_work(self, "native-default-help-")
        proc = run_child(self, logdir, "help", [cmd, "--help"], work,
                         INFO_TIMEOUT, env)
        self.assertEqual(proc.returncode, 0,
                         f"--help rc={proc.returncode}\nlog: {logdir}")
        self.assertIn(b"usage:", proc.stdout,
                      f"--help stdout missing usage: {proc.stdout!r}\nlog: {logdir}")

    def test_version_exits_zero(self) -> None:
        """ROUTE-INDEPENDENT: ``--version`` exits 0 with a version line."""
        cmd = need_cli(self)
        logdir = case_log(self)
        tmp = fresh_work(self, "native-default-version-tmp-")
        home = fresh_work(self, "native-default-version-home-")
        env = clean_env(tmpdir=tmp, homedir=home)
        work = fresh_work(self, "native-default-version-")
        proc = run_child(self, logdir, "version", [cmd, "--version"], work,
                         INFO_TIMEOUT, env)
        self.assertEqual(proc.returncode, 0,
                         f"--version rc={proc.returncode}\nlog: {logdir}")
        self.assertIn(b"0.1.0-prototype", proc.stdout,
                      f"--version stdout missing version: {proc.stdout!r}\n"
                      f"log: {logdir}")

    def test_broken_fresh_fails_without_jar(self) -> None:
        """ROUTE-INDEPENDENT: fresh Broken.hs is a stage refusal (exit 1).

        No jar is left behind and stderr names the refusing stage.
        """
        cmd = need_cli(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-default-broken-")
        tmp = fresh_work(self, "native-default-broken-tmp-")
        home = fresh_work(self, "native-default-broken-home-")
        install_fixture(self, FIXTURES / "Broken.hs",
                        work / "Main.hs", BROKEN_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        proc = run_child(self, logdir, "compile-broken",
                         [cmd, "Main.hs", "-o", "Main.jar"],
                         work, COMPILE_TIMEOUT, env)
        self.assertEqual(proc.returncode, 1,
                         f"broken fresh rc={proc.returncode}\nlog: {logdir}")
        check_refusal_names_stage(self, logdir, proc, "compile-broken")
        leftovers = sorted(p.name for p in work.glob("*.jar"))
        self.assertEqual(leftovers, [],
                         f"broken fresh compile left jars: {leftovers}\nlog: {logdir}")

    def test_broken_rebuild_preserves_artifact(self) -> None:
        """ROUTE-INDEPENDENT: refused rebuild preserves prior bytes exactly.

        A good default-route compile is followed by a broken-source
        rebuild: the rebuild fails nonzero (stage refusal, exit 1),
        stderr names the refusing stage, and the previous artifact is
        byte-identical afterwards.
        """
        cmd = need_cli(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-default-preserve-")
        tmp = fresh_work(self, "native-default-preserve-tmp-")
        home = fresh_work(self, "native-default-preserve-home-")
        install_fixture(self, FIXTURES / "Hello.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar = compile_default(self, logdir, "compile-good", cmd, work,
                              "Main.jar", env, extra=[])
        good_bytes = jar.read_bytes()
        install_fixture(self, FIXTURES / "Broken.hs",
                        work / "Main.hs", BROKEN_SRC)
        proc = run_child(self, logdir, "compile-broken",
                         [cmd, "Main.hs", "-o", "Main.jar"],
                         work, COMPILE_TIMEOUT, env)
        self.assertEqual(proc.returncode, 1,
                         f"broken rebuild rc={proc.returncode}\nlog: {logdir}")
        check_refusal_names_stage(self, logdir, proc, "compile-broken")
        self.assertTrue(jar.is_file(),
                        f"good artifact missing after refused rebuild\nlog: {logdir}")
        self.assertEqual(jar.read_bytes(), good_bytes,
                         f"good artifact changed after refused rebuild\nlog: {logdir}")


if __name__ == "__main__":
    unittest.main()
