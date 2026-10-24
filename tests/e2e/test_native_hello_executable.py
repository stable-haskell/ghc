# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native --prune Hello executable E2E: installed compiler -> standalone JAR.

Acceptance: for each fresh variant below, the INSTALLED native compiler's
--prune path compiles a fresh Main.hs OUTSIDE the checkout; ONLY the
produced JAR is copied elsewhere; a clean-environment `java -jar` prints
the exact expected bytes with empty runtime stderr and exit 0. Any
mismatch (compile rc, missing jar, stdout bytes, stderr bytes, exit
status) FAILS the leg; cleanup always runs.

Exact commands (cwd noted per leg):

  compile:  <compiler> +RTS -M384m -RTS -O1 --prune Main.hs -o Hello.jar
              (cwd = fresh work dir holding the fresh Main.hs)
  run:      java -jar Hello.jar [args...]
              (cwd = separate run dir holding ONLY the copied jar)

Required installed compiler: `jvm-unknown-java25-ghc` with --prune
support, resolved from $GHC_JVM_DEMO_CMD else PATH. `java` resolves
from $JAVA_HOME/bin/java else PATH. When either is absent the leg SKIPS
LOUDLY; a skip is NOT acceptance.

No production Python participates in any leg. The harness imports only
the Python standard library plus the test-support runners
scripts/procgroup.py (owned, reaped child process groups) and
scripts/agent_env.py (sanitized child env). It never imports the
compiler driver (scripts/ghc_jvm.py), the metadata pruner
(scripts/prune_executable_metadata.py), or the check_oracle /
check_prune_plan_oracle oracles. No hashes are hand-rolled: outputs are
asserted by exact byte equality only.

Variants:

  hello    fixtures-native-hello/hello/Main.hs   -> b"Hello JVM!\\n" (11B)
  changed  fixtures-native-hello/changed/Main.hs -> b"Hello Again!\\n" (13B),
           via recompile in place: the changed jar bytes must differ AND
           the changed RUN OUTPUT bytes are asserted (not just jar bytes)
  args     fixtures-native-hello/args/Main.hs, run with ["alpha", "beta"]
           -> b"alpha\\nbeta\\n"

Every leg owns its work/tmp/home dirs (removed on cleanup), logs the
FULL record of each child (argv, cwd, stdout, stderr, returncode) to a
per-case dir under a printed LOG_ROOT, and runs every child under a
bounded timeout.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- scripts/agent_env.py: clean child env

FIXTURES = ROOT / "tests" / "e2e" / "fixtures-native-hello"

CMD = os.environ.get("GHC_JVM_DEMO_CMD") or shutil.which("jvm-unknown-java25-ghc")

COMPILE_TIMEOUT = 1800
RUN_TIMEOUT = 120

# Exact fixture bytes, asserted before use (fixtures carry an SPDX header
# comment line above the semantic source; run output is unaffected).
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

_LOG_ROOT: Path | None = None


def log_root() -> Path:
    """Session log root (created lazily; printed once)."""
    global _LOG_ROOT
    if _LOG_ROOT is None:
        _LOG_ROOT = Path(tempfile.mkdtemp(prefix="native-hello-exe-"))
        print(f"[native-hello-exe] LOG_ROOT={_LOG_ROOT}", flush=True)
    return _LOG_ROOT


def case_log(test: unittest.TestCase) -> Path:
    """Fresh per-case log dir; its path is printed and asserted with."""
    base = log_root() / f"{type(test).__name__}.{test._testMethodName}"
    path, n = base, 0
    while path.exists():
        n += 1
        path = base.parent / f"{base.name}-{n}"
    path.mkdir(parents=True)
    print(f"[native-hello-exe] case log: {path}", flush=True)
    return path


def write_run_log(logdir: Path, name: str, *, argv: list[str],
                  cwd: Path, returncode: object, stdout: bytes,
                  stderr: bytes,
                  env: dict[str, str] | None = None) -> None:
    """Write the FULL record of one child run: argv/cwd/stdout/stderr/rc."""
    logdir.mkdir(parents=True, exist_ok=True)
    (logdir / f"{name}.command.txt").write_text(
        " ".join(argv) + f"\nreturncode: {returncode}\n"
        f"cwd: {cwd}\nstdout_bytes: {len(stdout)}\n"
        f"stderr_bytes: {len(stderr)}\n", encoding="utf-8")
    (logdir / f"{name}.stdout.bin").write_bytes(stdout)
    (logdir / f"{name}.stderr.bin").write_bytes(stderr)
    if env is not None:
        (logdir / f"{name}.env-keys.txt").write_text(
            "\n".join(sorted(env)) + "\n", encoding="utf-8")


def need_cmd(test: unittest.TestCase) -> str:
    """The installed compiler command, or a LOUD skip (never acceptance)."""
    if not CMD:
        msg = ("SKIP (NOT ACCEPTANCE): no installed jvm-unknown-java25-ghc "
               "(GHC_JVM_DEMO_CMD/PATH); install the compiler first")
        print(f"[native-hello-exe] {msg}", flush=True)
        test.skipTest(msg)
    assert CMD is not None
    return CMD


def resolve_java(test: unittest.TestCase) -> str:
    """The java under test, or a LOUD skip (a skip is NOT acceptance)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    found = shutil.which("java")
    if found is None:
        msg = "SKIP (NOT ACCEPTANCE): java not found (no JAVA_HOME, none on PATH)"
        print(f"[native-hello-exe] {msg}", flush=True)
        test.skipTest(msg)
    assert found is not None
    return found


def clean_env(*, tmpdir: Path, homedir: Path) -> dict[str, str]:
    """Minimal child env: sanitized, owned TMPDIR/HOME, no dev overrides."""
    env = sanitize_env()
    # Acceptance is of the INSTALLED command and the STANDALONE jar:
    # dev-tree discovery overrides would invalidate both.
    for var in ("GHC_JVM_HOME", "GHC_JVM_SRC", "GHC_JVM_PROFILE"):
        env.pop(var, None)
    # Self-contained install discovery: the install records its own
    # validator path (validator-pythonpath.txt) and JDK (jdk-home.txt).
    # Popping these here PROVES that fallback: a pass under an inherited
    # Nix PYTHONPATH or JAVA_HOME would mask missing automatic discovery.
    env.pop("PYTHONPATH", None)
    env.pop("JAVA_HOME", None)
    env["TMPDIR"] = str(tmpdir)
    env["HOME"] = str(homedir)
    env["XDG_CONFIG_HOME"] = str(homedir / ".config")
    env["XDG_CACHE_HOME"] = str(homedir / ".cache")
    for key in env:
        assert not key.upper().startswith("HELLO"), f"HELLO_* leaked: {key}"
        assert key not in ("CLASSPATH", "JAVA_TOOL_OPTIONS",
                           "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS"), key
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
    """One owned, reaped, logged child run (procgroup: timeout kills group)."""
    try:
        proc = procgroup.run(argv, timeout=timeout, cwd=str(cwd),
                             env=env, text=False, capture_output=True)
    except subprocess.TimeoutExpired as exc:
        out = exc.output if isinstance(exc.output, bytes) else b""
        err = exc.stderr if isinstance(exc.stderr, bytes) else b""
        write_run_log(logdir, name, argv=argv, cwd=cwd,
                      returncode="TIMEOUT", stdout=out, stderr=err, env=env)
        test.fail(f"{name}: timed out after {timeout}s (group killed)\n"
                  f"log: {logdir}")
        raise AssertionError("unreachable")
    assert isinstance(proc.stdout, bytes) and isinstance(proc.stderr, bytes)
    write_run_log(logdir, name, argv=argv, cwd=cwd,
                  returncode=proc.returncode, stdout=proc.stdout,
                  stderr=proc.stderr, env=env)
    return proc


def compile_prune(test: unittest.TestCase, logdir: Path, name: str,
                  cmd: str, work: Path, jar: str,
                  env: dict[str, str]) -> Path:
    """Compile the fresh Main.hs via the installed --prune path (rc 0 + jar)."""
    proc = run_child(test, logdir, name,
                     [cmd, "+RTS", "-M384m", "-RTS", "-O1",
                      "--prune", "Main.hs", "-o", jar],
                     work, COMPILE_TIMEOUT, env)
    test.assertEqual(proc.returncode, 0,
                     f"{name} rc={proc.returncode}\nlog: {logdir}")
    out = work / jar
    test.assertTrue(out.is_file(),
                    f"{name} produced no {jar} after rc 0\nlog: {logdir}")
    return out


def run_standalone(test: unittest.TestCase, logdir: Path, name: str,
                   jar: Path, rundir: Path,
                   env: dict[str, str],
                   args: list[str] | None = None) -> subprocess.CompletedProcess:
    """Run ONLY the copied jar elsewhere; the copy proves standalone-ness."""
    target = rundir / jar.name
    shutil.copy(jar, target)
    test.assertTrue(target.is_file(), f"copied jar missing: {target}")
    return run_child(test, logdir, name,
                     [resolve_java(test), "-jar", jar.name, *(args or [])],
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


class NativeHelloExecutable(unittest.TestCase):
    maxDiff = 4096

    def test_hello_exact_prune_standalone(self) -> None:
        """Fresh exact-greeting Main.hs -> installed --prune -> ONLY the
        jar copied elsewhere -> clean-env `java -jar`: exact 11B stdout,
        empty stderr, rc 0."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-hello-")
        tmp = fresh_work(self, "native-hello-tmp-")
        home = fresh_work(self, "native-hello-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar = compile_prune(self, logdir, "compile", cmd, work,
                            "Hello.jar", env)
        run = run_standalone(self, logdir, "run", jar,
                             fresh_work(self, "native-hello-run-"), env)
        check_run(self, logdir, run, HELLO_OUT)

    def test_changed_greeting_recompile_prune(self) -> None:
        """Changed-greeting recompile via --prune: the NEW jar bytes must
        differ AND the NEW jar is RUN with its changed RUN OUTPUT bytes
        asserted (not just jar bytes)."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-hello-re-")
        tmp = fresh_work(self, "native-hello-re-tmp-")
        home = fresh_work(self, "native-hello-re-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        java = resolve_java(self)
        jar1 = compile_prune(self, logdir, "compile-1", cmd, work,
                             "Hello.jar", env)
        first_bytes = jar1.read_bytes()
        run1 = run_child(self, logdir, "run-1",
                         [java, "-jar", "Hello.jar"], work,
                         RUN_TIMEOUT, env)
        check_run(self, logdir, run1, HELLO_OUT)
        install_fixture(self, FIXTURES / "changed" / "Main.hs",
                        work / "Main.hs", CHANGED_SRC)
        jar2 = compile_prune(self, logdir, "compile-2", cmd, work,
                             "Hello.jar", env)
        second_bytes = jar2.read_bytes()
        self.assertNotEqual(first_bytes, second_bytes,
                            f"recompile did not change jar bytes\nlog: {logdir}")
        run2 = run_standalone(self, logdir, "run-2", jar2,
                              fresh_work(self, "native-hello-re-run-"), env)
        check_run(self, logdir, run2, CHANGED_OUT)
        self.assertNotEqual(run1.stdout, run2.stdout,
                            "RUN OUTPUT did not change after recompile\n"
                            f"log: {logdir}")

    def test_args_variant_prune(self) -> None:
        """Args fixture via --prune: `java -jar` with argv forwards args;
        exact output bytes, empty stderr, rc 0."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-hello-args-")
        tmp = fresh_work(self, "native-hello-args-tmp-")
        home = fresh_work(self, "native-hello-args-home-")
        install_fixture(self, FIXTURES / "args" / "Main.hs",
                        work / "Main.hs", ARGS_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        jar = compile_prune(self, logdir, "compile", cmd, work,
                            "Hello.jar", env)
        run = run_standalone(self, logdir, "run", jar,
                             fresh_work(self, "native-hello-args-run-"),
                             env, args=ARGS_ARGV)
        check_run(self, logdir, run, ARGS_OUT)


if __name__ == "__main__":
    unittest.main()
