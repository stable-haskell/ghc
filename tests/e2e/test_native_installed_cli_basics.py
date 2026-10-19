# SPDX-License-Identifier: Apache-2.0
"""Native-installed CLI basics E2E: installed compiler -> packaged program.

Acceptance for the native-installed CLI basics slice (EARLY, no broad
claim): a fresh Main.hs OUTSIDE the checkout compiles via the
native-installed compiler command; the built program runs with exact
bytes; `-o` (incl. spaces), default output naming, program args, and
local imports behave; failed fresh builds leave no partials and failed
rebuilds preserve the prior artifact.

Legs (all real execution under the admitted controller; every leg
SKIPS LOUDLY when the admitted-controller env is absent, and a skip
is NOT acceptance):

  01  fresh hello outside checkout -> native-installed compile -> ONLY
      the built program copied elsewhere -> clean-env run: exact
      `Hello JVM!\\n`, empty stderr, rc 0.
  02  changed-greeting rerun: the NEW program is RUN and the changed
      RUN OUTPUT bytes are asserted (not just "artifact bytes differ").
  03  program args: generated args program run with argv, exact output.
  04  local import: generated Main.hs + helper module in the same dir
      compile and run with exact output.
  05  `-o` flag incl. spaces in paths; the spaced program runs, output
      asserted.
  06  default output name: compiling `Main.hs` without `-o` produces
      the default `Main.jar`, which runs with exact output.
  07  failed fresh build (with `-o OUT`) leaves no OUT, no
      OUT.building, no `*.staging-*` assembler staging dir, no
      jar/building partials, and no scratch in the owned TMPDIR.
  08  failed rebuild preserves the previous successful artifact bytes,
      and the preserved program still runs.

Admission (mirrors the `native-*-pipeline-check` Makefile guard):
every leg requires `GHC_JVM_NATIVE_PLAN_LEASED=1` plus a non-empty
native install env (`GHC_JVM_DEMO_CMD` and
`GHC_JVM_TEST_COMPILER_PROFILE`); otherwise the leg SKIPS LOUDLY.
All Haskell sources are generated at runtime in owned tmp dirs
OUTSIDE the checkout (no fixture files).

Infrastructure: children go through scripts/procgroup.py (a timeout
ends the whole process group; the direct child is reaped or the run
raises). EVERY `java -jar` run is prefixed with a deny-default
sandbox-exec profile built by scripts/jvm_sandbox.py `profile()`
(the copied program FILE plus the observed JDK readable; the
leg-owned TMPDIR writable; the child env with owned HOME + TMPDIR
unchanged), so leak assertions inspect the owned dirs AFTER child
exit. Child environments go through scripts/agent_env.py
sanitize_env (no HELLO_* vars, no manual classpath, dev-tree
GHC_JVM_* overrides stripped) plus owned TMPDIR/HOME scoping.
Bounded timeouts everywhere. Each leg gets an exact log dir
(argv/cwd/stdout/stderr/rc). No network. No historical /tmp
artifacts at runtime: every leg uses fresh mkdtemp dirs.

Status: UNRUN in this shell (owed to the admitted heavy window owned
by Root); queued selectors are listed in the commit message trailer
context and the delegation report.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import ExitStack
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402 -- scripts/procgroup.py: timeout ends the group
from agent_env import sanitize_env  # noqa: E402 -- scripts/agent_env.py

NATIVE_CMD = os.environ.get("GHC_JVM_DEMO_CMD") or shutil.which("jvm-unknown-java25-ghc")

COMPILE_TIMEOUT = 1800
RUN_TIMEOUT = 120
PROBE_TIMEOUT = 60

# Generated (runtime-written) Haskell sources; run output is exact bytes.
HELLO_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)
HELLO_OUT = b"Hello JVM!\n"
assert len(HELLO_OUT) == 11

CHANGED_GREETING = "Hello Again!"
CHANGED_OUT = b"Hello Again!\n"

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

LOCAL_MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import Greeting (greeting)\n"
    "main :: IO ()\n"
    "main = putStrLn greeting\n"
)
LOCAL_GREETING_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Greeting (greeting) where\n"
    "greeting :: String\n"
    'greeting = "Hello Local!"\n'
)
LOCAL_OUT = b"Hello Local!\n"

BAD_SRC = "module Main where\nmain = \n"

_LOG_ROOT: Path | None = None


def log_root() -> Path:
    """Session log root (created lazily; printed once)."""
    global _LOG_ROOT
    if _LOG_ROOT is None:
        _LOG_ROOT = Path(tempfile.mkdtemp(prefix="native-cli-basics-"))
        print(f"[native-cli-basics] LOG_ROOT={_LOG_ROOT}", flush=True)
    return _LOG_ROOT


def case_log(test: unittest.TestCase) -> Path:
    """Fresh per-leg log dir; its path is printed and asserted with."""
    base = log_root() / f"{type(test).__name__}.{test._testMethodName}"
    path, n = base, 0
    while path.exists():
        n += 1
        path = base.parent / f"{base.name}-{n}"
    path.mkdir(parents=True)
    print(f"[native-cli-basics] case log: {path}", flush=True)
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


def need_native_cmd(test: unittest.TestCase) -> str:
    """The native-installed compiler command, or a LOUD skip (NOT acceptance).

    Mirrors the `native-*-pipeline-check` Makefile guard: admitted only
    when GHC_JVM_NATIVE_PLAN_LEASED=1 with non-empty GHC_JVM_DEMO_CMD
    and GHC_JVM_TEST_COMPILER_PROFILE.
    """
    leased = os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") == "1"
    profile = os.environ.get("GHC_JVM_TEST_COMPILER_PROFILE")
    if not leased or not NATIVE_CMD or not profile:
        msg = ("SKIP (NOT ACCEPTANCE): native-installed CLI basics require "
               "the admitted controller (GHC_JVM_NATIVE_PLAN_LEASED=1 plus "
               "non-empty GHC_JVM_DEMO_CMD and "
               "GHC_JVM_TEST_COMPILER_PROFILE); owed to the Root heavy window")
        print(f"[native-cli-basics] {msg}", flush=True)
        test.skipTest(msg)
    assert NATIVE_CMD is not None
    return NATIVE_CMD


def clean_env(*, tmpdir: Path, homedir: Path) -> dict[str, str]:
    """Minimal child env: sanitized, owned TMPDIR/HOME, no dev overrides."""
    env = sanitize_env()
    for var in ("GHC_JVM_HOME", "GHC_JVM_SRC", "GHC_JVM_PROFILE"):
        env.pop(var, None)
    # Self-contained install discovery: the install records its own
    # validator path and JDK, and the shared driver falls back to those
    # records when the env vars are absent. Popping them here PROVES
    # that fallback instead of masking it with ambient discovery.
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


def is_java_jar_run(argv: list[str]) -> bool:
    """True when argv is a generated-program run: `java -jar ...`."""
    return (len(argv) >= 1 and os.path.basename(argv[0]) == "java"
            and "-jar" in argv)


_JDK_CACHE: dict[str, Path | None] = {}


def cached_jdk_home(java: str, logdir: Path,
                    env: dict[str, str]) -> Path | None:
    """The JDK's home, observed once per java binary."""
    if java not in _JDK_CACHE:
        _JDK_CACHE[java] = jdk_home_of(java, logdir, env)
    return _JDK_CACHE[java]


def sandboxed_argv(test: unittest.TestCase, logdir: Path, name: str,
                   argv: list[str], cwd: Path,
                   env: dict[str, str]) -> list[str]:
    """Prefix a `java -jar` run with its deny-profile sandbox wrapper."""
    import jvm_sandbox  # noqa: E402 -- scripts/jvm_sandbox.py, sandbox branch only
    java = argv[0]
    if not os.path.isabs(java):
        found = shutil.which(java)
        test.assertIsNotNone(found, f"{name}: cannot resolve {java!r} on "
                                    f"PATH for the profile exec rule\n"
                                    f"log: {logdir}")
        assert found is not None
        java = found
    jdk = cached_jdk_home(argv[0], logdir, env)
    test.assertIsNotNone(jdk, f"{name}: cannot observe java.home for "
                              f"{argv[0]}\nlog: {logdir}")
    assert jdk is not None
    jar_at = argv.index("-jar")
    if jar_at + 1 >= len(argv):
        test.fail(f"{name}: `-jar` without a jar in {argv}\nlog: {logdir}")
    jar = Path(argv[jar_at + 1])
    if not jar.is_absolute():
        jar = cwd / jar
    text = jvm_sandbox.profile(work=Path(env["TMPDIR"]).resolve(),
                               executable=Path(java).resolve(),
                               readable=[jar.resolve()], jdk=jdk,
                               literals=(cwd.resolve(),))
    profile_path = logdir / f"{name}.sb"
    profile_path.write_text(text, encoding="utf-8")
    (logdir / f"{name}.sandboxed.txt").write_text(
        f"jar={jar}\n"
        f"jdk={jdk}\n"
        f"work={env['TMPDIR']}\n"
        f"owned-home={env['HOME']}\n"
        f"cwd-literal={cwd.resolve()}\n"
        f"profile={profile_path}\n",
        encoding="utf-8")
    return [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile_path), *argv]


def run_child(test: unittest.TestCase, logdir: Path, name: str,
              argv: list[str], cwd: Path, timeout: int,
              env: dict[str, str]) -> subprocess.CompletedProcess:
    """One owned, reaped, logged child run (procgroup: timeout kills the group).

    `java -jar ...` runs (generated programs) are prefixed with a
    deny-default sandbox-exec profile (see `sandboxed_argv`); every
    other child (native-cmd compiles, java probes) runs on bare
    procgroup. The run log records the effective argv.
    """
    exec_argv = argv
    if is_java_jar_run(argv):
        exec_argv = sandboxed_argv(test, logdir, name, argv, cwd, env)
    try:
        proc = procgroup.run(exec_argv, timeout=timeout, cwd=str(cwd),
                             env=env, text=False, capture_output=True)
    except subprocess.TimeoutExpired as exc:
        out = exc.output if isinstance(exc.output, bytes) else b""
        err = exc.stderr if isinstance(exc.stderr, bytes) else b""
        write_run_log(logdir, name, argv=exec_argv, cwd=cwd,
                      returncode="TIMEOUT", stdout=out, stderr=err, env=env)
        test.fail(f"{name}: timed out after {timeout}s (group killed)\n"
                  f"log: {logdir}")
        raise AssertionError("unreachable")
    assert isinstance(proc.stdout, bytes) and isinstance(proc.stderr, bytes)
    write_run_log(logdir, name, argv=exec_argv, cwd=cwd,
                  returncode=proc.returncode, stdout=proc.stdout,
                  stderr=proc.stderr, env=env)
    return proc


def retain_build(logdir: Path, name: str, *paths: Path) -> None:
    """Copy built programs/sources into the case log BEFORE any runtime step.

    Work dirs are removed by cleanup even on failure; only the case log
    (which has no cleanup) survives. Missing paths are recorded as
    `<name>.retained-<base>.ABSENT` (never fatal: failure legs
    legitimately produce no program).
    """
    for src in paths:
        if src.is_file():
            shutil.copy(src, logdir / f"{name}.retained-{src.name}")
        else:
            (logdir / f"{name}.retained-{src.name}.ABSENT").write_text(
                f"absent after {name}: {src}\n", encoding="utf-8")


def fresh_work(test: unittest.TestCase, prefix: str) -> Path:
    """Fresh work dir OUTSIDE the checkout (asserted), removed on cleanup."""
    work = Path(tempfile.mkdtemp(prefix=prefix)).resolve()
    test.addCleanup(shutil.rmtree, work, ignore_errors=True)
    test.assertFalse(work == ROOT or ROOT in work.parents,
                     f"work dir inside checkout: {work}")
    test.assertFalse(work in ROOT.parents,
                     f"checkout inside work dir: {work}")
    return work


def resolve_java() -> str:
    """The java under test: inherited JAVA_HOME's, else PATH's, else `java`."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java") or "java"


def snapshot_tree(root: Path) -> set[str]:
    """All entries under root, relative posix paths (owned-dir inspection)."""
    if not root.is_dir():
        return set()
    return {p.relative_to(root).as_posix() for p in root.rglob("*")}


def without_jvm_admin(entries: set[str]) -> list[str]:
    """Entries minus JVM-administrative residue (`hsperfdata_*`)."""
    return sorted(p for p in entries
                  if not p.split("/")[0].startswith("hsperfdata_"))


def jdk_home_of(java: str, logdir: Path,
                env: dict[str, str]) -> Path | None:
    """The JDK's home, observed from the binary itself (never inherited)."""
    import re  # stdlib, local to keep module import light
    proc = procgroup.run([java, "-XshowSettings:properties", "-version"],
                         capture_output=True, text=True,
                         timeout=PROBE_TIMEOUT, env=env)
    (logdir / "jdk-home.stdout.txt").write_text(proc.stdout or "",
                                                encoding="utf-8")
    (logdir / "jdk-home.stderr.txt").write_text(proc.stderr or "",
                                                encoding="utf-8")
    combined = (proc.stderr or "") + "\n" + (proc.stdout or "")
    for line in combined.splitlines():
        match = re.match(r"\s*java\.home\s*=\s*(.+?)\s*$", line)
        if match:
            return Path(match.group(1)).resolve()
    return None


class NativeInstalledCliBasics(unittest.TestCase):
    maxDiff = 4096

    def test_01_fresh_hello_outside_checkout(self) -> None:
        """Fresh Main.hs outside checkout -> native-installed compile -> ONLY
        the program copied elsewhere -> clean-env run: exact 11B stdout,
        empty stderr, rc 0."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-cli-hello-")
        tmp = fresh_work(self, "native-cli-hello-tmp-")
        home = fresh_work(self, "native-cli-hello-home-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "native-cli-hello-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, HELLO_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 11)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_02_changed_greeting_rerun_output(self) -> None:
        """Changed-greeting recompile: the NEW program is RUN and its
        changed RUN OUTPUT bytes are asserted (not just artifact bytes)."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-cli-re-")
        tmp = fresh_work(self, "native-cli-re-tmp-")
        home = fresh_work(self, "native-cli-re-home-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        java = resolve_java()
        c1 = run_child(self, logdir, "compile-1", [cmd, "Main.hs"], work,
                       COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-1", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c1.returncode, 0)
        jar1 = (work / "Main.jar").read_bytes()
        run1 = run_child(self, logdir, "run-1", [java, "-jar", "Main.jar"],
                         work, RUN_TIMEOUT, env)
        self.assertEqual((run1.returncode, run1.stdout), (0, HELLO_OUT))
        (work / "Main.hs").write_text(
            HELLO_SRC.replace("Hello JVM!", CHANGED_GREETING), encoding="utf-8")
        c2 = run_child(self, logdir, "compile-2", [cmd, "Main.hs"], work,
                       COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-2", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c2.returncode, 0)
        jar2 = (work / "Main.jar").read_bytes()
        self.assertNotEqual(jar1, jar2, "recompile did not change program bytes")
        run2 = run_child(self, logdir, "run-2", [java, "-jar", "Main.jar"],
                         work, RUN_TIMEOUT, env)
        self.assertEqual(run2.returncode, 0)
        self.assertEqual(run2.stdout, CHANGED_OUT,
                         f"changed run output={run2.stdout!r}\nlog: {logdir}")
        self.assertNotEqual(run1.stdout, run2.stdout,
                            "RUN OUTPUT did not change after recompile")

    def test_03_program_args(self) -> None:
        """Generated args program: run with argv forwards args; exact output."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-cli-args-")
        tmp = fresh_work(self, "native-cli-args-tmp-")
        home = fresh_work(self, "native-cli-args-home-")
        (work / "Main.hs").write_text(ARGS_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "native-cli-args-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar", *ARGS_ARGV],
                        elsewhere, RUN_TIMEOUT, env)
        self.assertEqual(run.returncode, 0, f"rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, ARGS_OUT,
                         f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_04_local_import(self) -> None:
        """Generated local-import sources: Main.hs + helper module in the
        same dir compile and run with exact output."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-cli-local-")
        tmp = fresh_work(self, "native-cli-local-tmp-")
        home = fresh_work(self, "native-cli-local-home-")
        (work / "Main.hs").write_text(LOCAL_MAIN_SRC, encoding="utf-8")
        (work / "Greeting.hs").write_text(LOCAL_GREETING_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs",
                     work / "Greeting.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "native-cli-local-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, LOCAL_OUT, b""), f"log: {logdir}")

    def test_05_output_flag_and_spaces(self) -> None:
        """`-o` with spaces in paths: compiles, and the spaced program runs
        with exact output."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        base = fresh_work(self, "native-cli space-")
        work = base / "my dir"
        work.mkdir()
        tmp = fresh_work(self, "native-cli-sp-tmp-")
        home = fresh_work(self, "native-cli-sp-home-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile",
                        [cmd, "-o", "spaced name.jar", "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs",
                     work / "spaced name.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "spaced name.jar"
        self.assertTrue(jar.is_file(), f"spaced program missing\nlog: {logdir}")
        elsewhere = fresh_work(self, "native-cli-sp-run-")
        shutil.copy(jar, elsewhere / "spaced name.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "spaced name.jar"],
                        elsewhere, RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")

    def test_06_default_output_name(self) -> None:
        """Default output name: compiling `Main.hs` without `-o` produces
        `Main.jar`, which runs with exact output."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-cli-default-")
        tmp = fresh_work(self, "native-cli-default-tmp-")
        home = fresh_work(self, "native-cli-default-home-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(),
                        f"default Main.jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "native-cli-default-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")

    def test_07_failed_fresh_build_no_partials(self) -> None:
        """Failed fresh build (with `-o OUT`) leaves no OUT, no
        OUT.building, no `*.staging-*` assembler staging dir, no
        jar/building partials, and no owned-TMPDIR scratch."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-cli-part-")
        tmp = fresh_work(self, "native-cli-part-tmp-")
        home = fresh_work(self, "native-cli-part-home-")
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        tmp_before = snapshot_tree(tmp)
        cpl = run_child(self, logdir, "compile",
                        [cmd, "-o", "OUT.jar", "Main.hs"], work,
                        COMPILE_TIMEOUT,
                        clean_env(tmpdir=tmp, homedir=home))
        retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0, "bad source must fail")
        self.assertFalse((work / "OUT.jar").exists(),
                         f"failed build left OUT\nlog: {logdir}")
        self.assertFalse((work / "OUT.jar.building").exists(),
                         f"failed build left OUT.building\nlog: {logdir}")
        leftovers = sorted(p for p in snapshot_tree(work)
                           if p.endswith(".jar") or p.endswith(".building")
                           or ".staging-" in p
                           or "scratch" in p.lower() or p.startswith("tmp"))
        (logdir / "work-listing.txt").write_text(
            "\n".join(sorted(snapshot_tree(work))) + "\n", encoding="utf-8")
        self.assertEqual(leftovers, [],
                         f"failed build left partials: {leftovers}\nlog: {logdir}")
        tmp_after = snapshot_tree(tmp)
        tmp_new = without_jvm_admin(tmp_after - tmp_before)
        self.assertEqual(tmp_new, [],
                         f"failed build left owned-TMPDIR scratch: "
                         f"{tmp_new}\nlog: {logdir}")

    def test_08_failed_rebuild_preserves_artifact(self) -> None:
        """Failed rebuild preserves the previous successful artifact bytes,
        and the preserved program still runs."""
        cmd = need_native_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "native-cli-neg-")
        tmp = fresh_work(self, "native-cli-neg-tmp-")
        home = fresh_work(self, "native-cli-neg-home-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        ok = run_child(self, logdir, "compile-ok", [cmd, "Main.hs"], work,
                       COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-ok", work / "Main.hs", work / "Main.jar")
        self.assertEqual(ok.returncode, 0)
        good = (work / "Main.jar").read_bytes()
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        bad = run_child(self, logdir, "compile-bad", [cmd, "Main.hs"],
                        work, COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-bad", work / "Main.hs", work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0)
        self.assertEqual((work / "Main.jar").read_bytes(), good,
                         "failed rebuild clobbered the previous artifact\n"
                         f"log: {logdir}")
        run = run_child(self, logdir, "run-preserved",
                        [resolve_java(), "-jar", "Main.jar"], work,
                        RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")


if __name__ == "__main__":
    unittest.main(verbosity=2)
