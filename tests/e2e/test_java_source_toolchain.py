# SPDX-License-Identifier: Apache-2.0
"""Java source-toolchain acceptance: installed Java-owned CLI -> `java -jar`.

Acceptance for docs/demo-source-to-jar.md (EARLY DEMO, no broad claim),
proven against a Java-owned installed toolchain: the SAME documented
installed CLI surface (`jvm-unknown-java25-ghc Main.hs` -> `./Main.jar`;
`-o OUT`; `-O0`/`-O1`; `--timeout S`; `--help`; `--version`) must
compile WITHOUT any Python interpreter available to the compile child
-- not merely hidden from PATH, but denied at exec, INCLUDING absolute
paths -- while the accepted installed Python tooling stays untouched
and unasserted (Python retires only on parity, decided by integrator).

STATUS: RED-UNVERIFIED (source-only authorship). The author executed
nothing in this module: no compile, no `java -jar`, no sandbox probe.
The coordinator qualifies every leg in bound windows (heavy lease
required, NOT held by the author). A skip is NOT acceptance.

Leg map (all real execution when qualified; every leg SKIPS LOUDLY
with an attributed reason when its precondition is absent -- an
absent installed toolchain skips before the milestone-1 gate):

  Milestone 1 (must pass first; legs 05+ assert its PASS markers):
  01  fresh hello outside checkout -> installed Java-owned compile ->
      ONLY the jar copied elsewhere -> clean-env plain `java -jar`:
      exact 11B stdout, empty stderr, rc 0.
  02  changed-source recompile: the NEW jar is RUN and the changed
      RUN OUTPUT bytes are asserted (not just "jar bytes differ").
  03  independent Java validation: the M1 jar is validated with
      JDK-side means ONLY (pinned `java -version` == 25, manifest
      Main-Class present, compiler-produced classes (`hs/**`,
      `ghcjvm/**`) exactly major 69, dependency classes preserved
      byte-exactly with older majors logged, multirelease versioned
      classes admitted only for supported versions 9..25) -- never
      the driver's own Python validator, which stays unasserted here.
  04  existing assembly: the jar carries the existing assembly
      (`AssembleExecutable` -> `JarMain`) markers.

  Milestone 2 (gated: each leg requires the M1 PASS markers first):
  05  program-args fixture (`args/Main.hs`): run with argv asserted.
  06  local-import fixture (`localimport/Main.hs` + `Greeting.hs`):
      run asserted.
  07  `-o` flag with spaces in paths; the jar is run, output asserted.
  08  syntax error -> nonzero rc + NO final jar.
  09  unknown option -> rc 2 exactly.
  10  failure preservation: failed fresh build leaves no OUT, no
      staging/partial/scratch residue; failed rebuild preserves the
      previous artifact bytes, and the preserved jar still runs.
  11  stale-library refusal: a scratch `GHC_JVM_HOME` tree carrying
      no bootlib receipt/index refuses (nonzero rc, no jar) instead
      of substituting or silently validating.
  12  timeout: a tiny `--timeout` fails nonzero with no published
      jar (atomic publish preserved).
  13  opt-in `--prune-metadata`: run output byte-identical with and
      without the flag; ATTRIBUTED skip when the flag is unsupported
      (rc 2 names the unsupported option).
  14  signal/cleanup: a running jar child terminated via its process
      group is reaped and gone; no owned-process or owned-dir
      residue (positive pgrep control first, OWED only with reason).
  15  PYTHON-DENIAL CONTROL (mandatory): an absolute python exec
      attempt FAILS inside the denial sandbox while the same binary
      succeeds outside it -- proving the denial is active. A
      shim-name (`python3` first on PATH) and shebang-script
      attempts fail the same way; a permitted exec (`java -version`)
      succeeds, proving exec is not blanket-denied. The profile
      bytes are session-pinned (sha256) for leg 16.
  16  PYTHON ABSENCE (mandatory): the installed compile of fresh
      Hello SUCCEEDS under the EXACT session-pinned profile bytes
      from leg 15 (sha256-bound, plus a spot absolute-python
      re-proof) and the resulting jar runs to byte-identical output
      (exact 11B, empty stderr, rc 0). No python -- known or
      unknown, absolute, PATH-alias, or shebang-driven -- is
      allowlisted, so none can execute.

Infrastructure (mirrors tests/e2e/test_source_to_jar_demo.py, kept
self-contained; fixtures/helpers are USED read-only, never copied,
moved, or regenerated in the repo): children go through
scripts/procgroup.py (a timeout ends the whole process group; the
direct child is reaped or the run raises). EVERY `java -jar` run is
prefixed with a deny-default sandbox-exec profile built by
scripts/jvm_sandbox.py `profile()`; the python-denial legs use a
deny-default exec profile (every exec denied except verified
non-Python allowlisted literals) whose effect the control leg proves
empirically, with the exact profile bytes pinned across legs 15-16
by sha256. Child environments go through
scripts/agent_env.py sanitize_env (no HELLO_* vars, no manual
classpath, dev-tree GHC_JVM_* overrides stripped) plus owned
TMPDIR/HOME scoping; PYTHONPATH/JAVA_HOME are popped to prove
self-contained install discovery. Bounded timeouts everywhere. Pinned
tools only (install-recorded JDK preferred; every resolution logged).
No network. Every leg uses fresh mkdtemp dirs outside the checkout;
nothing installed and nothing in the checkout is modified.
"""
from __future__ import annotations

import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest
import uuid
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- scripts/agent_env.py: clean child env

FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo"

# The documented installed CLI (docs/demo-source-to-jar.md). The
# Java-owned toolchain presents this exact surface; an explicit env
# override names a qualified install under test. The accepted Python
# wrapper is NEVER modified, moved, or removed by this module.
PROG = "jvm-unknown-java25-ghc"
JAVA_CMD = os.environ.get("GHC_JVM_JAVA_TOOLCHAIN_CMD") or shutil.which(PROG)

COMPILE_TIMEOUT = 1800
RUN_TIMEOUT = 120
PROBE_TIMEOUT = 60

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

NATIVE_DIR_STEM = "ghcjvm-native-"
SANDBOX_EXEC = "/usr/bin/sandbox-exec"

# Milestone-1 PASS markers: written into the session log root by legs
# 01-04 on success; every milestone-2 leg requires all four first, so
# later legs never count ahead of an unproven milestone 1.
M1_LEGS = ("01", "02", "03", "04")

_LOG_ROOT: Path | None = None


def log_root() -> Path:
    """Session log root (created lazily; printed once)."""
    global _LOG_ROOT
    if _LOG_ROOT is None:
        _LOG_ROOT = Path(tempfile.mkdtemp(prefix="java-toolchain-e2e-"))
        print(f"[java-toolchain] LOG_ROOT={_LOG_ROOT}", flush=True)
    return _LOG_ROOT


def case_log(test: unittest.TestCase) -> Path:
    """Fresh per-leg log dir; its path is printed and asserted with."""
    base = log_root() / f"{type(test).__name__}.{test._testMethodName}"
    path, n = base, 0
    while path.exists():
        n += 1
        path = base.parent / f"{base.name}-{n}"
    path.mkdir(parents=True)
    print(f"[java-toolchain] case log: {path}", flush=True)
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


def skip_loud(test: unittest.TestCase, reason: str) -> None:
    """Attributed skip: every skip carries its reason (never silent)."""
    print(f"[java-toolchain] SKIP (NOT ACCEPTANCE): {reason}", flush=True)
    test.skipTest(f"SKIP (NOT ACCEPTANCE): {reason}")


def need_java_cmd(test: unittest.TestCase) -> str:
    """The installed Java-owned toolchain command, or a LOUD skip.

    A skip is NOT acceptance. The candidate must exist AND must not be
    a Python script (a `#!...python` shebang proves the Java-owned
    toolchain is not installed; the accepted Python wrapper cannot
    satisfy Python-absence and is never modified here).
    """
    if not JAVA_CMD:
        skip_loud(test, f"no installed {PROG} "
                        "(GHC_JVM_JAVA_TOOLCHAIN_CMD/PATH); "
                        "install the Java-owned toolchain first")
    assert JAVA_CMD is not None
    cmd_path = Path(JAVA_CMD)
    if cmd_path.is_file():
        try:
            with open(cmd_path, "rb") as handle:
                first = handle.readline(256)
        except OSError:
            first = b""
        if first.startswith(b"#!") and b"python" in first.lower():
            skip_loud(test, f"installed {JAVA_CMD} is a Python script "
                            f"(shebang {first!r}); the Java-owned toolchain "
                            "is not installed -- Python-absence legs cannot "
                            "pass against the Python wrapper")
    return JAVA_CMD


def mark_m1(logdir: Path, leg: str, jar: Path) -> None:
    """Record a milestone-1 PASS marker (leg id + built jar sha)."""
    import hashlib

    digest = hashlib.sha256(jar.read_bytes()).hexdigest()
    (log_root() / f"M1-PASS-{leg}").write_text(
        f"leg={leg}\nlogdir={logdir}\njar={jar}\nsha256={digest}\n",
        encoding="utf-8")


def require_milestone1(test: unittest.TestCase) -> dict[str, str]:
    """Gate: milestone 1 (legs 01-04) must have passed first in this
    session. Returns the recorded jar shas for cross-leg comparison."""
    missing = [leg for leg in M1_LEGS
               if not (log_root() / f"M1-PASS-{leg}").is_file()]
    if missing:
        test.fail(f"milestone-1 gate: legs {missing} have not passed in "
                  f"this session; run legs 01-04 first (ordered gating)")
    records = {}
    for leg in M1_LEGS:
        records[leg] = (log_root() / f"M1-PASS-{leg}").read_text(
            encoding="utf-8")
    return records


def clean_env(*, tmpdir: Path, homedir: Path) -> dict[str, str]:
    """Minimal child env: sanitized, owned TMPDIR/HOME, no dev overrides."""
    env = sanitize_env()
    for var in ("GHC_JVM_HOME", "GHC_JVM_SRC", "GHC_JVM_PROFILE"):
        env.pop(var, None)
    # Self-contained install discovery: the install records its own
    # validator path and JDK, so the compile must prove discovery with
    # ambient PYTHONPATH/JAVA_HOME absent. A leg failing for lack of
    # ambient discovery is a real BLOCKED-ON-SHARED finding.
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


def jdk_home_of(java: str, logdir: Path,
                env: dict[str, str]) -> Path | None:
    """The JDK's home, observed from the binary itself (never inherited)."""
    import re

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


def cached_jdk_home(java: str, logdir: Path,
                    env: dict[str, str]) -> Path | None:
    """The JDK's home, observed once per java binary."""
    if java not in _JDK_CACHE:
        _JDK_CACHE[java] = jdk_home_of(java, logdir, env)
    return _JDK_CACHE[java]


def resolve_java(test: unittest.TestCase, cmd: str,
                 logdir: Path) -> tuple[str, str]:
    """Pinned java under test: the install-recorded JDK first, else
    inherited JAVA_HOME's, else PATH's. Returns (java, provenance)."""
    candidates: list[tuple[str, str]] = []
    home = os.environ.get("GHC_JVM_HOME")
    if not home and shutil.which(cmd):
        found = Path(shutil.which(cmd) or "").resolve()
        if found.parent.name == "bin":
            home = str(found.parent.parent)
    if home:
        record = Path(home) / "libexec" / "ghc-jvm" / "jdk-home.txt"
        if record.is_file():
            recorded = record.read_text(encoding="utf-8").strip().split(
                "\n")[0].strip()
            if recorded:
                cand = str(Path(recorded) / "bin" / "java")
                candidates.append((cand, f"install-record {record}"))
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        candidates.append((str(Path(java_home) / "bin" / "java"),
                           "inherited JAVA_HOME"))
    path_java = shutil.which("java")
    if path_java:
        candidates.append((path_java, "PATH"))
    for cand, provenance in candidates:
        if os.path.isfile(cand) and os.access(cand, os.X_OK):
            (logdir / "java-resolution.txt").write_text(
                f"java={cand}\nprovenance={provenance}\n", encoding="utf-8")
            return cand, provenance
    test.fail(f"no executable java: tried {candidates}\nlog: {logdir}")
    raise AssertionError("unreachable")


def sandboxed_argv(test: unittest.TestCase, logdir: Path, name: str,
                   argv: list[str], cwd: Path,
                   env: dict[str, str]) -> list[str]:
    """Prefix a `java -jar` run with its deny-profile sandbox wrapper.

    The profile is built by the committed `jvm_sandbox.profile()`: the
    copied jar FILE plus the observed JDK readable, the leg-owned
    TMPDIR writable, the owned cwd allowed as ITSELF only (so getcwd
    works without opening any descendant), owned HOME + TMPDIR passed
    through unchanged.
    """
    import jvm_sandbox  # noqa: E402  -- scripts/jvm_sandbox.py, sandbox branch only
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
        f"jar={jar}\njdk={jdk}\nwork={env['TMPDIR']}\n"
        f"owned-home={env['HOME']}\ncwd-literal={cwd.resolve()}\n"
        f"profile={profile_path}\n",
        encoding="utf-8")
    return [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile_path), *argv]


def run_child(test: unittest.TestCase, logdir: Path, name: str,
              argv: list[str], cwd: Path, timeout: int,
              env: dict[str, str]) -> subprocess.CompletedProcess:
    """One owned, reaped, logged child run (procgroup: timeout kills the group).

    `java -jar ...` runs (generated programs) are prefixed with a
    deny-default sandbox-exec profile; every other child (compiles,
    pgrep, java probes) runs on bare procgroup.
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


def run_bare(test: unittest.TestCase, logdir: Path, name: str,
             argv: list[str], cwd: Path, timeout: int,
             env: dict[str, str]) -> subprocess.CompletedProcess:
    """One owned, reaped, logged child run with NO sandbox prefix, even
    for `java -jar` (used only where the leg supplies its own explicit
    sandbox argv, e.g. the python-denial profile)."""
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


def retain_build(logdir: Path, name: str, *paths: Path) -> None:
    """Copy built jars/sources into the case log BEFORE any runtime step.

    Work dirs are removed by cleanup even on failure; only the case log
    (which has no cleanup) survives. Missing paths are recorded as
    `<name>.retained-<base>.ABSENT` (failure legs legitimately
    produce no jar).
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


def install_fixture(test: unittest.TestCase, fixture: Path, dest: Path,
                    expected: str) -> None:
    """Copy a fixture into SCRATCH after asserting its EXACT bytes.

    Fixtures are used read-only: drift fails the leg, and no fixture is
    copied, moved, or regenerated anywhere inside the repo.
    """
    actual = fixture.read_text(encoding="utf-8")
    test.assertEqual(actual, expected, f"fixture drifted: {fixture}")
    dest.write_text(actual, encoding="utf-8")


def snapshot_tree(root: Path) -> set[str]:
    """All entries under root, relative posix paths (owned-dir inspection)."""
    if not root.is_dir():
        return set()
    return {p.relative_to(root).as_posix() for p in root.rglob("*")}


def without_jvm_admin(entries: set[str]) -> list[str]:
    """Entries minus JVM-administrative residue (`hsperfdata_*`)."""
    return sorted(p for p in entries
                  if not p.split("/")[0].startswith("hsperfdata_"))


def pgrep_marker(marker: str) -> tuple[bool, list[str] | str]:
    """PIDs whose full command line matches `marker`; (ok, pids-or-reason)."""
    pgrep = shutil.which("pgrep")
    if pgrep is None:
        return False, "pgrep not on PATH"
    pattern = "".join(f"[{c}]" if c in ".^$*+?{}()|[]\\" else c
                      for c in marker)
    try:
        proc = procgroup.run([pgrep, "-f", pattern],
                             timeout=PROBE_TIMEOUT, text=True,
                             capture_output=True)
    except subprocess.TimeoutExpired:
        return False, "pgrep -f timed out"
    except OSError as exc:
        return False, f"pgrep exec failed: {exc}"
    if proc.returncode not in (0, 1):
        return False, (f"pgrep rc={proc.returncode}: "
                       f"{(proc.stderr or '').strip()}")
    if proc.returncode == 1:
        return True, []
    return True, (proc.stdout or "").split()


def kill_group_and_reap(proc: subprocess.Popen) -> int | None:
    """End an owned control child's process group and reap it."""
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    try:
        return proc.wait(timeout=procgroup.CLEANUP_TIMEOUT)
    except subprocess.TimeoutExpired as exc:
        raise procgroup.ProcessGroupNotReapedError(proc.pid) from exc


# -- Python-absence machinery (legs 15-16) -------------------------------

#: Interpreter/shim names exercised by the PATH-alias negative probe
#: (via the owned shim dir, first on the child PATH). Nothing here is
#: allowlisted: a name-based `python3` resolution WOULD succeed if exec
#: were allowed, so the probe proves name-based execution fails too.
SHIM_NAMES = ("python", "python3", "python3.11", "python3.12")

#: Classfile major the pinned JDK 25 toolchain emits for
#: compiler-produced classes (generated `hs/**`, RTS `ghcjvm/**`).
COMPILER_CLASS_MAJOR = 69
#: Multirelease ceiling: the pinned JDK under test reports major 25.
SUPPORTED_JDK_MAJOR = 25

#: Session-pinned python-absence assets (leg 15 creates, leg 16 reuses
#: byte-identically; all under the session log root, never cleaned up).
SESSION_SHIMS_NAME = "python-absence-shims"
SESSION_PROFILE_NAME = "python-absence-profile.sb"
SESSION_CONTROL_NAME = "python-absence-control.txt"


def discover_pythons() -> list[str]:
    """Absolute paths of every Python interpreter visible to the harness.

    Includes the harness interpreter itself plus PATH-resolved names
    plus well-known absolute locations. Missing entries are skipped
    (never fabricated); the denial leg logs exactly what was denied.
    """
    seen: list[str] = []
    candidates: list[str] = [sys.executable,
                             os.path.join(sys.base_prefix, "bin",
                                          "python3")]
    for name in SHIM_NAMES:
        found = shutil.which(name)
        if found:
            candidates.append(found)
    for abs_path in ("/usr/bin/python3", "/usr/local/bin/python3"):
        candidates.append(abs_path)
    for cand in candidates:
        try:
            resolved = str(Path(cand).resolve())
        except OSError:
            continue
        if (resolved not in seen and os.path.isfile(resolved)
                and os.access(resolved, os.X_OK)):
            seen.append(resolved)
    return seen


def sha256_hex(data: bytes) -> str:
    """Hex sha256 (local import: no new top-level dependency)."""
    import hashlib

    return hashlib.sha256(data).hexdigest()


def is_python_executable(path: str | Path) -> bool:
    """True when `path` looks like a Python interpreter: fail-closed.

    The resolved basename is python-ish (`python`, `python2*`,
    `python3*`), or the file is a script whose `#!` line names python.
    Unresolvable or unreadable paths count as suspect (True): the
    allowlist builder refuses them, while the negative probes assert
    True for real interpreters. This proves name + script-interpreter
    only; a binary masquerading under a non-python name inside the
    pinned install is outside this harness (install integrity is
    integrator-owned) and is stated as residual, never as proven.
    """
    try:
        target = Path(str(path)).resolve()
    except OSError:
        return True
    stem = target.name.lower()
    if stem == "python" or stem.startswith("python2") or stem.startswith("python3"):
        return True
    try:
        with open(target, "rb") as handle:
            first = handle.readline(256)
    except OSError:
        return True
    return first.startswith(b"#!") and b"python" in first.lower()


def shebang_interpreter(path: str | Path) -> str | None:
    """The script interpreter of `path` (`#!...` first line), or None.

    `#!/usr/bin/env NAME` forms resolve NAME on PATH. Binaries and
    interpreter-less files yield None, as do relative interpreters
    (refused: the closure must be absolute). Used so a scripted
    toolchain entry contributes its interpreter to the required exec
    closure, subject to the same non-python proof.
    """
    try:
        with open(Path(str(path)), "rb") as handle:
            first = handle.readline(256)
    except OSError:
        return None
    if not first.startswith(b"#!"):
        return None
    text = first[2:].decode("utf-8", "replace").strip()
    if not text:
        return None
    parts = text.split()
    if os.path.basename(parts[0]) == "env" and len(parts) >= 2:
        return shutil.which(parts[1])
    if os.path.isabs(parts[0]):
        return parts[0]
    return None


def required_exec_allowlist(test: unittest.TestCase, logdir: Path,
                            cmd: str, java: str) -> list[str]:
    """Executables the python-absence compile may exec: each resolved to
    an absolute path, deduplicated, and verified non-Python.

    The closure is the toolchain entry itself (+ its script
    interpreter, when scripted), the pinned `java`, and every
    executable directly under the pinned JDK's `bin/` (the toolchain's
    sibling spawns such as `javac`/`jar`). `is_python_executable`
    refuses any suspect entry LOUDLY. Everything else on the
    filesystem -- every python, known or unknown -- is denied exec
    because it is simply not allowlisted (fail-closed: an unlisted
    toolchain dependency fails the compile loudly instead of ever
    reaching a python).
    """
    raw: list[str] = []
    cmd_abs = cmd if os.path.isabs(cmd) else (shutil.which(cmd) or cmd)
    raw.append(cmd_abs)
    interp = shebang_interpreter(cmd_abs)
    if interp is not None:
        raw.append(interp)
    raw.append(java)
    bindir = Path(java).resolve().parent
    if bindir.name == "bin" and bindir.is_dir():
        for entry in sorted(bindir.iterdir()):
            if entry.is_file() and os.access(entry, os.X_OK):
                raw.append(str(entry))
    uniq: list[str] = []
    for cand in raw:
        try:
            resolved = str(Path(cand).resolve())
        except OSError:
            test.fail(f"allowlist: cannot resolve {cand!r}\nlog: {logdir}")
            raise AssertionError("unreachable")
        if resolved not in uniq:
            uniq.append(resolved)
    for entry in uniq:
        test.assertTrue(os.path.isfile(entry)
                        and os.access(entry, os.X_OK),
                        f"allowlist entry not executable: {entry}\n"
                        f"log: {logdir}")
        test.assertFalse(
            is_python_executable(entry),
            f"allowlist REFUSES a python interpreter: {entry}\n"
            f"log: {logdir}")
    (logdir / "exec-allowlist.txt").write_text(
        "\n".join(uniq) + "\n", encoding="utf-8")
    return uniq


def absence_profile(allowlist: list[str]) -> str:
    """Deny-default exec profile over an otherwise untouched sandbox.

    `(allow default)` keeps file/network behavior identical to an
    unsandboxed compile; `(deny process-exec)` then closes EVERY
    exec; one literal allow per verified non-Python executable
    reopens exactly the required closure. A later rule wins, so the
    allows come last (the committed `jvm_sandbox` ordering). Any
    python -- enumerated absolute path, shim alias, shebang
    interpreter, or a binary never discovered here -- is denied
    because it is not allowlisted. The control leg (15) proves the
    enforcement empirically instead of trusting this text.
    """
    lines = ["(version 1)", "(allow default)", "(deny process-exec)"]
    for path in allowlist:
        assert not any(ch in path for ch in '"\\\n\r'), path
        lines.append(f'(allow process-exec (literal "{path}"))')
    return "\n".join(lines) + "\n"


def session_shim_dir(test: unittest.TestCase, logdir: Path,
                     pythons: list[str]) -> Path:
    """Session-pinned owned shim dir (`python*` -> first interpreter).

    Created ONCE under the session log root (no cleanup: leg 16 reuses
    the identical paths its profile was proven against); later calls
    verify every shim is intact and reuse the dir. Nothing here
    touches the repo or the install.
    """
    test.assertTrue(pythons, "no python interpreter discovered to shim; "
                             "refusing to prove absence vacuously")
    shims = log_root() / SESSION_SHIMS_NAME
    if not shims.is_dir():
        shims.mkdir(parents=True)
        target = pythons[0]
        made = []
        for name in SHIM_NAMES:
            link = shims / name
            if link.exists():
                continue
            try:
                link.symlink_to(target)
                made.append(str(link))
            except OSError as exc:
                test.fail(f"cannot create owned shim {link}: {exc}")
        (log_root() / "python-absence-shims.txt").write_text(
            f"target={target}\n" + "\n".join(made) + "\n", encoding="utf-8")
    else:
        for name in SHIM_NAMES:
            test.assertTrue((shims / name).exists(),
                            f"session shim missing: {shims / name}")
    (logdir / "shims.txt").write_text(f"shims={shims}\n", encoding="utf-8")
    return shims


def session_absence_profile(test: unittest.TestCase,
                            allowlist: list[str]) -> tuple[Path, str]:
    """Write-once session profile; returns (path, sha256 hex).

    Leg 15 creates it; leg 16 re-reads THESE bytes and asserts the
    control-recorded sha256, so both legs are bound to identical
    enforcement instead of two coincidentally similar profiles.
    """
    text = absence_profile(allowlist)
    digest = sha256_hex(text.encode("utf-8"))
    profile_path = log_root() / SESSION_PROFILE_NAME
    if profile_path.is_file():
        test.assertEqual(sha256_hex(profile_path.read_bytes()), digest,
                         "absence profile not deterministic across builds "
                         f"in one session\nlog root: {log_root()}")
    else:
        profile_path.write_bytes(text.encode("utf-8"))
    return profile_path, digest


class JavaSourceToolchain(unittest.TestCase):
    maxDiff = 4096

    # -- milestone 1: Java-owned compile + run (gates everything below) --

    def test_01_fresh_hello_clean_env(self) -> None:
        """Fresh Main.hs outside checkout -> installed Java-owned compile
        -> ONLY the jar copied elsewhere -> clean-env plain `java -jar`:
        exact 11B stdout, empty stderr, rc 0."""
        cmd = need_java_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-src-")
        tmp = fresh_work(self, "jtc-tmp-")
        home = fresh_work(self, "jtc-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(),
                        f"Main.jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "jtc-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run",
                        [java, "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, HELLO_OUT,
                         f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 11)
        self.assertEqual(run.stderr, b"",
                         f"stderr={run.stderr!r}\nlog: {logdir}")
        mark_m1(logdir, "01", jar)

    def test_02_changed_source_rerun_output(self) -> None:
        """Changed-source recompile: the NEW jar is RUN and its changed
        RUN OUTPUT bytes are asserted (not just "jar bytes differ")."""
        cmd = need_java_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-chg-")
        tmp = fresh_work(self, "jtc-chg-tmp-")
        home = fresh_work(self, "jtc-chg-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        first = run_child(self, logdir, "compile-hello", [cmd, "Main.hs"],
                          work, COMPILE_TIMEOUT, env)
        self.assertEqual(first.returncode, 0,
                         f"first compile rc={first.returncode}\nlog: {logdir}")
        changed_src = HELLO_SRC.replace("Hello JVM!", CHANGED_GREETING)
        (work / "Main.hs").write_text(changed_src, encoding="utf-8")
        second = run_child(self, logdir, "compile-changed",
                           [cmd, "Main.hs"], work, COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-changed", work / "Main.hs",
                     work / "Main.jar")
        self.assertEqual(second.returncode, 0,
                         f"changed compile rc={second.returncode}\n"
                         f"log: {logdir}")
        elsewhere = fresh_work(self, "jtc-chg-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run-changed",
                        [java, "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, CHANGED_OUT,
                         f"changed stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"",
                         f"stderr={run.stderr!r}\nlog: {logdir}")
        mark_m1(logdir, "02", work / "Main.jar")

    def test_03_independent_java_validation(self) -> None:
        """Independent Java-side validation of the milestone-1 jar: the
        pinned JDK reports major 25, the jar manifest carries a
        Main-Class, compiler-produced classes (`hs/**` generated,
        `ghcjvm/**` RTS) are exactly major 69, dependency classes are
        preserved byte-exactly (older majors logged, never rewritten),
        and multirelease versioned classes are admitted only for
        supported versions 9..25 with Multi-Release active.

        Uses JDK-side means ONLY. The driver's own validator stays
        unasserted here (Python fallback paths are untouched and
        unasserted throughout this module).
        """
        cmd = need_java_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-val-")
        tmp = fresh_work(self, "jtc-val-tmp-")
        home = fresh_work(self, "jtc-val-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        java, provenance = resolve_java(self, cmd, logdir)
        ver = run_child(self, logdir, "java-version",
                        [java, "-version"], work,
                        PROBE_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        combined = (ver.stdout + b"\n" + ver.stderr).decode(
            "utf-8", "replace")
        (logdir / "java-version.txt").write_text(
            f"java={java}\nprovenance={provenance}\n{combined}\n",
            encoding="utf-8")
        self.assertEqual(ver.returncode, 0,
                         f"java -version rc={ver.returncode}\nlog: {logdir}")
        self.assertIn('"25', combined,
                      f"pinned JDK 25 not reported by {java} "
                      f"({provenance}):\n{combined}\nlog: {logdir}")
        with zipfile.ZipFile(jar, "r") as archive:
            names = archive.namelist()
            try:
                manifest = archive.read("META-INF/MANIFEST.MF").decode(
                    "utf-8", "replace")
            except KeyError:
                self.fail(f"jar has no META-INF/MANIFEST.MF\nlog: {logdir}")
                raise AssertionError("unreachable")
            classes = [n for n in names if n.endswith(".class")]
        (logdir / "jar-manifest.txt").write_text(manifest, encoding="utf-8")
        (logdir / "jar-entries.txt").write_text("\n".join(names) + "\n",
                                                encoding="utf-8")
        main_class = ""
        multi_release = ""
        for line in manifest.splitlines():
            if line.lower().startswith("main-class:"):
                main_class = line.split(":", 1)[1].strip()
            if line.lower().startswith("multi-release:"):
                multi_release = line.split(":", 1)[1].strip().lower()
        self.assertTrue(main_class,
                        f"manifest carries no Main-Class\n{manifest}\n"
                        f"log: {logdir}")
        self.assertTrue(classes,
                        f"jar carries no .class entries\nlog: {logdir}")
        # Partition (mirrors JarAsm placement: a META-INF .class is
        # admitted ONLY under META-INF/versions/<n>/, n >= 9; every
        # other entry merges byte-exactly, so bundled dependency
        # bytecode legitimately carries older majors -- the accepted
        # aff JAR corroborates 52/53/55/59/65 alongside
        # compiler-produced 69).
        root_classes = [n for n in classes
                        if not n.startswith("META-INF/")]
        versioned = [n for n in classes
                     if n.startswith("META-INF/versions/")]
        stray = [n for n in classes
                 if n.startswith("META-INF/") and n not in versioned]
        self.assertEqual(
            stray, [],
            f"META-INF .class outside versions/<n>: {stray}\nlog: {logdir}")
        module_infos = [n for n in classes
                        if n == "module-info.class"
                        or n.endswith("/module-info.class")]
        self.assertEqual(
            module_infos, [],
            f"module-info not stripped: {module_infos}\nlog: {logdir}")
        if versioned:
            self.assertEqual(
                multi_release, "true",
                "versioned classes present but manifest Multi-Release "
                f"is {multi_release!r}\nlog: {logdir}")
        majors: dict[str, int] = {}
        with zipfile.ZipFile(jar, "r") as archive:
            for entry in classes:
                with archive.open(entry, "r") as handle:
                    header = handle.read(8)
                self.assertTrue(len(header) == 8
                                and header[:4] == b"\xca\xfe\xba\xbe",
                                f"{entry}: not a classfile\nlog: {logdir}")
                majors[entry] = int.from_bytes(header[6:8], "big")
        (logdir / "jar-class-majors.txt").write_text(
            "".join(f"{major:3d} {name}\n"
                    for name, major in sorted(majors.items())),
            encoding="utf-8")
        # Exact-major oracle: compiler-produced classes ONLY --
        # generated `hs/**` (Codegen.classNameOf) and the RTS/assembler
        # `ghcjvm/**` built with the pinned JDK 25.
        produced = [n for n in root_classes
                    if n.startswith("hs/") or n.startswith("ghcjvm/")]
        self.assertTrue(
            any(n.startswith("hs/") for n in produced),
            f"no generated hs/ class in {sorted(root_classes)}\n"
            f"log: {logdir}")
        for entry in produced:
            self.assertEqual(
                majors[entry], COMPILER_CLASS_MAJOR,
                f"{entry}: compiler-produced classfile major "
                f"{majors[entry]}, want {COMPILER_CLASS_MAJOR}\n"
                f"log: {logdir}")
        # Dependency bytes travel untouched: older majors are
        # legitimate (observed 52/53/55/59/65); they must simply be
        # readable by the pinned JDK 25, never rewritten to 69.
        for entry in sorted(set(root_classes) - set(produced)):
            self.assertTrue(
                45 <= majors[entry] <= COMPILER_CLASS_MAJOR,
                f"{entry}: dependency classfile major {majors[entry]} "
                f"outside the JDK-25-readable range "
                f"45..{COMPILER_CLASS_MAJOR} (bytes preserved, never "
                f"rewritten)\nlog: {logdir}")
        # Multirelease supported-version check (mirrors JarAsm: admitted
        # at n >= 9, activatable by the pinned JDK 25 at n <= 25).
        # Versioned bytes are preserved exactly: no major assertion.
        for entry in sorted(versioned):
            parts = entry.split("/")
            try:
                version = int(parts[2])
            except (IndexError, ValueError):
                self.fail(f"{entry}: unparsable versions/<n> path\n"
                          f"log: {logdir}")
                raise AssertionError("unreachable")
            self.assertTrue(
                9 <= version <= SUPPORTED_JDK_MAJOR,
                f"{entry}: versioned class for {version}, want a version "
                f"supported here (9..{SUPPORTED_JDK_MAJOR})\nlog: {logdir}")
        mark_m1(logdir, "03", jar)

    def test_04_existing_assembly(self) -> None:
        """Existing assembly: the jar carries the established executable
        assembly markers (`AssembleExecutable` -> `JarMain` stage per
        docs/demo-source-to-jar.md): a `JarMain` entry and a Main-Class
        naming it."""
        cmd = need_java_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-asm-")
        tmp = fresh_work(self, "jtc-asm-tmp-")
        home = fresh_work(self, "jtc-asm-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        with zipfile.ZipFile(jar, "r") as archive:
            names = archive.namelist()
            manifest = archive.read("META-INF/MANIFEST.MF").decode(
                "utf-8", "replace")
        main_class = ""
        for line in manifest.splitlines():
            if line.lower().startswith("main-class:"):
                main_class = line.split(":", 1)[1].strip()
        (logdir / "assembly-markers.txt").write_text(
            f"main-class={main_class}\n"
            f"jarmain-entries={[n for n in names if 'JarMain' in n]}\n",
            encoding="utf-8")
        self.assertIn("JarMain", main_class + "\n" + "\n".join(names),
                      f"no JarMain assembly marker in manifest/entries\n"
                      f"main-class={main_class!r}\nlog: {logdir}")
        mark_m1(logdir, "04", jar)

    # -- milestone 2 (gated on milestone 1) ------------------------------

    def test_05_program_args(self) -> None:
        """GATED (milestone 1): args fixture compiles; the copied jar runs
        with argv, output asserted."""
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-args-")
        tmp = fresh_work(self, "jtc-args-tmp-")
        home = fresh_work(self, "jtc-args-home-")
        install_fixture(self, FIXTURES / "args" / "Main.hs",
                        work / "Main.hs", ARGS_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "jtc-args-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run-args",
                        [java, "-jar", "Main.jar", *ARGS_ARGV], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, ARGS_OUT,
                         f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"",
                         f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_06_local_import(self) -> None:
        """GATED (milestone 1): same-dir helper module compiles; the
        copied jar runs, output asserted."""
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-local-")
        tmp = fresh_work(self, "jtc-local-tmp-")
        home = fresh_work(self, "jtc-local-home-")
        install_fixture(self, FIXTURES / "localimport" / "Main.hs",
                        work / "Main.hs", LOCAL_MAIN_SRC)
        install_fixture(self, FIXTURES / "localimport" / "Greeting.hs",
                        work / "Greeting.hs", LOCAL_GREETING_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs",
                     work / "Greeting.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "jtc-local-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run",
                        [java, "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, LOCAL_OUT,
                         f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"",
                         f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_07_output_flag_and_spaces(self) -> None:
        """GATED (milestone 1): `-o` with spaces in paths; the jar is
        run, output asserted."""
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        base = fresh_work(self, "jtc-space base-")
        srcdir = base / "my sources"
        srcdir.mkdir()
        outdir = base / "my outputs"
        outdir.mkdir()
        tmp = fresh_work(self, "jtc-space-tmp-")
        home = fresh_work(self, "jtc-space-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        srcdir / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        out = outdir / "spaced name.jar"
        cpl = run_child(self, logdir, "compile",
                        [cmd, "Main.hs", "-o", str(out)], srcdir,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", srcdir / "Main.hs", out)
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(out.is_file(), f"-o jar missing: {out}\n"
                                       f"log: {logdir}")
        elsewhere = fresh_work(self, "jtc-space-run-")
        shutil.copy(out, elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run",
                        [java, "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, HELLO_OUT,
                         f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"",
                         f"stderr={run.stderr!r}\nlog: {logdir}")

    # -- error legs (gated on milestone 1) -------------------------------

    def test_08_syntax_error_no_jar(self) -> None:
        """GATED (milestone 1): syntax error -> nonzero rc + NO final jar."""
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-bad-")
        tmp = fresh_work(self, "jtc-bad-tmp-")
        home = fresh_work(self, "jtc-bad-home-")
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        env = clean_env(tmpdir=tmp, homedir=home)
        bad = run_child(self, logdir, "compile-bad", [cmd, "Main.hs"],
                        work, COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-bad", work / "Main.hs",
                     work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0,
                            f"syntax error compiled rc=0\nlog: {logdir}")
        self.assertFalse((work / "Main.jar").is_file(),
                         f"jar published from bad source\nlog: {logdir}")

    def test_09_unknown_option_rc2(self) -> None:
        """GATED (milestone 1): unknown option -> rc 2 exactly (never a
        guess, per the documented CLI)."""
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-opt-")
        tmp = fresh_work(self, "jtc-opt-tmp-")
        home = fresh_work(self, "jtc-opt-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        opt = run_child(self, logdir, "unknown-option",
                        [cmd, "Main.hs", "--definitely-not-an-option"],
                        work, PROBE_TIMEOUT, env)
        self.assertEqual(opt.returncode, 2,
                         f"unknown option rc={opt.returncode}, want 2\n"
                         f"log: {logdir}")

    def test_10_failure_preservation(self) -> None:
        """GATED (milestone 1): failed fresh build publishes nothing (no
        OUT, no staging/partials/scratch residue); failed rebuild
        preserves the previous artifact bytes, and the preserved jar
        still runs."""
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-fail-")
        tmp = fresh_work(self, "jtc-fail-tmp-")
        home = fresh_work(self, "jtc-fail-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        out = work / "Fail.jar"
        bad_src = work / "Bad.hs"
        bad_src.write_text(BAD_SRC, encoding="utf-8")
        tmp_before = snapshot_tree(tmp)
        bad = run_child(self, logdir, "fresh-fail",
                        [cmd, "Bad.hs", "-o", str(out)], work,
                        COMPILE_TIMEOUT, env)
        self.assertNotEqual(bad.returncode, 0,
                            f"bad source compiled rc=0\nlog: {logdir}")
        self.assertFalse(out.is_file(),
                         f"failed fresh build published {out}\nlog: {logdir}")
        leftovers = [p for p in snapshot_tree(work)
                     if p.endswith(".building")
                     or ".staging-" in p or p.endswith(".staging")]
        self.assertEqual(leftovers, [],
                         f"failed fresh build left partials: {leftovers}\n"
                         f"log: {logdir}")
        new_tmp = [p for p in snapshot_tree(tmp) - tmp_before
                   if "hsperfdata_" not in p.split("/")[0]]
        self.assertEqual(sorted(new_tmp), [],
                         f"failed fresh build left scratch: {new_tmp}\n"
                         f"log: {logdir}")
        good = run_child(self, logdir, "good-build",
                         [cmd, "Main.hs", "-o", str(out)], work,
                         COMPILE_TIMEOUT, env)
        self.assertEqual(good.returncode, 0,
                         f"good build rc={good.returncode}\nlog: {logdir}")
        good_bytes = out.read_bytes()
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        rebad = run_child(self, logdir, "rebuild-fail",
                          [cmd, "Main.hs", "-o", str(out)], work,
                          COMPILE_TIMEOUT, env)
        self.assertNotEqual(rebad.returncode, 0,
                            f"bad rebuild rc=0\nlog: {logdir}")
        self.assertTrue(out.is_file(),
                        f"failed rebuild deleted {out}\nlog: {logdir}")
        self.assertEqual(out.read_bytes(), good_bytes,
                         f"failed rebuild altered {out}\nlog: {logdir}")
        elsewhere = fresh_work(self, "jtc-fail-run-")
        shutil.copy(out, elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run-preserved",
                        [java, "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"preserved run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, HELLO_OUT,
                         f"preserved stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"",
                         f"preserved stderr={run.stderr!r}\nlog: {logdir}")

    def test_11_stale_library_refusal(self) -> None:
        """GATED (milestone 1): a scratch `GHC_JVM_HOME` tree carrying no
        bootlib receipt/index refuses (nonzero rc, no jar) instead of
        substituting or silently validating.

        The scratch tree is owned and empty; nothing installed and
        nothing in the checkout is read as a fallback (dev-tree
        overrides stay stripped, so fallback would be a finding).
        """
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-stale-")
        tmp = fresh_work(self, "jtc-stale-tmp-")
        home = fresh_work(self, "jtc-stale-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        empty_home = fresh_work(self, "jtc-stale-emptyhome-")
        env = clean_env(tmpdir=tmp, homedir=home)
        env["GHC_JVM_HOME"] = str(empty_home)
        stale = run_child(self, logdir, "stale-library",
                          [cmd, "Main.hs"], work, COMPILE_TIMEOUT, env)
        retain_build(logdir, "stale-library", work / "Main.hs",
                     work / "Main.jar")
        self.assertNotEqual(stale.returncode, 0,
                            f"stale-library compile rc=0\nlog: {logdir}")
        self.assertFalse((work / "Main.jar").is_file(),
                         f"jar published without a library receipt\n"
                         f"log: {logdir}")

    # -- timeout / pruning / signal / cleanup legs (gated) ---------------

    def test_12_timeout_no_publish(self) -> None:
        """GATED (milestone 1): a tiny `--timeout` fails nonzero with no
        published jar (atomic publish preserved under timeout)."""
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-timeout-")
        tmp = fresh_work(self, "jtc-timeout-tmp-")
        home = fresh_work(self, "jtc-timeout-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        out = work / "Timeout.jar"
        timed = run_child(self, logdir, "timeout-build",
                          [cmd, "Main.hs", "-o", str(out), "--timeout",
                           "1"], work, COMPILE_TIMEOUT, env)
        retain_build(logdir, "timeout-build", work / "Main.hs", out)
        self.assertNotEqual(timed.returncode, 0,
                            f"--timeout 1 compiled rc=0\nlog: {logdir}")
        self.assertFalse(out.is_file(),
                         f"timed-out build published {out}\nlog: {logdir}")

    def test_13_prune_metadata_parity(self) -> None:
        """GATED (milestone 1): opt-in `--prune-metadata` keeps run
        output byte-identical (exact 11B, empty stderr, rc 0).

        ATTRIBUTED skip when the installed CLI reports the flag as an
        unsupported option (rc 2 naming it): pruning is opt-in and the
        skip reason is recorded, never silent.
        """
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        work = fresh_work(self, "jtc-prune-")
        tmp = fresh_work(self, "jtc-prune-tmp-")
        home = fresh_work(self, "jtc-prune-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        pruned = work / "Pruned.jar"
        cpl = run_child(self, logdir, "prune-build",
                        [cmd, "Main.hs", "-o", str(pruned),
                         "--prune-metadata"], work, COMPILE_TIMEOUT, env)
        if cpl.returncode == 2 and b"--prune-metadata" in (
                cpl.stdout + cpl.stderr):
            retain_build(logdir, "prune-build", work / "Main.hs", pruned)
            skip_loud(self, "--prune-metadata unsupported by the "
                            "installed CLI (rc 2 names the option); "
                            "pruning is opt-in")
        retain_build(logdir, "prune-build", work / "Main.hs", pruned)
        self.assertEqual(cpl.returncode, 0,
                         f"prune build rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "jtc-prune-run-")
        shutil.copy(pruned, elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run-pruned",
                        [java, "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"pruned run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, HELLO_OUT,
                         f"pruned stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"",
                         f"pruned stderr={run.stderr!r}\nlog: {logdir}")

    def test_14_signal_cleanup(self) -> None:
        """GATED (milestone 1): a running jar child terminated through
        its process group is reaped and gone: no marker-attributed PIDs
        remain and no owned TMPDIR/HOME residue appears.

        Leftover detection is `pgrep -f <marker>` (pattern-matched PIDs
        directly), validated first by a POSITIVE CONTROL (an owned
        marker-carrying child is detected while live, then
        terminated+reaped and gone). The marker sweep is OWED with its
        exact reason ONLY when pgrep itself is unusable; owned-dir
        inspection + procgroup reaping always execute.
        """
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        if shutil.which("sandbox-exec") != SANDBOX_EXEC:
            skip_loud(self, f"{SANDBOX_EXEC} absent; generated-program "
                            "runs require the deny profile")
        work = fresh_work(self, "jtc-sig-")
        tmp = fresh_work(self, "jtc-sig-tmp-")
        home = fresh_work(self, "jtc-sig-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "jtc-sig-run-")
        marker = f"SignaledRun-{uuid.uuid4().hex[:8]}.jar"
        shutil.copy(work / "Main.jar", elsewhere / marker)
        java, _ = resolve_java(self, cmd, logdir)

        owed_reason: str | None = None
        if shutil.which("pgrep") is None:
            owed_reason = "pgrep not on PATH"
        else:
            bash = shutil.which("bash")
            self.assertIsNotNone(
                bash, "positive control needs bash (pgrep IS usable, "
                      "so this fails loudly instead of going OWED)")
            assert bash is not None
            sleep = "/bin/sleep"
            self.assertTrue(
                os.path.isfile(sleep) and os.access(sleep, os.X_OK),
                f"positive control needs an executable {sleep}")
            control = subprocess.Popen(
                [bash, "-c", f'exec -a "$0" {sleep} 120',
                 f"{marker}-control"],
                cwd=str(elsewhere), env=env, stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                start_new_session=True)
            try:
                detected = False
                deadline = time.monotonic() + 15.0
                while time.monotonic() < deadline:
                    ok, found = pgrep_marker(marker)
                    if not ok:
                        assert isinstance(found, str)
                        owed_reason = found
                        break
                    assert isinstance(found, list)
                    if str(control.pid) in found:
                        detected = True
                        break
                    if control.poll() is not None:
                        break
                    time.sleep(0.2)
                live_at_detect = control.poll() is None
                (logdir / "positive-control.txt").write_text(
                    f"control-pid={control.pid}\n"
                    f"detected-while-live={detected}\n"
                    f"live-at-detect={live_at_detect}\n"
                    f"owed-reason={owed_reason}\n",
                    encoding="utf-8")
                if owed_reason is None:
                    self.assertTrue(
                        live_at_detect,
                        f"control child died before detection\nlog: {logdir}")
                    self.assertTrue(
                        detected,
                        f"POSITIVE CONTROL FAILED: pgrep -f <marker> "
                        f"never listed live owned pid {control.pid}\n"
                        f"log: {logdir}")
            finally:
                status = kill_group_and_reap(control)
            if owed_reason is None:
                self.assertIsNotNone(
                    status, f"control pid {control.pid} not reaped\n"
                            f"log: {logdir}")
                gone_ok, gone = pgrep_marker(marker)
                self.assertTrue(
                    gone_ok,
                    f"pgrep proved usable by the control, now failing: "
                    f"{gone}\nlog: {logdir}")
                assert isinstance(gone, list)
                self.assertEqual(
                    gone, [],
                    f"control still listed after terminate+reap: {gone}\n"
                    f"log: {logdir}")

        tmp_before = snapshot_tree(tmp)
        home_before = snapshot_tree(home)
        run_argv = [java, "-jar", marker]
        exec_argv = sandboxed_argv(self, logdir, "run-signaled",
                                   run_argv, elsewhere, env)
        child = subprocess.Popen(
            exec_argv, cwd=str(elsewhere), env=env,
            stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL, start_new_session=True)
        try:
            time.sleep(10.0)
            alive = child.poll() is None
            (logdir / "signaled-alive.txt").write_text(
                f"alive-after-10s={alive}\n", encoding="utf-8")
        finally:
            status = kill_group_and_reap(child)
        self.assertIsNotNone(status,
                             f"signaled child not reaped\nlog: {logdir}")
        (logdir / "signaled-reaped.txt").write_text(
            f"reaped-status={status}\n", encoding="utf-8")
        new_tmp = without_jvm_admin(snapshot_tree(tmp) - tmp_before)
        new_home = sorted(snapshot_tree(home) - home_before)
        (logdir / "owned-new.txt").write_text(
            f"tmp: {new_tmp}\nhome: {new_home}\n", encoding="utf-8")
        self.assertEqual(new_tmp, [],
                         f"signaled run left owned-TMPDIR entries: {new_tmp}\n"
                         f"log: {logdir}")
        self.assertEqual(new_home, [],
                         f"signaled run left owned-HOME entries: {new_home}\n"
                         f"log: {logdir}")
        natives = sorted(p for p in snapshot_tree(tmp)
                         if Path(p).name.startswith(NATIVE_DIR_STEM))
        self.assertEqual(natives, [],
                         f"leaked extracted native-asset dirs: {natives}\n"
                         f"log: {logdir}")
        if owed_reason is None:
            sweep_ok, sweep = pgrep_marker(marker)
            self.assertTrue(
                sweep_ok,
                f"pgrep proved usable by the control, now failing: "
                f"{sweep}\nlog: {logdir}")
            assert isinstance(sweep, list)
            (logdir / "process-scan-after.txt").write_text(
                f"marker-matches={len(sweep)}\nmatch-pids={sweep}\n",
                encoding="utf-8")
            self.assertEqual(sweep, [],
                             f"owned processes still listed after reap: "
                             f"{sweep}\nlog: {logdir}")
        else:
            owed = ("OWED: marker leftover-process sweep unexecutable here "
                    f"({owed_reason}); owned-dir inspection + procgroup "
                    "reaping above DID execute.")
            print(f"[java-toolchain] {owed}", flush=True)
            (logdir / "OWED-process-sweep.txt").write_text(
                owed + "\n", encoding="utf-8")

    # -- mandatory Python-absence proof (gated on milestone 1) ----------

    def test_15_python_denial_control_active(self) -> None:
        """GATED (milestone 1) CONTROL: under a deny-default exec profile
        whose allowlist holds ONLY verified non-Python executables, an
        absolute python exec attempt FAILS while the same binary
        succeeds outside it -- proving the denial is active. A
        shim-name (`python3` first on PATH) and a shebang-script
        attempt fail the same way; a permitted exec (`java -version`)
        succeeds, proving exec is not blanket-denied.

        The allowlist is verified per entry (`is_python_executable`
        refuses loudly), so an unknown absolute-path or shebang-driven
        python is denied for the same reason: it is not allowlisted.
        The profile bytes are session-pinned (sha256) for leg 16,
        which reuses them byte-identically instead of rebuilding.
        """
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        if shutil.which("sandbox-exec") != SANDBOX_EXEC:
            skip_loud(self, f"{SANDBOX_EXEC} absent; exec-denial needs "
                            "the sandbox")
        work = fresh_work(self, "jtc-denyctl-")
        tmp = fresh_work(self, "jtc-denyctl-tmp-")
        home = fresh_work(self, "jtc-denyctl-home-")
        pythons = discover_pythons()
        self.assertTrue(pythons,
                        "no python interpreter discovered; refusing to "
                        f"prove denial vacuously\nlog: {logdir}")
        self.assertTrue(all(is_python_executable(p) for p in pythons),
                        "discovery returned a non-python path as a "
                        f"negative probe: {pythons}\nlog: {logdir}")
        shims = session_shim_dir(self, logdir, pythons)
        java, _ = resolve_java(self, cmd, logdir)
        java_abs = str(Path(java).resolve())
        allowlist = required_exec_allowlist(self, logdir, cmd, java_abs)
        profile_path, digest = session_absence_profile(self, allowlist)
        case_profile = logdir / SESSION_PROFILE_NAME
        case_profile.write_bytes(profile_path.read_bytes())
        self.assertEqual(sha256_hex(case_profile.read_bytes()), digest,
                         "case profile copy differs from the session "
                         f"profile\nlog: {logdir}")
        env = clean_env(tmpdir=tmp, homedir=home)
        env["PATH"] = str(shims) + ":/usr/bin:/bin"
        target = pythons[0]
        outside = run_bare(self, logdir, "python-outside",
                           [target, "--version"], work, PROBE_TIMEOUT, env)
        self.assertEqual(outside.returncode, 0,
                         f"reference python {target} fails even "
                         f"unsandboxed (rc={outside.returncode}); the "
                         f"denial control is meaningless\nlog: {logdir}")
        denied_abs = run_bare(
            self, logdir, "python-denied-abs",
            [SANDBOX_EXEC, "-f", str(case_profile), target, "--version"],
            work, PROBE_TIMEOUT, env)
        self.assertNotEqual(
            denied_abs.returncode, 0,
            f"CONTROL FAILED: absolute python exec {target} succeeded "
            f"inside the denial sandbox (rc=0); the denial is NOT "
            f"active\nlog: {logdir}")
        denied_name = run_bare(
            self, logdir, "python-denied-name",
            [SANDBOX_EXEC, "-f", str(case_profile), "python3",
             "--version"], work, PROBE_TIMEOUT, env)
        self.assertNotEqual(
            denied_name.returncode, 0,
            "CONTROL FAILED: shim-name python3 exec succeeded inside "
            f"the denial sandbox (rc=0); the denial is NOT active\n"
            f"log: {logdir}")
        shebang_probe = work / "shebang-probe"
        shebang_probe.write_text(
            f"#!{target}\nprint('SHOULD-NOT-RUN')\n", encoding="utf-8")
        shebang_probe.chmod(0o755)
        denied_shebang = run_bare(
            self, logdir, "python-denied-shebang",
            [SANDBOX_EXEC, "-f", str(case_profile), str(shebang_probe)],
            work, PROBE_TIMEOUT, env)
        self.assertNotEqual(
            denied_shebang.returncode, 0,
            "CONTROL FAILED: shebang-script python exec succeeded "
            f"inside the denial sandbox (rc=0); the denial is NOT "
            f"active\nlog: {logdir}")
        permitted = run_bare(
            self, logdir, "permitted-exec",
            [SANDBOX_EXEC, "-f", str(case_profile), java_abs, "-version"],
            work, PROBE_TIMEOUT, env)
        self.assertEqual(
            permitted.returncode, 0,
            "POSITIVE CONTROL FAILED: allowlisted "
            f"{java_abs} -version failed inside the profile "
            f"(rc={permitted.returncode}); exec looks blanket-denied, "
            f"so the negatives prove nothing\nlog: {logdir}")
        control = (
            f"target={target}\n"
            f"profile={profile_path}\n"
            f"profile-sha256={digest}\n"
            f"allowlist-entries={len(allowlist)}\n"
            f"outside-rc={outside.returncode}\n"
            f"denied-abs-rc={denied_abs.returncode}\n"
            f"denied-name-rc={denied_name.returncode}\n"
            f"denied-shebang-rc={denied_shebang.returncode}\n"
            f"permitted-rc={permitted.returncode}\n"
            "verdict=DENIAL-ACTIVE\n")
        (logdir / "denial-control.txt").write_text(control, encoding="utf-8")
        (log_root() / SESSION_CONTROL_NAME).write_text(control,
                                                       encoding="utf-8")

    def test_16_python_absence_compile(self) -> None:
        """GATED (milestone 1) PYTHON ABSENCE: the installed compile of
        fresh Hello SUCCEEDS under the EXACT session-pinned profile
        bytes leg 15 proved active (sha256-bound, plus a spot
        absolute-python re-proof under those bytes), and the resulting
        jar runs to byte-identical output (exact 11B stdout, empty
        stderr, rc 0).

        Nothing python is allowlisted -- known or unknown, absolute,
        PATH-alias, or shebang-driven -- so no python can execute
        during the compile, whether or not discovery enumerated it.
        """
        cmd = need_java_cmd(self)
        require_milestone1(self)
        logdir = case_log(self)
        if shutil.which("sandbox-exec") != SANDBOX_EXEC:
            skip_loud(self, f"{SANDBOX_EXEC} absent; exec-denial needs "
                            "the sandbox")
        work = fresh_work(self, "jtc-noinputpy-")
        tmp = fresh_work(self, "jtc-noinputpy-tmp-")
        home = fresh_work(self, "jtc-noinputpy-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        # EXACT binding: leg 15's session-pinned profile bytes, not a
        # rebuild. The recorded sha256 is the enforcement identity.
        control_path = log_root() / SESSION_CONTROL_NAME
        self.assertTrue(
            control_path.is_file(),
            "python-denial control (leg 15) has no verdict in this "
            "session; run leg 15 first (ordered gating)")
        record = control_path.read_text(encoding="utf-8")
        self.assertIn("verdict=DENIAL-ACTIVE", record,
                      f"denial control did not prove DENIAL-ACTIVE:\n"
                      f"{record}\nlog: {logdir}")
        recorded = ""
        for line in record.splitlines():
            if line.startswith("profile-sha256="):
                recorded = line.split("=", 1)[1].strip()
        self.assertTrue(recorded,
                        f"control record carries no profile-sha256:\n"
                        f"{record}\nlog: {logdir}")
        session_profile = log_root() / SESSION_PROFILE_NAME
        self.assertTrue(session_profile.is_file(),
                        f"session profile missing: {session_profile}\n"
                        f"log: {logdir}")
        session_bytes = session_profile.read_bytes()
        self.assertEqual(sha256_hex(session_bytes), recorded,
                         "session profile bytes differ from the "
                         f"control-proven sha256 {recorded}\nlog: {logdir}")
        case_profile = logdir / SESSION_PROFILE_NAME
        case_profile.write_bytes(session_bytes)
        (logdir / "profile-binding.txt").write_text(
            f"session-profile={session_profile}\n"
            f"profile-sha256={recorded}\n"
            "binding=EXACT-BYTES\n",
            encoding="utf-8")
        pythons = discover_pythons()
        self.assertTrue(pythons,
                        "no python interpreter discovered; refusing to "
                        f"prove absence vacuously\nlog: {logdir}")
        shims = session_shim_dir(self, logdir, pythons)
        env = clean_env(tmpdir=tmp, homedir=home)
        env["PATH"] = str(shims) + ":/usr/bin:/bin"
        # Spot re-proof under the EXACT bytes before compiling: an
        # absolute python exec still fails here, so the compile below
        # cannot pass on an unenforced profile.
        spot = run_bare(
            self, logdir, "python-denied-spot",
            [SANDBOX_EXEC, "-f", str(case_profile), pythons[0],
             "--version"],
            work, PROBE_TIMEOUT, env)
        self.assertNotEqual(
            spot.returncode, 0,
            f"BINDING FAILED: absolute python exec {pythons[0]} "
            f"succeeded under the session-pinned profile (rc=0)\n"
            f"log: {logdir}")
        cmd_abs = cmd if os.path.isabs(cmd) else shutil.which(cmd)
        self.assertTrue(cmd_abs,
                        f"cannot resolve toolchain {cmd!r} to an absolute "
                        f"path for the allowlisted exec\nlog: {logdir}")
        assert cmd_abs is not None
        cpl = run_bare(
            self, logdir, "compile-no-python",
            [SANDBOX_EXEC, "-f", str(case_profile), cmd_abs, "Main.hs"],
            work, COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-no-python", work / "Main.hs",
                     work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile under python-denial "
                         f"rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(),
                        f"Main.jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "jtc-noinputpy-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        java, _ = resolve_java(self, cmd, logdir)
        run = run_child(self, logdir, "run-no-python-jar",
                        [java, "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0,
                         f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, HELLO_OUT,
                         f"stdout={run.stdout!r} (want byte-identical "
                         f"{HELLO_OUT!r})\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 11)
        self.assertEqual(run.stderr, b"",
                         f"stderr={run.stderr!r}\nlog: {logdir}")
