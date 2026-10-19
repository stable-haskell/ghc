# SPDX-License-Identifier: Apache-2.0
"""Packaged executable-jar E2E: `java -jar` Hello through ghcjvm.rts.JarMain.

Goal 0028 packaging queue 3. The FROZEN integrator-owned contracts under
test (see docs/packaged-hello.md):

- Build: `make jar-hello JAR_OUT=<path>` produces the executable jar.
- Run: `java -jar <jar> [args...]` with NO extra flags, NO classpath, NO -D
  properties, unrelated cwd, clean env.
- Jar layout: `Main-Class: ghcjvm.rts.JarMain`, manifest
  `Enable-Native-Access: ALL-UNNAMED`, `META-INF/ghcjvm/entry.json` (exact
  root Ident, NO ord key, declaring_module, io true),
  `META-INF/ghcjvm/native.json` + `NATIVE/...` assets, license record.
- UX: compiled-Haskell Hello prints EXACTLY 10 bytes `Hello JVM!` on
  stdout, stderr empty, status 0. No alias resource is modeled anywhere
  (the root link row is kind=function).

Runnable-vs-queued split (structural until the integrator lands
`make jar-hello` + the launcher; every queued leg skips loudly and stays
counted):

- NOW (green): `JarContractStructure` (hand-built contract jars via
  fixtures/jarhello/jar_builder.py: layout positive control, all negative
  variants against the REFUSED mirror, license + platform statements) and
  the HARNESS legs of `JarHarnessExec` (javac-built fixture jars proving
  byte-exact argv through `java -jar` and across a re-exec hop, isolation
  outside the checkout, twice-no-orphans mechanics, signal-assertion
  mechanics). HARNESS legs never emulate the launcher or Haskell output.
- QUEUED: `JarRealTarget` (real `make jar-hello` product: hello-exact
  O0/O1, -main-is routing, compiled-Haskell getArgs, uncaught, exit 7,
  SIGTERM, runtime negatives, real isolation/orphans/license). The
  compiled-Haskell getArgs leg additionally documents the integrator-owned
  getProgArgv seam dependency.

Every case asserts independently, owns its jars/tmpdirs, and writes FULL
logs (command, stdout, stderr, returncode, env keys, cwd) to per-case files
under a printed LOG_ROOT; assertion messages embed small outputs whole and
reference the log files otherwise. Owned `java -jar` children only, all
under timeouts, all reaped; only recorded pids/pgids are ever inspected (no
host-wide process scans). A `make -n jar-hello` probe that fails for any
reason OTHER than the missing target fails the real-target legs loudly
instead of skipping them.
"""
from __future__ import annotations

import json
import os
import platform
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "tests" / "e2e" / "fixtures" / "jarhello"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
import jar_builder as jb  # noqa: E402  -- fixtures/jarhello/jar_builder.py
import conformance_lib as cflib  # noqa: E402  -- RX-3 uncaught prog-prefix normalisation

FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "jarhello"
DOCS = ROOT / "docs" / "packaged-hello.md"

JAVA_TIMEOUT = 120
JAVAC_TIMEOUT = 120
# Must match NativeAssets.DIR_STEM ("ghcjvm-native-"): extraction dirs are
# <stem><pid>-<nonce> under the observed java.io.tmpdir.
NATIVE_DIR_STEM = "ghcjvm-native-"
MAKE_PROBE_TIMEOUT = 120
MAKE_TIMEOUT = 600

_LOG_ROOT: Path | None = None
_REAL_JARS: dict[tuple[str, ...], Path] = {}


def log_root() -> Path:
    """Session log root (created lazily; printed once per class)."""
    global _LOG_ROOT
    if _LOG_ROOT is None:
        _LOG_ROOT = Path(tempfile.mkdtemp(prefix="jarhello-e2e-"))
    return _LOG_ROOT


def case_log(test: unittest.TestCase) -> Path:
    """Fresh per-case log dir; its path is printed and asserted with."""
    base = log_root() / f"{type(test).__name__}.{test._testMethodName}"
    path, n = base, 0
    while path.exists():
        n += 1
        path = base.parent / f"{base.name}-{n}"
    path.mkdir(parents=True)
    print(f"[jarhello] case log: {path}")
    return path


def write_run_log(logdir: Path, name: str, *, argv: list[str],
                  returncode: int | None, stdout: bytes, stderr: bytes,
                  cwd: Path | None, env: dict[str, str] | None,
                  extra: dict[str, str] | None = None) -> None:
    """Write the FULL record of one child run (never tail-only)."""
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
    for key, value in (extra or {}).items():
        (logdir / f"{name}.{key}.txt").write_text(value, encoding="utf-8")


def tool(name: str) -> str:
    """Resolve a JDK tool via JAVA_HOME then PATH (loud skip when absent)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file():
            return str(cand)
    found = shutil.which(name)
    if found is None:
        raise unittest.SkipTest(
            f"QUEUED jarhello: {name} not found (no JAVA_HOME, none on PATH)")
    return found


def java_major(java: str) -> int | None:
    """Parse the java major version from `java -version` (stderr line 1)."""
    proc = procgroup.run([java, "-version"], capture_output=True, text=True,
                         timeout=MAKE_PROBE_TIMEOUT)
    text = (proc.stderr or "") + "\n" + (proc.stdout or "")
    match = re.search(r'version "(\d+)(?:\.(\d+))?', text)
    if not match:
        return None
    if match.group(1) == "1" and match.group(2):
        return int(match.group(2))
    return int(match.group(1))


def platform_token() -> str:
    """This host's platform token in the supported-platform vocabulary."""
    sysname, machine = platform.system(), platform.machine()
    bits_64 = sys.maxsize > 2 ** 32
    if sysname == "Darwin" and bits_64 and machine in ("arm64", "x86_64"):
        return "darwin64"
    if sysname == "Linux" and machine == "x86_64":
        return "linux-x86_64"
    if sysname == "Linux" and machine in ("aarch64", "arm64"):
        return "linux-aarch64"
    return f"{sysname}-{machine}"


def require_platform(test: unittest.TestCase) -> tuple[str, str]:
    """Gate execution legs on the supported platform (loud counted skip).

    Structural (pure zip/json) legs never call this; every `java -jar` leg
    does. Returns (java path, platform token).
    """
    java = tool("java")
    major = java_major(java)
    token = platform_token()
    logdir = log_root() / "platform-probes"
    logdir.mkdir(parents=True, exist_ok=True)
    with open(logdir / f"{type(test).__name__}.{test._testMethodName}.txt",
              "w", encoding="utf-8") as fh:
        fh.write(f"java: {java}\nmajor: {major}\ntoken: {token}\n"
                 f"supported_jdk: {jb.SUPPORTED_JDK_MAJOR}\n"
                 f"supported_platforms: {list(jb.SUPPORTED_PLATFORMS)}\n")
    if major != jb.SUPPORTED_JDK_MAJOR:
        test.skipTest(
            f"UNSUPPORTED PLATFORM (asserted, counted): JDK major {major} "
            f"!= supported {jb.SUPPORTED_JDK_MAJOR} "
            f"(docs/packaged-hello.md).")
    if token not in jb.SUPPORTED_PLATFORMS:
        test.skipTest(
            f"UNSUPPORTED PLATFORM (asserted, counted): {token} not in "
            f"{list(jb.SUPPORTED_PLATFORMS)} (docs/packaged-hello.md).")
    return java, token


# Names/prefixes that must NEVER reach a packaged child: no project, Nix,
# tmp-build, classpath, JVM-flag-injecting, or loader-path bindings.
STRIP_EXACT = frozenset({
    "BUILD_ROOT", "IN_NIX_SHELL", "NIX_PATH",
    "JAVA_TOOL_OPTIONS", "_JAVA_OPTIONS", "JDK_JAVA_OPTIONS",
    "CLASSPATH",
    "LD_LIBRARY_PATH", "LD_PRELOAD",
    "DYLD_LIBRARY_PATH", "DYLD_INSERT_LIBRARIES",
    "PWD", "OLDPWD",
})
STRIP_PREFIXES = ("NIX_", "__NIX", "GHC_", "CABAL_", "GHC_JVM", "JAVA_TOOL_",
                  "LD_", "DYLD_")


def show_settings(java: str, *, env: dict[str, str] | None = None,
                  cwd: str | None = None) -> dict[str, str]:
    """Ask the selected JDK for its `-XshowSettings:properties` map."""
    proc = procgroup.run([java, "-XshowSettings:properties", "-version"],
                         capture_output=True, text=True,
                         timeout=MAKE_PROBE_TIMEOUT, cwd=cwd, env=env)
    props: dict[str, str] = {}
    for line in ((proc.stderr or "") + "\n" + (proc.stdout or "")).splitlines():
        match = re.match(r"\s*([A-Za-z0-9._-]+)\s*=\s*(.+?)\s*$", line)
        if match:
            props[match.group(1)] = match.group(2)
    return props


_JDK_HOMES: dict[str, str] = {}


def jdk_home_of(java: str) -> str | None:
    """The selected JDK's home, observed from the binary itself (cached).

    Runs `<java> -XshowSettings:properties -version` and reads `java.home`;
    never trusts the inherited JAVA_HOME. None when the JDK cannot say.
    """
    if java not in _JDK_HOMES:
        try:
            home = show_settings(java).get("java.home")
        except Exception:
            home = None
        if home:
            _JDK_HOMES[java] = home
    return _JDK_HOMES.get(java)


def sanitized_env(test: unittest.TestCase, logdir: Path, *,
                  tmpdir: Path, java: str | None = None,
                  extra: dict[str, str] | None = None,
                  canaries: dict[str, str] | None = None) -> dict[str, str]:
    """Build the packaged child's MINIMAL environment (nothing inherited).

    The child gets exactly: PATH (the selected JDK's bin + /usr/bin:/bin),
    LC_ALL=C.UTF-8, JAVA_HOME (the explicitly selected JDK, observed via
    -XshowSettings, never inherited), TMPDIR pinned to the test-owned
    *tmpdir*, and HOME pinned to an owned `home/` dir under *tmpdir*
    (the pinned JDK 25 segfaults when HOME is unset, so the pin is
    load-bearing; user.home writes land inside the leak-snapshot
    roots). LC_ALL is C.UTF-8 rather than the jvm_sandbox precedent C
    because the JVM's stdout.encoding follows the locale: under C the
    child mangles non-ASCII argv/stdout bytes to `?`, breaking the
    UTF-8-exact argv contract. Test *canaries*
    (injected lookalikes) are added then stripped; allowlisted *extra*
    additions apply after the strip; TMPDIR is pinned last so nothing can
    hijack the owned temp root; and the case ASSERTS no stripped name
    survived. TMPDIR pinning is neutral (a fresh test-owned dir, never a
    project/Nix/build path) and makes java.io.tmpdir a precise
    leak-detection root (verified, not assumed, by the twice-no-orphans
    legs). Pass java=None only for non-JVM children (the POSIX self-check).
    """
    jdk_home = jdk_home_of(java) if java else None
    if java and not jdk_home:
        test.fail(f"cannot determine java.home for the selected JDK "
                  f"(ran `{java} -XshowSettings:properties -version`): "
                  f"refusing to run the child on an unknown JDK\n"
                  f"log: {logdir}")
        raise AssertionError("unreachable")
    env = {
        "PATH": f"{jdk_home}/bin:/usr/bin:/bin" if jdk_home else "/usr/bin:/bin",
        "LC_ALL": "C.UTF-8",
    }
    if jdk_home:
        env["JAVA_HOME"] = jdk_home
    env.update(canaries or {})
    stripped = [k for k in env
                if k in STRIP_EXACT or k.startswith(STRIP_PREFIXES)]
    for key in stripped:
        del env[key]
    env.update(extra or {})
    env["TMPDIR"] = str(tmpdir)
    owned_home = tmpdir / "home"
    owned_home.mkdir(parents=True, exist_ok=True)
    env["HOME"] = str(owned_home)
    leaked = [k for k in env
              if k in STRIP_EXACT or k.startswith(STRIP_PREFIXES)]
    (logdir / "env-sanitized.txt").write_text(
        f"java: {java}\njava.home: {jdk_home}\n"
        f"stripped {len(stripped)}: {sorted(stripped)}\n"
        f"child keys ({len(env)}): {sorted(env)}\n"
        f"child PATH: {env['PATH']}\n"
        f"child TMPDIR: {env['TMPDIR']}\n"
        f"child HOME: {env['HOME']}\n", encoding="utf-8")
    test.assertEqual(
        leaked, [],
        f"sanitized child env still carries stripped bindings: {leaked}\n"
        f"log: {logdir}")
    return env


# stderr lines matching these are stack-trace noise, not a refusal verdict.
TRACE_RES = (
    re.compile(r"^\s*at\s+[\w.$/]+\("),
    re.compile(r"^Exception in thread "),
    re.compile(r"^Caused by:"),
    re.compile(r"^\s*\.\.\. \d+ more\s*$"),
    re.compile(r"^\s*at 0x[0-9a-f]+", re.IGNORECASE),
)


def non_trace_lines(stderr: bytes) -> list[str]:
    """Decode stderr lossily and return lines that are not trace noise."""
    lines = stderr.decode("utf-8", errors="replace").splitlines()
    return [ln for ln in lines
            if ln.strip() and not any(rx.match(ln) for rx in TRACE_RES)]


def assert_loud_refusal(test: unittest.TestCase, stderr: bytes,
                        must_mention: tuple[str, ...], logdir: Path,
                        what: str,
                        require_all: tuple[str, ...] = ()) -> None:
    """A refusal is loud: non-empty, names the area, not trace-only.

    *must_mention* names the area (ANY match passes); *require_all* names
    the SPECIFIC offending key/reason and EVERY token must appear, so a
    generic area-only verdict cannot pass for the wrong corruption.
    """
    test.assertNotEqual(
        stderr, b"",
        f"{what}: refusal stderr is empty (silent verdict)\nlog: {logdir}")
    lowered = stderr.decode("utf-8", errors="replace").lower()
    test.assertTrue(
        any(tok.lower() in lowered for tok in must_mention),
        f"{what}: stderr names none of {list(must_mention)}:\n"
        f"{stderr!r}\nlog: {logdir}")
    for token in require_all:
        test.assertIn(
            token.lower(), lowered,
            f"{what}: stderr does not name the specific offending "
            f"key/reason {token!r}:\n{stderr!r}\nlog: {logdir}")
    test.assertNotEqual(
        non_trace_lines(stderr), [],
        f"{what}: stderr is stack-trace-only, no refusal line:\n"
        f"{stderr!r}\nlog: {logdir}")


def assert_tophandler_report(test: unittest.TestCase, stderr: bytes,
                             logdir: Path, what: str) -> str:
    """Strict TopHandler signature, verified against the pinned native oracle.

    The report is exactly one `TopHandler.report` record (ghcjvm.rts),
    byte-compatible with native GHC after RX-3 prog-prefix normalisation
    (verified: pinned oracle 9.14 over the unchanged fixture file):
    `<prog>: Uncaught exception <type>:` line, blank line, the
    payload message, blank line, `HasCallStack backtrace:` plus one or
    more two-space frames, and the trailing blank line. An unrelated
    Java crash (`Exception in thread ...`, exit 1) never has this
    shape. Returns the observed prog name (launcher-owned; normalised
    away by RX-3 `conformance_lib` before any pin comparison).
    """
    match = re.fullmatch(
        rb"(?P<prog>[^\x00:\n]+): Uncaught exception (?P<etype>[^\n]+):\n"
        rb"\n(?P<message>.+?)\n\nHasCallStack backtrace:\n"
        rb"(?P<frames>(?:  [^\n]*\n)+)\n",
        stderr, flags=re.DOTALL)
    test.assertIsNotNone(
        match,
        f"{what}: stderr is not a TopHandler report (an unrelated Java "
        f"crash or a silent verdict falsely passes a contains-check):\n"
        f"{stderr!r}\nlog: {logdir}")
    assert match is not None
    test.assertIn(
        b"jar-uncaught-boom", match.group("message"),
        f"{what}: TopHandler report lost the payload message:\n"
        f"{stderr!r}\nlog: {logdir}")
    test.assertRegex(
        match.group("frames").decode("utf-8", errors="replace"),
        r"error, called at \S+:15:8 in main:Main",
        f"{what}: TopHandler report lost the backtrace call site:\n"
        f"{stderr!r}\nlog: {logdir}")
    for marker in (b"Exception in thread", b"Caused by:"):
        test.assertNotIn(
            marker, stderr,
            f"{what}: TopHandler report carries a Java-crash marker "
            f"{marker!r}:\n{stderr!r}\nlog: {logdir}")
    test.assertNotEqual(
        non_trace_lines(stderr), [],
        f"{what}: stderr is stack-trace-only, no report line:\n"
        f"{stderr!r}\nlog: {logdir}")
    prog = match.group("prog").decode("utf-8", errors="replace")
    (logdir / "uncaught-prog.txt").write_text(
        f"observed prog: {prog!r}\n"
        f"normalised: {cflib.normalize_uncaught_stderr(stderr)!r}\n",
        encoding="utf-8")
    return prog


def run_jar(test: unittest.TestCase, logdir: Path, name: str, java: str,
            jar: Path, args: list[str], *, cwd: Path,
            env: dict[str, str],
            timeout: int = JAVA_TIMEOUT) -> subprocess.CompletedProcess:
    """Run exactly `java -jar <jar> [args...]` (no flags) and log it fully."""
    argv = [java, "-jar", str(jar), *args]
    proc = procgroup.run(argv, capture_output=True, text=False, timeout=timeout,
                         cwd=str(cwd), env=env)
    write_run_log(logdir, name, argv=argv, returncode=proc.returncode,
                  stdout=proc.stdout, stderr=proc.stderr, cwd=cwd, env=env)
    return proc


class OwnedChild:
    """A reaped owned child: pid + waitpid-caliber outcome (returncode<0
    on signal death, never 128+sig synthesis)."""

    def __init__(self, *, pid: int, returncode: int, stdout: bytes,
                 stderr: bytes):
        self.pid = pid
        self.returncode = returncode
        self.stdout = stdout
        self.stderr = stderr


def popen_jar(test: unittest.TestCase, logdir: Path, name: str, argv: list[str],
              *, cwd: Path, env: dict[str, str],
              timeout: int = JAVA_TIMEOUT) -> OwnedChild:
    """Spawn one owned child, record its pid, reap it, log it fully.

    Used where the pid or signal-death returncode is itself asserted
    (signal + twice-no-orphans legs). On timeout the whole process group is
    killed and the case fails loudly; only the recorded pid is inspected.
    """
    proc = subprocess.Popen(argv, cwd=str(cwd), env=env,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                            start_new_session=True)
    try:
        stdout, stderr = proc.communicate(timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        stdout, stderr = proc.communicate(timeout=procgroup.CLEANUP_TIMEOUT)
        write_run_log(logdir, name, argv=argv, returncode=proc.returncode,
                      stdout=stdout or b"", stderr=stderr or b"", cwd=cwd,
                      env=env, extra={"timeout": f"TIMEOUT after {timeout}s; "
                                                "group SIGKILLed"})
        test.fail(f"{name}: owned child pid {proc.pid} timed out after "
                  f"{timeout}s (group SIGKILLed)\nlog: {logdir}")
        raise AssertionError("unreachable")
    assert proc.returncode is not None  # communicate() reaped the child
    write_run_log(logdir, name, argv=argv, returncode=proc.returncode,
                  stdout=stdout, stderr=stderr, cwd=cwd, env=env,
                  extra={"pid": str(proc.pid)})
    return OwnedChild(pid=proc.pid, returncode=proc.returncode,
                      stdout=stdout, stderr=stderr)


def assert_reaped(test: unittest.TestCase, child: OwnedChild,
                  logdir: Path, what: str) -> None:
    """The recorded pid exited, is not alive, and left no group behind.

    Beyond the direct (already reaped) pid, the owned PROCESS GROUP must
    be empty: the child started as a group leader (`start_new_session`,
    so pgid == pid) and a launcher re-exec chain that forks must reap or
    forward its descendants. One targeted `killpg(pgid, 0)` on the
    recorded pgid -- not a host-wide scan -- proves no owned descendant
    survives. (A double-fork+setsid escapee would leave the group and is
    out of reach of any pid-scoped check; the leak-diff legs bound what
    such an escapee could leave behind.)
    """
    test.assertIsNotNone(
        child.returncode, f"{what}: pid {child.pid} has no exit status "
        f"(not reaped)\nlog: {logdir}")
    try:
        os.kill(child.pid, 0)
    except ProcessLookupError:
        pass
    except PermissionError:
        test.fail(f"{what}: pid {child.pid} unexpectedly alive but "
                  f"unsignalable\nlog: {logdir}")
    else:
        test.fail(f"{what}: pid {child.pid} still alive after reap "
                  f"(orphan leaked)\nlog: {logdir}")
    if hasattr(os, "killpg"):
        try:
            os.killpg(child.pid, 0)
        except ProcessLookupError:
            return
        except PermissionError:
            test.fail(f"{what}: process group {child.pid} has an "
                      f"unsignalable survivor\nlog: {logdir}")
        test.fail(f"{what}: process group {child.pid} still has a live "
                  f"member after the direct child exited (owned "
                  f"descendant leaked)\nlog: {logdir}")


def snapshot_files(root: Path) -> set[str]:
    """Relative file/dir names under *root* (for leak diffs)."""
    found: set[str] = set()
    if not root.is_dir():
        return found
    for dirpath, dirnames, filenames in os.walk(root):
        here = Path(dirpath)
        for name in (*dirnames, *filenames):
            found.add(str((here / name).relative_to(root)))
    return found


def snapshot_top_level(root: Path) -> set[str]:
    """Top-level entry names under *root* (one level, no recursion).

    Used for the OBSERVED jvm-tmpdir forensic diff: on macOS that root is
    the shared per-user temp dir, whose full recursive walk is far too
    big and too churny for a verdict. A launcher extracting there still
    shows up as a new top-level entry. (When the observed root coincides
    with an owned root, that root's recursive snapshot covers depth.)
    """
    if not root.is_dir():
        return set()
    with os.scandir(root) as entries:
        return {entry.name for entry in entries}


def observe_jvm_tmpdir(test: unittest.TestCase, logdir: Path, java: str, *,
                       env: dict[str, str], cwd: Path,
                       child_tmp: Path) -> Path:
    """Observe the actual JVM temp root under the child env.

    Runs `-XshowSettings:properties` with exactly the child's env/cwd and
    reads `java.io.tmpdir` -- the real native-asset extraction root, never
    assumed. The twice-no-orphans legs diff this root forensically and
    hard-verify the owned roots (child TMPDIR, run cwd, jar dir). Fails
    loudly only when the JVM cannot say where it extracts at all. NOTE:
    on macOS the pinned JDK 25 IGNORES $TMPDIR for java.io.tmpdir
    (per-user system temp dir instead), so an observed != owned escape is
    EXPECTED there -- it is logged, not a failure (see open dependency 4
    in docs/packaged-hello.md).
    """
    try:
        observed = show_settings(
            java, env=env, cwd=str(cwd)).get("java.io.tmpdir")
    except Exception as exc:
        observed = None
        detail = repr(exc)
    else:
        detail = ""
    (logdir / "jvm-tmpdir.txt").write_text(
        f"observed java.io.tmpdir: {observed}\n"
        f"owned child TMPDIR: {child_tmp}\n"
        f"{detail}\n", encoding="utf-8")
    if not observed:
        test.fail(f"the JVM would not say where it extracts "
                  f"(java.io.tmpdir unobserved{(': ' + detail) if detail else ''}); "
                  f"cannot establish the extraction root\nlog: {logdir}")
        raise AssertionError("unreachable")
    assert observed is not None
    return Path(observed)


def make_probe() -> tuple[str, str]:
    """Cheap read-only probe: does `make jar-hello` exist? (No build.)

    Returns (state, detail) with state "ready" (dry-run clean), "missing"
    (no such target -- the QUEUED skip), or "broken" (the probe ran and
    failed for any OTHER reason: broken recipe, missing prerequisite,
    unreadable makefile -- the real-target legs must FAIL, never
    green-skip, once the target exists). A probe that cannot run at all
    (no make binary, timeout) is environmental and reports "missing".
    """
    probe_out = log_root() / "make-probe.txt"
    try:
        proc = procgroup.run(
            ["make", "--no-print-directory", "-n", "jar-hello",
             "JAR_OUT=/tmp/jarhello-probe.jar"],
            capture_output=True, text=True, timeout=MAKE_PROBE_TIMEOUT,
            cwd=str(ROOT))
    except (OSError, subprocess.TimeoutExpired) as exc:
        probe_out.write_text(f"probe error: {exc!r}\n", encoding="utf-8")
        return "missing", f"make probe error (environmental): {exc!r}"
    probe_out.write_text(
        f"returncode: {proc.returncode}\n--- stdout ---\n{proc.stdout}"
        f"\n--- stderr ---\n{proc.stderr}\n", encoding="utf-8")
    if proc.returncode == 0:
        return "ready", (proc.stdout or "").strip()
    combined = ((proc.stderr or "") + "\n" + (proc.stdout or ""))
    # GNU make: "No rule to make target 'jar-hello'. Stop." means the
    # target has not landed. Any "needed by" qualifier (a PREREQUISITE
    # has no rule) or any other failure is a broken build, not a
    # missing target.
    if "needed by" not in combined.lower() and re.search(
            r"no rule to make target [`'\"]jar-hello['\"]?",
            combined, re.IGNORECASE):
        return "missing", combined.strip()
    return "broken", combined.strip()


def require_real_target(test: unittest.TestCase) -> None:
    """Gate real-target legs on the integrator-owned `make jar-hello`."""
    state, detail = make_probe()
    if state == "ready":
        return
    if state == "broken":
        test.fail(
            "BROKEN jarhello real-target gate: `make jar-hello` exists "
            "but `make -n jar-hello JAR_OUT=...` FAILED (broken recipe, "
            "missing prerequisite, or unreadable makefile). Failing, "
            "not skipping: a broken target must not green-skip product "
            f"acceptance.\nprobe: {detail[:2000]}\n"
            f"full probe: {log_root() / 'make-probe.txt'}\n"
            f"log: {log_root()}")
        raise AssertionError("unreachable")
    test.skipTest(
        "QUEUED jarhello real-target leg: integrator-owned "
        "`make jar-hello JAR_OUT=<path>` is not yet available "
        f"(probe: {detail[:300]}). Hand-built contract + HARNESS legs "
        "carry the coverage meanwhile.")


def build_real_jar(test: unittest.TestCase, logdir: Path, name: str,
                   extra_vars: tuple[str, ...] = ()) -> Path:
    """Build (cached per var-set) the real product and assert it is a jar."""
    key = tuple(sorted(extra_vars))
    if key not in _REAL_JARS:
        out = log_root() / "real-jars" / ("-".join(key) or "default")
        # Append, never with_suffix: MAIN_IS=Other.start contains a
        # dot, so with_suffix would swallow the distinguishing tail
        # (OPT=O0 vs O1) and collide both variants on one jar.
        out = out.parent / (out.name + ".jar")
        out.parent.mkdir(parents=True, exist_ok=True)
        argv = ["make", "--no-print-directory", "jar-hello",
                f"JAR_OUT={out}", *extra_vars]
        proc = procgroup.run(argv, capture_output=True, text=False,
                             timeout=MAKE_TIMEOUT, cwd=str(ROOT))
        write_run_log(logdir, f"{name}.make", argv=argv,
                      returncode=proc.returncode, stdout=proc.stdout,
                      stderr=proc.stderr, cwd=ROOT, env=None)
        test.assertEqual(
            proc.returncode, 0,
            f"{name}: `{' '.join(argv)}` failed\nlog: {logdir}")
        test.assertTrue(
            out.is_file(),
            f"{name}: make reported success but {out} is missing\n"
            f"log: {logdir}")
        try:
            with zipfile.ZipFile(out) as zf:
                names = zf.namelist()
        except zipfile.BadZipFile as exc:
            test.fail(f"{name}: built product is not a zip: {exc}\n"
                      f"log: {logdir}")
            raise AssertionError("unreachable")
        (logdir / f"{name}.jar-contents.txt").write_text(
            "\n".join(sorted(names)) + "\n", encoding="utf-8")
        _REAL_JARS[key] = out
    return _REAL_JARS[key]


# argv vectors shared by the HARNESS echo legs and (at integration) the
# compiled-Haskell getArgs leg. Expected stdout is always
# `"".join(a + "\n" for a in vec)`, UTF-8.
ARGV_VECTORS: dict[str, list[str]] = {
    "empty": [],
    "simple": ["hello"],
    "spaces": ["a b", "  lead", "trail  "],
    "quotes": ['a"b', "a'b", '"quoted"', "'sq'"],
    "unicode": ["héllo", "🌍🌏🌎", "tab\there"],
    "flags-like": ["--help", "-n", "--", "-Dfoo=bar"],
    "empty-string": [""],
    "newline-in-arg": ["a\nb"],
    "many": [f"arg-{i:03d}" for i in range(50)],
}


def echo_expected(vec: list[str]) -> bytes:
    return ("".join(a + "\n" for a in vec)).encode("utf-8")


def log_structure_case(logdir: Path, jar: Path, errors: list[str],
                       note: str = "") -> None:
    """File the full structural record (jar bytes + verdicts)."""
    shutil.copyfile(jar, logdir / "case.jar")
    (logdir / "validation.txt").write_text(
        f"{note}errors ({len(errors)}):\n"
        + "".join(f"- {e}\n" for e in errors), encoding="utf-8")


class JarContractStructure(unittest.TestCase):
    """Hand-built contract jars: layout + REFUSED mirror (runs anywhere).

    No `java` needed: pure zip/json conformance against the FROZEN layout
    contracts. Green before the integrator lands the launcher; the real
    product plugs into JarRealTarget unchanged.
    """

    @classmethod
    def setUpClass(cls) -> None:
        print(f"[jarhello] LOG_ROOT: {log_root()}")

    def test_valid_contract_jar_layout(self) -> None:
        """Positive control: a valid hand-built jar validates clean."""
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-valid-"))
        jar = jb.build_contract_jar(tmp / "hello.jar")
        errors = jb.validate_jar_layout(jar)
        log_structure_case(logdir, jar, errors, "valid hello jar; ")
        self.assertEqual(errors, [], f"log: {logdir}")
        with zipfile.ZipFile(jar) as zf:
            manifest = zf.read(jb.MANIFEST_PATH).decode("utf-8")
            entry = json.loads(zf.read(jb.ENTRY_PATH).decode("utf-8"))
            native = json.loads(zf.read(jb.NATIVE_PATH).decode("utf-8"))
            names = zf.namelist()
        self.assertIn("Main-Class: ghcjvm.rts.JarMain", manifest,
                      f"log: {logdir}")
        self.assertIn("Enable-Native-Access: ALL-UNNAMED", manifest,
                      f"log: {logdir}")
        self.assertEqual(entry, jb.entry_doc(), f"log: {logdir}")
        self.assertNotIn("ord", entry["entry"], f"log: {logdir}")
        self.assertNotIn("target", entry, f"log: {logdir}")
        self.assertEqual(entry["io"], True, f"log: {logdir}")
        self.assertEqual(entry["entry"], jb.DEFAULT_ENTRY, f"log: {logdir}")
        self.assertEqual(entry["declaring_module"], "Main", f"log: {logdir}")
        with zipfile.ZipFile(jar) as zf:
            raw_entry = zf.read(jb.ENTRY_PATH)
            raw_native = zf.read(jb.NATIVE_PATH)
        for blob, what in ((raw_entry, "entry.json"),
                            (raw_native, "native.json")):
            self.assertTrue(
                blob.endswith(b"\n") and b'": "' not in blob
                and b'", "' not in blob,
                f"{what} must be canonical compact JSON + LF, got "
                f"{blob!r}\nlog: {logdir}")
        self.assertEqual(native["schema"], jb.NATIVE_SCHEMA, f"log: {logdir}")
        for asset in native["assets"]:
            self.assertIn(asset["path"], names, f"log: {logdir}")
        lic = [n for n in names if n.startswith(jb.LICENSE_DIR)]
        self.assertNotEqual(lic, [], f"log: {logdir}")
        with zipfile.ZipFile(jar) as zf:
            record = zf.read(lic[0]).decode("utf-8")
        self.assertIn("Apache-2.0", record, f"log: {logdir}")
        self.assertEqual(jb.HELLO_BYTES, b"Hello JVM!", f"log: {logdir}")
        self.assertEqual(len(jb.HELLO_BYTES), 10, f"log: {logdir}")

    def test_main_is_entry_shape(self) -> None:
        """-main-is changes declaring_module ONLY; the root stays :Main.main."""
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-mainis-"))
        self.assertEqual(
            jb.OTHER_START_ENTRY, jb.DEFAULT_ENTRY,
            f"the -main-is root Ident must be the exact :Main.main root "
            f"(the root NEVER moves)\nlog: {logdir}")
        jar = jb.build_contract_jar(
            tmp / "other.jar", entry=dict(jb.OTHER_START_ENTRY),
            declaring_module=jb.OTHER_START_DECLARING_MODULE)
        errors = jb.validate_jar_layout(jar)
        log_structure_case(logdir, jar, errors, "-main-is shape; ")
        self.assertEqual(errors, [], f"log: {logdir}")
        with zipfile.ZipFile(jar) as zf:
            entry = json.loads(zf.read(jb.ENTRY_PATH).decode("utf-8"))
        self.assertEqual(entry["entry"], jb.DEFAULT_ENTRY, f"log: {logdir}")
        self.assertEqual(entry["entry"]["module"], ":Main", f"log: {logdir}")
        self.assertEqual(entry["entry"]["name"], "main", f"log: {logdir}")
        self.assertEqual(entry["declaring_module"], "Other", f"log: {logdir}")
        self.assertEqual(jb.OTHER_START_BYTES, b"Other start!",
                         f"log: {logdir}")
        self.assertEqual(len(jb.OTHER_START_BYTES), 12, f"log: {logdir}")
        self.assertNotEqual(jb.OTHER_START_BYTES, jb.HELLO_BYTES,
                             f"log: {logdir}")

    def _negative_case(self, logdir: Path, jar: Path, name: str,
                       must_name: tuple[str, ...]) -> None:
        errors = jb.validate_jar_layout(jar)
        log_structure_case(logdir, jar, errors, f"{name}; ")
        self.assertNotEqual(errors, [],
                             f"{name}: corrupt jar VALIDATED clean\n"
                             f"log: {logdir}")
        for err in errors:
            self.assertTrue(
                err.startswith("REFUSED"), f"{name}: non-REFUSED verdict "
                f"(stack-trace-only style): {err!r}\nlog: {logdir}")
        joined = "\n".join(errors).lower()
        for tok in must_name:
            self.assertIn(tok.lower(), joined,
                          f"{name}: verdict does not name the specific "
                          f"offending key/reason {tok!r}:\n{errors!r}\n"
                          f"log: {logdir}")

    def _entry_raw_jar(self, tmp: Path, name: str, doc: dict) -> Path:
        return jb.build_contract_jar(tmp / f"{name}.jar",
                                     entry_raw=jb.canonical_json(doc))

    def test_negative_entry_bad_schema(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        doc = jb.entry_doc()
        doc["schema"] = 999
        jar = self._entry_raw_jar(tmp, "bad-schema", doc)
        self._negative_case(logdir, jar, "bad-schema", ("schema", "999"))

    def test_negative_entry_unknown_key(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        doc = jb.entry_doc()
        doc["zzz_unknown"] = 1
        jar = self._entry_raw_jar(tmp, "unknown-key", doc)
        self._negative_case(logdir, jar, "unknown-key", ("zzz_unknown",))

    def test_negative_entry_missing_key(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        doc = jb.entry_doc()
        del doc["io"]
        jar = self._entry_raw_jar(tmp, "missing-key", doc)
        self._negative_case(logdir, jar, "missing-key", ("io",))

    def test_negative_entry_ord_present(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        doc = jb.entry_doc()
        doc["entry"]["ord"] = 0
        jar = self._entry_raw_jar(tmp, "ord-present", doc)
        self._negative_case(logdir, jar, "ord-present", ("ord",))

    def test_negative_missing_entry_json(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        jar = jb.build_contract_jar(tmp / "missing-entry.jar",
                                    omit=(jb.ENTRY_PATH,))
        self._negative_case(logdir, jar, "missing-entry",
                            ("entry.json",))

    def test_negative_native_sha_mismatch(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        assets = [("NATIVE/darwin64/libjarhello-test.dylib",
                   b"fake-dylib-bytes")]
        blob = jb.native_json_bytes(assets)
        tampered, desc = jb.flip_native_sha(blob)
        (logdir / "tamper.txt").write_text(desc + "\n", encoding="utf-8")
        jar = jb.build_contract_jar(tmp / "bad-sha.jar",
                                    native_assets=assets,
                                    native_raw=tampered)
        self._negative_case(logdir, jar, "native-sha",
                            ("sha256", "mismatch"))

    def test_negative_native_asset_missing(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        missing = "NATIVE/darwin64/libjarhello-test.dylib"
        jar = jb.build_contract_jar(tmp / "missing-asset.jar", omit=(missing,))
        self._negative_case(logdir, jar, "native-asset-missing",
                            (missing, "missing"))

    def test_negative_truncated_jar(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        whole = jb.build_contract_jar(tmp / "whole.jar")
        jar = jb.truncate_jar(whole, tmp / "truncated.jar")
        self._negative_case(logdir, jar, "truncated", ("zip",))

    def test_negative_manifest_missing_native_access(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        jar = jb.build_contract_jar(tmp / "no-ena.jar", native_access=None)
        self._negative_case(logdir, jar, "manifest-no-ena",
                            ("Enable-Native-Access",))

    def test_negative_manifest_wrong_main_class(self) -> None:
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-neg-"))
        jar = jb.build_contract_jar(tmp / "bad-main.jar",
                                    main_class="jarhello.EchoArgs")
        self._negative_case(logdir, jar, "manifest-main",
                            ("Main-Class",))

    def test_license_record_present(self) -> None:
        """The jar carries a non-empty dependency license record."""
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-lic-"))
        jar = jb.build_contract_jar(tmp / "lic.jar")
        with zipfile.ZipFile(jar) as zf:
            names = [n for n in zf.namelist()
                     if n.startswith(jb.LICENSE_DIR)]
            self.assertNotEqual(names, [],
                                f"no {jb.LICENSE_DIR} record\nlog: {logdir}")
            record = zf.read(names[0]).decode("utf-8")
        (logdir / "license-record.txt").write_text(record, encoding="utf-8")
        self.assertTrue(record.strip(), f"empty license record\nlog: {logdir}")
        self.assertIn("Apache-2.0", record, f"log: {logdir}")

    def test_supported_platform_statement(self) -> None:
        """Docs + fixture constants carry the SAME supported statement."""
        logdir = case_log(self)
        self.assertTrue(DOCS.is_file(), f"missing {DOCS}\nlog: {logdir}")
        text = DOCS.read_text(encoding="utf-8")
        (logdir / "docs-excerpt.txt").write_text(
            text[:4000], encoding="utf-8")
        self.assertIn("JDK 25", text, f"log: {logdir}")
        for token in ("darwin64", "linux-x86_64", "linux-aarch64"):
            self.assertIn(token, text, f"log: {logdir}")
        self.assertEqual(jb.SUPPORTED_JDK_MAJOR, 25, f"log: {logdir}")
        self.assertEqual(tuple(jb.SUPPORTED_PLATFORMS),
                         ("darwin64", "linux-x86_64", "linux-aarch64"),
                         f"log: {logdir}")


class JarHarnessExec(unittest.TestCase):
    """HARNESS-level `java -jar` legs (green now; fixture Main-Class only).

    These prove the driver's spawn path and the argv/isolation/orphan
    mechanics through hand-built fixture jars. They deliberately do NOT
    emulate `ghcjvm.rts.JarMain`, its re-exec chain, or Haskell output;
    every such behavior stays a QUEUED JarRealTarget leg.
    """

    @classmethod
    def setUpClass(cls) -> None:
        print(f"[jarhello] LOG_ROOT: {log_root()}")

    def _harness_run(self, logdir: Path, build, jar_name: str,
                     vectors: dict[str, list[str]]) -> None:
        java, token = require_platform(self)
        try:
            javac = tool("javac")
        except unittest.SkipTest:
            self.skipTest("QUEUED jarhello HARNESS leg: javac unavailable; "
                          "cannot build the fixture jar.")
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-harness-"))
        cwd = tmp / "unrelated-cwd"
        child_tmp = tmp / "child-tmp"
        cwd.mkdir()
        child_tmp.mkdir()
        try:
            jar = build(tmp / jar_name, tmp, timeout=JAVAC_TIMEOUT)
        except RuntimeError as exc:
            self.skipTest(f"QUEUED jarhello HARNESS leg: {exc}")
        env = sanitized_env(self, logdir, tmpdir=child_tmp, java=java)
        (logdir / "platform.txt").write_text(
            f"java: {java}\ntoken: {token}\njavac: {javac}\njar: {jar}\n",
            encoding="utf-8")
        for vec_name, vec in vectors.items():
            with self.subTest(vector=vec_name):
                proc = run_jar(self, logdir, f"echo-{vec_name}", java, jar,
                               vec, cwd=cwd, env=env)
                want = echo_expected(vec)
                self.assertEqual(
                    proc.returncode, 0,
                    f"HARNESS {vec_name}: status {proc.returncode}, "
                    f"stderr={proc.stderr!r}\nlog: {logdir}")
                self.assertEqual(
                    proc.stdout, want,
                    f"HARNESS {vec_name}: stdout mismatch\n"
                    f"want: {want!r}\ngot:  {proc.stdout!r}\nlog: {logdir}")
                self.assertEqual(
                    proc.stderr, b"",
                    f"HARNESS {vec_name}: stderr not empty: "
                    f"{proc.stderr!r}\nlog: {logdir}")

    def test_argv_harness_direct(self) -> None:
        """HARNESS: byte-exact argv through `java -jar` (direct)."""
        self._harness_run(case_log(self), jb.build_harness_echo_jar,
                           "echo.jar", ARGV_VECTORS)

    def test_argv_harness_reexec(self) -> None:
        """HARNESS: byte-exact argv across one self re-exec hop."""
        self._harness_run(case_log(self), jb.build_harness_reexec_jar,
                           "reexec.jar", ARGV_VECTORS)

    def test_isolation_harness_outside_checkout(self) -> None:
        """HARNESS: jar copied outside the checkout runs from a fresh cwd."""
        logdir = case_log(self)
        java, token = require_platform(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-isol-"))
        try:
            staged = jb.build_harness_echo_jar(tmp / "staged" / "echo.jar",
                                               tmp, timeout=JAVAC_TIMEOUT)
        except RuntimeError as exc:
            self.skipTest(f"QUEUED jarhello HARNESS leg: {exc}")
        outside = tmp / "outside-checkout"
        cwd = tmp / "unrelated-cwd"
        child_tmp = tmp / "child-tmp"
        outside.mkdir()
        cwd.mkdir()
        child_tmp.mkdir()
        jar = outside / "echo.jar"
        shutil.copyfile(staged, jar)
        self.assertFalse(str(jar.resolve()).startswith(str(ROOT.resolve())),
                         f"jar still inside checkout: {jar}\nlog: {logdir}")
        env = sanitized_env(self, logdir, tmpdir=child_tmp, java=java)
        (logdir / "platform.txt").write_text(
            f"java: {java}\ntoken: {token}\njar: {jar}\ncwd: {cwd}\n",
            encoding="utf-8")
        proc = run_jar(self, logdir, "isolated-echo", java, jar,
                       ["out", "side ok", "ünïcodé ✓"],
                       cwd=cwd, env=env)
        self.assertEqual(proc.returncode, 0, f"log: {logdir}\n"
                         f"stderr={proc.stderr!r}")
        self.assertEqual(proc.stdout,
                         echo_expected(["out", "side ok", "ünïcodé ✓"]),
                         f"log: {logdir}")
        self.assertEqual(proc.stderr, b"", f"log: {logdir}")

    def test_isolation_envprobe_no_leak(self) -> None:
        """HARNESS: stripped vars read <UNSET> through the real child path."""
        logdir = case_log(self)
        java, token = require_platform(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-env-"))
        cwd = tmp / "unrelated-cwd"
        child_tmp = tmp / "child-tmp"
        cwd.mkdir()
        child_tmp.mkdir()
        try:
            jar = jb.build_harness_envprobe_jar(tmp / "envprobe.jar", tmp,
                                                timeout=JAVAC_TIMEOUT)
        except RuntimeError as exc:
            self.skipTest(f"QUEUED jarhello HARNESS leg: {exc}")
        canaries = {
            "NIX_STORE": "/jarhello-canary/nix-store",
            "BUILD_ROOT": "/jarhello-canary/build-root",
            "JAVA_TOOL_OPTIONS": "-Djarhello.canary=true",
            "GHC_JVM_CANARY": "canary",
        }
        passthrough = "JARHELLO_PASSTHROUGH_OK"
        env = sanitized_env(
            self, logdir, tmpdir=child_tmp, java=java, canaries=canaries,
            extra={passthrough: "visible"})
        (logdir / "platform.txt").write_text(
            f"java: {java}\ntoken: {token}\njar: {jar}\n", encoding="utf-8")
        names = [*canaries, passthrough]
        proc = run_jar(self, logdir, "envprobe", java, jar, names,
                       cwd=cwd, env=env)
        self.assertEqual(proc.returncode, 0, f"log: {logdir}\n"
                         f"stderr={proc.stderr!r}")
        self.assertEqual(proc.stderr, b"", f"log: {logdir}")
        want = "".join(f"{n}=<UNSET>\n" for n in canaries) \
            + f"{passthrough}=visible\n"
        self.assertEqual(proc.stdout, want.encode("utf-8"),
                         f"child env leaked a stripped binding or dropped "
                         f"the passthrough control\nwant: {want!r}\n"
                         f"got:  {proc.stdout!r}\nlog: {logdir}")

    def test_twice_no_orphans_harness(self) -> None:
        """HARNESS: two sequential launches; pids reaped; no leaks."""
        logdir = case_log(self)
        java, token = require_platform(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-orph-"))
        cwd = tmp / "unrelated-cwd"
        child_tmp = tmp / "child-tmp"
        cwd.mkdir()
        child_tmp.mkdir()
        try:
            jar = jb.build_harness_echo_jar(tmp / "echo.jar", tmp,
                                            timeout=JAVAC_TIMEOUT)
        except RuntimeError as exc:
            self.skipTest(f"QUEUED jarhello HARNESS leg: {exc}")
        env = sanitized_env(self, logdir, tmpdir=child_tmp, java=java)
        (logdir / "platform.txt").write_text(
            f"java: {java}\ntoken: {token}\njar: {jar}\n", encoding="utf-8")
        jvm_tmp = observe_jvm_tmpdir(self, logdir, java, env=env, cwd=cwd,
                                     child_tmp=child_tmp)
        owned_roots = {"child-tmp": child_tmp, "cwd": cwd,
                       "jar-dir": jar.parent}
        before_owned = {name: snapshot_files(root)
                        for name, root in owned_roots.items()}
        before_observed = snapshot_top_level(jvm_tmp)
        children: list[OwnedChild] = []
        for i in range(2):
            child = popen_jar(
                self, logdir, f"launch-{i}",
                [java, "-jar", str(jar), f"run-{i}"], cwd=cwd, env=env)
            children.append(child)
            self.assertEqual(child.returncode, 0,
                             f"launch {i}: status {child.returncode}, "
                             f"stderr={child.stderr!r}\nlog: {logdir}")
            self.assertEqual(child.stdout, f"run-{i}\n".encode("utf-8"),
                             f"launch {i}: stdout {child.stdout!r}\n"
                             f"log: {logdir}")
            self.assertEqual(child.stderr, b"", f"launch {i}\nlog: {logdir}")
            assert_reaped(self, child, logdir, f"launch {i}")
        (logdir / "pids.txt").write_text(
            "\n".join(str(c.pid) for c in children) + "\n", encoding="utf-8")
        leaked_owned = {name: snapshot_files(root) - before_owned[name]
                        for name, root in owned_roots.items()}
        leaked_observed = sorted(snapshot_top_level(jvm_tmp) - before_observed)
        (logdir / "leak-diff.txt").write_text(
            "".join(f"{name} ({owned_roots[name]}) new: "
                    f"{sorted(new)}\n"
                    for name, new in leaked_owned.items())
            + f"observed-jvm-tmpdir top level ({jvm_tmp}) new (FORENSIC, shared "
            f"dir on macOS -- not verdict-critical): {leaked_observed}\n",
            encoding="utf-8")
        for name, new in leaked_owned.items():
            self.assertEqual(new, set(),
                             f"leaked files under owned {name} "
                             f"({owned_roots[name]}): {sorted(new)}\n"
                             f"log: {logdir}")

    def test_signal_assertion_mechanics_selfcheck(self) -> None:
        """HARNESS helper self-check: self-SIGTERM child => returncode -15.

        Exercises the waitpid-caliber assertion path (Popen returncode<0,
        never 128+sig synthesis) the QUEUED packaged signal leg uses, with
        a trivial POSIX self-signaling child. Not Haskell, not the
        launcher: mechanics only.
        """
        if os.name != "posix":
            self.skipTest("QUEUED jarhello HARNESS self-check: needs POSIX "
                          "sh/kill.")
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-sigmech-"))
        cwd = tmp / "cwd"
        child_tmp = tmp / "child-tmp"
        cwd.mkdir()
        child_tmp.mkdir()
        # No JDK for the POSIX self-check child (plain /bin/sh).
        env = sanitized_env(self, logdir, tmpdir=child_tmp, java=None)
        child = popen_jar(self, logdir, "self-term",
                           ["/bin/sh", "-c", "kill -TERM $$"],
                           cwd=cwd, env=env)
        self.assertEqual(child.returncode, -signal.SIGTERM,
                         f"expected waitpid signal death (-{signal.SIGTERM}), "
                         f"got {child.returncode}\nlog: {logdir}")
        assert_reaped(self, child, logdir, "self-term")


class JarRealTarget(unittest.TestCase):
    """Real-product legs behind `make jar-hello` (QUEUED until it lands).

    Every method gates on the supported platform and on the
    integrator-owned target, then builds via `make jar-hello
    JAR_OUT=<path>` (+ OPT/MAIN_IS/FIXTURE selectors) and runs exactly
    `java -jar`. Until the target exists each leg skips loudly and stays
    counted; the structural + HARNESS classes carry the coverage.
    """

    @classmethod
    def setUpClass(cls) -> None:
        print(f"[jarhello] LOG_ROOT: {log_root()}")

    def _real_run_setup(self, logdir: Path
                        ) -> tuple[str, str, Path, Path, dict[str, str]]:
        java, token = require_platform(self)
        require_real_target(self)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-real-"))
        cwd = tmp / "unrelated-cwd"
        child_tmp = tmp / "child-tmp"
        cwd.mkdir()
        child_tmp.mkdir()
        env = sanitized_env(self, logdir, tmpdir=child_tmp, java=java)
        (logdir / "platform.txt").write_text(
            f"java: {java}\ntoken: {token}\n", encoding="utf-8")
        return java, token, cwd, child_tmp, env

    def _hello_exact(self, opt: str) -> None:
        # Decoupled per profile: each leg builds and runs ONLY its own OPT
        # jar. O0's known-unsupported CAF root must never block O1 evidence.
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        jar = build_real_jar(self, logdir, f"hello-{opt}", (f"OPT={opt}",))
        import hashlib  # local: only the per-profile evidence note needs it

        (logdir / "opt-support.txt").write_text(
            f"OPT={opt} jar: {jar}\n"
            f"sha256: {hashlib.sha256(jar.read_bytes()).hexdigest()}\n",
            encoding="utf-8")
        proc = run_jar(self, logdir, f"hello-{opt}", java, jar, [],
                       cwd=cwd, env=env)
        self.assertEqual(proc.returncode, 0,
                         f"hello {opt}: status {proc.returncode}, "
                         f"stderr={proc.stderr!r}\nlog: {logdir}")
        self.assertEqual(proc.stdout, jb.HELLO_BYTES,
                         f"hello {opt}: stdout must be EXACTLY 10 bytes "
                         f"`Hello JVM!`\ngot: {proc.stdout!r}\n"
                         f"log: {logdir}")
        self.assertEqual(len(proc.stdout), 10, f"log: {logdir}")
        self.assertEqual(proc.stderr, b"",
                         f"hello {opt}: stderr not empty: "
                         f"{proc.stderr!r}\nlog: {logdir}")

    def test_hello_exact_O0(self) -> None:
        """Real Hello at OPT=O0: exactly `Hello JVM!`, silent, status 0.

        O0 emits a genuine updatable-CAF entry root; CAF-root execution
        (force under update frames, then void-apply the IO action) routes
        through Linker+CafEntryOps. This is O0 PROGRAM-entry support over
        the retained O1 base (extras compile at the base profile); it is
        not an all-base-O0 claim.
        """
        self._hello_exact("O0")

    def test_hello_exact_O1(self) -> None:
        """Real Hello at OPT=O1: exactly `Hello JVM!`, silent, status 0."""
        self._hello_exact("O1")

    def test_main_is_other_start(self) -> None:
        """-main-is Other.start routes via declaring_module (12 bytes)."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        want = jb.entry_doc(entry=dict(jb.OTHER_START_ENTRY),
                            declaring_module=jb.OTHER_START_DECLARING_MODULE)
        built: Path | None = None
        tried: list[str] = []
        for flag in ("MAIN_IS=Other.start", "MAIN-IS=Other.start"):
            jar = build_real_jar(self, logdir, "main-is", ("FIXTURE=othermain", flag))
            tried.append(f"{flag} -> {jar}")
            entry = json.loads(jb.read_jar_entry(jar, jb.ENTRY_PATH))
            (logdir / "entry.json.txt").write_text(
                json.dumps(entry, sort_keys=True) + "\n", encoding="utf-8")
            if entry == want:
                built = jar
                (logdir / "main-is-flag.txt").write_text(
                    f"worked: {flag}\ntried: {tried}\n", encoding="utf-8")
                break
        self.assertIsNotNone(
            built, "-main-is routing did not take: no MAIN_IS/MAIN-IS flag "
            "produced declaring_module 'Other' with the root entry kept at "
            "the exact :Main.main Ident "
            f"(exact flag name is integrator-owned; tried: {tried}; want: "
            f"{want})\nlog: {logdir}")
        assert built is not None
        proc = run_jar(self, logdir, "main-is-run", java, built, [],
                       cwd=cwd, env=env)
        self.assertEqual(proc.returncode, 0,
                         f"stderr={proc.stderr!r}\nlog: {logdir}")
        self.assertEqual(proc.stdout, jb.OTHER_START_BYTES,
                         f"-main-is output must be EXACTLY 12 bytes "
                         f"`Other start!`\ngot: {proc.stdout!r}\n"
                         f"log: {logdir}")
        self.assertEqual(proc.stderr, b"", f"log: {logdir}")

    def test_argv_compiled_haskell_getargs(self) -> None:
        """QUEUED: compiled-Haskell getArgs through the packaged launcher.

        Depends on the integrator-owned getProgArgv/program-args seam in
        addition to `make jar-hello`; the HARNESS argv legs (direct +
        re-exec) carry byte-exact argv coverage until then.
        """
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        jar = build_real_jar(self, logdir, "echo-hs", ("FIXTURE=echo",))
        for vec_name, vec in ARGV_VECTORS.items():
            with self.subTest(vector=vec_name):
                proc = run_jar(self, logdir, f"getargs-{vec_name}", java,
                               jar, vec, cwd=cwd, env=env)
                want = echo_expected(vec)
                self.assertEqual(
                    proc.returncode, 0,
                    f"getArgs {vec_name}: status {proc.returncode}, "
                    f"stderr={proc.stderr!r} (if this printed Hello, the "
                    f"FIXTURE=echo selector was ignored -- "
                    f"integrator-owned)\nlog: {logdir}")
                self.assertEqual(
                    proc.stdout, want,
                    f"getArgs {vec_name}: stdout mismatch\nwant: {want!r}\n"
                    f"got:  {proc.stdout!r}\nlog: {logdir}")
                self.assertEqual(
                    proc.stderr, b"",
                    f"getArgs {vec_name}: stderr {proc.stderr!r}\n"
                    f"log: {logdir}")

    def test_uncaught_exception(self) -> None:
        """Uncaught `error` => TopHandler report: rc 1, stdout empty, exact shape."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        jar = build_real_jar(self, logdir, "uncaught", ("FIXTURE=uncaught",))
        proc = run_jar(self, logdir, "uncaught-run", java, jar, [],
                       cwd=cwd, env=env)
        self.assertNotEqual(
            proc.returncode, 0,
            f"uncaught: status must be nonzero per the TopHandler contract "
            f"(if this printed Hello, FIXTURE=uncaught was ignored -- "
            f"integrator-owned)\nlog: {logdir}")
        self.assertEqual(
            proc.returncode, 1,
            f"uncaught: TopHandler contract pins status 1, got "
            f"{proc.returncode}\nlog: {logdir}")
        self.assertEqual(
            proc.stdout, b"",
            f"uncaught: the TopHandler report goes to stderr; stdout must "
            f"be EMPTY (got {proc.stdout!r})\nlog: {logdir}")
        # Strict TopHandler.report signature (multi-line, verified against
        # the pinned native oracle over the unchanged fixture file): a
        # contains-check for boom/uncaught/exception also accepts an
        # unrelated Java crash (JVM exit 1 + `Exception in thread ...`),
        # so the exact shape -- header, payload message, HasCallStack
        # backtrace with call site, trailing blank line -- is asserted,
        # and the payload message plus backtrace call site must survive.
        # Exact bytes are pinned via EXPECTED.stderr at integration.
        assert_tophandler_report(self, proc.stderr, logdir, "uncaught")
        pin = FIXTURES / "uncaught" / "EXPECTED.stderr"
        normalised = cflib.normalize_uncaught_stderr(proc.stderr)
        (logdir / "normalised-stderr.bin").write_bytes(normalised)
        if pin.is_file():
            self.assertEqual(
                normalised,
                cflib.normalize_uncaught_stderr(pin.read_bytes()),
                f"uncaught: normalised stderr differs from {pin} (RX-3: "
                f"only the launcher-owned <prog>: prefix is normalised; "
                f"every other byte is exact)\nlog: {logdir}")
        else:
            (logdir / "recorded-stderr-note.txt").write_text(
                "No EXPECTED.stderr pin yet (never invented): the full "
                "stderr above is the recorded TopHandler output; pin it at "
                "integration by copying uncaught-run.stderr.bin to "
                "tests/e2e/fixtures/jarhello/uncaught/EXPECTED.stderr.\n",
                encoding="utf-8")

    def test_exit_status_7(self) -> None:
        """exitWith (ExitFailure 7) => status 7, silent on both streams."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        jar = build_real_jar(self, logdir, "exit7", ("FIXTURE=exit7",))
        proc = run_jar(self, logdir, "exit7-run", java, jar, [],
                       cwd=cwd, env=env)
        self.assertEqual(
            proc.returncode, 7,
            f"exit7: status must be exactly 7, got {proc.returncode} "
            f"(if this printed Hello, FIXTURE=exit7 was ignored -- "
            f"integrator-owned)\nlog: {logdir}")
        self.assertEqual(proc.stdout, b"",
                         f"exit7: stdout {proc.stdout!r}\nlog: {logdir}")
        self.assertEqual(proc.stderr, b"",
                         f"exit7: stderr {proc.stderr!r}\nlog: {logdir}")

    def test_signal_sigterm_packaged(self) -> None:
        """shutdownHaskellAndSignal(SIGTERM) => child dies WIFSIGNALED(-15).

        Through the PACKAGED launcher including its internal re-exec chain:
        if that chain uses spawn+forward instead of exec, the integrator
        must forward the signal death so the owned direct child still
        reports returncode -15 (never 128+sig synthesis), and no owned
        descendant may survive in the child's process group.
        """
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        jar = build_real_jar(self, logdir, "signalterm",
                             ("FIXTURE=signalterm",))
        child = popen_jar(self, logdir, "signalterm-run",
                           [java, "-jar", str(jar)], cwd=cwd, env=env)
        self.assertEqual(
            child.returncode, -signal.SIGTERM,
            f"signalterm: owned child must die WIFSIGNALED(SIGTERM) "
            f"(-{signal.SIGTERM}), got {child.returncode} "
            f"(if this printed Hello, FIXTURE=signalterm was ignored -- "
            f"integrator-owned)\nlog: {logdir}")
        assert_reaped(self, child, logdir, "signalterm")

    def _runtime_entry_negative(self, logdir: Path, java: str, cwd: Path,
                                env: dict[str, str], base: Path,
                                entry_mutation, name: str,
                                must_mention: tuple[str, ...],
                                require_all: tuple[str, ...]) -> None:
        doc = json.loads(jb.read_jar_entry(base, jb.ENTRY_PATH))
        entry_mutation(doc)
        raw = jb.canonical_json(doc)
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-rtneg-"))
        jar = jb.repack_jar(base, tmp / f"{name}.jar", {jb.ENTRY_PATH: raw})
        (logdir / f"{name}.entry.json.txt").write_text(
            raw.decode("utf-8"), encoding="utf-8")
        proc = run_jar(self, logdir, name, java, jar, [], cwd=cwd, env=env)
        self.assertNotEqual(
            proc.returncode, 0,
            f"runtime-negative {name}: corrupt entry.json EXECUTED "
            f"(status 0)\nlog: {logdir}")
        self.assertEqual(
            proc.stdout, b"",
            f"runtime-negative {name}: refused run must print nothing "
            f"(got {proc.stdout!r})\nlog: {logdir}")
        assert_loud_refusal(self, proc.stderr, must_mention, logdir,
                             f"runtime-negative {name}",
                             require_all=require_all)

    def test_negative_runtime_entry_variants(self) -> None:
        """Corrupt entry.json in the REAL jar => loud refusal, no exec."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        base = build_real_jar(self, logdir, "rtneg-base", ())

        def bad_schema(doc: dict) -> None:
            doc["schema"] = 999

        def unknown_key(doc: dict) -> None:
            doc["zzz_unknown_rt"] = 1

        def missing_key(doc: dict) -> None:
            del doc["io"]

        def ord_present(doc: dict) -> None:
            doc["entry"]["ord"] = 0

        variants = [
            ("rtneg-bad-schema", bad_schema, ("entry.json",), ("schema",)),
            ("rtneg-unknown-key", unknown_key,
             ("entry.json",), ("zzz_unknown_rt",)),
            ("rtneg-missing-key", missing_key, ("entry.json",), ("io",)),
            ("rtneg-ord-present", ord_present, ("entry.json",), ("ord",)),
        ]
        for name, mutation, mention, specific in variants:
            with self.subTest(variant=name):
                self._runtime_entry_negative(logdir, java, cwd, env, base,
                                             mutation, name, mention,
                                             specific)

    def test_negative_runtime_missing_entry(self) -> None:
        """REAL jar minus entry.json => loud refusal, no exec."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        base = build_real_jar(self, logdir, "rtneg-base", ())
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-rtneg-"))
        jar = jb.repack_jar(base, tmp / "rtneg-no-entry.jar",
                             {jb.ENTRY_PATH: None})
        proc = run_jar(self, logdir, "rtneg-no-entry", java, jar, [],
                       cwd=cwd, env=env)
        self.assertNotEqual(proc.returncode, 0,
                            f"entryless jar EXECUTED\nlog: {logdir}")
        self.assertEqual(proc.stdout, b"", f"log: {logdir}")
        assert_loud_refusal(self, proc.stderr, ("entry.json", "entry"),
                             logdir, "runtime-negative missing-entry")

    def test_negative_runtime_native_sha(self) -> None:
        """Corrupt native.json sha in the REAL jar => refusal pre-exec."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        base = build_real_jar(self, logdir, "rtneg-base", ())
        blob = jb.read_jar_entry(base, jb.NATIVE_PATH)
        (logdir / "native.json.orig.txt").write_text(
            blob.decode("utf-8", errors="replace"), encoding="utf-8")
        tampered, desc = jb.flip_native_sha(blob)
        (logdir / "tamper.txt").write_text(desc + "\n", encoding="utf-8")
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-rtneg-"))
        jar = jb.repack_jar(base, tmp / "rtneg-bad-sha.jar",
                             {jb.NATIVE_PATH: tampered})
        proc = run_jar(self, logdir, "rtneg-bad-sha", java, jar, [],
                       cwd=cwd, env=env)
        self.assertNotEqual(proc.returncode, 0,
                            f"sha-corrupt jar EXECUTED\nlog: {logdir}")
        self.assertEqual(
            proc.stdout, b"",
            f"sha-corrupt jar printed before refusal "
            f"({proc.stdout!r}): refusal must precede execution\n"
            f"log: {logdir}")
        assert_loud_refusal(self, proc.stderr,
                             ("native.json", "native", "sha", "asset"),
                             logdir, "runtime-negative native-sha")

    def test_negative_runtime_native_asset_missing(self) -> None:
        """REAL jar minus a NATIVE asset => refusal before execution."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        base = build_real_jar(self, logdir, "rtneg-base", ())
        with zipfile.ZipFile(base) as zf:
            natives = sorted(n for n in zf.namelist()
                             if n.startswith("NATIVE/"))
        (logdir / "native-assets.txt").write_text(
            "\n".join(natives) + "\n", encoding="utf-8")
        if not natives:
            self.skipTest(
                "QUEUED jarhello runtime-negative leg: the real jar "
                "carries no NATIVE/ assets, so the missing-asset tamper "
                "cannot be constructed (native.json recorded in the log).")
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-rtneg-"))
        jar = jb.repack_jar(base, tmp / "rtneg-no-asset.jar",
                             {natives[0]: None})
        proc = run_jar(self, logdir, "rtneg-no-asset", java, jar, [],
                       cwd=cwd, env=env)
        self.assertNotEqual(proc.returncode, 0,
                            f"assetless jar EXECUTED\nlog: {logdir}")
        self.assertEqual(
            proc.stdout, b"",
            f"assetless jar printed before refusal ({proc.stdout!r})\n"
            f"log: {logdir}")
        assert_loud_refusal(self, proc.stderr,
                             ("native.json", "native", "asset", natives[0]),
                             logdir, "runtime-negative native-asset")

    def test_negative_runtime_truncated(self) -> None:
        """Truncated REAL jar => loud refusal (JVM zip verdict)."""
        logdir = case_log(self)
        java, _, cwd, _, env = self._real_run_setup(logdir)
        base = build_real_jar(self, logdir, "rtneg-base", ())
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-rtneg-"))
        jar = jb.truncate_jar(base, tmp / "truncated.jar")
        proc = run_jar(self, logdir, "rtneg-truncated", java, jar, [],
                       cwd=cwd, env=env)
        self.assertNotEqual(proc.returncode, 0,
                            f"truncated jar EXITED 0\nlog: {logdir}")
        assert_loud_refusal(self, proc.stderr,
                             ("invalid", "corrupt", "error", "zip", "jar"),
                             logdir, "runtime-negative truncated")

    def test_isolation_real_target(self) -> None:
        """Real jar copied outside the checkout runs green from fresh cwd."""
        logdir = case_log(self)
        java, _, _, _, _ = self._real_run_setup(logdir)
        base = build_real_jar(self, logdir, "isol-base", ())
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-realisol-"))
        outside = tmp / "outside-checkout"
        cwd = tmp / "unrelated-cwd"
        child_tmp = tmp / "child-tmp"
        outside.mkdir()
        cwd.mkdir()
        child_tmp.mkdir()
        jar = outside / "hello.jar"
        shutil.copyfile(base, jar)
        self.assertFalse(str(jar.resolve()).startswith(str(ROOT.resolve())),
                         f"jar still inside checkout: {jar}\nlog: {logdir}")
        env = sanitized_env(self, logdir, tmpdir=child_tmp, java=java)
        proc = run_jar(self, logdir, "isolated-hello", java, jar, [],
                       cwd=cwd, env=env)
        self.assertEqual(proc.returncode, 0,
                         f"stderr={proc.stderr!r}\nlog: {logdir}")
        self.assertEqual(proc.stdout, jb.HELLO_BYTES,
                         f"got: {proc.stdout!r}\nlog: {logdir}")
        self.assertEqual(proc.stderr, b"", f"log: {logdir}")

    def test_twice_no_orphans_real_target(self) -> None:
        """Real jar twice: pids reaped, no leaked native assets/orphans."""
        logdir = case_log(self)
        java, _, _, _, _ = self._real_run_setup(logdir)
        jar = build_real_jar(self, logdir, "orph-base", ())
        tmp = Path(tempfile.mkdtemp(prefix="jarhello-realorph-"))
        cwd = tmp / "unrelated-cwd"
        child_tmp = tmp / "child-tmp"
        cwd.mkdir()
        child_tmp.mkdir()
        env = sanitized_env(self, logdir, tmpdir=child_tmp, java=java)
        jvm_tmp = observe_jvm_tmpdir(self, logdir, java, env=env, cwd=cwd,
                                     child_tmp=child_tmp)
        owned_roots = {"child-tmp": child_tmp, "cwd": cwd,
                       "jar-dir": jar.parent}
        before_owned = {name: snapshot_files(root)
                        for name, root in owned_roots.items()}
        before_observed = snapshot_top_level(jvm_tmp)
        children: list[OwnedChild] = []
        for i in range(2):
            child = popen_jar(self, logdir, f"launch-{i}",
                               [java, "-jar", str(jar)], cwd=cwd, env=env)
            children.append(child)
            self.assertEqual(child.returncode, 0,
                             f"launch {i}: status {child.returncode}, "
                             f"stderr={child.stderr!r}\nlog: {logdir}")
            self.assertEqual(child.stdout, jb.HELLO_BYTES,
                             f"launch {i}: {child.stdout!r}\nlog: {logdir}")
            self.assertEqual(child.stderr, b"", f"launch {i}\nlog: {logdir}")
            assert_reaped(self, child, logdir, f"launch {i}")
        (logdir / "pids.txt").write_text(
            "\n".join(str(c.pid) for c in children) + "\n", encoding="utf-8")
        leaked_owned = {name: snapshot_files(root) - before_owned[name]
                        for name, root in owned_roots.items()}
        leaked_observed = sorted(snapshot_top_level(jvm_tmp) - before_observed)
        (logdir / "leak-diff.txt").write_text(
            "".join(f"{name} ({owned_roots[name]}) new: "
                    f"{sorted(new)}\n"
                    for name, new in leaked_owned.items())
            + f"observed-jvm-tmpdir top level ({jvm_tmp}) new (FORENSIC, shared "
            f"dir on macOS -- not verdict-critical): {leaked_observed}\n",
            encoding="utf-8")
        for name, new in leaked_owned.items():
            self.assertEqual(new, set(),
                             f"leaked extracted assets under owned {name} "
                             f"({owned_roots[name]}): {sorted(new)}\n"
                             f"log: {logdir}")
        # Verdict on the ACTUAL extraction root: no owned
        # ghcjvm-native-<childPID>-* leftovers (NativeAssets.DIR_STEM +
        # pid + nonce). Filtered to the exact observed child PIDs so
        # unrelated shared-temp churn cannot fail the run.
        child_pids = {c.pid for c in children}
        owned_leftover = sorted(
            n for n in leaked_observed
            if any(n.startswith(f"{NATIVE_DIR_STEM}{pid}-") for pid in child_pids))
        self.assertEqual(owned_leftover, [],
                         f"leaked owned native-asset dirs in actual JVM tmpdir "
                         f"({jvm_tmp}): {owned_leftover}\nlog: {logdir}")

    def test_license_record_real_target(self) -> None:
        """The REAL jar carries its dependency license record."""
        logdir = case_log(self)
        require_platform(self)
        require_real_target(self)
        jar = build_real_jar(self, logdir, "lic-base", ())
        with zipfile.ZipFile(jar) as zf:
            names = [n for n in zf.namelist()
                     if n.startswith(jb.LICENSE_DIR)]
            self.assertNotEqual(
                names, [], f"real jar has no {jb.LICENSE_DIR} record\n"
                f"log: {logdir}")
            record = zf.read(names[0]).decode("utf-8", errors="replace")
        (logdir / "license-record.txt").write_text(record, encoding="utf-8")
        self.assertTrue(record.strip(), f"empty license record\nlog: {logdir}")
        self.assertIn("apache", record.lower(),
                      f"real license record does not name Apache:\n{record}\n"
                      f"log: {logdir}")


if __name__ == "__main__":
    unittest.main()
