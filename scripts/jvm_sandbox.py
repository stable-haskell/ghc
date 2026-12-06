# SPDX-License-Identifier: Apache-2.0
"""Run a generated program under Goal 0005's sandbox (freeze §8).

`launch` is the one function every run of a generated program goes through
(`ghc_jvm.py launch`, and so `ghc_jvm.py run`, the differential runner, the
negative runner and the stack tests), and the planted probe that controls it.
It

* makes a private run directory holding the profile and `work/`, the only
  writable path. The profile, the JARs and the executable sit outside `work/`,
  so no launch can rewrite what a later launch reads (Goal 0004's MEDIUM-R);
* runs the executable under a deny-default `sandbox-exec` profile. Each allow is
  needed by a clean run, measured by dropping it (`RULES`): exec of that one
  executable, `sysctl-read`, `mach*`, file metadata, `/` itself, CoreServices,
  the JDK, the named inputs, and reading `work/`. Writing `work/` is needed for a
  crash's fatal-error report. `process-fork` and `network*` are denied by the
  default and denied again by name;
* passes a fixed environment (`PATH`, `LC_ALL`, `TMPDIR` set to `work/`), never
  an inherited one, and no standard input;
* bounds the run: a wall timeout and an output cap per stream, both enforced by
  the reader, which then kills the process group; and `RLIMIT_CPU`;
* keeps, before cleanup, the exit status, the capped outputs and a HotSpot
  fatal-error report written to `work/` (`-XX:ErrorFile={work}/...`), then kills
  what is left of the process group and removes the run directory.

`sandbox=False` runs the same argv with no profile and the inherited
environment; `omit` drops named rules and `extra` appends rules, which win as
the last match. All three exist for controls.

Declared bound (freeze §8): macOS only; `sandbox-exec` cannot report denied
paths; JDK 25 has no in-process security manager; HotSpot handles SIGSEGV
itself, so a SIGSEGV ends in a fatal-error report and SIGABRT.

Two further bounds, measured on 2026-09-16 for round B2's findings 2 and 8:

* `file-read-metadata` stays global, so a sandboxed program can stat a path
  outside its inputs. It cannot be scoped: dropping it, and narrowing it to a
  list of system subpaths, each stop the JVM from starting (SIGSEGV, no
  output); denying it under `/Users` gives `ClassNotFoundException`, because
  the JARs live there; and `sandbox-exec` cannot report which path it wanted.
  `mach*` is unrestricted too, and no reach through it is demonstrated.
* Content reads and listings outside the program's inputs are denied, with
  two exceptions the profile grants on purpose and which the first wording of
  this bound wrongly omitted (round C, finding 2): `/` itself is listable
  through the `root` rule (measured: 18 entries), and everything under
  `/System/Library/CoreServices` is readable through the `coreservices` rule
  (measured: `SystemVersion.plist`, 20 lines, build id and product version).
  Both rules are needed -- dropping `root` alone ends the process at once
  (status -6). Symlink reads and writes, a `..` write, and content and
  listings elsewhere are denied (`test_sandbox.py`), and `/Users` is denied.
* The `process-table` rule denies the JDK's `ProcessHandle` route and only
  that (round C, finding 3). It is not a denial of the process table: under
  the same profile `pgrep -f -l .` enumerated 733 processes with command
  lines, against 733 unsandboxed, and neither denying `sysctl-read` entirely
  (732) nor adding `(deny process-info*)` (731) changed that. The governing
  operation for the non-JDK route was not identified. No generated program
  can reach it: `Loader` confines generated classes to a fixed allowlist and
  the native harness is oracle-GHC-compiled corpus Haskell, so this is a
  bound on the claim, not a demonstrated escape.
* No disk bound. §8's bounds are heap, wall clock, CPU, output and child
  processes; none of them is disk, and `TMPDIR` points into `work/`, so a run
  may write there until the filesystem is full.
"""
from __future__ import annotations

import os
import resource
import selectors
import shutil
import signal
import subprocess
import tempfile
import time
from dataclasses import dataclass
from pathlib import Path

SANDBOX_EXEC = "/usr/bin/sandbox-exec"
OUTPUT_CAP = 16 * 1024 * 1024
ENVIRONMENT = {"PATH": "/usr/bin:/bin", "LC_ALL": "C"}
WORK = "{work}"

# Note [B3 sandbox profile building]:
# ``rules`` stringifies each path once and probes a frozenset of
# forbidden characters (the old ``any(ch in str(path) ...)`` rebuilt
# the string per probe character); ``out``/``lines`` grow by
# ``extend`` so the temporary-list copies of ``+=`` disappear; and
# ``native_inputs`` splits each ``otool`` line once (``split()`` with
# no args already skips blank lines, so the separate ``strip()``
# pre-scan is redundant). Profile text and rule order are unchanged.
_UNSAFE_PROFILE_CHARS = frozenset(("\"", "\\", "\n", "\r"))


@dataclass(frozen=True)
class Record:
    status: int
    stdout: bytes
    stderr: bytes
    ended: str | None  # "timeout" or "output cap" when the reader ended the run
    fatal_error_report: str | None

    @property
    def returncode(self) -> int:
        """Alias for `status` (matches `subprocess`/`procgroup` spelling)."""
        return self.status


class UnsafePath(ValueError):
    """A path that the profile text cannot hold safely."""


def rules(work: Path, executable: Path, readable: list[Path], jdk: Path | None,
          literals: tuple[Path, ...] = ()) -> list[tuple[str, str]]:
    """(name, rule) in profile order; `omit` names refer to these.

    Paths are pasted into the profile's string literals, so a path holding a
    double quote, a backslash or a line break is refused rather than escaped.
    `literals` are read-allowed as THEMSELVES only (even when they are
    directories): the one established use is the owned cwd, so getcwd works
    without opening any descendant.
    """
    for path in (work, executable, *readable, *literals, *([jdk] if jdk is not None else [])):
        # See Note [B3 sandbox profile building].
        text = str(path)
        if any(ch in _UNSAFE_PROFILE_CHARS for ch in text):
            raise UnsafePath(f"a sandbox path may not contain a quote, a backslash or a line break: {text!r}")
    out = [
        ("exec", f'(allow process-exec (literal "{executable}"))'),
        ("sysctl", "(allow sysctl-read)"),
        # The process table is read through sysctl, not through file metadata: as
        # shipped a sandboxed program listed 765 processes and 525 command lines.
        # A later rule wins, so the allow stays (ergonomics reads hw.*: without it
        # the JVM dies with "FLAG_SET_ERGO cannot be used to set an invalid value
        # for ReservedCodeCacheSize") and kern.proc alone is denied. Measured: a
        # clean -O1 run of P07TwoArgs is byte-identical with this deny in place.
        ("process-table", '(deny sysctl-read (sysctl-name-prefix "kern.proc"))'),
        ("mach", "(allow mach*)"),
        ("metadata", "(allow file-read-metadata)"),
        ("root", '(allow file-read* (literal "/"))'),
        ("coreservices", '(allow file-read* (subpath "/System/Library/CoreServices"))'),
        # Measured Hello-startup correction: the JDK seeds SecureRandom on
        # first UUID/random use, which stalls for seconds when the standard
        # OS entropy devices are unreadable under deny-default. Exactly these
        # two read-only literals; no /dev subtree, and every write/fork/
        # network denial below is unchanged.
        ("entropy", '(allow file-read* (literal "/dev/urandom"))'),
        ("entropy", '(allow file-read* (literal "/dev/random"))'),
    ]
    if jdk is not None:
        out.append(("jdk", f'(allow file-read* (subpath "{jdk}"))'))
    # See Note [B3 sandbox profile building].
    out.extend([("inputs", f'(allow file-read* ({"subpath" if p.is_dir() else "literal"} "{p}"))') for p in readable])
    out.extend([("literal", f'(allow file-read* (literal "{p}"))') for p in literals])
    out.extend([
        ("work-read", f'(allow file-read* (subpath "{work}"))'),
        ("work-write", f'(allow file-write* (subpath "{work}"))'),
        ("fork", "(deny process-fork)"),
        ("network", "(deny network*)"),
    ])
    return out


def profile(work: Path, executable: Path, readable: list[Path], jdk: Path | None,
            omit: frozenset[str] = frozenset(), extra: tuple[str, ...] = (),
            literals: tuple[Path, ...] = ()) -> str:
    lines = ["(version 1)", "(deny default)"]
    # See Note [B3 sandbox profile building].
    lines.extend([rule for name, rule in rules(work, executable, readable, jdk, literals) if name not in omit])
    lines.extend(extra)
    return "\n".join(lines) + "\n"


def native_inputs(executable: Path) -> list[Path]:
    """A native harness's inputs: the executable and the store directories of the libraries it links.

    `/usr/lib` libraries come from the system's shared cache and need no allow;
    a GHC-built harness also links libiconv from the Nix store.
    """
    r = subprocess.run(["otool", "-L", str(executable)], capture_output=True, text=True, timeout=60, check=True)
    # See Note [B3 sandbox profile building]: one split per line; a blank
    # line splits to ``[]`` exactly when ``strip()`` is falsy, so the
    # guard and the field select share the single scan.
    libs = []
    for line in r.stdout.splitlines()[1:]:
        parts = line.split()
        if parts:
            libs.append(parts[0])
    return [executable.resolve(), *sorted({Path(lib).parent for lib in libs if lib.startswith("/nix/store/")})]


#: Names `env_extra` may set. HOME is the established need (the pinned
#: JDK 25 crashes with HOME unset; qualified packaged runs pin an owned
#: HOME); GHC_JVM_INNER_TIMER_STDERR enables JarMain's stderr-only
#: NOFIB_INNER_NS marker without -javaagent (which breaks JDK 25 Leyden
#: -XX:AOTCache). Extend only with a named, reviewed need: the sandbox
#: env is a fixed boundary, not a passthrough.
ENV_EXTRA_ALLOWLIST = frozenset({"HOME", "GHC_JVM_INNER_TIMER_STDERR"})


def launch(argv: list[str], *, readable: list[Path], timeout: float, cpu_seconds: int, jdk: Path | None,
           sandbox: bool = True, cap: int = OUTPUT_CAP, omit: frozenset[str] = frozenset(),
           extra: tuple[str, ...] = (), started=None,
           env_extra: dict[str, str] | None = None) -> Record:
    """Run `argv` (`argv[0]` an executable; `{work}` replaced) and return its record.

    `started(proc, work)`, when given, is called once the process exists.
    `env_extra`, when given, adds allowlisted entries (`HOME` only) to the
    child env: merged over the fixed sandbox env, or over the inherited env
    when `sandbox` is False. Anything outside the allowlist refuses loudly.
    """
    if env_extra:
        unknown = set(env_extra) - ENV_EXTRA_ALLOWLIST
        if unknown:
            raise ValueError(f"jvm_sandbox: env_extra allows only {sorted(ENV_EXTRA_ALLOWLIST)}; got {sorted(unknown)}")
    run = Path(tempfile.mkdtemp(prefix="ghc-jvm-run-")).resolve()
    work = run / "work"
    work.mkdir()
    try:
        executable = Path(argv[0]).resolve()
        args = [str(executable), *(a.replace(WORK, str(work)) for a in argv[1:])]
        env = None
        if sandbox:
            sb = run / "profile.sb"
            sb.write_text(profile(work, executable, [Path(p).resolve() for p in readable], jdk, omit, extra),
                          encoding="utf-8")
            args = [SANDBOX_EXEC, "-f", str(sb), *args]
            env = {**ENVIRONMENT, "TMPDIR": str(work), **dict(env_extra or {})}
        elif env_extra:
            env = {**os.environ, **env_extra}

        def limits() -> None:
            resource.setrlimit(resource.RLIMIT_CPU, (cpu_seconds, cpu_seconds))

        proc = subprocess.Popen(args, cwd=work, env=env, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE, start_new_session=True, preexec_fn=limits)
        try:
            if started is not None:
                started(proc, work)
            stdout, stderr, ended = _read(proc, time.monotonic() + timeout, cap)
        finally:
            _end_group(proc)
        reports = sorted(work.glob("hs_err_pid*.log"))
        report = reports[0].read_text(encoding="utf-8", errors="replace") if reports else None
        return Record(proc.returncode, stdout, stderr, ended, report)
    finally:
        shutil.rmtree(run, ignore_errors=True)


def _read(proc: subprocess.Popen, deadline: float, cap: int) -> tuple[bytes, bytes, str | None]:
    streams = {proc.stdout: bytearray(), proc.stderr: bytearray()}

    def result(ended: str | None) -> tuple[bytes, bytes, str | None]:
        return bytes(streams[proc.stdout]), bytes(streams[proc.stderr]), ended

    with selectors.DefaultSelector() as sel:
        for f in streams:
            sel.register(f, selectors.EVENT_READ)
        while sel.get_map():
            left = deadline - time.monotonic()
            if left <= 0:
                return result("timeout")
            for key, _ in sel.select(left):
                chunk = os.read(key.fd, 65536)
                if not chunk:
                    sel.unregister(key.fileobj)
                    continue
                buf = streams[key.fileobj]
                buf += chunk
                if len(buf) > cap:
                    del buf[cap:]
                    return result("output cap")
    try:
        proc.wait(timeout=max(0.0, deadline - time.monotonic()))
    except subprocess.TimeoutExpired:
        return result("timeout")
    return result(None)


def _end_group(proc: subprocess.Popen) -> None:
    """Kill whatever is left of the run's process group, then reap the leader.

    Only while the child is still ours. `_read` reaps it with `proc.wait()` on
    the normal-exit path, and signalling a reaped pid is not harmless: the
    number can have been recycled, and `killpg` would then end an unrelated
    process group. Measured before the guard (round C, finding 5): a plain
    `/bin/echo` run reached `killpg` with the pid already gone, and the
    `ProcessLookupError` below hid it -- as it would hide the recycled case.
    """
    if proc.poll() is None:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
    proc.wait()
    proc.stdout.close()
    proc.stderr.close()
