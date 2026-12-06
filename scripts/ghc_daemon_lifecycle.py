#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Resident compiler-daemon lifecycle for managed pixel runs.

Opt-in/auto-managed wrapper around the installed native compiler's
built-in daemon client (``GHC_USE_DAEMON``/``GHC_JVM_USE_DAEMON``,
socket ``GHC_DAEMON_SOCKET``/``GHC_JVM_DAEMON_SOCKET``; the binary
itself routes compiles through the daemon, auto-spawning it under a
spawn lock when the socket is cold). This module owns the per-run
lifecycle the binary cannot: a per-run socket/state dir inside caller
temp, clean startup with a bounded readiness wait, graceful shutdown
and cleanup on exit/SIGTERM, and a deterministic fail-closed fallback
(cold compile, never wrong artifacts, never a hang) when the daemon
is disabled or unavailable.

Environment contract (mirrors ``shouldUseDaemonByEnv`` /
``resolveDaemonSocketPath`` in ``native-hs/codegen/PureCompilerDaemon.hs``):

* ``GHC_USE_DAEMON`` / ``GHC_JVM_USE_DAEMON`` truthy (``1``/``true``/
  ``yes``/``on``, case-insensitive, trimmed) opts into the daemon
  client. Anything else (including unset) keeps the legacy cold
  compile byte-for-byte.
* ``GHC_NO_DAEMON`` / ``GHC_JVM_NO_DAEMON`` set to a non-empty value
  other than ``0`` forces cold compilation even when enabled.
* ``GHC_DAEMON_SOCKET`` (then ``GHC_JVM_DAEMON_SOCKET``) pins the
  socket path. Otherwise the runner assigns a per-run path under the
  state dir; the binary's own target-scoped ``/tmp`` default is only
  used when nobody pins a path.
* ``GHC_DAEMON_TARGET`` / ``GHC_DAEMON_COMPILER_ID``,
  ``GHC_JVM_DAEMON_CORES`` / ``GHC_JVM_DAEMON_IDLE_MS`` pass through
  untouched (the binary resolves them).

Sandbox compatibility: the socket/state dir defaults under ``TMPDIR``
(the same caller-owned temp the upstream driver uses for test
scratch), so a compiler sandbox profile admitting test scratch keeps
working. The serve process itself runs outside the per-test sandbox;
only daemon clients (the sandboxed compiler) connect. Any denial
fails closed to the cold path with one diagnostic line.

Orphan bound: a serve child that outlives its runner (SIGKILL, host
loss) self-exits after its idle timeout (the binary default is 60s,
operator-tunable via ``GHC_JVM_DAEMON_IDLE_MS``), so no extra
reaper is needed.

Standard library only.
"""
from __future__ import annotations

import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

# Truthy enable values (mirrors isUseDaemon: lowercase(trimmed) in
# 1/true/yes/on).
_ENABLE_VALUES = frozenset({"1", "true", "yes", "on"})

#: Env keys opting into the daemon client (either one enables).
USE_VARS = ("GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON")

#: Env keys forcing cold compilation (either one disables, winning
#: over the enable keys, mirroring ``enabled && not disabled``).
NO_VARS = ("GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON")

#: Explicit socket pin (first non-blank wins, mirroring the binary).
SOCKET_VARS = ("GHC_DAEMON_SOCKET", "GHC_JVM_DAEMON_SOCKET")

#: Passthrough identity knobs (never interpreted here).
TARGET_VAR = "GHC_DAEMON_TARGET"
COMPILER_ID_VAR = "GHC_DAEMON_COMPILER_ID"

#: All daemon env keys owned by this contract (for cold fallback stripping).
DAEMON_ENV_VARS = (
    "GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON",
    "GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON",
    "GHC_DAEMON_SOCKET", "GHC_JVM_DAEMON_SOCKET",
)

# Note [B3 daemon env stripping]:
# ``DAEMON_ENV_VARS`` stays a tuple (public contract: stable order for
# documentation and any external introspection), while
# ``strip_daemon_env`` probes the frozenset copy so each of the N
# environment keys costs O(1) instead of an O(len(DAEMON_ENV_VARS))
# tuple scan. ``validate_socket_path`` likewise probes a frozenset of
# the three forbidden characters instead of re-scanning the path per
# character.
_DAEMON_ENV_SET = frozenset(DAEMON_ENV_VARS)
_BAD_SOCKET_CHARS = frozenset(("\0", "\r", "\n"))

#: Bound for a Unix socket path (macOS ``sun_path`` is 104 bytes; the
#: most restrictive common limit, so a pinned path works everywhere).
MAX_SOCKET_PATH_BYTES = 104

#: Bounded waits (seconds).
SERVE_START_TIMEOUT_S = 120.0
STATUS_POLL_INTERVAL_S = 0.5
STOP_TIMEOUT_S = 60.0
PROBE_TIMEOUT_S = 30.0


class DaemonError(ValueError):
    """Invalid daemon configuration (caller fails closed, exit 2)."""


class DaemonUnavailable(RuntimeError):
    """The daemon could not serve (caller falls back to cold compile)."""


def _trimmed(environ: dict[str, str], key: str) -> str:
    value = environ.get(key, "")
    return value.strip() if isinstance(value, str) else ""


def daemon_enabled(environ: dict[str, str]) -> bool:
    """True when the env opts into the daemon client (mirror the binary).

    Any ``NO_*`` key holding a non-empty value other than ``0``
    disables, winning over the enable keys; otherwise any ``USE_*``
    key holding a truthy value enables. Anything else is cold.
    """
    for key in NO_VARS:
        raw = _trimmed(environ, key)
        if raw and raw != "0":
            return False
    return any(_trimmed(environ, key).lower() in _ENABLE_VALUES
               for key in USE_VARS)


def explicit_socket(environ: dict[str, str]) -> str | None:
    """The operator-pinned socket path, or None when unpinned.

    First non-blank of ``GHC_DAEMON_SOCKET`` /
    ``GHC_JVM_DAEMON_SOCKET`` (trimmed, mirroring the binary).
    """
    for key in SOCKET_VARS:
        raw = _trimmed(environ, key)
        if raw:
            return raw
    return None


def validate_socket_path(path: str) -> str | None:
    """Fail-closed validation of an explicit socket path.

    Returns an error string when the path is unusable (relative,
    embedded NUL/newline, or over the socket length bound), else None.
    """
    if not path or not Path(path).is_absolute():
        return "daemon socket must be an absolute path, got %r" % (path,)
    # See Note [B3 daemon env stripping].
    if any(c in _BAD_SOCKET_CHARS for c in path):
        return "daemon socket carries NUL/newline; refusing %r" % (path,)
    if len(path.encode("utf-8")) > MAX_SOCKET_PATH_BYTES:
        return ("daemon socket exceeds %d bytes: %r "
                "(socket paths are bounded; use a shorter TMPDIR)" %
                (MAX_SOCKET_PATH_BYTES, path))
    return None


def validate_daemon_env(environ: dict[str, str]) -> str | None:
    """Fail-closed validation of the daemon env subset (adapter seam).

    Returns an error string when an explicitly pinned socket path is
    unusable, else None. Unpinned (auto-managed) and disabled configs
    always validate: the lifecycle assigns a bounded path, and the
    cold path ignores the rest.
    """
    if not daemon_enabled(environ):
        return None
    pinned = explicit_socket(environ)
    if pinned is None:
        return None
    return validate_socket_path(pinned)


def strip_daemon_env(environ: dict[str, str]) -> dict[str, str]:
    """Copy of ``environ`` with every daemon key removed (cold fallback).

    Never mutates its input; keys absent stay absent.
    """
    # See Note [B3 daemon env stripping].
    return {k: v for k, v in environ.items() if k not in _DAEMON_ENV_SET}


def probe_daemon(prefix: list[str], environ: dict[str, str],
                 timeout_s: float = PROBE_TIMEOUT_S) -> bool:
    """Bounded daemon readiness probe; True only on a clean status answer.

    Runs ``<prefix> --daemon-status`` with captured output (never
    leaking the status JSON into caller streams) and a hard timeout.
    Any failure, refusal, timeout, or spawn error is False: the caller
    falls back to the cold path deterministically.
    """
    if not prefix:
        return False
    try:
        proc = subprocess.run(
            [*prefix, "--daemon-status"],
            stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, env=dict(environ),
            timeout=timeout_s, check=False)
    except (OSError, subprocess.SubprocessError):
        return False
    return proc.returncode == 0


class ManagedDaemon:
    """Per-run daemon lifecycle: state dir, serve, readiness, shutdown.

    Auto mode (no pinned socket): creates ``<tmp>/ghcd-daemon-*/``,
    serves ``<compiler> --daemon-serve --socket <dir>/ghcd.sock``
    detached in its own process group, waits for ``--daemon-status``
    within the start bound, and on close stops the daemon
    (``--daemon-stop``), then removes the socket and state dir.
    Pinned mode (operator socket): probe-only; never serves or stops
    another owner's daemon, and never touches the pinned path.

    Every failure raises :class:`DaemonUnavailable` with the cause;
    callers fall back to the cold path with one diagnostic line.
    """

    def __init__(self, compiler: str, environ: dict[str, str] | None = None,
                 tmpdir: str | None = None,
                 start_timeout_s: float = SERVE_START_TIMEOUT_S,
                 stop_timeout_s: float = STOP_TIMEOUT_S) -> None:
        self._compiler = compiler
        self._environ = dict(os.environ if environ is None else environ)
        self._tmpdir = tmpdir
        self._start_timeout_s = start_timeout_s
        self._stop_timeout_s = stop_timeout_s
        self._state_dir: Path | None = None
        self._owned_dir = False
        self._socket: str | None = None
        self._serve_proc: subprocess.Popen | None = None
        self._serve_log: Path | None = None
        self._active = False

    @property
    def socket_path(self) -> str | None:
        """The socket this run pinned (None until :meth:`start`)."""
        return self._socket

    @property
    def state_dir(self) -> Path | None:
        """The owned per-run state dir (None in pinned mode)."""
        return self._state_dir if self._owned_dir else None

    def _child_env(self) -> dict[str, str]:
        env = dict(self._environ)
        assert self._socket is not None
        env["GHC_DAEMON_SOCKET"] = self._socket
        env.pop("GHC_JVM_DAEMON_SOCKET", None)
        return env

    def start(self) -> str:
        """Bring up the run daemon; return the pinned socket path.

        Raises :class:`DaemonUnavailable` on any failure (invalid
        compiler, mkdir failure, serve spawn failure, or the
        readiness bound expiring).
        """
        if self._active:
            assert self._socket is not None
            return self._socket
        if not self._compiler or "\0" in self._compiler:
            raise DaemonUnavailable("daemon compiler path is missing")
        compiler_path = Path(self._compiler)
        if not compiler_path.is_absolute():
            raise DaemonUnavailable(
                "daemon compiler path is not absolute: %r" % (self._compiler,))
        pinned = explicit_socket(self._environ)
        if pinned is not None:
            problem = validate_socket_path(pinned)
            if problem is not None:
                raise DaemonUnavailable(problem)
            self._socket = pinned
            self._owned_dir = False
            if not self._wait_ready(self._child_env()):
                raise DaemonUnavailable(
                    "pinned daemon socket has no live daemon: %s" % pinned)
            self._active = True
            return pinned
        # Caller temp first (the run env owns the test scratch
        # TMPDIR), then the process env, then the platform default.
        base = (self._tmpdir or self._environ.get("TMPDIR")
                or os.environ.get("TMPDIR") or "/tmp")
        try:
            self._state_dir = Path(tempfile.mkdtemp(prefix="ghcd-daemon-",
                                                    dir=base))
        except OSError as exc:
            raise DaemonUnavailable(
                "cannot create daemon state dir under %r: %s" % (base, exc))
        self._owned_dir = True
        self._socket = str(self._state_dir / "ghcd.sock")
        problem = validate_socket_path(self._socket)
        if problem is not None:
            self._cleanup_dir()
            raise DaemonUnavailable(problem)
        log = self._state_dir / "daemon.log"
        try:
            handle = log.open("wb")
        except OSError as exc:
            self._cleanup_dir()
            raise DaemonUnavailable(
                "cannot open daemon log %s: %s" % (log, exc))
        self._serve_log = log
        try:
            # Own process group: a runner SIGTERM/SIGINT kills the
            # runner, not the serve child mid-compile; normal flow
            # stops it via --daemon-stop in close(). Orphans self-exit
            # on the idle timeout (see module docstring).
            self._serve_proc = subprocess.Popen(
                [self._compiler, "--daemon-serve", "--socket", self._socket],
                stdin=subprocess.DEVNULL, stdout=handle, stderr=subprocess.STDOUT,
                env=self._child_env(), start_new_session=True)
        except OSError as exc:
            handle.close()
            self._cleanup_dir()
            raise DaemonUnavailable("daemon serve spawn failed: %s" % (exc,))
        finally:
            # The child holds its own descriptor now (or is gone and
            # the readiness wait will fail closed below).
            try:
                handle.close()
            except OSError:
                pass
        if not self._wait_ready(self._child_env()):
            self._stop_owned()
            raise DaemonUnavailable(
                "daemon did not answer within %.0fs on %s (see %s)" %
                (self._start_timeout_s, self._socket, log))
        self._active = True
        return self._socket

    def _wait_ready(self, env: dict[str, str]) -> bool:
        deadline = time.monotonic() + self._start_timeout_s
        prefix = self._exec_prefix()
        while time.monotonic() < deadline:
            if self._serve_proc is not None and self._serve_proc.poll() is not None:
                return False
            if probe_daemon(prefix, env, timeout_s=min(
                    PROBE_TIMEOUT_S, max(1.0, deadline - time.monotonic()))):
                return True
            time.sleep(STATUS_POLL_INTERVAL_S)
        return probe_daemon(prefix, env, timeout_s=1.0)

    def _exec_prefix(self) -> list[str]:
        return [self._compiler]

    def _stop_owned(self) -> None:
        proc, self._serve_proc = self._serve_proc, None
        if proc is not None and proc.poll() is None:
            try:
                proc.terminate()
            except (OSError, ProcessLookupError):
                pass
            try:
                proc.wait(timeout=self._stop_timeout_s)
            except (OSError, subprocess.SubprocessError):
                try:
                    proc.kill()
                except (OSError, ProcessLookupError):
                    pass

    def stop(self) -> None:
        """Graceful shutdown: ``--daemon-stop`` the owned daemon only.

        Pinned (operator-owned) daemons are never stopped. Idempotent;
        failures are swallowed after best effort (cleanup still runs).
        """
        if not self._active:
            self._cleanup_dir()
            return
        self._active = False
        try:
            if self._owned_dir and self._socket is not None:
                try:
                    subprocess.run(
                        [self._compiler, "--daemon-stop", "--socket", self._socket],
                        stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                        stderr=subprocess.DEVNULL, env=self._child_env(),
                        timeout=self._stop_timeout_s, check=False)
                except (OSError, subprocess.SubprocessError):
                    pass
        finally:
            self._stop_owned()
            self._cleanup_dir()

    def _cleanup_dir(self) -> None:
        if self._owned_dir and self._state_dir is not None:
            shutil.rmtree(self._state_dir, ignore_errors=True)
        self._state_dir = None
        self._owned_dir = False

    def close(self) -> None:
        """Idempotent shutdown plus owned-dir cleanup."""
        self.stop()

    def __enter__(self) -> "ManagedDaemon":
        self.start()
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()


def daemon_env_for_run(environ: dict[str, str], socket_path: str) -> dict[str, str]:
    """Copy of ``environ`` pinning this run's daemon socket.

    Sets ``GHC_DAEMON_SOCKET`` (clearing the legacy alias so exactly
    one pin wins, mirroring the binary's precedence) for driver/test
    children to inherit.
    """
    env = dict(environ)
    env["GHC_DAEMON_SOCKET"] = socket_path
    env.pop("GHC_JVM_DAEMON_SOCKET", None)
    return env


def main(argv: list[str] | None = None) -> int:
    """Smoke the lifecycle helpers without a toolchain (self-check).

    ``--self-check`` exercises mode resolution, socket validation,
    and cold-fallback stripping purely; it never spawns a compiler.
    """
    args = list(sys.argv[1:] if argv is None else argv)
    if args != ["--self-check"]:
        print("usage: ghc_daemon_lifecycle.py --self-check", file=sys.stderr)
        return 2
    failures: list[str] = []

    def check(name: str, cond: bool) -> None:
        if not cond:
            failures.append(name)

    check("disabled-empty", daemon_enabled({}) is False)
    check("enabled-1", daemon_enabled({"GHC_USE_DAEMON": "1"}) is True)
    check("enabled-true", daemon_enabled({"GHC_JVM_USE_DAEMON": " True "}) is True)
    check("enabled-no", daemon_enabled({"GHC_USE_DAEMON": "no"}) is False)
    check("no-wins", daemon_enabled(
        {"GHC_USE_DAEMON": "1", "GHC_JVM_NO_DAEMON": "yes"}) is False)
    check("no-zero-keeps", daemon_enabled(
        {"GHC_USE_DAEMON": "1", "GHC_NO_DAEMON": "0"}) is True)
    check("sock-precedence",
          explicit_socket({"GHC_DAEMON_SOCKET": " /a.sock ",
                           "GHC_JVM_DAEMON_SOCKET": "/b.sock"}) == "/a.sock")
    check("sock-alias",
          explicit_socket({"GHC_JVM_DAEMON_SOCKET": "/b.sock"}) == "/b.sock")
    check("sock-absent", explicit_socket({}) is None)
    check("sock-valid", validate_socket_path("/tmp/ghcd.sock") is None)
    check("sock-relative",
          validate_socket_path("rel.sock") is not None)
    check("sock-long",
          validate_socket_path("/" + "s" * 104) is not None)
    check("sock-newline",
          validate_socket_path("/tmp/a\nb.sock") is not None)
    check("validate-disabled", validate_daemon_env({}) is None)
    check("validate-bad", validate_daemon_env(
        {"GHC_USE_DAEMON": "1", "GHC_DAEMON_SOCKET": "rel"}) is not None)
    stripped = strip_daemon_env({"GHC_USE_DAEMON": "1", "PATH": "/bin"})
    check("strip", stripped == {"PATH": "/bin"})
    check("probe-empty", probe_daemon([], {}) is False)
    if failures:
        print("ghc_daemon_lifecycle self-check FAILED: %s"
              % ", ".join(failures), file=sys.stderr)
        return 1
    print("ghc_daemon_lifecycle self-check: ok")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
