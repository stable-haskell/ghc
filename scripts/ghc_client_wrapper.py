#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Thin drop-in ``ghc`` / ``jvm-unknown-java25-ghc`` client wrapper.

Forwards every invocation (``cwd``, ``argv``, environment, and ``stdin`` when
``-`` is requested) to the persistent :mod:`ghcd` daemon over a user-owned
Unix domain socket, then reproduces the exact ``stdout`` bytes, ``stderr``
bytes, and exit code. The daemon is auto-started under a file lock when the
socket is cold, so any number of simultaneous clients spawn exactly one daemon.

Set ``GHC_JVM_NO_DAEMON=1`` (or the ``GHC_NO_DAEMON=1`` alias) to bypass the
daemon and exec the underlying compiler directly. Useful per-invocation
management flags:

* ``--no-daemon``: bypass the daemon for this invocation (stripped).
* ``--daemon-status``: print ``ghcd --status`` for the target socket and exit.
* ``--daemon-stop``: request ``ghcd --shutdown`` for the target socket.
"""

from __future__ import annotations

import base64
import hashlib
import json
import os
import signal
import socket
import stat
import struct
import subprocess
import sys
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
GHCD_SCRIPT = REPO_ROOT / "scripts" / "ghcd.py"
DEFAULT_COMPILER = str(
    REPO_ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc"
)

AUTOSTART_TIMEOUT = 10.0
AUTOSTART_POLL_INTERVAL = 0.02


def _socket_tag(compiler: str) -> str:
    """Short stable tag binding a default socket path to one compiler binary."""
    try:
        probe = os.path.abspath(compiler)
        st = os.stat(probe)
        basis = f"{probe}:{st.st_mtime_ns}:{st.st_size}"
    except OSError:
        try:
            probe = os.path.abspath(compiler)
        except OSError:
            probe = str(compiler)
        basis = f"{probe}:missing"
    return hashlib.sha256(basis.encode("utf-8")).hexdigest()[:12]


def default_socket_path(compiler: str | None = None) -> str:
    """Mirror of ``ghcd.default_socket_path`` kept dependency-free."""
    override = os.environ.get("GHC_JVM_DAEMON_SOCKET")
    if override:
        return override
    run_dir = os.environ.get("XDG_RUNTIME_DIR", "/tmp") or "/tmp"
    try:
        uid = os.getuid()
    except AttributeError:  # pragma: no cover - non-POSIX fallback
        uid = 0
    comp = compiler if compiler is not None else real_compiler()
    return os.path.join(run_dir, f"ghc-jvm-{uid}", f"ghcd-{_socket_tag(comp)}.sock")


def real_compiler() -> str:
    """Underlying compiler used for bypass mode and daemon spawning."""
    return os.environ.get("GHC_JVM_REAL_COMPILER", DEFAULT_COMPILER)


# Note [B3 client response buffering]:
# The daemon response accumulates in a chunk list joined once. Repeated
# ``buf += chunk`` on immutable ``bytes`` copies the whole prefix per
# chunk (O(N^2) on large stdout/stderr payloads). The delimiter is the
# single byte ``b"\n"``, which can never straddle two chunks, so testing
# each chunk preserves the exact loop-exit behavior while the running
# total preserves the exact size-limit check.
def _read_response(conn: socket.socket) -> dict:
    parts: list[bytes] = []
    total = 0
    while True:
        chunk = conn.recv(65536)
        if not chunk:
            break
        parts.append(chunk)
        total += len(chunk)
        if total > 256 * 1024 * 1024:
            raise ValueError("response exceeds size limit")
        if b"\n" in chunk:
            break
    line, _, _ = b"".join(parts).partition(b"\n")
    if not line.strip():
        raise ValueError("empty daemon response")
    return json.loads(line.decode("utf-8"))


def _verify_daemon_socket(conn: socket.socket, socket_path: str) -> bool:
    """True when the daemon socket file and peer belong to this user."""
    try:
        st = os.lstat(socket_path)
    except OSError:
        return False
    if not stat.S_ISSOCK(st.st_mode):
        return False
    try:
        uid = os.getuid()
    except AttributeError:  # pragma: no cover - non-POSIX fallback
        return True
    if st.st_uid != uid:
        return False
    if st.st_mode & 0o077:
        return False
    try:
        if hasattr(socket, "SO_PEERCRED"):
            raw = conn.getsockopt(
                socket.SOL_SOCKET, socket.SO_PEERCRED, struct.calcsize("3i")
            )
            _pid, peer_uid, _gid = struct.unpack("3i", raw)
            if peer_uid != uid:
                return False
        else:
            # Best-effort macOS LOCAL_PEERCRED (level 0, type 0x001) check.
            try:
                raw = conn.getsockopt(0, 0x001, 128)
            except OSError:
                raw = b""
            if len(raw) >= 8:
                _version, peer_uid = struct.unpack("II", raw[:8])
                if peer_uid != uid:
                    return False
    except (OSError, ValueError):
        pass
    return True


def _ping(socket_path: str, *, timeout: float = 2.0) -> bool:
    """True when a live, user-owned daemon answers ``status``."""
    try:
        conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    except OSError:
        return False
    try:
        conn.settimeout(timeout)
        conn.connect(socket_path)
        if not _verify_daemon_socket(conn, socket_path):
            return False
        conn.sendall(b'{"op": "status"}\n')
        resp = _read_response(conn)
        return isinstance(resp, dict) and resp.get("status") == "ok"
    except (OSError, ValueError):
        return False
    finally:
        try:
            conn.close()
        except OSError:
            pass


def _socket_dir_ok(sock_dir: str) -> bool:
    """Refuse socket parents that another local user could tamper with."""
    try:
        st_dir = os.lstat(sock_dir)
    except OSError:
        return False
    if stat.S_ISLNK(st_dir.st_mode):
        return False
    if not stat.S_ISDIR(st_dir.st_mode):
        return False
    try:
        uid = os.getuid()
    except AttributeError:  # pragma: no cover - non-POSIX fallback
        return True
    if st_dir.st_uid != uid:
        return False
    mode = stat.S_IMODE(st_dir.st_mode)
    if mode & 0o022:
        return False
    if os.path.basename(os.path.abspath(sock_dir)) == f"ghc-jvm-{uid}":
        if mode != 0o700:
            return False
    return True


def _spawn_daemon(socket_path: str) -> None:
    """Launch a detached daemon inheriting this process's environment."""
    cmd = [
        sys.executable,
        "-B",
        str(GHCD_SCRIPT),
        "--serve",
        "--socket",
        socket_path,
    ]
    with open(os.devnull, "rb") as devnull_in, open(
        os.devnull, "wb"
    ) as devnull_out:
        subprocess.Popen(
            cmd,
            env=os.environ.copy(),
            stdin=devnull_in,
            stdout=devnull_out,
            stderr=devnull_out,
            start_new_session=True,
            close_fds=True,
        )


def ensure_daemon(
    socket_path: str,
    *,
    timeout: float = AUTOSTART_TIMEOUT,
    interval: float = AUTOSTART_POLL_INTERVAL,
) -> bool:
    """Connect to the daemon, auto-starting it under a file lock if cold.

    The ``flock``-guarded double-checked start guarantees that any number of
    simultaneous clients on a cold socket spawn exactly one daemon. Never
    ``chmod`` an existing caller-owned parent directory; refuse insecure
    parents instead.
    """
    if _ping(socket_path):
        return True
    sock_dir = os.path.dirname(os.path.abspath(socket_path)) or "."
    try:
        if not os.path.lexists(sock_dir):
            os.makedirs(sock_dir, mode=0o700, exist_ok=True)
            os.chmod(sock_dir, 0o700)
    except OSError:
        pass
    if not _socket_dir_ok(sock_dir):
        print(
            f"ghc_client_wrapper: refusing insecure socket directory: {sock_dir}",
            file=sys.stderr,
        )
        return False
    try:
        import fcntl

        lock_path = os.path.join(sock_dir, "ghcd.autostart.lock")
        with open(lock_path, "a+b") as lock_file:
            fcntl.flock(lock_file.fileno(), fcntl.LOCK_EX)
            try:
                if _ping(socket_path):
                    return True
                _spawn_daemon(socket_path)
                deadline = time.monotonic() + timeout
                while time.monotonic() < deadline:
                    if _ping(socket_path):
                        return True
                    time.sleep(interval)
                return _ping(socket_path)
            finally:
                try:
                    fcntl.flock(lock_file.fileno(), fcntl.LOCK_UN)
                except OSError:
                    pass
    except ImportError:  # pragma: no cover - POSIX-only fast path
        _spawn_daemon(socket_path)
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if _ping(socket_path):
                return True
            time.sleep(interval)
        return _ping(socket_path)
    except OSError:
        return _ping(socket_path)


def _current_umask() -> int | None:
    """Read the client's umask without changing it."""
    try:
        current = os.umask(0o077)
    except (AttributeError, OSError):
        return None
    os.umask(current)
    return current


def _roundtrip(socket_path: str, req: dict) -> dict:
    """Send one request and wait (unboundedly) for the daemon response.

    ``SIGINT``/``SIGTERM`` during the wait close the connection and exit
    ``128 + signum`` with no traceback so the daemon observes the disconnect
    and cancels the in-flight compile. Queued clients never time out: the
    response wait is unbounded (``settimeout(None)``).
    """
    conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    holders: dict[str, object] = {"conn": conn}
    try:
        old_int = signal.getsignal(signal.SIGINT)
        old_term = signal.getsignal(signal.SIGTERM)
    except (AttributeError, OSError, ValueError):
        old_int = old_term = None
        holders["installed"] = False
    else:
        holders["installed"] = True
        holders["old_int"] = old_int
        holders["old_term"] = old_term

        def _cancel(signum, _frame) -> None:  # noqa: ARG001
            try:
                conn.close()
            except OSError:
                pass
            sys.exit(128 + signum)

        try:
            signal.signal(signal.SIGINT, _cancel)
            signal.signal(signal.SIGTERM, _cancel)
        except (OSError, ValueError):
            holders["installed"] = False
    try:
        conn.settimeout(10.0)
        conn.connect(socket_path)
        if not _verify_daemon_socket(conn, socket_path):
            raise OSError(
                f"refusing untrusted daemon socket: {socket_path}"
            )
        conn.sendall((json.dumps(req) + "\n").encode("utf-8"))
        # Unbounded wait: clients queued behind many jobs must not time out.
        try:
            conn.settimeout(None)
        except OSError:
            pass
        return _read_response(conn)
    finally:
        if holders.get("installed"):
            try:
                signal.signal(signal.SIGINT, holders["old_int"])
                signal.signal(signal.SIGTERM, holders["old_term"])
            except (OSError, ValueError):
                pass
        try:
            conn.close()
        except OSError:
            pass


def run_bypass(args: list[str]) -> int:
    """Exec the underlying compiler directly (no-daemon mode).

    The argument list is passed through untouched: with no scheduler in the
    way, the compiler itself owns ``-j`` semantics.
    """
    compiler = real_compiler()
    try:
        proc = subprocess.run([compiler, *args])
    except FileNotFoundError:
        print(
            f"ghc_client_wrapper: compiler not found: {compiler}", file=sys.stderr
        )
        return 1
    except OSError as exc:
        print(
            f"ghc_client_wrapper: failed to exec {compiler}: {exc}",
            file=sys.stderr,
        )
        return 1
    return proc.returncode


def _ghcd_control(command: str, socket_path: str) -> int:
    """Run ``ghcd --status`` / ``ghcd --shutdown`` against a socket."""
    try:
        proc = subprocess.run(
            [sys.executable, "-B", str(GHCD_SCRIPT), command, "--socket", socket_path]
        )
    except OSError as exc:
        print(f"ghc_client_wrapper: cannot run ghcd {command}: {exc}", file=sys.stderr)
        return 1
    return proc.returncode


def bypass_requested() -> bool:
    """True when the environment selects no-daemon mode (either alias)."""
    return (
        os.environ.get("GHC_JVM_NO_DAEMON") == "1"
        or os.environ.get("GHC_NO_DAEMON") == "1"
    )


def _extract_socket_override(args: list[str]) -> tuple[list[str], str | None]:
    """Split an optional ``--socket PATH`` / ``--socket=PATH`` selection out."""
    kept: list[str] = []
    override: str | None = None
    i = 0
    while i < len(args):
        arg = args[i]
        if arg == "--socket" and i + 1 < len(args):
            override = args[i + 1]
            i += 2
            continue
        if arg.startswith("--socket="):
            override = arg[len("--socket="):]
            i += 1
            continue
        kept.append(arg)
        i += 1
    return kept, override


def main(argv: list[str] | None = None) -> int:
    args = list(sys.argv[1:] if argv is None else argv)
    args, socket_override = _extract_socket_override(args)
    socket_path = (
        socket_override
        or os.environ.get("GHC_JVM_DAEMON_SOCKET")
        or default_socket_path(real_compiler())
    )
    # Note [B3 client flag set]: the four management-flag probes share one
    # O(N) set build so each probe is O(1) instead of a repeated O(N)
    # list scan; ``args`` keeps its order and the ``--no-daemon``
    # filtering is unchanged.
    arg_set = set(args)
    if "--daemon-status" in arg_set:
        return _ghcd_control("--status", socket_path)
    if "--daemon-stop" in arg_set:
        return _ghcd_control("--shutdown", socket_path)
    if "--no-daemon" in arg_set:
        args = [a for a in args if a != "--no-daemon"]
        return run_bypass(args)
    if bypass_requested():
        return run_bypass(args)
    if not _ping(socket_path) and not ensure_daemon(socket_path):
        print(
            f"ghc_client_wrapper: failed to start ghcd on {socket_path}",
            file=sys.stderr,
        )
        return 1
    # See Note [B3 client flag set].
    if "-" in arg_set:
        stdin_b64 = base64.b64encode(sys.stdin.buffer.read()).decode("ascii")
    else:
        # Never block on TTY stdin when no '-' argument requests it.
        stdin_b64 = ""
    req: dict = {
        "op": "compile",
        "cwd": os.getcwd(),
        "argv": args,
        "env": dict(os.environ),
        "stdin_b64": stdin_b64,
    }
    umask = _current_umask()
    if isinstance(umask, int):
        req["umask"] = umask
    res: dict | None = None
    last_exc: Exception | None = None
    for attempt in range(2):
        try:
            res = _roundtrip(socket_path, req)
            if (
                isinstance(res, dict)
                and res.get("status") == "error"
                and "shutting down" in str(res.get("message", ""))
                and attempt == 0
            ):
                if ensure_daemon(socket_path):
                    continue
            break
        except (OSError, ValueError) as exc:
            last_exc = exc
            if attempt == 0 and ensure_daemon(socket_path):
                continue
            print(f"ghc_client_wrapper: daemon request failed: {exc}", file=sys.stderr)
            return 1
    if res is None:
        print(f"ghc_client_wrapper: daemon request failed: {last_exc}", file=sys.stderr)
        return 1
    if not isinstance(res, dict) or res.get("status") == "error":
        message = res.get("message", "unknown daemon error") if isinstance(res, dict) else res
        print(f"ghc_client_wrapper: {message}", file=sys.stderr)
        return 1
    try:
        stdout_data = base64.b64decode(res.get("stdout_b64", "") or "")
        stderr_data = base64.b64decode(res.get("stderr_b64", "") or "")
    except (ValueError, base64.binascii.Error) as exc:
        print(f"ghc_client_wrapper: bad daemon payload: {exc}", file=sys.stderr)
        return 1
    sys.stdout.buffer.write(stdout_data)
    sys.stderr.buffer.write(stderr_data)
    sys.stdout.buffer.flush()
    sys.stderr.buffer.flush()
    try:
        return int(res.get("returncode", 1))
    except (TypeError, ValueError):
        return 1


if __name__ == "__main__":
    sys.exit(main())
